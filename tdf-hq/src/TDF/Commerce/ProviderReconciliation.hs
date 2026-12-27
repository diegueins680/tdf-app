{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Authoritative reconciliation for hosted providers. Incoming callbacks
-- only wake this processor; all financial state changes depend on an
-- authenticated provider query matching the immutable local binding.
module TDF.Commerce.ProviderReconciliation
  ( ReconciliationDisposition(..)
  , ProviderReconciliationResult(..)
  , recordDeadLetterReview
  , deadLetterReviewExceptionType
  , processProviderEventIO
  , processProviderEventWith
  , applyQueryResult
  , startProviderQueryWorker
  , providerQueryWorkerTickWith
  , providerQueryWorkerIterationWith
  , startPayPhoneReversalWorker
  , payPhoneReversalTickWith
  , ReversalCheckOutcome(..)
  , classifyReversalCheck
  ) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Exception.Safe (tryAny)
import           Control.Monad (forever, void, when)
import qualified Data.Aeson as A
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime, getCurrentTime)
import           Data.UUID (toText)
import           Data.UUID.V4 (nextRandom)
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql
  ( ConnectionPool, Single(..), SqlPersistT, rawExecute, rawSql, runSqlPool, toSqlKey )
import           System.Entropy (getEntropy)
import           System.Environment (lookupEnv)
import           System.IO (hPutStrLn, stderr)

import qualified TDF.Commerce.DatafastRecovery as Datafast
import qualified TDF.Commerce.CheckoutStore as Checkout
import qualified TDF.Commerce.PaymentIntentStore as Intent
import           TDF.Commerce.ProviderAdapter
import           TDF.Commerce.ProviderAdapter.PayPhone (payPhoneButtonReferencePrefix)
import           TDF.Commerce.ProviderAdapter.PlaceToPay (placeToPayApprovedAuthorization)
import           TDF.Commerce.ProviderAdapter.Http
  ( AdapterTransportError(..), executeAdapterRequest, sharedProviderManager )
import qualified TDF.Commerce.ProviderEventStore as ProviderEvent
import qualified TDF.Commerce.ProviderExecutionStore as Execution
import           TDF.Commerce.ProviderCapabilities (ProviderOutcomeCertainty(..))
import           TDF.Commerce.ProviderRuntimeConfig
  ( RuntimeProviderAdapter(..), loadRuntimeProviderAdapter, loadConfiguredCheckoutEnvironment )
import           TDF.Commerce.StateMachine (PaymentEvent(..))
import           TDF.DB (Env(..))
import qualified TDF.Ticketing.Issuance as Issuance
import qualified TDF.Ticketing.Refund as TicketRefund

data ReconciliationDisposition
  = ReconciliationProcessed
  | ReconciliationRetry
  | ReconciliationDeadLetter
  deriving (Eq, Show)

data ProviderReconciliationResult = ProviderReconciliationResult
  { prrDisposition :: ReconciliationDisposition
  , prrSummary     :: Text
  , prrCheckoutId  :: Maybe Text
  , prrAttemptId   :: Maybe Text
    -- | The bound payment of an outcome that recorded no reconciliation
    -- exception of its own. If the inbox event ends as a dead letter the
    -- worker records one from it (PAY-CAPTURE-RECON-001).
  , prrReview      :: Maybe Execution.BoundProviderPayment
    -- | A retry that only waits for the shared authoritative-query budget.
    -- The worker offers the event again after one budget window instead of
    -- the failure backoff.
  , prrBudgetDeferred :: Bool
  } deriving (Eq, Show)

processProviderEventIO
  :: Env
  -> ProviderEvent.ProviderEventPayload
  -> UTCTime
  -> IO ProviderReconciliationResult
processProviderEventIO = processProviderEventWith
  (executeAdapterRequest sharedProviderManager) getCurrentTime

-- | Injectable transport/clock for contract tests. Production always uses the
-- bounded, no-implicit-retry shared transport above. This does not bypass
-- callback trust validation, immutable binding lookup or adapter parsing.
processProviderEventWith
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value))
  -> IO UTCTime
  -> Env
  -> ProviderEvent.ProviderEventPayload
  -> UTCTime
  -> IO ProviderReconciliationResult
processProviderEventWith fetch appliedAt env@Env{envPool} payload now =
  case validateStoredEventEnvelope payload of
    Left problem -> pure (deadLetter problem Nothing)
    Right (provider, environment, rawValue) -> do
      runtimeResult <- loadRuntimeProviderAdapter environment provider
      case runtimeResult of
        Left _ -> pure (retry "Provider runtime configuration is unavailable" Nothing)
        Right RuntimeProviderAdapter{rpaAdapter} ->
          case adapterAssessNotification rpaAdapter rawValue of
            Left _ -> pure (deadLetter "Stored provider callback is invalid" Nothing)
            Right assessment ->
              case validateAssessment payload provider assessment of
                Left problem -> pure (deadLetter problem Nothing)
                Right () -> do
                  boundResult <- runSqlPool
                    (Execution.loadNotificationPayment
                      provider environment (ProviderEvent.pepMerchantRef payload)
                      (notificationExternalId assessment)
                      (notificationMerchantReference assessment))
                    envPool
                  case boundResult of
                    Left _ -> pure (retry
                      "Provider callback has no available immutable binding yet" Nothing)
                    -- A Button return identifies the preparation by reference.
                    -- Its transaction ID becomes evidence only after Confirm.
                    Right payment ->
                      either (const (retry "Hosted provider reconciliation failed" (preConfirmationReview payment))) id
                        <$> tryAny (queryAndApply fetch appliedAt env rpaAdapter payload assessment payment now)

-- The returned Button ID is only a hint until PayPhone confirms the pair.
-- An unrelated ID must not open an exception against the referenced order.
-- Its scheduled job still escalates a genuinely unresolved attempt.
preConfirmationReview :: Execution.BoundProviderPayment -> Maybe Execution.BoundProviderPayment
preConfirmationReview payment
  | Execution.bppProvider payment == Checkout.ProviderPayPhone
  , payPhoneButtonReferencePrefix `T.isPrefixOf` Execution.bppProviderReference payment = Nothing
  | otherwise = Just payment

queryAndApply
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value))
  -> IO UTCTime
  -> Env
  -> ProviderAdapter
  -> ProviderEvent.ProviderEventPayload
  -> NotificationAssessment
  -> Execution.BoundProviderPayment
  -> UTCTime
  -> IO ProviderReconciliationResult
queryAndApply fetch appliedAt Env{envPool} adapter payload assessment payment now = do
  let review = preConfirmationReview payment
  granted <- runSqlPool (Execution.reserveProviderQueryBudget
    (Execution.bppProvider payment) (Execution.bppEnvironment payment)) envPool
  if not granted
    -- Another confirmation holds this window. Waiting for the next one is not
    -- a failure: PayPhone reverses a Button payment left unconfirmed for five
    -- minutes, which the exponential failure backoff would exceed for the
    -- fifth return of a burst.
    then pure (retry "Authoritative query budget is temporarily unavailable" review)
      { prrBudgetDeferred = True }
    else do
      evidence <- queryProviderWithEvidence fetch adapter payment (Just assessment) now
      let queried = fst <$> evidence
      observedAt <- appliedAt
      case queried of
        Left QueryBindingMismatch | Nothing <- review ->
          pure (deadLetter "Button confirmation did not match the returned transaction" Nothing)
        Left QueryBindingMismatch -> do
          runSqlPool (recordQueryMismatch payment observedAt) envPool
          -- The mismatch exception was just recorded; no second one is needed.
          pure (deadLetter "Authoritative query did not match its immutable binding" (Just payment))
            { prrReview = Nothing }
        Left QueryAwaitingReturn -> pure (retry "Waiting for a provider transaction ID" review)
        Left QueryUnsupported -> pure (deadLetter "Stored binding cannot form a safe query" review)
        Left QueryUnavailable -> pure (retry "Authoritative provider query is temporarily unavailable" review)
        Right result -> do
          applied <- runSqlPool (applyQueryResult payment result
            (ProviderEvent.providerEventReferenceId (ProviderEvent.pepReference payload)) observedAt) envPool
          keepAuthorizationCode envPool payment evidence
          -- A committed dead letter recorded its own exception and a processed
          -- event needs none. A refused application, and a payment the provider
          -- still reports as pending or unknown, keep the binding: if the event
          -- runs out of retries the worker records the review from it.
          pure $ either (\problem -> retry problem (Just payment))
            (\disposition -> (resultFor disposition (Just payment))
              { prrReview = if disposition == ReconciliationRetry then Just payment else Nothing }) applied

data QueryFailure = QueryUnsupported | QueryUnavailable | QueryBindingMismatch | QueryAwaitingReturn

-- | The authoritative provider query, with the authorization code a
-- Placetopay answer names for its approved transaction. The code is display
-- evidence for the buyer's payment history and never takes part in admitting
-- the payment.
queryProviderWithEvidence
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value))
  -> ProviderAdapter -> Execution.BoundProviderPayment -> Maybe NotificationAssessment -> UTCTime
  -> IO (Either QueryFailure (AdapterResult, Maybe Text))
queryProviderWithEvidence fetch adapter payment assessment now = do
  nonce <- getEntropy 32
  let locator = PaymentLocator
        { plExternalId = Execution.bppProviderResourceId payment
        , plExpected = ExpectedPayment
            { epReference = Execution.bppProviderReference payment
            , epAmountMinor = Execution.bppAmountMinor payment
            , epCurrency = Execution.bppCurrency payment
            }
        }
      context = AdapterContext now nonce
  case adapterBuildQuery adapter context locator assessment of
    Left _ -> pure (Left QueryUnsupported)
    Right Nothing -> pure (Left QueryAwaitingReturn)
    Right (Just query) -> do
      response <- fetch (statusRequest query)
      pure $ case response of
        Left AdapterTransportError{} -> Left QueryUnavailable
        Right value -> either (const (Left QueryBindingMismatch))
          (\result -> Right (result, authorizationCode value))
          (parseStatusResponse query value)
  where
    authorizationCode value
      | Execution.bppProvider payment == Checkout.ProviderPlaceToPay =
          placeToPayApprovedAuthorization value
      | otherwise = Nothing

-- | After the query result was applied in its own transaction, keep the
-- authorization code of an approved payment. The store accepts it only for an
-- attempt already recorded as succeeded. A failure here is ignored: the code
-- is display evidence and must never undo or block reconciliation.
keepAuthorizationCode
  :: ConnectionPool -> Execution.BoundProviderPayment
  -> Either QueryFailure (AdapterResult, Maybe Text) -> IO ()
keepAuthorizationCode pool payment evidence = case evidence of
  Right (result, Just code) | adapterResultState result == AdapterSucceeded ->
    void $ tryAny $ runSqlPool
      (Execution.recordProviderAuthorizationCode (Execution.bppAttempt payment)
        (Execution.bppProvider payment) code) pool
  _ -> pure ()

-- No thread is started by default. The process switch is also reread each
-- tick; the database gate and account qualification remain independently required.
startProviderQueryWorker :: Env -> IO ()
startProviderQueryWorker env = do
  enabled <- queryWorkerEnabled
  when enabled $ void $ forkIO $ forever $ do
    providerQueryWorkerIterationWith
      (providerQueryWorkerTickWith (executeAdapterRequest sharedProviderManager) env)
      (hPutStrLn stderr)
    threadDelay (5 * 1000000)

providerQueryWorkerIterationWith :: IO Int -> (String -> IO ()) -> IO ()
providerQueryWorkerIterationWith tick logError = do
  outcome <- tryAny tick
  case outcome of
    -- A failed diagnostic must not end lease recovery or repeat provider work.
    -- tryAny deliberately preserves asynchronous cancellation at both boundaries.
    Left _ -> void $ tryAny $ logError
      ("{\"component\":\"provider-query-worker\",\"level\":\"error\","
        <> "\"message\":\"tick failed; lease recovery required\"}")
    Right _ -> pure ()

queryWorkerEnabled :: IO Bool
queryWorkerEnabled = (== Just "true") <$> lookupEnv "COMMERCE_PROVIDER_QUERY_RECOVERY_ENABLED"

-- One job per provider per tick, never a batch of leases aging during HTTP.
-- Tests inject only transport; runtime, flag, account, binding and lease gates
-- are the same as production. Return the number of claimed jobs, not payments.
providerQueryWorkerTickWith
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value)) -> Env -> IO Int
providerQueryWorkerTickWith fetch env@Env{envPool} = do
  enabled <- queryWorkerEnabled
  configuredEnvironment <- loadConfiguredCheckoutEnvironment
  if not enabled then pure 0 else case configuredEnvironment of
    Left _ -> pure 0
    Right environment -> do
      installed <- runSqlPool Execution.providerQueryRecoveryInstalled envPool
      if not installed then pure 0 else do
        placeToPay <- tickProvider environment Checkout.ProviderPlaceToPay
        payPhone <- tickProvider environment Checkout.ProviderPayPhone
        datafast <- Datafast.recoverOne fetch env environment
        pure (placeToPay + payPhone + datafast)
  where
    tickProvider environment provider = do
      runtime <- loadRuntimeProviderAdapter environment provider
      case runtime of
        Left _ -> pure 0
        Right RuntimeProviderAdapter{rpaAdapter} -> do
          _ <- runSqlPool (Execution.enqueueProviderQueries provider environment) envPool
          claimed <- runSqlPool (Execution.claimProviderQuery provider environment) envPool
          case claimed of
            Nothing -> pure 0
            Just claim -> processQueryClaimWith fetch env rpaAdapter claim >> pure 1

processQueryClaimWith
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value)) -> Env
  -> ProviderAdapter -> Execution.ProviderQueryClaim -> IO ()
processQueryClaimWith fetch Env{envPool} adapter claim = do
  prepared <- runSqlPool (validateQueryClaim claim True) envPool
  case prepared of
    Nothing -> pure ()
    Just payment -> do
      now <- getCurrentTime
      evidence <- queryProviderWithEvidence fetch adapter payment Nothing now
      let queried = fst <$> evidence
      observedAt <- getCurrentTime
      processEnabled <- queryWorkerEnabled
      runSqlPool (do
        current <- validateQueryClaim claim False
        case current of
          Nothing -> pure ()
          Just bound
            | not processEnabled -> finish "retry" "process_switch_disabled"
            | bound /= payment -> finish "dead_letter" "binding_changed"
            | otherwise -> case queried of
                Left QueryAwaitingReturn -> finish "retry" "awaiting_provider_return"
                Left QueryUnavailable -> finish "retry" "query_unavailable"
                Left QueryUnsupported -> finish "dead_letter" "query_unsupported"
                Left QueryBindingMismatch -> finish "dead_letter" "query_binding_mismatch"
                Right result -> do
                  applied <- applyQueryResultCorrelated payment result
                    ("provider-query-job:" <> Execution.pqcOperationId claim) observedAt
                  case applied of
                    Left _ -> finish "dead_letter" "query_application_rejected"
                    Right ReconciliationProcessed -> finish "completed" "query_applied"
                    Right ReconciliationRetry -> finish "retry" "provider_nonterminal"
                    Right ReconciliationDeadLetter -> finish "dead_letter" "provider_requires_review"
        ) envPool
      keepAuthorizationCode envPool payment evidence
  where finish = Execution.finishProviderQuery claim

validateQueryClaim
  :: Execution.ProviderQueryClaim -> Bool
  -> SqlPersistT IO (Maybe Execution.BoundProviderPayment)
validateQueryClaim claim closeTerminal = do
  live <- Execution.lockLiveProviderQuery claim
  if not live then pure Nothing else do
    ready <- Execution.queryRecoveryReady (Execution.pqcProvider claim)
      (Execution.pqcEnvironment claim) (Execution.pqcMerchantRef claim)
    terminal <- Execution.providerQueryOperationTerminal claim
    if not ready then finish "retry" "configuration_revoked"
    else if closeTerminal && terminal then finish "completed" "operation_already_terminal"
    else do
      payment <- Execution.loadQueryClaimPayment claim
      case payment of
        Left _ -> finish "dead_letter" "immutable_binding_unavailable"
        Right bound -> pure (Just bound)
  where finish status code = Execution.finishProviderQuery claim status code >> pure Nothing

-- | Apply only an authenticated query parsed by the provider adapter against
-- a database-loaded immutable binding. The caller owns the transaction (and
-- any worker lease lock). A domain rejection rolls back just this application;
-- SQL exceptions escape so the outer transaction can roll back in full.
-- Never use this with callback-supplied financial fields.
applyQueryResult
  :: Execution.BoundProviderPayment
  -> AdapterResult
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
applyQueryResult payment result eventId =
  applyQueryResultCorrelated payment result (correlationId eventId)

applyQueryResultCorrelated
  :: Execution.BoundProviderPayment -> AdapterResult -> Text -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
applyQueryResultCorrelated payment result eventId now = do
  rebound <- Execution.loadBoundProviderPayment
    (Execution.bppProvider payment) (Execution.bppEnvironment payment)
    (Execution.bppMerchantRef payment) (Execution.bppProviderResourceId payment)
    (Just (Execution.bppProviderReference payment))
  if rebound /= Right payment || not (queryResultMatches payment result)
    then pure (Left "Provider query result does not match its immutable binding")
    else do
      rawExecute "SAVEPOINT tdf_provider_query_apply" []
      applied <- applyQueryResultInTransaction payment result eventId now
      case applied of
        Left _ -> rawExecute "ROLLBACK TO SAVEPOINT tdf_provider_query_apply" []
        Right _ -> pure ()
      rawExecute "RELEASE SAVEPOINT tdf_provider_query_apply" []
      pure applied

-- Both supported query parsers return exact money for every status. A create
-- response (which lacks verified money), or a wrongly assembled typed result,
-- must not accidentally become authoritative evidence at this boundary.
queryResultMatches :: Execution.BoundProviderPayment -> AdapterResult -> Bool
queryResultMatches payment result =
  adapterResultExternalId result == Execution.bppProviderResourceId payment
    && adapterResultAmountMinor result == Just (Execution.bppAmountMinor payment)
    && adapterResultCurrency result == Just (Execution.bppCurrency payment)
    && adapterResultCertainty result == expectedCertainty (adapterResultState result)
  where
    expectedCertainty AdapterSucceeded = ProviderSucceeded
    expectedCertainty AdapterDeclined = ProviderConfirmedNoCharge
    expectedCertainty AdapterCancelled = ProviderConfirmedNoCharge
    expectedCertainty _ = ProviderAmbiguous

applyQueryResultInTransaction
  :: Execution.BoundProviderPayment
  -> AdapterResult
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
applyQueryResultInTransaction payment result eventId now = do
  review <- Execution.reviewClosedCheckoutApproval payment result eventId now
  case review of
    Left problem -> pure (Left problem)
    Right True -> pure (Right ReconciliationDeadLetter)
    Right False -> applyUnheldQueryResult payment result eventId now

applyUnheldQueryResult
  :: Execution.BoundProviderPayment -> AdapterResult -> Text -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
applyUnheldQueryResult payment result eventId now = do
  operationResult <- Execution.recordReconciledCreateResult payment result now
  case operationResult of
    Left problem -> pure (Left problem)
    Right () -> case adapterResultState result of
      AdapterSucceeded -> do
        verified <- Checkout.recordVerifiedPayment Checkout.VerifiedPayment
          { Checkout.vpAttempt = Execution.bppAttempt payment
          , Checkout.vpCheckout = Execution.bppCheckout payment
          , Checkout.vpProvider = Execution.bppProvider payment
          , Checkout.vpEnvironment = Execution.bppEnvironment payment
          , Checkout.vpMerchantRef = Execution.bppMerchantRef payment
          , Checkout.vpResourceType = Execution.bppResourceType payment
          , Checkout.vpProviderResource = Execution.bppProviderResourceId payment
          , Checkout.vpProviderResourcePath = Execution.bppProviderResourcePath payment
          , Checkout.vpOrderReference = Execution.bppDomainOrderId payment
          , Checkout.vpProviderReference = Execution.bppProviderReference payment
          , Checkout.vpAmountMinor = Execution.bppAmountMinor payment
          , Checkout.vpCurrency = Execution.bppCurrency payment
          , Checkout.vpEvidence = "server_to_server"
          , Checkout.vpOccurredAt = now
          , Checkout.vpCorrelationId = eventId
          }
        case verified of
          Left problem -> pure (Left problem)
          Right _ -> synchronizePaidOrder payment now
      AdapterDeclined -> confirmNoCharge payment PaymentFailureConfirmed
        "provider_declined" eventId now
      AdapterCancelled -> confirmNoCharge payment PaymentCancellationRequested
        "provider_cancelled" eventId now
      AdapterPending -> markStillProcessing payment eventId now
      AdapterRequiresCustomerAction -> markStillProcessing payment eventId now
      AdapterUnknown -> do
        Checkout.recordReconciliationException
          (Execution.bppProvider payment)
          (Execution.bppEnvironment payment)
          (Execution.bppMerchantRef payment)
          "provider_status_unknown"
          (Checkout.checkoutReferenceId (Execution.bppCheckout payment))
          (Execution.bppProviderResourceId payment)
          (Execution.bppAmountMinor payment)
          (adapterResultAmountMinor result)
          (Execution.bppCurrency payment)
          now
        pure (Right ReconciliationRetry)
      AdapterAuthorized ->
        pure (Left "Unsupported authorization state requires operator review")
      AdapterReversed ->
        pure (Left "Unexpected reversal state requires operator review")

-- Runs inside the reconciliation savepoint. A missing or inconsistent domain
-- order rejects the entire capture, including its ledger, receipt and intent.
-- The checkout/attempt locks serialize replays; the order lock also preserves
-- fulfillment progress made by operators after the original payment.
synchronizePaidOrder
  :: Execution.BoundProviderPayment -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
synchronizePaidOrder payment now = do
  domains <- rawSql "SELECT domain_type,status FROM commerce_checkout_session WHERE id=?::uuid"
    [checkoutParam] :: SqlPersistT IO [(Single Text, Single Text)]
  case domains of
    [(Single "event_ticket_order", Single "paid")] -> do
      tickets <- rawSql
        "SELECT order_id,fulfillment_status,issued_at FROM event_ticket_checkout_runtime\
        \ WHERE checkout_id=?::uuid AND order_id::text=? AND checkout_total_minor=? AND currency=?\
        \ AND payment_status='paid' FOR UPDATE"
        [checkoutParam, orderParam, PersistInt64 (Execution.bppAmountMinor payment),
          PersistText (Execution.bppCurrency payment)]
        :: SqlPersistT IO [(Single Int64, Single Text, Single (Maybe UTCTime))]
      case tickets of
        [(Single orderId, Single "seat_held", Single Nothing)] -> do
          void (Issuance.finalizePaidTicketOrder now (toSqlKey orderId))
          pure (Right ReconciliationProcessed)
        -- Delivery or transfer may have progressed since the first confirmation.
        [(_, _, Single (Just _))] -> pure (Right ReconciliationProcessed)
        _ -> pure (Left "Ticket order does not match an issuable verified checkout")
    [(Single "mixing_mastering", _)] -> do
      orders <- rawSql
        "SELECT status,paid_at FROM service_storefront_order\
        \ WHERE id=?::uuid AND checkout_id=?::uuid AND price_usd_cents=? AND currency=? FOR UPDATE"
        [orderParam, checkoutParam, PersistInt64 (Execution.bppAmountMinor payment),
          PersistText (Execution.bppCurrency payment)]
        :: SqlPersistT IO [(Single Text, Single (Maybe UTCTime))]
      case orders of
        [(_, Single (Just _))] -> pure (Right ReconciliationProcessed)
        [(Single status, Single Nothing)]
          | status `elem` ["pending_payment", "awaiting_payment", "payment_failed",
              "awaiting_manual_confirmation", "datafast_pending", "paypal_pending"] -> do
              rawExecute
                "UPDATE service_storefront_order SET status='paid',payment_provider=?,paid_at=?,updated_at=?\
                \ WHERE id=?::uuid AND checkout_id=?::uuid"
                [PersistText (Checkout.paymentProviderText (Execution.bppProvider payment)),
                  PersistUTCTime now, PersistUTCTime now, orderParam, checkoutParam]
              rawExecute
                "INSERT INTO service_storefront_order_status_change\
                \ (order_id,status,notes,changed_by,created_at)\
                \ VALUES (?::uuid,'paid','Hosted payment confirmed by an authenticated provider query',\
                \ 'provider_authoritative_query',?)"
                [orderParam, PersistUTCTime now]
              pure (Right ReconciliationProcessed)
        _ -> pure (Left "Service order does not match the verified checkout payment")
    [_] -> pure (Right ReconciliationProcessed)
    _ -> pure (Left "Verified checkout is unavailable")
  where
    checkoutParam = PersistText (Checkout.checkoutReferenceId (Execution.bppCheckout payment))
    orderParam = PersistText (Execution.bppDomainOrderId payment)

confirmNoCharge
  :: Execution.BoundProviderPayment
  -> PaymentEvent
  -> Text
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
confirmNoCharge payment event failureCode eventId now = do
  observed <- Execution.validateNoChargeObservation payment
  case observed of
    Left problem -> pure (Left problem)
    Right True -> pure (Right ReconciliationProcessed)
    Right False -> do
      transitioned <- Intent.transitionPaymentIntent
        (Intent.PaymentIntentReference (Execution.bppPaymentIntentId payment))
        event "provider" eventId now
      case transitioned of
        Left problem -> pure (Left problem)
        Right _ -> do
          if event == PaymentCancellationRequested
            then Checkout.recordPaymentCancellation
              (Execution.bppCheckout payment) (Execution.bppAttempt payment)
              (Execution.bppProvider payment) eventId now
            else Checkout.recordPaymentFailure
              (Execution.bppCheckout payment) (Execution.bppAttempt payment)
              (Execution.bppProvider payment) failureCode eventId now
          pure (Right ReconciliationProcessed)

markStillProcessing
  :: Execution.BoundProviderPayment
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ReconciliationDisposition)
markStillProcessing payment eventId now = do
  Checkout.recordPaymentProcessing
    (Execution.bppCheckout payment)
    (Execution.bppAttempt payment)
    (Execution.bppProvider payment)
    eventId
    now
  pure (Right ReconciliationRetry)

recordQueryMismatch
  :: Execution.BoundProviderPayment
  -> UTCTime
  -> SqlPersistT IO ()
recordQueryMismatch payment now =
  Checkout.recordReconciliationException
    (Execution.bppProvider payment)
    (Execution.bppEnvironment payment)
    (Execution.bppMerchantRef payment)
    "provider_query_binding_mismatch"
    (Checkout.checkoutReferenceId (Execution.bppCheckout payment))
    (Execution.bppProviderResourceId payment)
    (Execution.bppAmountMinor payment)
    Nothing
    (Execution.bppCurrency payment)
    now

validateStoredEventEnvelope
  :: ProviderEvent.ProviderEventPayload
  -> Either Text (Checkout.PaymentProvider, Checkout.CheckoutEnvironment, A.Value)
validateStoredEventEnvelope payload = do
  provider <- case ProviderEvent.pepProvider payload of
    "placetopay" -> Right Checkout.ProviderPlaceToPay
    "payphone" -> Right Checkout.ProviderPayPhone
    _ -> Left "Unsupported provider event was routed to hosted-provider reconciliation"
  environment <- case ProviderEvent.pepEnvironment payload of
    "sandbox" -> Right Checkout.CheckoutSandbox
    "production" -> Right Checkout.CheckoutProduction
    _ -> Left "Stored provider event environment is invalid"
  rawValue <- either (const (Left "Stored provider event is not valid JSON")) Right
    (A.eitherDecodeStrict' (ProviderEvent.pepRawPayload payload))
  pure (provider, environment, rawValue)

validateAssessment
  :: ProviderEvent.ProviderEventPayload
  -> Checkout.PaymentProvider
  -> NotificationAssessment
  -> Either Text ()
validateAssessment payload provider assessment
  | Just (notificationExternalId assessment) /=
      ProviderEvent.pepProviderResourceId payload =
      Left "Stored callback resource does not match its immutable metadata"
  | not (notificationRequiresQuery assessment) =
      Left "Provider callback must require authoritative reconciliation"
  | provider == Checkout.ProviderPlaceToPay
      && (ProviderEvent.pepEvidenceType payload /= "signature_verified"
        || not (ProviderEvent.pepSignatureVerified payload)
        || not (notificationAuthenticated assessment)) =
      Left "PlaceToPay callback lacks valid signed evidence"
  | provider == Checkout.ProviderPayPhone
      && (ProviderEvent.pepEvidenceType payload /= "untrusted_callback"
        || ProviderEvent.pepSignatureVerified payload
        || notificationAuthenticated assessment) =
      Left "PayPhone callback trust classification is invalid"
  | otherwise = Right ()

resultFor
  :: ReconciliationDisposition
  -> Maybe Execution.BoundProviderPayment
  -> ProviderReconciliationResult
resultFor disposition payment = ProviderReconciliationResult
  { prrDisposition = disposition
  , prrSummary = case disposition of
      ReconciliationProcessed -> "Authoritative provider state was applied"
      ReconciliationRetry -> "Provider payment remains non-terminal"
      ReconciliationDeadLetter -> "Provider event requires operator review"
  , prrCheckoutId = Checkout.checkoutReferenceId . Execution.bppCheckout <$> payment
  , prrAttemptId = Checkout.paymentAttemptReferenceId . Execution.bppAttempt <$> payment
  , prrReview = payment
  , prrBudgetDeferred = False
  }

deadLetterReviewExceptionType :: Text
deadLetterReviewExceptionType = "provider_event_dead_letter"

-- | Leave an open reconciliation exception for a hosted-provider event that
-- ended as a dead letter while bound to a real payment: the provider may hold
-- captured money that no checkout admitted. It is written only if the inbox
-- row is a dead letter at this attempt, so a former lease holder whose late
-- write was fenced out records nothing; the open-exception fingerprint keeps
-- replays to one row.
recordDeadLetterReview
  :: ProviderEvent.ProviderEventReference
  -> Int
  -> Execution.BoundProviderPayment
  -> UTCTime
  -> SqlPersistT IO ()
recordDeadLetterReview eventRef attemptCount payment now = do
  deadLettered <- rawSql
    "SELECT 1 FROM commerce_provider_event_inbox\
    \ WHERE id = ?::uuid AND processing_status = 'dead_letter' AND attempt_count = ?"
    [ PersistText (ProviderEvent.providerEventReferenceId eventRef)
    , PersistInt64 (fromIntegral attemptCount)
    ]
  case (deadLettered :: [Single Int]) of
    [] -> pure ()
    _ ->
      Checkout.recordReconciliationException
        (Execution.bppProvider payment)
        (Execution.bppEnvironment payment)
        (Execution.bppMerchantRef payment)
        deadLetterReviewExceptionType
        (Checkout.checkoutReferenceId (Execution.bppCheckout payment))
        (Execution.bppProviderResourceId payment)
        (Execution.bppAmountMinor payment)
        Nothing
        (Execution.bppCurrency payment)
        now

retry :: Text -> Maybe Execution.BoundProviderPayment -> ProviderReconciliationResult
retry summary payment = (resultFor ReconciliationRetry payment) { prrSummary = summary }

deadLetter :: Text -> Maybe Execution.BoundProviderPayment -> ProviderReconciliationResult
deadLetter summary payment =
  (resultFor ReconciliationDeadLetter payment) { prrSummary = summary }

correlationId :: Text -> Text
correlationId eventId = "provider-event:" <> T.take 220 eventId

-- | Outcome of one post-capture PayPhone status check.
data ReversalCheckOutcome
  = ReversalCheckStillApproved
  | ReversalCheckReversed
  | ReversalCheckUnknown
  | ReversalCheckMismatch
  | ReversalCheckUnavailable
  deriving (Eq, Show)

-- | Only an authenticated answer that matches the immutable binding and
-- reports the charge reversed may change money. Everything else is a no-op.
classifyReversalCheck
  :: Execution.BoundProviderPayment
  -> Either AdapterTransportError A.Value
  -> (A.Value -> Either AdapterError AdapterResult)
  -> ReversalCheckOutcome
classifyReversalCheck payment response parse = case response of
  Left _ -> ReversalCheckUnavailable
  Right value -> case parse value of
    Left _ -> ReversalCheckMismatch
    Right result
      | adapterResultAmountMinor result /= Just (Execution.bppAmountMinor payment)
          || adapterResultCurrency result /= Just (Execution.bppCurrency payment) ->
          ReversalCheckMismatch
      | adapterResultState result == AdapterSucceeded
          && adapterResultCertainty result == ProviderSucceeded -> ReversalCheckStillApproved
      | adapterResultState result == AdapterReversed
          && adapterResultCertainty result == ProviderSucceeded -> ReversalCheckReversed
      | otherwise -> ReversalCheckUnknown

-- | Reversal reconciliation for verified PayPhone ticket charges (an "Anular"
-- in PayPhone Business, or a TDF same-day reverse whose answer was lost).
-- Off unless COMMERCE_PAYPHONE_REVERSAL_RECONCILIATION_ENABLED is exactly
-- "true"; it also needs the checkout.provider_query_recovery flag with a ready
-- PayPhone account. One charge is checked per minute. A detected reversal
-- completes a refund two parties already approved; otherwise it opens the
-- external_reversal_detected review, which fences admission, and invents no
-- refund (the same rule as an external PayPal refund).
startPayPhoneReversalWorker :: Env -> IO ()
startPayPhoneReversalWorker env = do
  enabled <- reversalWorkerEnabled
  when enabled $ void $ forkIO $ forever $ do
    providerQueryWorkerIterationWith
      (payPhoneReversalTickWith (executeAdapterRequest sharedProviderManager) env)
      (hPutStrLn stderr)
    threadDelay (60 * 1000000)

reversalWorkerEnabled :: IO Bool
reversalWorkerEnabled =
  (== Just "true") <$> lookupEnv "COMMERCE_PAYPHONE_REVERSAL_RECONCILIATION_ENABLED"

-- | One check per tick. The claim commits an audit row before the HTTP call,
-- so a crash cannot make the same charge starve the rest; the application
-- rechecks every gate and the binding after the call.
payPhoneReversalTickWith
  :: (AdapterRequest -> IO (Either AdapterTransportError A.Value)) -> Env -> IO Int
payPhoneReversalTickWith fetch Env{envPool} = do
  enabled <- reversalWorkerEnabled
  configuredEnvironment <- loadConfiguredCheckoutEnvironment
  case (enabled, configuredEnvironment) of
    (True, Right environment) -> do
      runtime <- loadRuntimeProviderAdapter environment Checkout.ProviderPayPhone
      case runtime of
        Left _ -> pure 0
        Right RuntimeProviderAdapter{rpaAdapter} -> do
          installed <- runSqlPool Execution.providerQueryRecoveryInstalled envPool
          correlation <- ("payphone-reversal-check:" <>) . toText <$> nextRandom
          claimed <- if not installed then pure Nothing
            else runSqlPool (claimReversalCandidate environment correlation) envPool
          case claimed of
            Nothing -> pure 0
            Just payment -> do
              now <- getCurrentTime
              nonce <- getEntropy 32
              let locator = PaymentLocator
                    { plExternalId = Execution.bppProviderResourceId payment
                    , plExpected = ExpectedPayment
                        { epReference = Execution.bppProviderReference payment
                        , epAmountMinor = Execution.bppAmountMinor payment
                        , epCurrency = Execution.bppCurrency payment
                        }
                    }
              case adapterBuildSettledStatusQuery rpaAdapter (AdapterContext now nonce) locator of
                Left _ -> runSqlPool (reversalCheckAudit payment correlation "query_unsupported") envPool
                Right query -> do
                  response <- fetch (statusRequest query)
                  let outcome = classifyReversalCheck payment response (parseStatusResponse query)
                  observedAt <- getCurrentTime
                  stillEnabled <- reversalWorkerEnabled
                  applied <- tryAny $ runSqlPool
                    (applyReversalCheck payment outcome stillEnabled correlation observedAt)
                    envPool
                  case applied of
                    Right () -> pure ()
                    Left _ -> runSqlPool (reversalCheckAudit payment correlation "application_failed") envPool
              pure 1
    _ -> pure 0

-- | Recently paid PayPhone ticket charges that still count as paid, least
-- recently checked first. A charge under review, or checked in the last ten
-- minutes, is skipped. PayPhone allows a reversal only on the day of the
-- charge, so two days of history covers it. Only accounts that may be queried
-- now are considered, and a charge whose binding no longer loads is audited as
-- checked: neither can stay first and starve the rest.
claimReversalCandidate
  :: Checkout.CheckoutEnvironment -> Text
  -> SqlPersistT IO (Maybe Execution.BoundProviderPayment)
claimReversalCandidate environment correlation = do
  rows <- rawSql
    ("SELECT checkout.id::text,attempt.merchant_account_ref,binding.provider_resource_id,\
    \ binding.merchant_reference\
    \ FROM commerce_checkout_session checkout\
    \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
    \ JOIN commerce_provider_binding binding ON binding.payment_attempt_id=attempt.id\
    \ AND binding.provider=attempt.provider AND binding.environment=attempt.environment\
    \ AND binding.merchant_account_ref=attempt.merchant_account_ref AND binding.resource_type='sale'\
    \ JOIN commerce_provider_account account ON account.provider=attempt.provider\
    \ AND account.environment=attempt.environment\
    \ AND account.merchant_account_ref=attempt.merchant_account_ref\
    \ JOIN revenue_feature_flag flag ON flag.environment=account.environment\
    \ AND flag.flag_key='checkout.provider_query_recovery'\
    \ WHERE " <> Execution.queryAuthorityPredicate <>
     " AND checkout.domain_type='event_ticket_order' AND checkout.status='paid'\
    \ AND checkout.refunded_minor=0 AND checkout.paid_at>=clock_timestamp()-INTERVAL '2 days'\
    \ AND attempt.status='succeeded' AND attempt.provider='payphone' AND attempt.environment=?\
    \ AND NOT EXISTS (SELECT 1 FROM commerce_reconciliation_exception exception\
    \ WHERE exception.provider='payphone' AND exception.environment=attempt.environment\
    \ AND exception.merchant_account_ref=attempt.merchant_account_ref\
    \ AND exception.provider_reference=binding.provider_resource_id\
    \ AND exception.exception_type='external_reversal_detected' AND exception.status='open')\
    \ AND NOT EXISTS (SELECT 1 FROM commerce_checkout_audit_event audit\
    \ WHERE audit.checkout_id=checkout.id AND audit.event_type='provider_reversal_check'\
    \ AND audit.created_at>clock_timestamp()-INTERVAL '10 minutes')\
    \ ORDER BY (SELECT max(audit.created_at) FROM commerce_checkout_audit_event audit\
    \ WHERE audit.checkout_id=checkout.id AND audit.event_type='provider_reversal_check') NULLS FIRST,\
    \ checkout.paid_at,checkout.id LIMIT 1 FOR UPDATE OF checkout SKIP LOCKED")
    [PersistText (Checkout.checkoutEnvironmentText environment)]
    :: SqlPersistT IO [(Single Text, Single Text, Single Text, Single Text)]
  case rows of
    [(Single checkoutId, Single merchantRef, Single resource, Single reference)] -> do
      ready <- Execution.queryRecoveryReady Checkout.ProviderPayPhone environment merchantRef
      bound <- Execution.loadBoundProviderPayment Checkout.ProviderPayPhone environment
        merchantRef resource (Just reference)
      case bound of
        Right payment | ready -> do
          granted <- Execution.reserveProviderQueryBudget Checkout.ProviderPayPhone environment
          if not granted then pure Nothing else do
            reversalCheckAudit payment correlation "requested"
            pure (Just payment)
        Left _ | ready -> do
          reversalCheckAuditFor (Checkout.CheckoutReference checkoutId) correlation "binding_unavailable"
          pure Nothing
        _ -> pure Nothing
    _ -> pure Nothing

applyReversalCheck
  :: Execution.BoundProviderPayment -> ReversalCheckOutcome -> Bool
  -> Text -> UTCTime -> SqlPersistT IO ()
applyReversalCheck payment outcome enabled correlation now = do
  ready <- Execution.queryRecoveryReady (Execution.bppProvider payment)
    (Execution.bppEnvironment payment) (Execution.bppMerchantRef payment)
  rebound <- Execution.loadBoundProviderPayment
    (Execution.bppProvider payment) (Execution.bppEnvironment payment)
    (Execution.bppMerchantRef payment) (Execution.bppProviderResourceId payment)
    (Just (Execution.bppProviderReference payment))
  if not enabled || not ready || rebound /= Right payment
    then reversalCheckAudit payment correlation "authority_changed"
    else case outcome of
      ReversalCheckStillApproved -> reversalCheckAudit payment correlation "still_approved"
      ReversalCheckUnknown -> reversalCheckAudit payment correlation "status_unknown"
      ReversalCheckMismatch -> reversalCheckAudit payment correlation "query_mismatch"
      ReversalCheckUnavailable -> reversalCheckAudit payment correlation "query_unavailable"
      ReversalCheckReversed -> do
        recorded <- TicketRefund.recordTicketReversal TicketRefund.TicketReversal
          { TicketRefund.trCheckout = Execution.bppCheckout payment
          , TicketRefund.trAttempt = Execution.bppAttempt payment
          , TicketRefund.trProvider = Execution.bppProvider payment
          , TicketRefund.trEnvironment = Execution.bppEnvironment payment
          , TicketRefund.trMerchantRef = Execution.bppMerchantRef payment
          , TicketRefund.trProviderResource = Execution.bppProviderResourceId payment
          , TicketRefund.trMerchantReference = Execution.bppProviderReference payment
          , TicketRefund.trAmountMinor = Execution.bppAmountMinor payment
          , TicketRefund.trCurrency = Execution.bppCurrency payment
          , TicketRefund.trCorrelationId = correlation
          , TicketRefund.trOccurredAt = now
          }
        reversalCheckAudit payment correlation $ case recorded of
          TicketRefund.ReversalRecorded _ -> "reversal_recorded"
          TicketRefund.ReversalAlreadyRecorded -> "reversal_already_recorded"
          TicketRefund.ReversalNeedsReview _ -> "reversal_needs_review"

reversalCheckAudit :: Execution.BoundProviderPayment -> Text -> Text -> SqlPersistT IO ()
reversalCheckAudit = reversalCheckAuditFor . Execution.bppCheckout

reversalCheckAuditFor :: Checkout.CheckoutReference -> Text -> Text -> SqlPersistT IO ()
reversalCheckAuditFor checkout correlation outcome = rawExecute
  "INSERT INTO commerce_checkout_audit_event\
  \ (checkout_id,event_type,actor_type,correlation_id,metadata)\
  \ VALUES (?::uuid,'provider_reversal_check','system',?,\
  \ jsonb_build_object('provider','payphone','outcome',?::text))"
  [ PersistText (Checkout.checkoutReferenceId checkout)
  , PersistText correlation, PersistText outcome
  ]
