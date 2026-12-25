{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | MKT-MERCH-FEE-001 and MKT-MERCH-REFUND-EXEC-001 (ADR 0141), strict
-- administrators only.
--
-- * Staff record the processor's cost of a paid order when the payment method
--   did not report it.
-- * An approved refund of a store order is executed. A PayPal payment is
--   refunded through PayPal and counts only once PayPal's own record of the
--   refund is read back and matches. Every other payment is refunded outside
--   TDF and counts when someone other than its requester records the receipt.
--
-- The refund's money lives in the shared refund ledger
-- ("TDF.Commerce.RefundStore"). Its @processing@ status is the permit to ask
-- the provider once: it is committed before the request and never expires, so
-- a retry, a second person or a restarted server sends nothing again. A
-- request without a verified answer keeps the balance reserved and opens a
-- reconciliation case.
module TDF.Server.MerchRefundExecution
  ( merchRefundExecutionServer
  , merchRefundExecutionServerWithManager
  , refundSelectSql
  , refuseUnknownProcessorFees
  , refuseSettlementWithOpenRefund
  ) where

import           Codec.Picture (DynamicImage(..), convertRGB8, decodeImage, imageHeight, imageWidth, saveJpgImage)
import           Control.Exception (SomeException, try)
import           System.IO (hPutStrLn, stderr)
import           Control.Monad (unless, void, when)
import           Control.Monad.Except (catchError)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, ask, asks, runReaderT)
import           Crypto.Hash (Digest, SHA256, hash)
import           Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Char (isControl)
import           Data.IORef (newIORef, readIORef, writeIORef)
import           Data.Int (Int64)
import           Data.List (isPrefixOf)
import           Data.Maybe (fromMaybe, listToMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (UTCTime, addUTCTime, getCurrentTime)
import           Data.Time.Format.ISO8601 (iso8601ParseM)
import           Data.UUID (UUID)
import qualified Data.UUID as UUID
import           Data.UUID.V4 (nextRandom)
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, rawExecute, rawSql, runSqlPool)
import           Network.HTTP.Client (Manager)
import           Servant
import           Servant.Multipart (FileData(..))
import           System.Directory
  ( canonicalizePath, createDirectoryIfMissing, emptyPermissions, getFileSize, makeAbsolute, removeFile
  , setOwnerReadable, setOwnerSearchable, setOwnerWritable, setPermissions )
import           System.Environment (lookupEnv)
import           System.FilePath ((</>), addTrailingPathSeparator, normalise, takeExtension)

import           TDF.API.Merch
import           TDF.Auth (AuthedUser(..), hasStrictAdminAccess, withCurrentAuthorization)
import qualified TDF.CMS.Models as CMS
import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.MerchProcessorFee
import           TDF.Commerce.MerchRefundExecution
import qualified TDF.Commerce.ProviderAdapter.Http as Http
import qualified TDF.Commerce.ProviderAdapter.PayPalRefund as PayPalRefund
import qualified TDF.Commerce.RefundReconciliation as Recovery
import qualified TDF.Commerce.RefundStore as Refund
import           TDF.Config (assetsRootDir)
import           TDF.DB (Env(..))
import           TDF.Internationalization (formatMinorUnitsDecimal)
import           TDF.Server.ProviderTransport

type AppM = ReaderT Env Handler

merchRefundExecutionServer :: AuthedUser -> ServerT MerchRefundExecutionAPI AppM
merchRefundExecutionServer = merchRefundExecutionServerWithManager Http.sharedProviderManager

-- | The same routes over a given HTTP manager, so tests answer for the provider.
merchRefundExecutionServerWithManager :: Manager -> AuthedUser -> ServerT MerchRefundExecutionAPI AppM
merchRefundExecutionServerWithManager manager user =
       recordProcessorFee user
  :<|> executeRefund manager user
  :<|> reconcileRefund manager user
  :<|> bindProviderReference user
  :<|> recordManualEvidence user

-- ---------------------------------------------------------------------------
-- Shared pieces
-- ---------------------------------------------------------------------------

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

-- | A database refusal (a guard trigger, a concurrent change) is a conflict
-- for the caller, never a 500.
runGuarded :: Text -> SqlPersistT IO a -> AppM a
runGuarded message action = do
  pool <- asks envPool
  outcome <- liftIO (trySql (runSqlPool action pool))
  case outcome of
    Right value -> pure value
    Left failure -> do
      liftIO (logRefusal message failure)
      throwError (conflict message)

trySql :: IO a -> IO (Either SomeException a)
trySql = try

-- | The caller gets a plain refusal; the cause stays in the server's log for
-- whoever has to look into it. It carries no buyer data: database guards and
-- the refund ledger name rules, not people.
logRefusal :: Text -> SomeException -> IO ()
logRefusal message failure =
  hPutStrLn stderr ("[merch-refunds] " <> T.unpack message <> ": " <> take 600 (show failure))

textError :: ServerError -> Text -> ServerError
textError base message = base { errBody = BL.fromStrict (TE.encodeUtf8 message) }

badRequest, conflict, unavailable :: Text -> ServerError
badRequest = textError err400
conflict = textError err409
unavailable = textError err503

actorId :: AuthedUser -> Int64
actorId = fromSqlKey . auPartyId

requireAdmin :: AuthedUser -> AppM ()
requireAdmin user = unless (hasStrictAdminAccess user) (throwError err403)

strictAdmin :: AuthedUser -> Either ServerError ()
strictAdmin current = unless (hasStrictAdminAccess current) (Left err403)

featureEnvironment :: IO Text
featureEnvironment = do
  raw <- lookupEnv "APP_ENV"
  pure $ case fmap (T.toLower . T.strip . T.pack) raw of
    Just "production" -> "production"
    Just "prod" -> "production"
    Just "staging" -> "staging"
    _ -> "sandbox"

flagOn :: Text -> Text -> SqlPersistT IO Bool
flagOn key environment = do
  rows <- rawSql "SELECT enabled FROM revenue_feature_flag WHERE flag_key=? AND environment=? FOR SHARE"
    [PersistText key, PersistText environment] :: SqlPersistT IO [Single Bool]
  pure (rows == [Single True])

-- | Every refund route answers 503 while `merch.refunds` is off.
requireRefunds :: AppM Text
requireRefunds = do
  environment <- liftIO featureEnvironment
  enabled <- runDB (flagOn "merch.refunds" environment)
  unless enabled $ throwError (unavailable "Feature merch.refunds is not enabled in this environment")
  pure environment

audit :: AuthedUser -> Maybe Text -> Text -> Text -> Text -> Value -> SqlPersistT IO ()
audit user storeId action entityType entityId afterState = rawExecute
  "INSERT INTO merch_audit_event(store_id,actor_party_id,actor_type,action,entity_type,entity_id,correlation_id,after_state)\
  \ VALUES(?::uuid,?,'staff',?,?,?,gen_random_uuid()::text,?::jsonb)"
  [ maybe PersistNull PersistText storeId, PersistInt64 (actorId user), PersistText action
  , PersistText entityType, PersistText entityId
  , PersistText (TE.decodeUtf8 (BL.toStrict (encode afterState)))
  ]

safeText :: Text -> Int -> Text -> AppM Text
safeText label limit raw = do
  let value = T.strip raw
  when (T.null value || T.length value > limit || T.any isControl value) $
    throwError (badRequest (label <> " must contain 1 to " <> T.pack (show limit) <> " printable characters"))
  pure value

hashText :: Text -> Text
hashText input = T.pack (show (hash (TE.encodeUtf8 input) :: Digest SHA256))

-- ---------------------------------------------------------------------------
-- Processor cost (MKT-MERCH-FEE-001)
-- ---------------------------------------------------------------------------

-- | Staff record what the processor charged for one paid order, as read from
-- the provider's statement. A cost the payment method itself reported is not
-- edited here, and nothing changes once the order is in a settlement.
recordProcessorFee :: AuthedUser -> UUID -> MerchProcessorFeeRequest -> AppM Value
recordProcessorFee user orderId MerchProcessorFeeRequest{..} = do
  requireAdmin user
  when (mpfAmountMinor < 0) $ throwError (badRequest "amountMinor cannot be negative")
  evidence <- safeText "evidenceReference" 160 mpfEvidenceReference
  when (T.length evidence < 3) $ throwError (badRequest "evidenceReference must contain at least 3 characters")
  note <- traverse (safeText "note" 2000) mpfNote
  let orderText = UUID.toText orderId
  outcome <- runGuarded "The processor cost could not be recorded; reload the order and retry" $ do
    result <- recordStaffProcessorFee orderText mpfAmountMinor evidence note (actorId user)
    case result of
      Right True -> do
        stores <- rawSql "SELECT store_id::text FROM merch_order WHERE id=?::uuid" [PersistText orderText]
          :: SqlPersistT IO [Single Text]
        audit user (listToMaybe [store | Single store <- stores]) "order.processor_fee_recorded" "order" orderText
          (object ["amountMinor" .= mpfAmountMinor, "source" .= processorFeeSourceText FeeStaffRecorded,
            "evidenceReference" .= evidence])
      _ -> pure ()
    pure result
  case outcome of
    Left StaffFeeOrderMissing -> throwError err404
    Left refusal -> throwError (conflict (staffFeeRefusalMessage refusal))
    Right _ -> do
      rows <- runDB (rawSql
        "SELECT jsonb_build_object('orderId',placed.id,'orderNumber',placed.order_number,'currency',placed.currency,\
        \ 'processorFeeMinor',placed.processor_fee_minor,'processorFeeStatus',placed.processor_fee_status,\
        \ 'sellerNetMinor',placed.seller_net_minor,'settlementStatus',placed.settlement_status)\
        \ FROM merch_order placed WHERE placed.id=?::uuid"
        [PersistText orderText] :: SqlPersistT IO [Single CMS.AesonValue])
      maybe (throwError err404) (pure . CMS.unAesonValue) (listToMaybe [value | Single value <- rows])

-- | The orders of a settlement request whose processor cost is unknown are
-- named, so staff know what to record first. The database refuses them too.
refuseUnknownProcessorFees :: [UUID] -> AppM ()
refuseUnknownProcessorFees orderIds = do
  rows <- runDB (rawSql
    "SELECT order_number FROM merch_order WHERE id=ANY(?::uuid[]) AND processor_fee_status='unknown' ORDER BY order_number LIMIT 5"
    [PersistArray (map (PersistText . UUID.toText) orderIds)] :: SqlPersistT IO [Single Text])
  unless (null rows) $ throwError (conflict
    ("Record the processor cost of these orders before preparing their settlement: "
      <> T.intercalate ", " [number | Single number <- rows]))

-- | A settlement is neither approved nor paid while a refund of one of its
-- orders is open: that refund may complete at any moment and change what the
-- seller is owed. The order is named so staff know what to finish first. The
-- database refuses it too (merch_settlement_refund_guard).
refuseSettlementWithOpenRefund :: UUID -> AppM ()
refuseSettlementWithOpenRefund settlementId = do
  rows <- runDB (rawSql
    "SELECT placed.order_number FROM merch_settlement_order linked JOIN merch_order placed ON placed.id=linked.order_id\
    \ WHERE linked.settlement_id=?::uuid AND EXISTS(SELECT 1 FROM commerce_refund refund WHERE refund.checkout_id=placed.checkout_id\
    \ AND refund.status IN ('requested','approved','processing')) ORDER BY placed.order_number LIMIT 5"
    [PersistText (UUID.toText settlementId)] :: SqlPersistT IO [Single Text])
  unless (null rows) $ throwError (conflict
    ("A refund of these orders is still open. Finish or cancel it before approving or paying their settlement: "
      <> T.intercalate ", " [number | Single number <- rows]))

-- ---------------------------------------------------------------------------
-- Refund view
-- ---------------------------------------------------------------------------

-- | One refund of a store order as staff see it. @executionAvailable@ is true
-- only where this system can ask the provider; @receiptRequired@ where the
-- money goes back outside TDF.
refundSelectSql :: Text
refundSelectSql =
  "SELECT jsonb_strip_nulls(jsonb_build_object('id',refund.id,'orderId',order_record.id,\
  \ 'orderNumber',order_record.order_number,'storeId',store.id,'storeName',store.display_name,\
  \ 'issueId',case_record.issue_id,'status',refund.status,'amountMinor',refund.amount_minor,\
  \ 'currency',refund.currency,'reasonCode',refund.reason_code,'requestNote',case_record.request_note,\
  \ 'provider',refund.provider,'providerRefundId',refund.provider_refund_id,\
  \ 'requestedBy',refund.requested_by,'requestedByName',requester.display_name,\
  \ 'approvedBy',refund.approved_by,'approvedByName',approver.display_name,\
  \ 'createdAt',refund.created_at,'completedAt',refund.completed_at,\
  \ 'settlementStatus',order_record.settlement_status,\
  \ 'commissionReversedMinor',order_record.adjusted_minor,\
  \ 'rail',CASE WHEN refund.provider='paypal' THEN 'paypal' ELSE 'manual' END,\
  \ 'executionState',CASE WHEN refund.status='succeeded' THEN 'succeeded' ELSE execution.state END,\
  \ 'executionAvailable',(refund.provider='paypal' AND refund.status='approved'),\
  \ 'readbackAvailable',(refund.provider='paypal' AND refund.status='processing' AND refund.provider_refund_id IS NOT NULL),\
  \ 'providerReferenceNeeded',(refund.provider='paypal' AND refund.status='processing' AND refund.provider_refund_id IS NULL),\
  \ 'receiptRequired',(refund.provider<>'paypal' AND refund.status IN ('approved','processing')),\
  \ 'failureCode',refund.failure_code,\
  \ 'providerStatus',execution.provider_status,\
  \ 'providerFeeRefundedMinor',execution.provider_fee_refunded_minor,\
  \ 'manualEvidence',(SELECT jsonb_build_object('externalReference',evidence.external_reference,\
  \   'refundedAt',evidence.refunded_at,'checksumSha256',evidence.checksum_sha256,'byteSize',evidence.byte_size,\
  \   'submittedBy',evidence.submitted_by,'submittedByName',submitter.display_name,'notes',evidence.notes)\
  \   FROM merch_refund_manual_evidence evidence JOIN party submitter ON submitter.id=evidence.submitted_by\
  \   WHERE evidence.refund_id=refund.id)))\
  \ FROM merch_refund_case case_record\
  \ JOIN commerce_refund refund ON refund.id=case_record.refund_id\
  \ JOIN merch_order order_record ON order_record.id=case_record.order_id AND order_record.checkout_id=refund.checkout_id\
  \ JOIN merch_store store ON store.id=order_record.store_id\
  \ JOIN party requester ON requester.id=refund.requested_by\
  \ LEFT JOIN party approver ON approver.id=refund.approved_by\
  \ LEFT JOIN merch_refund_execution execution ON execution.refund_id=refund.id"

refundView :: Text -> AppM Value
refundView refundId = do
  rows <- runDB (rawSql (refundSelectSql <> " WHERE refund.id=?::uuid") [PersistText refundId]
    :: SqlPersistT IO [Single CMS.AesonValue])
  maybe (throwError err404) (pure . CMS.unAesonValue) (listToMaybe [value | Single value <- rows])

-- ---------------------------------------------------------------------------
-- What is recorded about a refund
-- ---------------------------------------------------------------------------

data Loaded = Loaded
  { lRecord  :: Refund.RefundRecord
  , lOrderId :: Text
  , lStoreId :: Text
  , lFacts   :: RefundFacts
  }

-- | The refund, bound to its store order and support case. With the lock, the
-- refund row is held until the transaction ends, so the decision made on
-- these facts is the one that is carried out.
loadRefund :: Bool -> Text -> SqlPersistT IO (Maybe Loaded)
loadRefund locked refundId = do
  rows <- rawSql
    ("SELECT case_record.order_id::text,order_record.store_id::text,execution.state\
     \ FROM merch_refund_case case_record\
     \ JOIN merch_order order_record ON order_record.id=case_record.order_id\
     \ JOIN commerce_refund refund ON refund.id=case_record.refund_id AND refund.checkout_id=order_record.checkout_id\
     \ LEFT JOIN merch_refund_execution execution ON execution.refund_id=refund.id\
     \ WHERE case_record.refund_id=?::uuid" <> (if locked then " FOR UPDATE OF refund" else ""))
    [PersistText refundId] :: SqlPersistT IO [(Single Text, Single Text, Single (Maybe Text))]
  case rows of
    [(Single orderId, Single storeId, Single state)] -> do
      record <- Refund.loadRefund (Refund.RefundReference refundId)
      pure $ fmap (\found -> Loaded found orderId storeId RefundFacts
        { rfStatus = Refund.rrStatus found
        , rfRequestedBy = Refund.rrRequestedBy found
        , rfApprovedBy = Refund.rrApprovedBy found
        , rfRail = refundRailForProvider (Refund.rrProvider found)
        , rfExecution = state >>= parseExecutionState
        , rfProviderRefundId = Refund.rrProviderRefundId found
        }) record
    _ -> pure Nothing

refundReference :: Loaded -> Refund.RefundReference
refundReference = Refund.rrReference . lRecord

refundIdOf :: Loaded -> Text
refundIdOf = Refund.refundReferenceId . refundReference

requireLoaded :: UUID -> AppM Loaded
requireLoaded refundId = runDB (loadRefund False (UUID.toText refundId)) >>= maybe (throwError err404) pure

-- ---------------------------------------------------------------------------
-- PayPal: one request, then PayPal's own record
-- ---------------------------------------------------------------------------

-- | The capture this refund returns money from: the one PayPal capture bound
-- to the order's successful payment, for the same merchant account, amount
-- and currency.
loadCapture :: Refund.RefundRecord -> SqlPersistT IO (Maybe Text)
loadCapture record = do
  rows <- rawSql
    "SELECT b.provider_resource_id FROM commerce_provider_binding b\
    \ JOIN commerce_payment_attempt a ON a.id=b.payment_attempt_id\
    \ WHERE a.id=?::uuid AND a.checkout_id=?::uuid AND a.status='succeeded'\
    \ AND b.resource_type='capture' AND b.provider='paypal' AND b.provider=a.provider\
    \ AND b.environment=a.environment AND b.merchant_account_ref=a.merchant_account_ref\
    \ AND b.amount_minor=a.amount_minor AND b.currency=a.currency\
    \ AND a.environment=? AND a.merchant_account_ref=? AND a.currency=?"
    [ PersistText (Checkout.paymentAttemptReferenceId (Refund.rrPaymentAttempt record))
    , PersistText (Checkout.checkoutReferenceId (Refund.rrCheckout record))
    , PersistText (Refund.rrEnvironment record), PersistText (Refund.rrMerchantRef record)
    , PersistText (Refund.rrCurrency record) ] :: SqlPersistT IO [Single Text]
  pure $ case rows of
    [Single capture] -> Just capture
    _ -> Nothing

-- | PayPal is configured for the refund's own environment and merchant
-- account, and reading refunds back is switched on for this server.
paypalConfigured :: Refund.RefundRecord -> AppM Bool
paypalConfigured record = do
  enabled <- liftIO (lookupEnv "PAYPAL_REFUND_RECONCILIATION_ENABLED")
  if enabled /= Just "true" then pure False else
    (do
      (_, _, _, environment, merchant) <- loadPaypalEnvForService
      pure (Checkout.checkoutEnvironmentText environment == Refund.rrEnvironment record
        && merchant == Refund.rrMerchantRef record))
    `catchError` const (pure False)

-- | MKT-MERCH-REFUND-EXEC-001. Execute an approved refund.
--
-- For a PayPal payment: everything that can fail without touching money
-- (configuration, the capture, PayPal's token) happens first and leaves the
-- refund approved. Then one transaction takes the permit, and only the caller
-- that took it sends the one refund request. Whatever PayPal answers, the
-- refund counts only when PayPal's own record of it is read back.
executeRefund :: Manager -> AuthedUser -> UUID -> AppM Value
executeRefund manager user refundId = do
  requireAdmin user
  flagEnvironment <- requireRefunds
  loaded <- requireLoaded refundId
  step <- either (throwError . conflict) pure (decideExecution (actorId user) (lFacts loaded))
  case step of
    NothingLeft -> pure ()
    WaitForStaff -> pure ()
    ReadProviderRecord -> void (readBack manager user flagEnvironment loaded)
    AskProvider -> do
      let record = lRecord loaded
      (clientId, secret, baseUrl, environment, merchant) <- loadPaypalEnvForService
        `catchError` const (throwError (unavailable "PayPal is not configured on this server"))
      ready <- paypalConfigured record
      unless (ready && Checkout.checkoutEnvironmentText environment == Refund.rrEnvironment record
          && merchant == Refund.rrMerchantRef record) $
        throwError (unavailable "PayPal refunds are not configured for this payment's account")
      capture <- runDB (loadCapture record)
        >>= maybe (throwError (conflict "This refund has no single PayPal capture to return money from")) pure
      let binding = PayPalRefund.RefundQueryBinding environment (refundIdOf loaded) capture merchant
            (Refund.rrAmountMinor record) (Refund.rrCurrency record)
      either (const (throwError (conflict "This refund cannot be sent to PayPal as recorded"))) pure
        (PayPalRefund.validateRefundQueryBinding binding)
      -- A token is not a refund: failing here leaves the refund approved.
      token <- paypalAccessTokenForService manager clientId secret baseUrl
      now <- liftIO getCurrentTime
      -- The token request above took time. The permit is claimed only if the
      -- caller's session is still valid and they are still a strict
      -- administrator, read under lock in the transaction that claims it.
      claimed <- runGuarded "This refund changed meanwhile; reload it" $ withCurrentAuthorization strictAdmin user $ do
        current <- loadRefund True (refundIdOf loaded) >>= maybe (fail "Refund not found") pure
        switched <- flagOn "merch.refunds" flagEnvironment
        gate <- flagOn "checkout.paypal.refunds" (Refund.rrEnvironment record)
        capable <- Recovery.queryReady binding
        case decideExecution (actorId user) (lFacts current) of
          Right AskProvider | not (switched && gate && capable) -> pure (Left
            "PayPal refunds are not switched on and verified for this account (checkout.paypal.refunds, checkout.paypal.refund_reconciliation and the refund capabilities)")
          Right AskProvider -> fmap Right $ do
            (_, permit) <- either (fail . T.unpack) pure
              =<< Refund.approveRefundForProcessing (refundReference current) (actorId user) now
            when permit $ do
              rawExecute
                "INSERT INTO merch_refund_execution(refund_id,order_id,rail,state,provider_capture_id,claimed_by,claimed_at)\
                \ VALUES(?::uuid,?::uuid,'paypal','executing',?,?,?)"
                [ PersistText (refundIdOf current), PersistText (lOrderId current), PersistText capture
                , PersistInt64 (actorId user), PersistUTCTime now ]
              audit user (Just (lStoreId current)) "refund.execution_started" "refund" (refundIdOf current)
                (object ["rail" .= refundRailText RailPayPal, "amountMinor" .= Refund.rrAmountMinor record])
            pure permit
          _ -> pure (Right False)
      admitted <- either throwError pure claimed
      permitted <- either (throwError . unavailable) pure admitted
      when permitted $ do
        outcome <- issuePaypalRefundWithTokenRemote manager token baseUrl capture record
          `catchError` \failure -> do
            unknownOutcome user loaded capture "merch_refund_outcome_unknown" Nothing
            throwError failure
        let matches = proCurrency outcome == Refund.rrCurrency record
              && proAmount outcome == formatMinorUnitsDecimal (Refund.rrCurrency record)
                   (fromIntegral (Refund.rrAmountMinor record))
        named <- runGuarded "The refund answer could not be recorded; it stays under reconciliation" $ do
          bound <- Refund.recordRefundPending (refundReference loaded) (proRefundId outcome) now
          case bound of
            Right () | matches -> do
              Refund.recordRefundFailure (refundReference loaded) "merch_refund_awaiting_readback" now
              rawExecute
                "UPDATE merch_refund_execution SET state='awaiting_readback',provider_status=?,updated_at=now()\
                \ WHERE refund_id=?::uuid AND state='executing'"
                [PersistText (T.take 40 (proStatus outcome)), PersistText (refundIdOf loaded)]
              audit user (Just (lStoreId loaded)) "refund.provider_answered" "refund" (refundIdOf loaded)
                (object ["providerRefundId" .= proRefundId outcome, "providerStatus" .= proStatus outcome])
              pure True
            _ -> pure False
        if named
          then void (readBack manager user flagEnvironment loaded)
          else unknownOutcome user loaded capture "merch_refund_response_mismatch" (Just (proRefundId outcome))
  refundView (UUID.toText refundId)

-- | The request had no answer that can be trusted. The refund keeps its
-- permit and its reserved balance, staff get an open reconciliation case, and
-- nothing is sent again.
unknownOutcome :: AuthedUser -> Loaded -> Text -> Text -> Maybe Text -> AppM ()
unknownOutcome user loaded capture code providerRefund = do
  now <- liftIO getCurrentTime
  let record = lRecord loaded
  runGuarded "The refund outcome could not be recorded; it stays under reconciliation" $ do
    Refund.recordRefundFailure (refundReference loaded) code now
    rawExecute
      "UPDATE merch_refund_execution SET state='outcome_unknown',updated_at=now()\
      \ WHERE refund_id=?::uuid AND state='executing'"
      [PersistText (refundIdOf loaded)]
    case Checkout.resolveCheckoutEnvironment (Just (T.unpack (Refund.rrEnvironment record))) of
      Right environment ->
        Checkout.recordReconciliationException Checkout.ProviderPayPal environment (Refund.rrMerchantRef record)
          code (refundIdOf loaded) (fromMaybe capture providerRefund)
          (Refund.rrAmountMinor record) Nothing (Refund.rrCurrency record) now
      _ -> pure ()
    audit user (Just (lStoreId loaded)) "refund.outcome_unknown" "refund" (refundIdOf loaded)
      (object ["code" .= code, "providerRefundId" .= providerRefund])

-- | Read PayPal's record of the refund it named. Only an exact match (refund,
-- capture, merchant account, amount, currency, completed) completes the
-- refund, in one transaction with the money and the order. Whatever PayPal
-- reports about its own fee is recorded as reported; nothing is assumed when
-- it reports nothing.
readBack
  :: Manager -> AuthedUser -> Text -> Loaded
  -> AppM (Either Recovery.RefundRecoveryError Recovery.RefundRecoveryView)
readBack manager user flagEnvironment loaded = do
  env <- ask
  reported <- liftIO (newIORef Nothing)
  let record = lRecord loaded
      configured binding = do
        result <- runHandler (runReaderT (paypalConfigured record) env)
        pure (result == Right True
          && Refund.rrEnvironment record == Checkout.checkoutEnvironmentText (PayPalRefund.rqbEnvironment binding)
          && Refund.rrMerchantRef record == PayPalRefund.rqbMerchantId binding)
      query binding = do
        result <- runHandler (runReaderT (queryRemote binding) env)
        pure (either (const (Left Recovery.RefundRecoveryQueryFailed)) Right result)
      queryRemote binding = do
        (clientId, secret, baseUrl, environment, merchant) <- loadPaypalEnvForService
        unless (environment == PayPalRefund.rqbEnvironment binding && merchant == PayPalRefund.rqbMerchantId binding) $
          throwError err503
        token <- paypalAccessTokenForService manager clientId secret baseUrl
        request <- either (const (throwError err409)) pure (PayPalRefund.buildRefundQuery token binding)
        response <- liftIO (Http.executeAdapterRequest manager request)
        value <- either (const (throwError err502)) pure response
        outcome <- either (const (throwError err502)) pure (PayPalRefund.parseRefundQuery binding value)
        liftIO (writeIORef reported
          (paypalRefundFeeReturned (PayPalRefund.rqbCurrency binding) (PayPalRefund.rqbAmountMinor binding) value))
        pure outcome
      -- Re-read under the same transaction as the completion: the caller is
      -- still a strict administrator and refunds are still switched on.
      authorized = do
        admitted <- withCurrentAuthorization strictAdmin user (pure ())
        switched <- flagOn "merch.refunds" flagEnvironment
        pure (either (const False) (const True) admitted && switched)
  result <- liftIO $ Recovery.reconcileKnownRefundGuarded authorized (envPool env)
    (refundReference loaded) (actorId user) configured query
  case result of
    Right view | Recovery.rrvOutcome view `elem` ["completed", "already_completed"] -> do
      fee <- liftIO (readIORef reported)
      runGuarded "The completed refund could not be annotated" $ do
        rawExecute
          "UPDATE merch_refund_execution SET provider_status='COMPLETED',\
          \ provider_fee_refunded_minor=coalesce(provider_fee_refunded_minor,?),updated_at=now() WHERE refund_id=?::uuid"
          [maybe PersistNull PersistInt64 fee, PersistText (refundIdOf loaded)]
        when (Recovery.rrvOutcome view == "completed") $
          audit user (Just (lStoreId loaded)) "refund.succeeded" "refund" (refundIdOf loaded)
            (object ["rail" .= refundRailText RailPayPal, "providerFeeRefundedMinor" .= fee])
    Right _ -> pure ()
    Left problem -> liftIO (hPutStrLn stderr
      ("[merch-refunds] PayPal's record of refund " <> T.unpack (refundIdOf loaded) <> " was not accepted: " <> show problem))
  pure result

-- | MKT-MERCH-REFUND-EXEC-001. Ask PayPal again for the record of a refund it
-- already named. It never sends a refund.
reconcileRefund :: Manager -> AuthedUser -> UUID -> AppM Value
reconcileRefund manager user refundId = do
  requireAdmin user
  flagEnvironment <- requireRefunds
  loaded <- requireLoaded refundId
  step <- either (throwError . conflict) pure (decideExecution (actorId user) (lFacts loaded))
  case step of
    NothingLeft -> pure ()
    ReadProviderRecord -> do
      result <- readBack manager user flagEnvironment loaded
      case result of
        Right _ -> pure ()
        Left Recovery.RefundRecoveryRateLimited -> throwError
          (textError err429 "Refund query limit reached; retry in a few seconds") { errHeaders = [("Retry-After", "10")] }
        Left _ -> throwError (conflict "PayPal did not confirm this refund; it stays reserved under reconciliation")
    WaitForStaff -> throwError (conflict
      "Nobody knows whether PayPal received this refund. Find it in PayPal and record its refund ID first")
    AskProvider -> throwError (conflict "This refund has not been sent to PayPal yet")
  refundView (UUID.toText refundId)

-- | MKT-MERCH-REFUND-EXEC-001. Staff found the refund in PayPal's panel (it
-- went through although the answer was lost, or they made it there by hand).
-- The identifier is only a candidate: the refund still counts only when
-- PayPal's record of it is read back and matches.
bindProviderReference :: AuthedUser -> UUID -> MerchRefundProviderReferenceRequest -> AppM Value
bindProviderReference user refundId (MerchRefundProviderReferenceRequest rawReference) = do
  requireAdmin user
  _ <- requireRefunds
  let reference = T.strip rawReference
  unless (isProviderReference reference) $ throwError (badRequest "providerRefundId is not a PayPal refund ID")
  now <- liftIO getCurrentTime
  outcome <- runGuarded "This refund changed meanwhile; reload it" $ do
    loaded <- loadRefund True (UUID.toText refundId)
    case loaded of
      Nothing -> pure (Left Nothing)
      Just current -> case decideProviderReference (actorId user) (lFacts current) of
        Left refusal -> pure (Left (Just refusal))
        Right () -> do
          bound <- Refund.recordRefundPending (refundReference current) reference now
          case bound of
            Left problem -> pure (Left (Just problem))
            Right () -> do
              rawExecute
                "UPDATE merch_refund_execution SET state='awaiting_readback',updated_at=now()\
                \ WHERE refund_id=?::uuid AND state IN ('executing','outcome_unknown')"
                [PersistText (refundIdOf current)]
              audit user (Just (lStoreId current)) "refund.provider_reference_recorded" "refund" (refundIdOf current)
                (object ["providerRefundId" .= reference])
              pure (Right ())
  case outcome of
    Left Nothing -> throwError err404
    Left (Just refusal) -> throwError (conflict refusal)
    Right () -> refundView (UUID.toText refundId)

-- ---------------------------------------------------------------------------
-- Every other payment method: a receipt of the refund made outside TDF
-- ---------------------------------------------------------------------------

-- | MKT-MERCH-REFUND-EXEC-001. Record the receipt of a refund made outside
-- TDF (a bank transfer back to the buyer, or a reversal in a card provider's
-- own panel). The same rules as the receipt of a settlement payment: a JPEG
-- or PNG that is re-encoded and kept privately with its checksum, the date,
-- and an external reference that is used once. It must be recorded by someone
-- other than the refund's requester, after a different person approved it.
-- Recording it completes the refund in the same transaction; it never moves
-- money.
recordManualEvidence :: AuthedUser -> UUID -> Maybe Text -> MerchRefundEvidenceForm -> AppM Value
recordManualEvidence user refundId rawIdempotency MerchRefundEvidenceForm{..} = do
  requireAdmin user
  flagEnvironment <- requireRefunds
  idempotency <- safeText "Idempotency-Key" 200 (fromMaybe "" rawIdempotency)
  when (T.length idempotency < 8) $ throwError (badRequest "Idempotency-Key must contain at least 8 characters")
  refundedAt <- maybe (throwError (badRequest "refundedAt must be an ISO-8601 timestamp with timezone")) pure
    (iso8601ParseM (T.unpack mrefRefundedAt) :: Maybe UTCTime)
  now <- liftIO getCurrentTime
  when (refundedAt > addUTCTime 300 now) $ throwError (badRequest "refundedAt cannot be in the future")
  let externalReference = T.strip mrefExternalReference
  unless (T.length externalReference >= 3 && T.length externalReference <= 160
      && T.all (\c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
           || c `elem` ("-_." :: String)) externalReference) $
    throwError (badRequest "externalReference must contain 3 to 160 letters, digits, dots, hyphens or underscores")
  notes <- traverse (safeText "notes" 2000) mrefNotes
  sourceSize <- liftIO (getFileSize (fdPayload mrefFile))
  when (sourceSize < 1 || sourceSize > 10 * 1024 * 1024) $
    throwError (badRequest "Refund evidence must be between 1 byte and 10 MB")
  let mime = T.toLower (T.strip (fdFileCType mrefFile))
      extension = T.toLower . T.pack . takeExtension . T.unpack $ fdFileName mrefFile
  unless ((mime == "image/jpeg" && extension `elem` [".jpg", ".jpeg"]) || (mime == "image/png" && extension == ".png")) $
    throwError (badRequest "Refund evidence MIME type and extension must match JPEG or PNG")
  sourceBytes <- liftIO (BS.readFile (fdPayload mrefFile))
  decoded <- either (const (throwError (badRequest "Refund evidence image is invalid or unsupported"))) pure
    (decodeImage sourceBytes)
  let rgb = convertRGB8 decoded
  when (imageWidth rgb < 1 || imageHeight rgb < 1 || imageWidth rgb > 12000 || imageHeight rgb > 12000
      || imageWidth rgb * imageHeight rgb > 40000000) $
    throwError (badRequest "Refund evidence dimensions exceed the safe processing limit")
  let refundText = UUID.toText refundId
      sourceChecksum = T.pack (show (hash sourceBytes :: Digest SHA256))
      fingerprint = hashText (TE.decodeUtf8 (BL.toStrict (encode (object
        [ "refundId" .= refundId, "refundedAt" .= refundedAt, "externalReference" .= externalReference
        , "notes" .= notes, "sourceChecksum" .= sourceChecksum ]))))
      stored = rawSql
        "SELECT request_sha256 FROM merch_refund_manual_evidence WHERE refund_id=?::uuid AND idempotency_key=?"
        [PersistText refundText, PersistText idempotency] :: SqlPersistT IO [Single Text]
  existing <- runDB stored
  case existing of
    [Single known]
      | known == fingerprint -> refundView refundText
      | otherwise -> throwError (conflict "Idempotency-Key conflicts with a different refund receipt")
    _ -> do
      loaded <- requireLoaded refundId
      either (throwError . conflict) pure (decideManualReceipt (actorId user) (lFacts loaded))
      -- The money goes back after the refund was requested and approved, not before.
      when (refundedAt < Refund.rrCreatedAt (lRecord loaded)) $
        throwError (conflict "refundedAt is earlier than the refund request; a refund is made after it is approved")
      evidenceId <- liftIO nextRandom
      configuredRoot <- liftIO (lookupEnv "MERCH_SETTLEMENT_EVIDENCE_DIR")
      environment <- liftIO featureEnvironment
      when (environment == "production" && configuredRoot == Nothing) $
        throwError (unavailable "MERCH_SETTLEMENT_EVIDENCE_DIR must point to durable private storage in production")
      let evidenceRoot = fromMaybe "uploads/merch-settlements" configuredRoot </> "refunds"
          directory = evidenceRoot </> T.unpack refundText
          fileName = T.unpack (UUID.toText evidenceId) <> ".jpg"
          destination = directory </> fileName
          objectKey = "merch-refunds/" <> refundText <> "/" <> T.pack fileName
          ownerOnlyDirectory = setOwnerSearchable True . setOwnerWritable True . setOwnerReadable True $ emptyPermissions
          ownerOnlyFile = setOwnerWritable True . setOwnerReadable True $ emptyPermissions
      publicAssetsRoot <- asks (assetsRootDir . envConfig)
      prepared <- liftIO (try (createDirectoryIfMissing True evidenceRoot) :: IO (Either SomeException ()))
      either (const (throwError err500 { errBody = "Refund evidence storage is unavailable" })) pure prepared
      evidenceCanonical <- liftIO (normalise <$> (canonicalizePath =<< makeAbsolute evidenceRoot))
      assetsCanonical <- liftIO (normalise <$> (canonicalizePath =<< makeAbsolute publicAssetsRoot))
      when (evidenceCanonical == assetsCanonical
          || addTrailingPathSeparator assetsCanonical `isPrefixOf` addTrailingPathSeparator evidenceCanonical) $
        throwError (unavailable "Refund evidence storage must be outside the public assets directory")
      written <- liftIO (try (do
        setPermissions evidenceRoot ownerOnlyDirectory
        createDirectoryIfMissing True directory
        setPermissions directory ownerOnlyDirectory
        saveJpgImage 90 destination (ImageRGB8 rgb)
        setPermissions destination ownerOnlyFile) :: IO (Either SomeException ()))
      either (const (throwError err500 { errBody = "Refund evidence processing failed" })) pure written
      storedBytes <- liftIO (BS.readFile destination)
      let storedChecksum = T.pack (show (hash storedBytes :: Digest SHA256))
      pool <- asks envPool
      -- Reading and storing the image took time. The receipt and the refund
      -- are committed only if the caller's session is still valid and they are
      -- still a strict administrator, and only while refunds are still switched
      -- on, all read under lock in this transaction.
      recorded <- liftIO (try (flip runSqlPool pool $ fmap (either Left id) $ withCurrentAuthorization strictAdmin user $ do
       switched <- flagOn "merch.refunds" flagEnvironment
       if not switched then pure (Left (unavailable "Feature merch.refunds is not enabled in this environment")) else fmap Right $ do
        current <- loadRefund True refundText >>= maybe (fail "Refund not found") pure
        either (fail . T.unpack) pure (decideManualReceipt (actorId user) (lFacts current))
        -- The permit is taken here for a refund still only approved; one that
        -- already holds it (a receipt that failed before) keeps it.
        _ <- either (fail . T.unpack) pure
          =<< Refund.approveRefundForProcessing (refundReference current) (actorId user) now
        rawExecute
          "INSERT INTO merch_refund_execution(refund_id,order_id,rail,state,claimed_by,claimed_at)\
          \ VALUES(?::uuid,?::uuid,'manual','executing',?,?) ON CONFLICT(refund_id) DO NOTHING"
          [PersistText refundText, PersistText (lOrderId current), PersistInt64 (actorId user), PersistUTCTime now]
        rawExecute
          "INSERT INTO merch_refund_manual_evidence(id,refund_id,evidence_object_key,mime_type,byte_size,checksum_sha256,\
          \ external_reference,refunded_at,amount_minor,currency,notes,idempotency_key,request_sha256,submitted_by)\
          \ VALUES(?::uuid,?::uuid,?,'image/jpeg',?,?,?,?,?,?,?,?,?,?)"
          [ PersistText (UUID.toText evidenceId), PersistText refundText, PersistText objectKey
          , PersistInt64 (fromIntegral (BS.length storedBytes)), PersistText storedChecksum
          , PersistText externalReference, PersistUTCTime refundedAt
          , PersistInt64 (Refund.rrAmountMinor (lRecord current)), PersistText (Refund.rrCurrency (lRecord current))
          , maybe PersistNull PersistText notes, PersistText idempotency, PersistText fingerprint
          , PersistInt64 (actorId user) ]
        -- The receipt and the money commit or roll back together.
        _ <- either (fail . T.unpack) pure =<< Refund.recordVerifiedRefund Refund.VerifiedRefund
          { Refund.vrRefund = refundReference current
          , Refund.vrProviderRefund = externalReference
          , Refund.vrAmountMinor = Refund.rrAmountMinor (lRecord current)
          , Refund.vrCurrency = Refund.rrCurrency (lRecord current)
          , Refund.vrOccurredAt = refundedAt
          , Refund.vrCorrelationId = "merch-manual-refund:" <> refundText
          }
        audit user (Just (lStoreId current)) "refund.manual_receipt_recorded" "refund" refundText
          (object ["rail" .= refundRailText RailManual, "externalReference" .= externalReference,
            "evidenceChecksum" .= storedChecksum, "amountMinor" .= Refund.rrAmountMinor (lRecord current)])
        ) :: IO (Either SomeException (Either ServerError ())))
      case recorded of
        Right (Right ()) -> refundView refundText
        Right (Left rejected) -> do
          -- Nothing was written: the stored image has no receipt to belong to.
          liftIO (void (try (removeFile destination) :: IO (Either SomeException ())))
          throwError rejected
        Left failure -> do
          liftIO (logRefusal "A refund receipt was not recorded" failure)
          liftIO (void (try (removeFile destination) :: IO (Either SomeException ())))
          retry <- runDB stored
          if retry == [Single fingerprint]
            then refundView refundText
            else throwError (conflict
              "The refund changed, the external reference was already used, or the receipt could not be recorded")
