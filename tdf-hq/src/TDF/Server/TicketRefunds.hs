{-# LANGUAGE OverloadedStrings #-}

-- | PayPal execution behind the existing organizer refund endpoints. A durable
-- canonical claim precedes the refund POST; retries only query a bound refund.
module TDF.Server.TicketRefunds
  ( approvePaypalTicketRefund, approvePaypalTicketRefundWithManager
  , approveTicketRefund, approvePayPhoneTicketReverseWithManager
  , approvePlaceToPayTicketReverseWithManager
  , payPhoneTicketRefundsEnabled, payPhoneTicketReverseEnabled
  , placeToPayTicketRefundsEnabled, placeToPayTicketReverseEnabled
  , listTicketRefundQueue, refundEntityToDTO ) where

import Control.Exception (IOException, try)
import Control.Monad (unless, void, when)
import Control.Monad.Except (catchError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)
import Database.Persist
import Database.Persist.Sql
import Network.HTTP.Client (Manager)
import Servant
import System.Environment (lookupEnv)
import TDF.Auth (AuthedUser(..), hasStrictAdminAccess)
import TDF.DTO.SocialEventsDTO (RefundDTO(..), RefundQueueItemDTO(..))
import TDF.Server.EventAdminDelegation (isEventManager)
import TDF.DB (Env(..))
import TDF.Internationalization (formatMinorUnitsDecimal)
import qualified TDF.Models.SocialEventsModels as M
import qualified TDF.Commerce.CheckoutStore as C
import qualified TDF.Commerce.RefundStore as R
import qualified TDF.Commerce.RefundReconciliation as Recovery
import qualified TDF.Commerce.ProviderAdapter.PayPalRefund as Q
import qualified TDF.Commerce.ProviderAdapter.Http as Http
import qualified TDF.Ticketing.Refund as Ticket
import TDF.Server.ProviderTransport
import System.Entropy (getEntropy)
import qualified TDF.Commerce.ProviderAdapter as Adapter
import qualified TDF.Commerce.ProviderExecutionStore as Execution
import TDF.Commerce.ProviderCapabilities (ProviderOutcomeCertainty(..))
import TDF.Commerce.ProviderRuntimeConfig
  (RuntimeProviderAdapter(..), loadConfiguredCheckoutEnvironment, loadRuntimeProviderAdapter)

type AppM = ReaderT Env Handler

-- | The organizer approval of a canonical ticket refund executes it with the
-- provider that took the original payment.
approveTicketRefund :: AuthedUser -> M.SocialEventId -> M.TicketRefundRequestId
  -> AppM (Entity M.TicketRefundRequest)
approveTicketRefund user eventKey requestKey = do
  provider <- transaction $ do
    ref <- Ticket.loadTicketRefundReference requestKey >>= maybe (fail "Canonical refund missing") pure
    R.rrProvider <$> (R.loadRefund ref >>= maybe (fail "Canonical refund missing") pure)
  case provider of
    "payphone" -> approvePayPhoneTicketReverseWithManager Http.sharedProviderManager user eventKey requestKey
    "placetopay" -> approvePlaceToPayTicketReverseWithManager Http.sharedProviderManager user eventKey requestKey
    _ -> approvePaypalTicketRefund user eventKey requestKey

-- | PayPhone ticket refunds join the canonical request/approval flow only
-- when this is exactly "true". Approval then records a reversal PayPhone
-- already reports (for example an "Anular" in PayPhone Business).
payPhoneTicketRefundsEnabled :: IO Bool
payPhoneTicketRefundsEnabled = (== Just "true") <$> lookupEnv "COMMERCE_PAYPHONE_TICKET_REFUNDS_ENABLED"

-- | Separately, TDF may ask PayPhone to reverse a still-approved charge only
-- when this is exactly "true" as well.
payPhoneTicketReverseEnabled :: IO Bool
payPhoneTicketReverseEnabled = (== Just "true") <$> lookupEnv "COMMERCE_PAYPHONE_TICKET_REVERSE_ENABLED"

-- | The same two switches for Placetopay: the first lets a Placetopay ticket
-- order join the canonical request/approval flow and records a reversal that
-- Placetopay already reports (made in its console); the second also lets TDF
-- send the reverse itself.
placeToPayTicketRefundsEnabled :: IO Bool
placeToPayTicketRefundsEnabled = (== Just "true") <$> lookupEnv "COMMERCE_PLACETOPAY_TICKET_REFUNDS_ENABLED"

placeToPayTicketReverseEnabled :: IO Bool
placeToPayTicketReverseEnabled = (== Just "true") <$> lookupEnv "COMMERCE_PLACETOPAY_TICKET_REVERSE_ENABLED"

-- | What differs between the providers that reverse a whole ticket charge.
data ReverseProvider = ReverseProvider
  { rpProvider :: C.PaymentProvider
  , rpLabel :: BL.ByteString
    -- ^ Provider name as shown in operator-facing errors.
  , rpResourceType :: Text
    -- ^ The binding that identifies the original charge.
  , rpRefundsEnabled :: IO Bool
  , rpReverseEnabled :: IO Bool
  , rpReverseLocator :: Adapter.PaymentLocator -> Adapter.AdapterResult -> Adapter.PaymentLocator
    -- ^ The locator a reverse is sent for, given the stored one and the
    -- verified status answer.
  }

payPhoneReverse :: ReverseProvider
payPhoneReverse = ReverseProvider
  { rpProvider = C.ProviderPayPhone, rpLabel = "PayPhone", rpResourceType = "sale"
  , rpRefundsEnabled = payPhoneTicketRefundsEnabled, rpReverseEnabled = payPhoneTicketReverseEnabled
  , rpReverseLocator = const
  }

-- Placetopay reverses a transaction by its internal reference, which only the
-- verified session answer names; the stored binding is the session.
placeToPayReverse :: ReverseProvider
placeToPayReverse = ReverseProvider
  { rpProvider = C.ProviderPlaceToPay, rpLabel = "Placetopay", rpResourceType = "session"
  , rpRefundsEnabled = placeToPayTicketRefundsEnabled, rpReverseEnabled = placeToPayTicketReverseEnabled
  , rpReverseLocator = \locator result ->
      locator { Adapter.plExternalId = Adapter.adapterResultExternalId result }
  }

approvePayPhoneTicketReverseWithManager :: Manager -> AuthedUser -> M.SocialEventId
  -> M.TicketRefundRequestId -> AppM (Entity M.TicketRefundRequest)
approvePayPhoneTicketReverseWithManager = approveTicketReverseWithManager payPhoneReverse

approvePlaceToPayTicketReverseWithManager :: Manager -> AuthedUser -> M.SocialEventId
  -> M.TicketRefundRequestId -> AppM (Entity M.TicketRefundRequest)
approvePlaceToPayTicketReverseWithManager = approveTicketReverseWithManager placeToPayReverse

-- | Approval of a whole-order ticket refund that the provider executes as a
-- reversal of the charge. The requester and the approver are two different
-- authenticated parties, as for every refund.
-- 1. An authenticated status lookup of the original charge comes first
--    (PayPhone: GET /api/Sale/client/{clientTransactionId},
--    https://docs.payphone.app/api-sale; Placetopay: the session query). If
--    the provider reports the charge reversed, the approval records it and no
--    reverse request is sent.
-- 2. If the charge is still approved and TDF reversal is enabled, a committed
--    processing refund fences one reverse request (PayPhone: same-day POST
--    /api/Reverse/Client, https://docs.payphone.app/reversar-pago; Placetopay:
--    POST /api/reverse). A confirming answer completes the refund; any other
--    answer leaves it processing with its tickets reserved. Approving again
--    re-reads the provider and never sends a second reverse.
approveTicketReverseWithManager :: ReverseProvider -> Manager -> AuthedUser -> M.SocialEventId
  -> M.TicketRefundRequestId -> AppM (Entity M.TicketRefundRequest)
approveTicketReverseWithManager reverse' manager user eventKey requestKey = do
  now <- liftIO getCurrentTime
  enabled <- liftIO (rpRefundsEnabled reverse')
  unless enabled $ throwError err503 { errBody=label <> " refunds are unavailable" }
  (orderKey, ref, existing, sale) <- transaction $ do
    request <- get requestKey >>= maybe (fail "Refund not found") pure
    let orderKey = M.ticketRefundRequestOrderId request
    Ticket.withOrder orderKey $ \event order _ -> do
      authorize event order
      ref <- Ticket.loadTicketRefundReference requestKey >>= maybe (fail "Canonical refund missing") pure
      record <- R.loadRefund ref >>= maybe (fail "Canonical refund missing") pure
      unless (R.rrProvider record == providerText) $ fail "Refund is not a charge of this provider"
      unless (R.rrStatus record == "succeeded" || R.rrRequestedBy record /= actorId) $
        fail "Refund approval requires a different authenticated party"
      sale <- loadProviderSale providerText (rpResourceType reverse') record
      pure (orderKey,ref,record,sale)
  if R.rrStatus existing == "succeeded" then reload else do
    configured <- liftIO loadConfiguredCheckoutEnvironment
    environment <- either (const (throwError unavailable)) pure configured
    unless (C.checkoutEnvironmentText environment == R.rrEnvironment existing) $ throwError unavailable
    runtime <- liftIO (loadRuntimeProviderAdapter environment provider)
    adapter <- either (const (throwError unavailable)) (pure . rpaAdapter) runtime
    let (resource, reference, paidAt) = sale
        locator = Adapter.PaymentLocator
          { Adapter.plExternalId = resource
          , Adapter.plExpected = Adapter.ExpectedPayment
              { Adapter.epReference = reference
              , Adapter.epAmountMinor = R.rrAmountMinor existing
              , Adapter.epCurrency = R.rrCurrency existing }
          }
        reversal at = Ticket.TicketReversal
          { Ticket.trCheckout = R.rrCheckout existing, Ticket.trAttempt = R.rrPaymentAttempt existing
          , Ticket.trProvider = provider, Ticket.trEnvironment = environment
          , Ticket.trMerchantRef = R.rrMerchantRef existing, Ticket.trProviderResource = resource
          , Ticket.trMerchantReference = reference, Ticket.trAmountMinor = R.rrAmountMinor existing
          , Ticket.trCurrency = R.rrCurrency existing
          , Ticket.trCorrelationId = providerText <> "-ticket-refund:" <> R.refundReferenceId ref
          , Ticket.trOccurredAt = at
          }
        -- Approve (two parties, committed fence) and apply the verified
        -- reversal together. The approval is idempotent on processing.
        approveAndRecord at = transaction $ Ticket.withOrder orderKey $ \event order _ -> do
          authorize event order
          approved <- approveAsActor at
          outcome <- Ticket.recordTicketReversal (reversal at)
          pure (approved, outcome)
    nonce <- liftIO (getEntropy 32)
    lookupQuery <- either (const (throwError unavailable)) pure
      (Adapter.adapterBuildSettledStatusQuery adapter (Adapter.AdapterContext now nonce) locator)
    granted <- transaction (Execution.reserveProviderQueryBudget provider environment)
    unless granted $ throwError err429 { errBody=label <> " status query limit reached; retry shortly" }
    lookedUp <- liftIO (Http.executeAdapterRequest manager (Adapter.statusRequest lookupQuery))
    checkedAt <- liftIO getCurrentTime
    let settled = either (const Nothing) (either (const Nothing) Just . Adapter.parseStatusResponse lookupQuery) lookedUp
        exact result = Adapter.adapterResultAmountMinor result == Just (R.rrAmountMinor existing)
          && Adapter.adapterResultCurrency result == Just (R.rrCurrency existing)
          && Adapter.adapterResultCertainty result == ProviderSucceeded
    case settled of
      Just result | exact result && Adapter.adapterResultState result == Adapter.AdapterReversed -> do
        (_, outcome) <- approveAndRecord checkedAt
        settle outcome
      Just result | exact result && Adapter.adapterResultState result == Adapter.AdapterSucceeded -> do
        reverseEnabled <- liftIO (rpReverseEnabled reverse')
        unless reverseEnabled $
          throwError err409 { errBody=label <> " still reports this charge as paid; TDF reversal is disabled" }
        -- The provider reverses only the whole charge (PayPhone only on its own day).
        let reverseLocator = rpReverseLocator reverse' locator result
        request <- either (const (throwError err409 { errBody=label <> " can no longer reverse this charge" })) pure
          (Adapter.adapterBuildSameDayReverse adapter (Adapter.AdapterContext now nonce)
            (Adapter.PaymentMutation reverseLocator (R.rrAmountMinor existing) paidAt))
        (record, shouldIssue) <- transaction $ Ticket.withOrder orderKey $ \event order _ -> do
          authorize event order
          providerOn <- C.providerEnabledForEnvironment environment provider
          account <- Execution.loadReadyMerchantAccount environment provider
          unless (providerOn && account == Right (R.rrMerchantRef existing)) $
            fail "Provider account is unavailable"
          approveAsActor now
        unless (R.rrStatus record == "processing") $ throwError unavailable
        when shouldIssue $ do
          response <- liftIO (Http.executeAdapterRequest manager request)
          completedAt <- liftIO getCurrentTime
          let confirmed = case response of
                Right value -> case Adapter.adapterParseResponse adapter Adapter.AdapterSameDayReverse reverseLocator value of
                  Right result' -> Adapter.adapterResultState result' == Adapter.AdapterReversed
                  Left _ -> False
                Left _ -> False
          if not confirmed then do
            -- Not proof that nothing happened: the refund stays processing and
            -- its tickets reserved until the provider's status shows the outcome.
            transaction (R.recordRefundFailure ref (providerText <> "_reverse_unverified") completedAt)
            throwError err502 { errBody="Reversal outcome requires reconciliation; tickets remain reserved" }
          else transaction (Ticket.recordTicketReversal (reversal completedAt)) >>= settle
      _ -> throwError err503 { errBody=label <> " did not confirm this charge's status; nothing changed" }
    reload
  where
    provider = rpProvider reverse'
    providerText = C.paymentProviderText provider
    label = rpLabel reverse'
    actorId = fromSqlKey (auPartyId user)
    actor = T.pack (show actorId)
    unavailable = err503 { errBody=label <> " refund configuration is unavailable" }
    reload = transaction $ getEntity requestKey >>= maybe (fail "Refund missing") pure
    authorize event order =
      unless (M.eventTicketOrderEventId order == eventKey &&
        (hasStrictAdminAccess user || M.socialEventOrganizerPartyId event == Just actor)) $
        fail "Refund approval is not authorized"
    approveAsActor at = do
      ref <- Ticket.loadTicketRefundReference requestKey >>= maybe (fail "Canonical refund missing") pure
      result <- either (fail . T.unpack) pure =<< R.approveRefundForProcessing ref actorId at
      when (snd result) $ update requestKey
        [M.TicketRefundRequestStatus =. "processing",M.TicketRefundRequestApprovedByPartyId =. Just actor,
         M.TicketRefundRequestApprovedAt =. Just at,M.TicketRefundRequestUpdatedAt =. at]
      pure result
    settle :: Ticket.TicketReversalOutcome -> AppM ()
    settle outcome = case outcome of
      Ticket.ReversalRecorded _ -> pure ()
      Ticket.ReversalAlreadyRecorded -> pure ()
      Ticket.ReversalNeedsReview _ ->
        throwError err409 { errBody=label <> " reversed the charge; the order needs operator review" }

-- The original charge binding: provider resource, merchant reference and the
-- verified payment time that a same-day rule is measured from.
loadProviderSale :: Text -> Text -> R.RefundRecord -> SqlPersistT IO (Text, Text, UTCTime)
loadProviderSale providerText resourceType record = do
  rows <- rawSql
    "SELECT binding.provider_resource_id,binding.merchant_reference,checkout.paid_at\
    \ FROM commerce_provider_binding binding\
    \ JOIN commerce_payment_attempt attempt ON attempt.id=binding.payment_attempt_id\
    \ JOIN commerce_checkout_session checkout ON checkout.id=attempt.checkout_id\
    \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid AND checkout.domain_type='event_ticket_order'\
    \ AND attempt.status='succeeded' AND binding.resource_type=? AND binding.provider=?\
    \ AND binding.provider=attempt.provider AND binding.environment=attempt.environment\
    \ AND binding.merchant_account_ref=attempt.merchant_account_ref AND checkout.paid_at IS NOT NULL\
    \ AND binding.amount_minor=attempt.amount_minor AND checkout.total_minor=attempt.amount_minor\
    \ AND binding.currency=attempt.currency AND checkout.currency=attempt.currency\
    \ AND attempt.environment=? AND attempt.merchant_account_ref=? AND attempt.currency=?"
    [PersistText (C.checkoutReferenceId (R.rrCheckout record)),PersistText (C.paymentAttemptReferenceId (R.rrPaymentAttempt record)),
     PersistText resourceType,PersistText providerText,
     PersistText (R.rrEnvironment record),PersistText (R.rrMerchantRef record),PersistText (R.rrCurrency record)]
  case rows of
    [(Single resource,Single reference,Single (Just paidAt))] -> pure (resource,reference,paidAt)
    _ -> fail "Reversal requires one exact original provider charge"

approvePaypalTicketRefund :: AuthedUser -> M.SocialEventId -> M.TicketRefundRequestId
  -> AppM (Entity M.TicketRefundRequest)
approvePaypalTicketRefund = approvePaypalTicketRefundWithManager Http.sharedProviderManager

-- Injection keeps the same bounded HTTP executor for deterministic transport tests.
approvePaypalTicketRefundWithManager :: Manager -> AuthedUser -> M.SocialEventId
  -> M.TicketRefundRequestId -> AppM (Entity M.TicketRefundRequest)
approvePaypalTicketRefundWithManager manager user eventKey requestKey = do
  env <- ask
  now <- liftIO getCurrentTime
  -- Authorize against stored event/order relationships before reading credentials.
  (orderKey, ref, existing, capture) <- transaction $ do
    request <- get requestKey >>= maybe (fail "Refund not found") pure
    let orderKey = M.ticketRefundRequestOrderId request
    Ticket.withOrder orderKey $ \event order _ -> do
      unless (M.eventTicketOrderEventId order == eventKey &&
        (hasStrictAdminAccess user || M.socialEventOrganizerPartyId event == Just actor)) $
        fail "Refund approval is not authorized"
      ref <- Ticket.loadTicketRefundReference requestKey >>= maybe (fail "Canonical refund missing") pure
      record <- R.loadRefund ref >>= maybe (fail "Canonical refund missing") pure
      unless (R.rrStatus record == "succeeded" || R.rrRequestedBy record /= actorId) $
        fail "Refund approval requires a different authenticated party"
      capture <- loadCapture record
      pure (orderKey,ref,record,capture)
  if R.rrStatus existing == "succeeded" then reload else do
    (cid, secret, baseUrl, environment, merchant) <- loadPaypalEnvForService
    unless (R.rrProvider existing == "paypal" &&
      C.checkoutEnvironmentText environment == R.rrEnvironment existing &&
      merchant == R.rrMerchantRef existing) $
      throwError err503 { errBody="Refund provider configuration is unavailable" }
    enabled <- liftIO (lookupEnv "PAYPAL_REFUND_RECONCILIATION_ENABLED")
    unless (enabled == Just "true") $
      throwError err503 { errBody="Refund reconciliation is unavailable" }
    let readiness = Q.RefundQueryBinding environment (R.refundReferenceId ref) capture merchant
          (R.rrAmountMinor existing) (R.rrCurrency existing)
    -- A failed token request has not submitted a refund: keep the request
    -- pending so it can be safely retried. Never hold database locks during HTTP.
    token <- paypalAccessTokenForService manager cid secret baseUrl
    (record, shouldIssue) <- transaction $ Ticket.withOrder orderKey $ \event order _ -> do
      unless (M.eventTicketOrderEventId order == eventKey &&
        (hasStrictAdminAccess user || M.socialEventOrganizerPartyId event == Just actor)) $
        fail "Refund approval authority changed"
      enabled <- C.capabilityEnabledForEnvironment environment "checkout.paypal.refunds"
      ready <- Recovery.queryReady readiness
      unless (enabled && ready) $ fail "Verified refund capabilities are unavailable"
      result <- either (fail . T.unpack) pure =<< R.approveRefundForProcessing ref actorId now
      when (snd result) $ update requestKey
        [M.TicketRefundRequestStatus =. "processing",M.TicketRefundRequestApprovedByPartyId =. Just actor,
         M.TicketRefundRequestApprovedAt =. Just now,M.TicketRefundRequestUpdatedAt =. now]
      pure result
    when shouldIssue $ do
      outcome <- issuePaypalRefundWithTokenRemote manager token baseUrl capture record
        `catchError` (\failure -> do
          transaction (R.recordRefundFailure ref "ticket_refund_transport_unknown" now)
          throwError failure)
      -- Preserve the accepted provider identity even if monetary evidence differs.
      -- Only an exact authenticated readback may complete its reserved tickets.
      transaction $ either (fail . T.unpack) pure =<< R.recordRefundPending ref (proRefundId outcome) now
      unless (proCurrency outcome == R.rrCurrency record &&
        proAmount outcome == formatMinorUnitsDecimal (R.rrCurrency record) (fromIntegral (R.rrAmountMinor record))) $ do
        transaction (R.recordRefundFailure ref "ticket_refund_response_mismatch" now)
        throwError err502 { errBody="Refund outcome requires reconciliation; funds remain reserved" }
    current <- transaction $ R.loadRefund ref >>= maybe (fail "Refund missing") pure
    when (R.rrStatus current == "processing") $ case R.rrProviderRefundId current of
      Nothing -> pure () -- Unknown POST outcome is never permission for another POST.
      Just _ -> do
        result <- liftIO $ Recovery.reconcileKnownRefund (envPool env) ref actorId
          (\binding -> pure (Q.rqbEnvironment binding == environment && Q.rqbMerchantId binding == merchant))
          (\binding -> do
            queried <- runHandler (runReaderT (queryRefund manager token binding) env)
            pure (either (const (Left Recovery.RefundRecoveryQueryFailed)) Right queried))
        case result of
          Right _ -> pure ()
          Left Recovery.RefundRecoveryRateLimited -> throwError err429 { errBody="Refund query limit reached" }
          Left _ -> throwError err503 { errBody="Refund remains reserved pending provider reconciliation" }
    reload
  where
    actorId = fromSqlKey (auPartyId user)
    actor = T.pack (show actorId)
    reload = transaction $ getEntity requestKey >>= maybe (fail "Refund missing") pure

-- IO user errors carry domain denials, not provider payloads or database details.
transaction :: SqlPersistT IO a -> AppM a
transaction action = do
  env <- ask
  result <- liftIO $ tryIO (runSqlPool action (envPool env))
  either (const (throwError err409 {errBody="Refund state or authorization does not permit this operation"})) pure result
  where tryIO :: IO a -> IO (Either IOException a)
        tryIO = try

loadCapture :: R.RefundRecord -> SqlPersistT IO Text
loadCapture record = do
  rows <- rawSql
    "SELECT binding.provider_resource_id FROM commerce_provider_binding binding\
    \ JOIN commerce_payment_attempt attempt ON attempt.id=binding.payment_attempt_id\
    \ JOIN commerce_checkout_session checkout ON checkout.id=attempt.checkout_id\
    \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid AND checkout.domain_type='event_ticket_order'\
    \ AND attempt.status='succeeded' AND binding.resource_type='capture'\
    \ AND binding.provider='paypal' AND binding.provider=attempt.provider\
    \ AND binding.environment=attempt.environment AND checkout.environment=attempt.environment\
    \ AND binding.merchant_account_ref=attempt.merchant_account_ref\
    \ AND binding.amount_minor=attempt.amount_minor AND checkout.total_minor=attempt.amount_minor\
    \ AND binding.currency=attempt.currency AND checkout.currency=attempt.currency\
    \ AND attempt.environment=? AND attempt.merchant_account_ref=? AND attempt.currency=?"
    [PersistText (C.checkoutReferenceId (R.rrCheckout record)),PersistText (C.paymentAttemptReferenceId (R.rrPaymentAttempt record)),
     PersistText (R.rrEnvironment record),PersistText (R.rrMerchantRef record),PersistText (R.rrCurrency record)]
  case rows of
    [Single capture] | isProviderReference capture -> pure capture
    _ -> fail "Refund requires one exact original capture"

queryRefund :: Manager -> Text -> Q.RefundQueryBinding -> AppM Q.RefundQueryOutcome
queryRefund manager token binding = do
  void $ either (const (throwError err409)) pure (Q.validateRefundQueryBinding binding)
  request <- either (const (throwError err503)) pure (Q.buildRefundQuery token binding)
  response <- liftIO (Http.executeAdapterRequest manager request)
  value <- either (const (throwError err502)) pure response
  either (const (throwError err502)) pure (Q.parseRefundQuery binding value)

-- | Ticket refund requests across every event the caller manages: all events
-- for a strict admin, otherwise the events they organize; anyone else gets an
-- empty list. Read-only: approval still goes through the per-event handlers,
-- which re-check every rule, so 'rqiCanApprove' is advisory.
listTicketRefundQueue :: AuthedUser -> Maybe Text -> AppM [RefundQueueItemDTO]
listTicketRefundQueue user mStatus = do
  env <- ask
  let admin = hasStrictAdminAccess user
      actor = T.pack (show (fromSqlKey (auPartyId user)))
      wanted = maybe "" (T.toLower . T.strip) mStatus
      anyStatus = T.null wanted || wanted == "all"
  rows <- liftIO $ runSqlPool
    (rawSql
      "SELECT ??, ??, ?? FROM ticket_refund_request \
      \JOIN event_ticket_order ON event_ticket_order.id = ticket_refund_request.order_id \
      \JOIN social_event ON social_event.id = event_ticket_order.event_id \
      \WHERE (? OR social_event.organizer_party_id = ?) \
      \AND (? OR ticket_refund_request.status = ?) \
      \ORDER BY ticket_refund_request.created_at DESC, ticket_refund_request.id DESC \
      \LIMIT 500"
      [toPersistValue admin, toPersistValue actor, toPersistValue anyStatus, toPersistValue wanted])
    (envPool env)
  pure
    [ RefundQueueItemDTO
        { rqiRefund = refundEntityToDTO (M.eventTicketOrderCurrency orderRow) refundEntity
        , rqiEventId = T.pack (show (fromSqlKey eventKey))
        , rqiEventTitle = M.socialEventTitle eventRow
        , rqiBuyerName = M.eventTicketOrderBuyerName orderRow
        , rqiBuyerEmail = M.eventTicketOrderBuyerEmail orderRow
        , rqiRequestedByYou = requestedByYou
        , rqiCanApprove = M.ticketRefundRequestStatus refundRow == "pending" && not requestedByYou
            && (admin || isEventManager actor eventRow)
        }
    | (refundEntity@(Entity _ refundRow), Entity _ orderRow, Entity eventKey eventRow)
        <- rows :: [(Entity M.TicketRefundRequest, Entity M.EventTicketOrder, Entity M.SocialEvent)]
    , let requestedByYou = M.ticketRefundRequestRequestedByPartyId refundRow == Just actor
    ]

refundEntityToDTO :: Text -> Entity M.TicketRefundRequest -> RefundDTO
refundEntityToDTO currency (Entity refundKey refundRow) =
  RefundDTO
    { refundId = Just (T.pack (show (fromSqlKey refundKey)))
    , refundOrderId = T.pack (show (fromSqlKey (M.ticketRefundRequestOrderId refundRow)))
    , refundRequestedByPartyId = M.ticketRefundRequestRequestedByPartyId refundRow
    , refundReason = M.ticketRefundRequestReason refundRow
    , refundAmountCents = M.ticketRefundRequestAmountCents refundRow
    , refundCurrency = currency
    , refundStatus = M.ticketRefundRequestStatus refundRow
    , refundApprovedByPartyId = M.ticketRefundRequestApprovedByPartyId refundRow
    , refundApprovedAt = M.ticketRefundRequestApprovedAt refundRow
    , refundRejectionReason = M.ticketRefundRequestRejectionReason refundRow
    , refundStripeRefundId = M.ticketRefundRequestStripeRefundId refundRow
    , refundProcessedAt = M.ticketRefundRequestProcessedAt refundRow
    , refundCreatedAt = Just (M.ticketRefundRequestCreatedAt refundRow)
    , refundUpdatedAt = Just (M.ticketRefundRequestUpdatedAt refundRow)
    }
