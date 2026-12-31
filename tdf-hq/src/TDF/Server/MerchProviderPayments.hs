{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | MKT-MERCH-PAYPAL-001 and MKT-MERCH-DATAFAST-001. Paying a store order with
-- PayPal or with the Datafast card form. Both journeys use the provider calls,
-- bindings and verification that event tickets use
-- ("TDF.Server.EventTicketCheckout"); what differs is what a store order may
-- do with the answer:
--
-- * Admission is the store's own ('ProviderExecutionStore.merchOrderRailRefusal'):
--   the switches, the payout pilot, one rail per order and held stock.
-- * A store order releases its stock the moment its checkout fails, so only an
--   answer that proves there was no charge fails the order. A request that got
--   no answer leaves the order open for the buyer to try again.
-- * A payment the provider confirms is recorded only while the order still
--   holds its stock. Otherwise the money is left as an open reconciliation
--   case and the order is not paid.
--
-- "TDF.Server.Merch" mounts these and checks the order lookup token.
module TDF.Server.MerchProviderPayments
  ( createPaypalOrder
  , capturePaypalOrder
  , capturePaypalOrderWith
  , createDatafastCheckout
  , confirmDatafastPayment
  , merchPaypalOrderIdProblem
  , OrderPayment(..)
  , Settlement(..)
  , settleVerifiedPayment
  , releaseUnusedAttempt
  , creationStep
  ) where

import           Control.Exception (SomeException, try)
import           Control.Monad (forM_, unless, void, when)
import           Control.Monad.Except (catchError)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, asks)
import           Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString.Lazy as BL
import           Data.Char (isAlphaNum, isAscii)
import           Data.Int (Int64)
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (UTCTime, getCurrentTime)
import           Data.UUID (UUID)
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawExecute, rawSql, runSqlPool)
import           Network.HTTP.Client (Manager)
import           Servant

import qualified TDF.API.Types as APITypes
import           TDF.API.Merch (MerchPaypalCaptureRequest(..))
import qualified TDF.Commerce.CheckoutStore as Checkout
import qualified TDF.Commerce.DatafastBuyer as DatafastBuyer
import qualified TDF.Commerce.DatafastClientIP as ClientIP
import qualified TDF.Commerce.PaymentIntentStore as Intent
import qualified TDF.Commerce.PaymentRuntimeStore as PaymentRuntime
import           TDF.Commerce.MerchProcessorFee (providerReportedFee, recordProviderReportedFee)
import           TDF.Commerce.ProviderAdapter.Http (sharedProviderManager)
import           TDF.Commerce.ProviderExecutionStore (MerchRail(..))
import qualified TDF.Commerce.ProviderExecutionStore as ProviderExecutionStore
import           TDF.Commerce.StateMachine (PaymentEvent(PaymentCancellationRequested))
import           TDF.DB (Env(..))
import qualified TDF.Internationalization as Internationalization
import qualified TDF.Server.PaymentAvailability as PaymentAvailability
import qualified TDF.Server.ServiceStorefront as Provider

type AppM = ReaderT Env Handler

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

textError :: ServerError -> Text -> ServerError
textError base message = base { errBody = BL.fromStrict (TE.encodeUtf8 message) }

badRequest, conflict, unavailable, badGateway :: Text -> ServerError
badRequest = textError err400
conflict = textError err409
unavailable = textError err503
badGateway = textError err502

hashText :: Text -> Text
hashText input = T.pack (show (hash (TE.encodeUtf8 input) :: Digest SHA256))

-- | A store order and the checkout that holds its amount. The amount and the
-- currency are the checkout's; nothing a buyer sends changes them.
data OrderPayment = OrderPayment
  { opOrderId        :: UUID
  , opCheckout       :: Checkout.CheckoutReference
  , opEnvironment    :: Checkout.CheckoutEnvironment
  , opCheckoutStatus :: Text
  , opAmountMinor    :: Int64
  , opCurrency       :: Text
  , opBuyerName      :: Text
  , opBuyerEmail     :: Text
  , opBuyerPhone     :: Maybe Text
  }

orderReference :: OrderPayment -> Text
orderReference = UUID.toText . opOrderId

checkoutId :: OrderPayment -> Text
checkoutId = Checkout.checkoutReferenceId . opCheckout

amountCents :: OrderPayment -> Int
amountCents = fromIntegral . opAmountMinor

loadOrderPayment :: UUID -> Text -> AppM OrderPayment
loadOrderPayment orderId tokenHash = do
  rows <- runDB (rawSql
    "SELECT checkout.id::text,checkout.environment,checkout.status,checkout.total_minor,checkout.currency,\
    \ placed.customer_name,placed.customer_email,placed.customer_phone\
    \ FROM merch_order placed JOIN commerce_checkout_session checkout\
    \   ON checkout.id=placed.checkout_id AND checkout.domain_type='merch_order' AND checkout.domain_order_id=placed.id::text\
    \ WHERE placed.id=?::uuid AND placed.lookup_token_hash=?"
    [PersistText (UUID.toText orderId),PersistText tokenHash]
    :: SqlPersistT IO
      [(Single Text,Single Text,Single Text,Single Int64,Single Text,Single Text,Single Text,Single (Maybe Text))])
  case rows of
    [(Single checkout,Single environmentText,Single status,Single amount,Single currency,Single name,Single email,Single phone)] -> do
      environment <- either (const (throwError (textError err500 "Order checkout environment is invalid"))) pure
        (Checkout.resolveCheckoutEnvironment (Just (T.unpack environmentText)))
      pure OrderPayment
        { opOrderId = orderId
        , opCheckout = Checkout.CheckoutReference checkout
        , opEnvironment = environment
        , opCheckoutStatus = status
        , opAmountMinor = amount
        , opCurrency = currency
        , opBuyerName = name
        , opBuyerEmail = email
        , opBuyerPhone = phone
        }
    _ -> throwError err404

providerLabel :: Checkout.PaymentProvider -> Text
providerLabel provider = case provider of
  Checkout.ProviderPayPal -> "PayPal"
  _ -> "Datafast"

correlation :: OrderPayment -> Checkout.PaymentProvider -> Text -> Text
correlation order provider step =
  "merch-order:" <> orderReference order <> ":" <> Checkout.paymentProviderText provider <> ":" <> step

attemptKey :: OrderPayment -> Checkout.PaymentProvider -> Text -> Text
attemptKey order provider step = hashText $
  "merch-order-payment:" <> orderReference order <> ":" <> Checkout.paymentProviderText provider <> ":" <> step

-- | The store's rules for the rail, read on their own. The same rules run again
-- in the transaction that records the attempt; this earlier read only spares a
-- refused order the provider's configuration and network.
requireRail :: OrderPayment -> MerchRail -> AppM ()
requireRail order rail =
  runDB (ProviderExecutionStore.merchOrderRailRefusal rail (checkoutId order))
    >>= maybe (pure ()) (throwError . conflict)

-- | The provider's settings, or the answer that it is not set up here. A
-- server without them cannot ask the provider anything.
configured :: Checkout.PaymentProvider -> AppM a -> AppM a
configured provider load =
  load `catchError` const (throwError (unavailable (providerLabel provider <> " is not configured in this environment")))

-- | The provider is configured for the checkout's own environment, enabled,
-- and verified for merchandise at this amount.
requireProvider :: OrderPayment -> Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> AppM ()
requireProvider order provider configuredEnvironment = do
  let closed = unavailable (providerLabel provider <> " is not configured in this environment")
  unless (configuredEnvironment == opEnvironment order) (throwError closed)
  methods <- PaymentAvailability.availableImplementedPaymentMethods
    (opEnvironment order) PaymentAvailability.FlowMerchandise (opAmountMinor order) (opCurrency order) False
  enabled <- runDB (Checkout.providerEnabledForEnvironment (opEnvironment order) provider)
  unless (enabled && Checkout.paymentProviderText provider `elem` methods) (throwError closed)

beginAttempt
  :: OrderPayment -> Maybe MerchRail -> Checkout.PaymentProvider -> Checkout.PaymentOperation
  -> Text -> Text -> AppM (Either Text Checkout.PaymentAttemptReference)
beginAttempt order rail provider operation merchantRef step = do
  now <- liftIO getCurrentTime
  -- A capture joins the payment the buyer approved at the provider, also
  -- shortly after the order's payment window: the rail's rules say how long.
  -- Anything that starts a payment meets the window like every other product.
  let begin = if operation == Checkout.OperationCapture
        then PaymentRuntime.beginCaptureContinuationGuarded
        else PaymentRuntime.beginPaymentAttemptGuarded
  runDB $ begin
    (maybe (pure Nothing) (\admitted -> ProviderExecutionStore.merchOrderRailRefusal admitted (checkoutId order)) rail)
    Checkout.PaymentAttemptCreation
      { Checkout.pacCheckout = opCheckout order
      , Checkout.pacProvider = provider
      , Checkout.pacEnvironment = opEnvironment order
      , Checkout.pacOperation = operation
      , Checkout.pacAmountMinor = opAmountMinor order
      , Checkout.pacCurrency = opCurrency order
      , Checkout.pacMerchantRef = merchantRef
      , Checkout.pacIdempotencyKey = attemptKey order provider step
      , Checkout.pacCreatedAt = now
      , Checkout.pacCorrelationId = correlation order provider step
      }

-- | The step name of the order's next request to create a provider payment.
-- Each creation that failed and was released ('releaseUnusedAttempt') moves it
-- on, so a later request starts a new attempt instead of replaying a closed one.
creationStep :: OrderPayment -> Checkout.PaymentProvider -> SqlPersistT IO Text
creationStep order provider = do
  released <- rawSql
    "SELECT count(*) FROM commerce_payment_attempt\
    \ WHERE checkout_id=?::uuid AND provider=? AND operation='create' AND status='cancelled'"
    [PersistText (checkoutId order),PersistText (Checkout.paymentProviderText provider)]
    :: SqlPersistT IO [Single Int64]
  pure $ case released of
    [Single count] | count > 0 -> "create-" <> T.pack (show count)
    _ -> "create"

-- | The provider could not create the payment, so the buyer was given nothing
-- to pay with and no money can move on this attempt. Its payment intent is
-- released, so the order can be paid another way or asked again. The order,
-- its checkout and its stock are not touched.
--
-- Only an attempt that still has no provider resource is released, under the
-- checkout's lock: a creation that did succeed meanwhile keeps its attempt.
releaseUnusedAttempt
  :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text -> UTCTime
  -> SqlPersistT IO Bool
releaseUnusedAttempt order attempt provider step now = do
  _ <- rawSql "SELECT id::text FROM commerce_checkout_session WHERE id=?::uuid FOR UPDATE"
    [PersistText (checkoutId order)] :: SqlPersistT IO [Single Text]
  unused <- rawSql
    "SELECT intent.id::text FROM commerce_payment_attempt attempt\
    \ JOIN commerce_payment_intent intent ON intent.id=attempt.payment_intent_id\
    \ WHERE attempt.id=?::uuid AND attempt.checkout_id=?::uuid AND attempt.provider=?\
    \ AND attempt.operation='create' AND attempt.status='created'\
    \ AND intent.status='requires_payment_method'\
    \ AND NOT EXISTS (SELECT 1 FROM commerce_provider_binding binding WHERE binding.payment_attempt_id=attempt.id)\
    \ AND NOT EXISTS (SELECT 1 FROM commerce_payment_attempt other\
    \   WHERE other.payment_intent_id=intent.id AND other.id<>attempt.id)\
    \ FOR UPDATE OF attempt"
    [ PersistText (Checkout.paymentAttemptReferenceId attempt), PersistText (checkoutId order)
    , PersistText (Checkout.paymentProviderText provider) ]
    :: SqlPersistT IO [Single Text]
  case unused of
    [Single intentId] -> do
      released <- Intent.transitionPaymentIntent (Intent.PaymentIntentReference intentId)
        PaymentCancellationRequested "system" (correlation order provider step) now
      case released of
        Left _ -> pure False
        Right _ -> do
          rawExecute
            "UPDATE commerce_payment_attempt SET status='cancelled',failure_code='provider_creation_failed',\
            \ failure_summary='The provider created no payment; nothing could be paid.',updated_at=?\
            \ WHERE id=?::uuid AND status='created'"
            [PersistUTCTime now,PersistText (Checkout.paymentAttemptReferenceId attempt)]
          pure True
    _ -> pure False

-- | Run the request that creates the provider's payment. If it fails, the
-- attempt it was made for is released and the failure is passed on.
creating :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text -> AppM a -> AppM a
creating order attempt provider step request =
  request `catchError` \failure -> do
    now <- liftIO getCurrentTime
    _ <- runDB (releaseUnusedAttempt order attempt provider step now)
    throwError failure

-- | Bind the payment the provider created to its attempt, unless the attempt
-- was released meanwhile by a concurrent request whose creation failed.
bindCreated :: OrderPayment -> Checkout.ProviderBindingCreation -> AppM ()
bindCreated order creation = do
  bound <- runDB $ do
    _ <- rawSql "SELECT id::text FROM commerce_checkout_session WHERE id=?::uuid FOR UPDATE"
      [PersistText (checkoutId order)] :: SqlPersistT IO [Single Text]
    open <- rawSql
      "SELECT 1 FROM commerce_payment_attempt WHERE id=?::uuid\
      \ AND status IN ('created','requires_customer_action','processing')"
      [PersistText (Checkout.paymentAttemptReferenceId (Checkout.pbcAttempt creation))]
      :: SqlPersistT IO [Single Int]
    if null open
      then pure (Left "This payment could not be started. Try again")
      else Checkout.bindProviderResource creation
  either (throwError . conflict) pure bound

-- | The provider resource bound to this order's checkout, with the attempt
-- that holds it: the PayPal order or the Datafast card form. One exists per
-- order and rail, and it never changes.
loadBinding
  :: OrderPayment -> Checkout.PaymentProvider -> Text -> Text
  -> AppM (Maybe (Checkout.PaymentAttemptReference, Text, Maybe Text))
loadBinding order provider merchantRef resourceType = do
  rows <- runDB (rawSql
    "SELECT attempt.id::text, binding.provider_resource_id, binding.provider_resource_path\
    \ FROM commerce_provider_binding binding\
    \ JOIN commerce_payment_attempt attempt ON attempt.id = binding.payment_attempt_id\
    \ WHERE attempt.checkout_id = ?::uuid AND attempt.provider = ?\
    \ AND attempt.environment = ? AND attempt.merchant_account_ref = ?\
    \ AND binding.provider = attempt.provider AND binding.environment = attempt.environment\
    \ AND binding.merchant_account_ref = attempt.merchant_account_ref\
    \ AND binding.resource_type = ? AND binding.merchant_reference = ?\
    \ AND binding.amount_minor = ? AND binding.currency = ?"
    [ PersistText (checkoutId order)
    , PersistText (Checkout.paymentProviderText provider)
    , PersistText (Checkout.checkoutEnvironmentText (opEnvironment order))
    , PersistText merchantRef, PersistText resourceType
    , PersistText (orderReference order), PersistInt64 (opAmountMinor order)
    , PersistText (opCurrency order)
    ] :: SqlPersistT IO [(Single Text, Single Text, Single (Maybe Text))])
  case rows of
    [] -> pure Nothing
    [(Single attempt, Single resourceId, Single resourcePath)] ->
      pure (Just (Checkout.PaymentAttemptReference attempt, resourceId, resourcePath))
    _ -> throwError (textError err500 "Store order provider binding is ambiguous")

binding
  :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text
  -> Text -> Text -> Maybe Text -> Checkout.PaymentAttemptStage -> Text -> UTCTime
  -> Checkout.ProviderBindingCreation
binding order attempt provider merchantRef resourceType resourceId resourcePath stage step now =
  Checkout.ProviderBindingCreation
    { Checkout.pbcAttempt = attempt
    , Checkout.pbcCheckout = opCheckout order
    , Checkout.pbcProvider = provider
    , Checkout.pbcEnvironment = opEnvironment order
    , Checkout.pbcMerchantRef = merchantRef
    , Checkout.pbcResourceType = resourceType
    , Checkout.pbcProviderResource = resourceId
    , Checkout.pbcResourcePath = resourcePath
    , Checkout.pbcOrderReference = orderReference order
    , Checkout.pbcAmountMinor = opAmountMinor order
    , Checkout.pbcCurrency = opCurrency order
    , Checkout.pbcStage = stage
    , Checkout.pbcOccurredAt = now
    , Checkout.pbcCorrelationId = correlation order provider step
    }

-- | Money the provider reports that the order cannot simply take: an open
-- case for staff, never a paid order.
reconcile :: OrderPayment -> Checkout.PaymentProvider -> Text -> Text -> Text -> Maybe Int64 -> AppM ()
reconcile order provider merchantRef exceptionType providerRef actualAmount = do
  now <- liftIO getCurrentTime
  runDB $ Checkout.recordReconciliationException provider (opEnvironment order) merchantRef
    exceptionType (orderReference order) providerRef (opAmountMinor order) actualAmount (opCurrency order) now

-- | The provider's answer proves there was no charge, or proves a charge that
-- does not match the order. The order fails and releases its stock; the buyer
-- starts a new order.
failOrder :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text -> Text -> AppM ()
failOrder order attempt provider failureCode step = do
  now <- liftIO getCurrentTime
  runDB $ Checkout.recordPaymentFailure (opCheckout order) attempt provider failureCode
    (correlation order provider step) now

-- | The provider is still deciding. Only an order that still waits for its
-- payment is marked as being processed: a closed order released its stock and
-- is never reopened by a pending answer.
markProcessing :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text -> AppM ()
markProcessing order attempt provider step = do
  now <- liftIO getCurrentTime
  runDB $ do
    open <- (rawSql
      "SELECT TRUE FROM commerce_checkout_session WHERE id=?::uuid AND status IN ('awaiting_payment','processing') FOR UPDATE"
      [PersistText (checkoutId order)] :: SqlPersistT IO [Single Bool])
    unless (null open) $
      Checkout.recordPaymentProcessing (opCheckout order) attempt provider (correlation order provider step) now

-- | What became of a payment the provider confirmed.
data Settlement
  = Settled
  -- ^ The order is paid, now or already.
  | NotAdmitted Text
  -- ^ The shared payment runtime refused the record; nothing changed.
  | HoldEnded
  -- ^ The order no longer holds its items. It stays unpaid and the money is
  -- an open reconciliation case.
  deriving (Eq, Show)

-- | Record a payment the provider confirmed, in one transaction with the
-- check that the order can still take it. The checkout row is locked first,
-- as expiry and every other writer do, so the stock cannot be released
-- between the check and the payment. A checkout that failed or expired has
-- already released its stock: paying it would sell items nobody holds, so the
-- money becomes an open reconciliation case instead.
settleVerifiedPayment
  :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text
  -> (Text, Text, Maybe Text)
  -- ^ The resource the provider's confirmation names, bound now: the PayPal
  -- capture or the Datafast payment.
  -> (Text, Text, Maybe Text)
  -- ^ The bound resource the verified payment is recorded against.
  -> Text -> UTCTime -> SqlPersistT IO Settlement
settleVerifiedPayment order attempt provider merchantRef (boundType, boundId, boundPath)
    (verifiedType, verifiedId, verifiedPath) step now = do
  states <- (rawSql
    "SELECT checkout.status,placed.commercial_status,placed.payment_status,\
    \ NOT EXISTS (SELECT 1 FROM merch_inventory_reservation reservation\
    \   WHERE reservation.checkout_id=checkout.id AND reservation.status<>'active')\
    \ FROM commerce_checkout_session checkout\
    \ JOIN merch_order placed ON placed.checkout_id=checkout.id AND placed.id::text=checkout.domain_order_id\
    \ WHERE checkout.id=?::uuid AND checkout.domain_type='merch_order' FOR UPDATE OF checkout"
    [PersistText (checkoutId order)]
    :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Bool)])
  case states of
    [(Single "paid",_,_,_)] -> pure Settled
    [(Single status,Single "created",Single "pending",Single True)]
      | status `elem` ["awaiting_payment","processing"] -> do
          bound <- Checkout.bindProviderResource
            (binding order attempt provider merchantRef boundType boundId boundPath Checkout.AttemptProcessing step now)
          case bound of
            Left problem -> pure (NotAdmitted problem)
            Right () -> do
              verified <- Checkout.recordVerifiedPaymentOrReconcile Checkout.VerifiedPayment
                { Checkout.vpAttempt = attempt
                , Checkout.vpCheckout = opCheckout order
                , Checkout.vpProvider = provider
                , Checkout.vpEnvironment = opEnvironment order
                , Checkout.vpMerchantRef = merchantRef
                , Checkout.vpResourceType = verifiedType
                , Checkout.vpProviderResource = verifiedId
                , Checkout.vpProviderResourcePath = verifiedPath
                , Checkout.vpOrderReference = orderReference order
                , Checkout.vpProviderReference = orderReference order
                , Checkout.vpAmountMinor = opAmountMinor order
                , Checkout.vpCurrency = opCurrency order
                , Checkout.vpEvidence = "server_to_server"
                , Checkout.vpOccurredAt = now
                , Checkout.vpCorrelationId = correlation order provider step
                }
              case verified of
                Left problem -> pure (NotAdmitted problem)
                Right newlyPaid -> do
                  when newlyPaid $ rawExecute
                    "INSERT INTO merch_fulfillment_event(order_id,event_type,public_note) VALUES(?::uuid,'payment_confirmed',?)"
                    [PersistText (orderReference order),PersistText (providerLabel provider <> " payment confirmed")]
                  pure Settled
    _ -> do
      Checkout.recordReconciliationException provider (opEnvironment order) merchantRef
        "payment_after_merch_hold_expiry" (orderReference order) boundId
        (opAmountMinor order) (Just (opAmountMinor order)) (opCurrency order) now
      pure HoldEnded

settle
  :: OrderPayment -> Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text
  -> (Text, Text, Maybe Text) -> (Text, Text, Maybe Text) -> Text -> AppM ()
settle order attempt provider merchantRef bound verified step = do
  now <- liftIO getCurrentTime
  outcome <- runDB (settleVerifiedPayment order attempt provider merchantRef bound verified step now)
  case outcome of
    Settled -> pure ()
    NotAdmitted problem -> throwError (conflict problem)
    HoldEnded -> throwError (conflict
      (providerLabel provider <> " reports a payment for an order that no longer holds its items. The order was not paid; the payment is under review and will be refunded or completed by our team"))

-- ---------------------------------------------------------------------------
-- PayPal
-- ---------------------------------------------------------------------------

-- | Why a PayPal order id sent by a buyer's browser cannot be one, if so.
merchPaypalOrderIdProblem :: Text -> Maybe Text
merchPaypalOrderIdProblem raw
  | T.length clean < 6 || T.length clean > 80 = Just "PayPal order ID is invalid"
  | T.any (\character -> not (isAscii character && (isAlphaNum character || character `elem` ['-','_']))) clean =
      Just "PayPal order ID is invalid"
  | otherwise = Nothing
  where clean = T.strip raw

-- | MKT-MERCH-PAYPAL-001. The buyer chooses PayPal: one PayPal order is
-- created for the store order, for the checkout's amount, and bound to it.
-- Asking again returns the same PayPal order. Creating it moves no money.
createPaypalOrder :: UUID -> Text -> AppM APITypes.PaypalCreateDTO
createPaypalOrder orderId tokenHash = do
  order <- loadOrderPayment orderId tokenHash
  when (opCheckoutStatus order == "paid") $ throwError (conflict "This order is already paid")
  requireRail order MerchRailPayPal
  (clientId, clientSecret, baseUrl, environment, merchantRef) <- configured Checkout.ProviderPayPal Provider.loadPaypalEnvForService
  requireProvider order Checkout.ProviderPayPal environment
  existing <- loadBinding order Checkout.ProviderPayPal merchantRef "order"
  step <- maybe (runDB (creationStep order Checkout.ProviderPayPal)) (const (pure "create")) existing
  (attempt, paypalOrderId, approvalUrl) <- case existing of
    Just (boundAttempt, storedOrderId, _) -> pure (boundAttempt, storedOrderId, Nothing)
    Nothing -> do
      attempt <- beginAttempt order (Just MerchRailPayPal) Checkout.ProviderPayPal
        Checkout.OperationCreate merchantRef step >>= either (throwError . conflict) pure
      -- A request that fails here created nothing the buyer could pay, so the
      -- attempt is released: the order can be paid another way or asked again.
      (createdOrderId, url) <- creating order attempt Checkout.ProviderPayPal step $
        Provider.createPaypalOrderRemoteForService sharedProviderManager clientId clientSecret baseUrl
          (orderReference order) (amountCents order) (opCurrency order) (opBuyerName order) (opBuyerEmail order)
      pure (attempt, createdOrderId, url)
  now <- liftIO getCurrentTime
  bindCreated order
    (binding order attempt Checkout.ProviderPayPal merchantRef "order" paypalOrderId
      (Just ("/v2/checkout/orders/" <> paypalOrderId)) Checkout.AttemptRequiresCustomerAction step now)
  pure APITypes.PaypalCreateDTO
    { APITypes.pcOrderId = orderReference order
    , APITypes.pcPaypalOrderId = paypalOrderId
    , APITypes.pcApprovalUrl = approvalUrl
    , APITypes.pcLookupToken = Nothing
    }

-- | MKT-MERCH-PAYPAL-001. The buyer approved the payment at PayPal; the server
-- takes it and reads the order back from PayPal. The order is paid only when
-- PayPal reports a completed capture for the bound PayPal order, the
-- checkout's amount and currency, this order and TDF's merchant account.
capturePaypalOrder :: UUID -> Text -> MerchPaypalCaptureRequest -> AppM ()
capturePaypalOrder = capturePaypalOrderWith sharedProviderManager

-- | The same over a given HTTP manager, so tests answer for PayPal.
capturePaypalOrderWith :: Manager -> UUID -> Text -> MerchPaypalCaptureRequest -> AppM ()
capturePaypalOrderWith manager orderId tokenHash MerchPaypalCaptureRequest{..} = do
  order <- loadOrderPayment orderId tokenHash
  unless (opCheckoutStatus order == "paid") $ do
    maybe (pure ()) (throwError . badRequest) (merchPaypalOrderIdProblem mpcPaypalOrderId)
    let supplied = T.strip mpcPaypalOrderId
    (clientId, clientSecret, baseUrl, environment, merchantRef) <- configured Checkout.ProviderPayPal Provider.loadPaypalEnvForService
    unless (environment == opEnvironment order) $
      throwError (unavailable "PayPal is not configured in this environment")
    stored <- loadBinding order Checkout.ProviderPayPal merchantRef "order"
      >>= maybe (throwError (conflict "This order has no PayPal payment to confirm")) (\(_, storedOrderId, _) -> pure storedOrderId)
    unless (stored == supplied) $
      throwError (conflict "PayPal order does not match this store order")
    let readBack = Provider.getPaypalOrderRemoteForService manager clientId clientSecret baseUrl supplied
        begin rail = beginAttempt order rail Checkout.ProviderPayPal Checkout.OperationCapture merchantRef "capture"
        unverified :: ServerError -> AppM a
        unverified providerError = do
          -- PayPal may have taken the money. The order stays open, so the
          -- buyer can ask again, and staff have a case if they do not.
          reconcile order Checkout.ProviderPayPal merchantRef "paypal_capture_unverified" supplied Nothing
          throwError providerError
    admitted <- begin (Just MerchRailPayPalCapture)
    (attempt, outcome) <- case admitted of
      Right attempt -> do
        -- The request can fail after PayPal took the capture, so the order is
        -- read back before anything is concluded from the failure.
        outcome <- Provider.capturePaypalOrderRemoteForService manager clientId clientSecret baseUrl supplied
          `catchError` \captureError -> do
            readback <- (Just <$> readBack) `catchError` const (pure Nothing)
            case readback of
              Just known | Provider.spcoStatus known `elem` ["COMPLETED","DECLINED","FAILED"] -> pure known
              _ -> unverified captureError
        pure (attempt, outcome)
      -- No new capture is sent for an order that may not start one. One that
      -- PayPal already completed is still recorded, or left for staff.
      Left refusal -> do
        known <- readBack `catchError` const (throwError (conflict refusal))
        unless (Provider.spcoStatus known == "COMPLETED") $ throwError (conflict refusal)
        -- PayPal holds a completed capture. If not even its record is
        -- admitted, the money is still written down for staff.
        attempt <- begin Nothing >>= either
          (\problem -> do
            reconcile order Checkout.ProviderPayPal merchantRef "paypal_capture_not_admitted" supplied Nothing
            throwError (conflict problem))
          pure
        pure (attempt, known)
    case Provider.spcoStatus outcome of
      "COMPLETED" -> do
        case Provider.validatePaypalSuccessfulCapture (orderReference order) (amountCents order)
            (opCurrency order) merchantRef outcome of
          Left problem -> do
            let actual = Provider.spcoAmount outcome
                  >>= either (const Nothing) (Just . fromIntegral) . Provider.parseDatafastCents
            reconcile order Checkout.ProviderPayPal merchantRef "provider_binding_mismatch" supplied actual
            failOrder order attempt Checkout.ProviderPayPal "provider_binding_mismatch" "capture"
            throwError (badGateway problem)
          Right () -> pure ()
        captureId <- maybe (throwError (badGateway "PayPal capture ID is missing")) pure (Provider.spcoCaptureId outcome)
        let capture = ("capture", captureId, Just ("/v2/checkout/orders/" <> supplied <> "/capture"))
        settle order attempt Checkout.ProviderPayPal merchantRef capture capture "capture"
        -- MKT-MERCH-FEE-001: PayPal's own fee for this capture, when its
        -- answer states it. Otherwise the cost stays unknown for staff.
        pool <- asks envPool
        forM_ (providerReportedFee (opCurrency order) (opAmountMinor order) (Provider.spcoFee outcome)) $ \fee ->
          liftIO (void (try (runSqlPool
            (recordProviderReportedFee (orderReference order) "paypal" captureId fee (opCurrency order)) pool)
            :: IO (Either SomeException Bool)))
      "PENDING" -> do
        -- PayPal holds the capture for its own review. Nothing tells this
        -- server when it completes, so staff follow it from an open case.
        reconcile order Checkout.ProviderPayPal merchantRef "paypal_capture_pending" supplied Nothing
        markProcessing order attempt Checkout.ProviderPayPal "capture"
      status | status `elem` ["DECLINED","FAILED"] ->
        failOrder order attempt Checkout.ProviderPayPal ("paypal_" <> T.toLower status) "capture"
      _ -> unverified (badGateway "PayPal did not confirm this payment. Try again; you will not be charged twice")

-- ---------------------------------------------------------------------------
-- Datafast
-- ---------------------------------------------------------------------------

datafastWidgetUrl :: Provider.ServiceDatafastEnv -> Text -> Text
datafastWidgetUrl datafast providerCheckoutId =
  T.dropWhileEnd (== '/') (T.pack (Provider.sdfBaseUrl datafast))
    <> "/v1/paymentWidgets.js?checkoutId=" <> providerCheckoutId

-- | MKT-MERCH-DATAFAST-001. The buyer chooses to pay by card with Datafast:
-- one Datafast card form is created for the store order, for the checkout's
-- amount, and bound to it. Asking again returns the same form. Everything a
-- new form needs is checked before the attempt is recorded, so a refusal
-- leaves no trace on the order.
createDatafastCheckout
  :: UUID -> Text -> DatafastBuyer.DatafastCheckoutRequest -> ClientIP.DatafastClientRequest
  -> AppM APITypes.DatafastCheckoutDTO
createDatafastCheckout orderId tokenHash datafastRequest clientRequest = do
  order <- loadOrderPayment orderId tokenHash
  when (opCheckoutStatus order == "paid") $ throwError (conflict "This order is already paid")
  requireRail order MerchRailDatafast
  (datafast, _) <- configured Checkout.ProviderDatafast Provider.loadServiceDatafastCheckoutEnv
  let merchantRef = Provider.sdfEntityId datafast
      reload = fmap (\(_, stored, _) -> stored) <$> loadBinding order Checkout.ProviderDatafast merchantRef "checkout"
  requireProvider order Checkout.ProviderDatafast (Provider.sdfEnvironment datafast)
  existing <- reload
  preflight <- case existing of
    Just stored -> pure (Left stored)
    Nothing -> do
      fresh <- Provider.loadDatafastFreshCheckout datafastRequest clientRequest
      -- Datafast receives the order's lines exactly as the checkout holds
      -- them. An order they cannot describe is refused here, before any
      -- attempt, and can be paid another way.
      _ <- Provider.loadDatafastCartParameters (opCheckout order) (amountCents order) (opCurrency order)
      pure (Right fresh)
  (attempt, step, providerCheckoutId) <- case preflight of
    Left stored -> do
      (boundAttempt, _, _) <- loadBinding order Checkout.ProviderDatafast merchantRef "checkout"
        >>= maybe (throwError (conflict "This payment could not be started. Try again")) pure
      pure (boundAttempt, "create", stored)
    Right _ -> do
      step <- runDB (creationStep order Checkout.ProviderDatafast)
      attempt <- beginAttempt order (Just MerchRailDatafast) Checkout.ProviderDatafast
        Checkout.OperationCreate merchantRef step >>= either (throwError . conflict) pure
      -- A request that fails here created no form the buyer could pay, so the
      -- attempt is released: the order can be paid another way or asked again.
      created <- creating order attempt Checkout.ProviderDatafast step $ do
        checkoutRequest <- Provider.recheckDatafastCheckout reload preflight
        case checkoutRequest of
          Left stored -> pure stored
          Right fresh -> fst <$> Provider.requestDatafastCheckoutForService (opCheckout order) attempt fresh
            (amountCents order) (opCurrency order) (opBuyerName order) (opBuyerEmail order) (opBuyerPhone order)
      pure (attempt, step, created)
  now <- liftIO getCurrentTime
  bindCreated order
    (binding order attempt Checkout.ProviderDatafast merchantRef "checkout" providerCheckoutId
      (Just ("/v1/checkouts/" <> providerCheckoutId <> "/payment")) Checkout.AttemptRequiresCustomerAction step now)
  pure APITypes.DatafastCheckoutDTO
    { APITypes.dcOrderId = orderReference order
    , APITypes.dcCheckoutId = providerCheckoutId
    , APITypes.dcWidgetUrl = datafastWidgetUrl datafast providerCheckoutId
    , APITypes.dcAmount = Internationalization.formatMinorUnitsDecimal (opCurrency order) (fromIntegral (opAmountMinor order))
    , APITypes.dcCurrency = opCurrency order
    , APITypes.dcLookupToken = Nothing
    }

-- | MKT-MERCH-DATAFAST-001. The buyer came back from the card form; the
-- server asks Datafast what happened. The order is paid only when Datafast
-- reports a successful debit for the bound form, the checkout's amount and
-- currency, and this order's attempt.
--
-- An answer that is not a success does not fail the order: Datafast lets the
-- same form be paid again until it is paid or thirty minutes pass, and a
-- repeated question can be answered with an error after a success. The order
-- stays open and expires by its own clock.
confirmDatafastPayment :: UUID -> Text -> Text -> AppM ()
confirmDatafastPayment orderId tokenHash rawResourcePath = do
  order <- loadOrderPayment orderId tokenHash
  unless (opCheckoutStatus order == "paid") $ do
    datafast <- configured Checkout.ProviderDatafast Provider.loadServiceDatafastEnv
    let merchantRef = Provider.sdfEntityId datafast
    unless (Provider.sdfEnvironment datafast == opEnvironment order) $
      throwError (unavailable "Datafast is not configured in this environment")
    (attempt, providerCheckoutId, storedPath) <- loadBinding order Checkout.ProviderDatafast merchantRef "checkout"
      >>= maybe (throwError (conflict "This order has no Datafast payment to confirm")) pure
    resourcePath <- either (throwError . badRequest) pure
      (Provider.validateDatafastOrderResourcePath (Just providerCheckoutId) rawResourcePath)
    unless (storedPath == Just resourcePath) $
      throwError (conflict "Datafast resource path does not match this store order")
    status <- Provider.checkDatafastPaymentStatus resourcePath
    let resultCode = Provider.sdfpsResultCode status
    if Provider.isDatafastPaymentSuccess (Provider.sdfEnvironment datafast) resultCode
      then do
        validation <- Provider.validateBoundDatafastSuccessfulPayment (opCheckout order)
          (Provider.sdfEnvironment datafast) merchantRef providerCheckoutId
          (amountCents order) (opCurrency order) status
        case validation of
          Left problem -> do
            let actual = Provider.sdfpsAmount status
                  >>= either (const Nothing) (Just . fromIntegral) . Provider.parseDatafastCents
            reconcile order Checkout.ProviderDatafast merchantRef "provider_binding_mismatch"
              (fromMaybe providerCheckoutId (Provider.sdfpsPaymentId status)) actual
            failOrder order attempt Checkout.ProviderDatafast "provider_binding_mismatch" "status"
            throwError (badGateway problem)
          Right () -> pure ()
        paymentId <- maybe (throwError (badGateway "Datafast payment ID is missing")) pure (Provider.sdfpsPaymentId status)
        settle order attempt Checkout.ProviderDatafast merchantRef
          ("payment", paymentId, Just resourcePath)
          ("checkout", providerCheckoutId, Just resourcePath) "status"
      else when (resultCode == "000.200.000") $
        markProcessing order attempt Checkout.ProviderDatafast "status"
