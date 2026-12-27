{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Server.ProviderExecution
  ( providerExecutionServer
  , createPaymentSession
  , verifiedBuyerAddress
  , providerReference
  , providerReferenceFor
  , providerReturnUrl
  , checkoutMoneyBreakdown
  ) where

import           Control.Exception.Safe (tryAny)
import           Control.Monad (unless, void, when)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, ask)
import           Crypto.Hash (Digest, SHA256, hash)
import qualified Data.Aeson as A
import qualified Data.ByteArray.Encoding as BAE
import qualified Data.ByteString.Lazy as BL
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import           Database.Persist.Sql (ConnectionPool, runSqlPool)
import           Network.Socket (NameInfoFlag(NI_NUMERICHOST), SockAddr, getNameInfo)
import           Servant
import           System.Entropy (getEntropy)

import           TDF.API.ProviderExecution
import           System.Environment (lookupEnv)
import qualified TDF.Commerce.DatafastClientIP as ClientIP
import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.ProviderAdapter
import           TDF.Commerce.ProviderAdapter.Http
  ( AdapterTransportError(..), executeAdapterRequest, sharedProviderManager )
import qualified TDF.Commerce.ProviderAdapter.PayPhone as PayPhone
import qualified TDF.Commerce.ProviderAdapter.PlaceToPay as PlaceToPay
import           TDF.Commerce.ProviderCapabilities
import qualified TDF.Commerce.PaymentRuntimeStore as PaymentRuntime
import qualified TDF.Commerce.ProviderEventStore as ProviderEvent
import qualified TDF.Commerce.ProviderExecutionStore as Store
import           TDF.Commerce.ProviderRuntimeConfig
import           TDF.DB (Env(..))
import qualified TDF.Server.EventTicketCheckout as EventTicketCheckout
import           TDF.Server.PaymentAvailability (loadRuntimeReadyRoutesForCheckout, payPhoneNotificationCapability)
import           TDF.Server.PaymentCapabilities (parsePaymentMethod)

type AppM = ReaderT Env Handler

providerExecutionServer :: ServerT ProviderExecutionAPI AppM
providerExecutionServer =
       createPaymentSessionRoute
  :<|> getPaymentSession
  :<|> placeToPayNotification
  :<|> payPhoneNotification
  :<|> payPhoneNotification
  :<|> listPaymentSessions

createPaymentSessionRoute
  :: Text -> Maybe Text -> Maybe Text -> Maybe Text
  -> ClientIP.DatafastClientRequest -> SockAddr -> PaymentSessionCreateDTO
  -> AppM PaymentSessionDTO
createPaymentSessionRoute checkoutId lookupToken idempotencyKey userAgent clientRequest peer request = do
  configured <- liftIO (lookupEnv "DATAFAST_TRUSTED_PROXY_IPS")
  createPaymentSession checkoutId lookupToken idempotencyKey userAgent
    (verifiedBuyerAddress configured clientRequest) peer request

createPaymentSession
  :: Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -- ^ transport-verified buyer address, when it could be established
  -> SockAddr
  -> PaymentSessionCreateDTO
  -> AppM PaymentSessionDTO
createPaymentSession rawCheckoutId rawLookupToken rawIdempotencyKey rawUserAgent
    verifiedAddress remoteAddress request = do
  Env{envPool} <- ask
  checkoutId <- either (throwError . badRequest) pure (validatedUuid "checkoutId" rawCheckoutId)
  lookupToken <- requireLookupToken rawLookupToken
  idempotencyKey <- requireIdempotencyKey rawIdempotencyKey
  userAgent <- requireUserAgent rawUserAgent
  provider <- either (throwError . badRequest) pure (parseProvider (pscProvider request))
  paymentMethod <- either (throwError . badRequest) pure
    (parsePaymentMethod (pscPaymentMethod request))
  let lookupHash = sha256Text lookupToken
  encryptionKey <- liftIO loadProviderOperationEncryptionKey
    >>= either (throwError . unavailableText) pure
  replay <- liftIO (runSqlPool
      (Store.loadAuthorizedCreateReplay checkoutId lookupHash provider paymentMethod
        idempotencyKey (pscBuyerPhone request) (pscBuyerCountryCode request) encryptionKey) envPool)
    >>= either (throwError . conflict) pure
  case replay of
    Just known | Store.porStatus known /= "prepared" -> pure (operationToDTO checkoutId known)
    -- A prepared operation has not been contacted. Starting it still needs all
    -- current checkout, account, capability and secret gates below.
    _ -> startPaymentSession checkoutId lookupHash idempotencyKey userAgent provider
      paymentMethod verifiedAddress remoteAddress request encryptionKey

startPaymentSession
  :: Text -> Text -> Text -> Text -> Checkout.PaymentProvider -> PaymentMethod
  -> Maybe Text -> SockAddr -> PaymentSessionCreateDTO -> Text
  -> AppM PaymentSessionDTO
startPaymentSession checkoutId lookupHash idempotencyKey userAgent provider paymentMethod
    verifiedAddress remoteAddress request encryptionKey = do
  Env{envPool} <- ask
  now <- liftIO getCurrentTime
  checkout <- liftIO (runSqlPool
      (Store.loadAuthorizedCheckout checkoutId lookupHash now) envPool)
    >>= either (const (throwError err404)) pure
  -- A ticket checkout reaches this shared path with only its checkout id, so the
  -- ticket handlers' sales-closed gate has to be applied here as well.
  when (Store.ceDomainType checkout == "event_ticket_order") $ do
    salesOpen <- liftIO (runSqlPool
      (EventTicketCheckout.ticketOrderSalesOpen (Store.ceDomainOrderId checkout)) envPool)
    unless salesOpen $
      throwError (conflict "Tickets are no longer on sale for this event; this order cannot be paid")
  -- A store order has its own switch and is payable once (MKT-MERCH-PAY-001).
  -- The same check runs again in the transaction that records the attempt.
  when (Store.ceDomainType checkout == "merch_order") $
    liftIO (runSqlPool (Store.merchOrderPaymentRefusal checkoutId) envPool)
      >>= maybe (pure ()) (throwError . conflict)
  -- ADR 0136: an agreement charge is split between the platform and the
  -- service provider in the same provider operation. Its recipients come from
  -- the charge, and an adapter that cannot split refuses them, so the
  -- provider's share is never collected into the platform account (ADR 0115
  -- rejects that custody). Every other domain keeps its charge whole.
  transfers <- liftIO (runSqlPool (Store.lockCheckoutSplit checkout provider) envPool)
    >>= either (throwError . conflict) pure
  flow <- maybe
    (throwError (conflict "Checkout domain does not support shared provider execution"))
    pure
    (PaymentRuntime.productFlowForDomain (Store.ceDomainType checkout))
  let routeRequest = PaymentRouteRequest
        { prEnvironment = Store.ceEnvironment checkout
        , prBuyerCountry = "ZZ"
        , prCurrency = Store.ceCurrency checkout
        , prAmountMinor = Store.ceTotalMinor checkout
        , prMethod = paymentMethod
        , prFlow = flow
        , prRequiredCapabilities = PaymentRuntime.operationCapabilities
            flow Checkout.OperationCreate
        }
  routes <- loadRuntimeReadyRoutesForCheckout (Just checkoutId) routeRequest
  unless (any ((== provider) . routeProvider) routes) $
    throwError unavailable
      { errBody = "Requested provider and payment method are not operationally available" }
  merchantRef <- liftIO (runSqlPool
      (Store.loadReadyMerchantAccount (Store.ceEnvironment checkout) provider) envPool)
    >>= either (throwError . unavailableText) pure
  runtime <- liftIO (loadRuntimeProviderAdapter (Store.ceEnvironment checkout) provider)
    >>= either (throwError . unavailableText) pure
  -- Routing already requires the method's configuration; recheck it on the
  -- runtime that builds the request so no unconfigured method reaches a provider.
  unless (paymentMethod `elem` rpaConfiguredMethods runtime) $
    throwError unavailable
      { errBody = "Requested provider and payment method are not operationally available" }
  -- Without a verified address the socket peer is sent, as before: behind an
  -- unlisted proxy that is the proxy's own address, never a client-written one.
  clientIp <- case verifiedAddress of
    Just address -> pure address
    Nothing -> liftIO (numericHost remoteAddress)
      >>= either (throwError . unavailableText) pure
  nonce <- liftIO (getEntropy 32)
  let correlationId = "provider-create:" <> checkoutId <> ":" <> idempotencyKey
      preflightPayment = CreatePayment
        { cpPaymentMethod = paymentMethod
        , cpReference = providerReferenceFor provider paymentMethod checkoutId
        , cpDescription = checkoutDescription checkout
        , cpMoney = checkoutMoneyBreakdown checkout
        , cpReturnUrl = providerReturnUrl (rpaReturnUrl runtime)
            (Checkout.checkoutReferenceId (Store.ceCheckout checkout))
        , cpNotificationUrl = rpaNotificationUrl runtime
        , cpBuyerPhone = T.strip <$> pscBuyerPhone request
        , cpBuyerCountryCode = T.strip <$> pscBuyerCountryCode request
        , cpBuyer = PaymentBuyer
            <$> (T.strip <$> pscBuyerGivenName request)
            <*> Just (maybe "" T.strip (pscBuyerSurname request))
            <*> (T.strip <$> pscBuyerEmail request)
            <*> (T.strip <$> pscBuyerDocumentType request)
            <*> (T.strip <$> pscBuyerDocument request)
        , cpIpAddress = clientIp
        , cpUserAgent = userAgent
        , cpTransfers = transfers
        }
      context = AdapterContext now nonce
      adapter = rpaAdapter runtime
  _ <- either (throwError . badRequest . adapterErrorPublicMessage) pure
    (adapterBuildCreate adapter context preflightPayment)
  let attemptCreation = Checkout.PaymentAttemptCreation
        { Checkout.pacCheckout = Store.ceCheckout checkout
        , Checkout.pacProvider = provider
        , Checkout.pacEnvironment = Store.ceEnvironment checkout
        , Checkout.pacOperation = Checkout.OperationCreate
        , Checkout.pacAmountMinor = Store.ceTotalMinor checkout
        , Checkout.pacCurrency = Store.ceCurrency checkout
        , Checkout.pacMerchantRef = merchantRef
        , Checkout.pacIdempotencyKey = idempotencyKey
        , Checkout.pacCreatedAt = now
        , Checkout.pacCorrelationId = correlationId
        }
  -- Recheck ticket eligibility under the event lock in the transaction that
  -- records the attempt: the check above can be overtaken by a closure.
  let ticketSalesGuard
        | Store.ceDomainType checkout == "event_ticket_order" = do
            closed <- EventTicketCheckout.ticketSalesClosedRefusal
              <$> EventTicketCheckout.lockTicketOrderSalesOpen (Store.ceDomainOrderId checkout)
            -- A hosted session is another rail: not while a PayPal capture
            -- for this checkout is unverified.
            maybe (EventTicketCheckout.ticketUnverifiedCaptureRefusal
              (Checkout.pacCheckout attemptCreation)) (pure . Just) closed
        | otherwise = pure Nothing
      -- The agreement charge or artist tip must still be payable, to the same
      -- recipients, when the attempt is recorded: it can be replaced, cancelled or expired
      -- in the meantime. Once the attempt exists, cancellation and expiry wait.
      splitGuard
        | Store.ceDomainType checkout `elem` ["marketplace_agreement", "artist_tip"] = do
            current <- Store.lockCheckoutSplit checkout provider
            pure $ case current of
              Left problem -> Just problem
              Right recipients
                | recipients == transfers -> Nothing
                | otherwise -> Just "This charge changed; start the payment again"
        | otherwise = pure Nothing
      merchGuard
        | Store.ceDomainType checkout == "merch_order" = Store.merchOrderPaymentRefusal checkoutId
        | otherwise = pure Nothing
      attemptGuard = ticketSalesGuard >>= maybe splitGuard (pure . Just) >>= maybe merchGuard (pure . Just)
  attempt <- liftIO (runSqlPool
      (PaymentRuntime.beginPaymentAttemptForMethodGuarded attemptGuard paymentMethod attemptCreation)
      envPool)
    >>= either (throwError . conflict) pure
  previousReference <- liftIO (runSqlPool (Store.loadAttemptProviderReference attempt) envPool)
    >>= either (throwError . conflict) pure
  let merchantReference = fromMaybe
        (providerReferenceFor provider paymentMethod (Checkout.paymentAttemptReferenceId attempt))
        previousReference
      payment = preflightPayment { cpReference = merchantReference }
      expected = ExpectedPayment merchantReference
        (Store.ceTotalMinor checkout) (Store.ceCurrency checkout)
      locator = PaymentLocator "pending" expected
      fingerprint = Store.providerCreateRequestFingerprint (Store.ceCheckout checkout)
        provider paymentMethod merchantReference (Store.ceTotalMinor checkout)
        (Store.ceCurrency checkout) (cpBuyerPhone payment) (cpBuyerCountryCode payment)
  adapterRequest <- either (throwError . badRequest . adapterErrorPublicMessage) pure
    (adapterBuildCreate adapter context payment)
  operation <- liftIO (runSqlPool
      (Store.prepareProviderOperation Store.ProviderOperationPreparation
        { Store.popAttempt = attempt
        , Store.popProvider = provider
        , Store.popEnvironment = Store.ceEnvironment checkout
        , Store.popMerchantRef = merchantRef
        , Store.popProviderReference = merchantReference
        , Store.popOperation = AdapterCreate
        , Store.popIdempotencyKey = idempotencyKey
        , Store.popRequestSha256 = fingerprint
        , Store.popOccurredAt = now
        }) envPool)
    >>= either (throwError . conflict) pure
  claim <- liftIO (runSqlPool
      (Store.claimProviderOperation (Store.porReference operation) now encryptionKey) envPool)
    >>= either (throwError . conflict) pure
  case claim of
    Store.ProviderOperationKnown known ->
      pure (operationToDTO checkoutId known)
    Store.ProviderOperationBusy ->
      pure (operationToDTO checkoutId (operation
        { Store.porStatus = "in_flight"
        , Store.porOutcomeCertainty = ProviderAmbiguous
        }))
    Store.ProviderOperationClaimed operationRef -> do
      transport <- liftIO (executeAdapterRequest sharedProviderManager adapterRequest)
      case transport of
        Left AdapterTransportError{adapterTransportPublicMessage} -> do
          markAmbiguous envPool operationRef checkout attempt provider
            "provider_transport_ambiguous" correlationId
          throwError unavailable { errBody = textBody adapterTransportPublicMessage }
        Right providerValue ->
          case adapterParseResponse adapter AdapterCreate locator providerValue of
            Left _ -> do
              markAmbiguous envPool operationRef checkout attempt provider
                "provider_response_ambiguous" correlationId
              throwError unavailable
                { errBody = "Payment provider response requires reconciliation" }
            Right result -> do
              completed <- liftIO (runSqlPool
                  (Store.recordCreateResult operationRef checkout attempt provider
                    merchantRef merchantReference encryptionKey result correlationId now)
                  envPool)
              case completed of
                Left _ -> do
                  markAmbiguous envPool operationRef checkout attempt provider
                    "provider_persistence_ambiguous" correlationId
                  throwError unavailable
                    { errBody = "Payment provider result requires reconciliation" }
                Right stored -> pure (operationToDTO checkoutId stored)

getPaymentSession
  :: Text
  -> Text
  -> Maybe Text
  -> AppM PaymentSessionDTO
getPaymentSession rawCheckoutId rawAttemptId rawLookupToken = do
  Env{envPool} <- ask
  checkoutId <- either (throwError . badRequest) pure (validatedUuid "checkoutId" rawCheckoutId)
  attemptId <- either (throwError . badRequest) pure (validatedUuid "attemptId" rawAttemptId)
  lookupToken <- requireLookupToken rawLookupToken
  let lookupHash = sha256Text lookupToken
  authorized <- liftIO $ runSqlPool
    (Store.authorizeCreateOperation checkoutId attemptId lookupHash) envPool
  _ <- either (const (throwError err404)) pure authorized
  encryptionKey <- liftIO loadProviderOperationEncryptionKey
    >>= either (throwError . unavailableText) pure
  loaded <- liftIO $ runSqlPool
    (Store.loadAuthorizedCreateOperation checkoutId attemptId
      lookupHash encryptionKey) envPool
  operation <- either (const (throwError err404)) pure loaded
  -- Watching an unresolved Placetopay attempt brings its next scheduled
  -- check forward (bounded; see expediteWatchedPlaceToPayQuery). It is only a
  -- scheduling hint: a failure here must not hide the stored status.
  when (Store.porProvider operation == Checkout.ProviderPlaceToPay) $
    void $ liftIO $ tryAny $ runSqlPool
      (Store.expediteWatchedPlaceToPayQuery (Store.porReference operation)) envPool
  -- The return page shows reference, amount, currency and last change
  -- (Placetopay certification 7.3); only this authorized read carries them.
  liftIO (sessionWithReceipt envPool checkoutId operation)

-- The stored session with its receipt fields and, for an approved payment,
-- the provider's authorization code. The code is optional display evidence:
-- failing to read it must not hide the stored status.
sessionWithReceipt
  :: ConnectionPool -> Text -> Store.ProviderOperationRecord -> IO PaymentSessionDTO
sessionWithReceipt envPool checkoutId operation = do
  receipt <- runSqlPool
    (Store.loadOperationReceipt (Store.porReference operation)) envPool
  authorization <- either (const Nothing) id <$> tryAny (runSqlPool
    (Store.loadProviderAuthorizationCode (Store.porAttempt operation)) envPool)
  let session = (operationToDTO checkoutId operation) { pssAuthorization = authorization }
  pure $ case receipt of
    Just (reference, amountMinor, currency, updatedAt) -> session
      { pssReference = Just reference
      , pssAmountMinor = Just amountMinor
      , pssCurrency = Just currency
      , pssUpdatedAt = Just updatedAt
      }
    Nothing -> session

-- | The buyer's payment history of one checkout (Placetopay certification:
-- approved, pending and rejected transactions with reference, date, status,
-- amount and authorization). Each entry is the same stored state the single
-- session read returns, without the provider page address. It only reads.
listPaymentSessions :: Text -> Maybe Text -> AppM [PaymentSessionDTO]
listPaymentSessions rawCheckoutId rawLookupToken = do
  Env{envPool} <- ask
  checkoutId <- either (throwError . badRequest) pure (validatedUuid "checkoutId" rawCheckoutId)
  lookupToken <- requireLookupToken rawLookupToken
  let lookupHash = sha256Text lookupToken
  listed <- liftIO $ runSqlPool (Store.listCheckoutCreateAttempts checkoutId lookupHash) envPool
  attempts <- maybe (throwError err404) pure listed
  encryptionKey <- liftIO loadProviderOperationEncryptionKey
    >>= either (throwError . unavailableText) pure
  sessions <- liftIO $ mapM (\attemptId -> do
    loaded <- runSqlPool
      (Store.loadAuthorizedCreateOperation checkoutId attemptId lookupHash encryptionKey) envPool
    either (const (pure Nothing))
      (fmap (\session -> Just session { pssRedirectUrl = Nothing })
        . sessionWithReceipt envPool checkoutId) loaded) attempts
  pure [session | Just session <- sessions]

placeToPayNotification :: BL.ByteString -> AppM NoContent
placeToPayNotification rawBody = do
  Env{envPool} <- ask
  (environment, merchantRef, runtime, encryptionKey) <-
    loadNotificationContext Checkout.ProviderPlaceToPay
      "checkout.placetopay.webhooks"
  value <- either (throwError . badRequest) pure
    (decodeProviderNotification rawBody)
  assessment <- either
    (throwError . unauthorizedNotification . adapterErrorPublicMessage)
    pure
    (adapterAssessNotification (rpaAdapter runtime) value)
  unless (notificationAuthenticated assessment
      && notificationRequiresQuery assessment) $
    throwError (unauthorizedNotification "PlaceToPay notification is not authoritative")
  eventId <- either (throwError . badRequest) pure
    (ProviderEvent.placeToPayNotificationEventId (BL.toStrict rawBody))
  now <- liftIO getCurrentTime
  stored <- liftIO $ runSqlPool
      (ProviderEvent.storeVerifiedProviderEvent ProviderEvent.ProviderEventCreation
        { ProviderEvent.pecProvider = Checkout.ProviderPlaceToPay
        , ProviderEvent.pecEnvironment = environment
        , ProviderEvent.pecMerchantRef = merchantRef
        , ProviderEvent.pecProviderEventId = eventId
        , ProviderEvent.pecEventType = "SESSION_STATUS"
        , ProviderEvent.pecProviderCreatedAt = Nothing
        , ProviderEvent.pecProviderResource =
            Just (notificationExternalId assessment)
        , ProviderEvent.pecRawPayload = BL.toStrict rawBody
        , ProviderEvent.pecEncryptionKey = encryptionKey
        , ProviderEvent.pecReceivedAt = now
        }) envPool
  _ <- either (throwError . conflict) pure stored
  pure NoContent

payPhoneNotification :: BL.ByteString -> AppM PayPhoneNotificationAck
payPhoneNotification rawBody = do
  Env{envPool} <- ask
  (environment, merchantRef, runtime, encryptionKey) <-
    loadNotificationContext Checkout.ProviderPayPhone
      payPhoneNotificationCapability
  value <- either (throwError . badRequest) pure
    (decodeProviderNotification rawBody)
  assessment <- either
    (throwError . badRequest . adapterErrorPublicMessage)
    pure
    (adapterAssessNotification (rpaAdapter runtime) value)
  unless (not (notificationAuthenticated assessment)
      && notificationRequiresQuery assessment) $
    throwError (badRequest "PayPhone notification trust classification is invalid")
  bound <- liftIO (runSqlPool
      (Store.loadNotificationPayment
        Checkout.ProviderPayPhone environment merchantRef
        (notificationExternalId assessment)
        (notificationMerchantReference assessment)) envPool)
  _ <- either (const (throwError err404)) pure bound
  now <- liftIO getCurrentTime
  stored <- liftIO $ runSqlPool
    (ProviderEvent.storeUntrustedProviderEvent ProviderEvent.ProviderEventCreation
      { ProviderEvent.pecProvider = Checkout.ProviderPayPhone
      , ProviderEvent.pecEnvironment = environment
      , ProviderEvent.pecMerchantRef = merchantRef
      , ProviderEvent.pecProviderEventId =
          case notificationMerchantReference assessment of
            Just ref | PayPhone.payPhoneButtonReferencePrefix `T.isPrefixOf` ref ->
              "payphone-button-" <> sha256Text (ref <> ":" <> notificationExternalId assessment)
            _ -> "payphone-" <> notificationExternalId assessment
      , ProviderEvent.pecEventType = "PAYMENT_NOTIFICATION"
      , ProviderEvent.pecProviderCreatedAt = Nothing
      , ProviderEvent.pecProviderResource =
          Just (notificationExternalId assessment)
      , ProviderEvent.pecRawPayload = BL.toStrict rawBody
      , ProviderEvent.pecEncryptionKey = encryptionKey
      , ProviderEvent.pecReceivedAt = now
      }) envPool
  _ <- either (throwError . conflict) pure stored
  pure PayPhoneNotificationAck
    { ppnAccepted = True
    , ppnErrorCode = "000"
    }

loadNotificationContext
  :: Checkout.PaymentProvider
  -> Text
  -> AppM
      ( Checkout.CheckoutEnvironment
      , Text
      , RuntimeProviderAdapter
      , Text
      )
loadNotificationContext provider featureFlag = do
  Env{envPool} <- ask
  environment <- liftIO loadConfiguredCheckoutEnvironment
    >>= either (throwError . unavailableText) pure
  enabled <- liftIO $ runSqlPool
    (Checkout.capabilityEnabledForEnvironment environment featureFlag) envPool
  unless enabled $
    throwError unavailable { errBody = "Provider notification processing is disabled" }
  merchantRef <- liftIO (runSqlPool
      (Store.loadReadyMerchantAccount environment provider) envPool)
    >>= either (throwError . unavailableText) pure
  runtime <- liftIO (loadRuntimeProviderAdapter environment provider)
    >>= either (throwError . unavailableText) pure
  encryptionKey <- liftIO loadProviderOperationEncryptionKey
    >>= either (throwError . unavailableText) pure
  pure (environment, merchantRef, runtime, encryptionKey)

decodeProviderNotification :: BL.ByteString -> Either Text A.Value
decodeProviderNotification rawBody
  | BL.null rawBody = Left "Provider notification body is required"
  | BL.length rawBody > 1024 * 1024 = Left "Provider notification body is too large"
  | otherwise = either (const (Left "Provider notification body is invalid")) Right
      (A.eitherDecode rawBody)

unauthorizedNotification :: Text -> ServerError
unauthorizedNotification message = err401 { errBody = textBody message }

markAmbiguous
  :: ConnectionPool
  -> Store.ProviderOperationReference
  -> Store.CheckoutExecution
  -> Checkout.PaymentAttemptReference
  -> Checkout.PaymentProvider
  -> Text
  -> Text
  -> AppM ()
markAmbiguous envPool operationRef checkout attempt provider errorCode correlationId = do
  observedAt <- liftIO getCurrentTime
  liftIO $ runSqlPool
    (Store.recordAmbiguousOperation operationRef checkout attempt provider
      errorCode correlationId observedAt) envPool

operationToDTO :: Text -> Store.ProviderOperationRecord -> PaymentSessionDTO
operationToDTO checkoutId operation = PaymentSessionDTO
  { pssCheckoutId = checkoutId
  , pssAttemptId = Checkout.paymentAttemptReferenceId (Store.porAttempt operation)
  , pssOperationId = Store.providerOperationReferenceId (Store.porReference operation)
  , pssProvider = Checkout.paymentProviderText (Store.porProvider operation)
  , pssState = Store.porStatus operation
  , pssExternalId = Store.porProviderResourceId operation
  , pssRedirectUrl = Store.porRedirectUrl operation
  , pssOutcomeCertainty = outcomeCertaintyText (Store.porOutcomeCertainty operation)
  , pssCanRetryOrFallback = hostedSessionCanRetry (Store.porStatus operation) (Store.porOutcomeCertainty operation)
  , pssReference = Nothing
  , pssAmountMinor = Nothing
  , pssCurrency = Nothing
  , pssUpdatedAt = Nothing
  , pssAuthorization = Nothing
  }

checkoutMoneyBreakdown :: Store.CheckoutExecution -> MoneyBreakdown
checkoutMoneyBreakdown checkout = MoneyBreakdown
  { mbCurrency = Store.ceCurrency checkout
  , mbTotalMinor = Store.ceTotalMinor checkout
  , mbWithoutTaxMinor = if Store.ceTaxMinor checkout == 0 then netSubtotal else 0
  , mbTaxableBaseMinor = if Store.ceTaxMinor checkout == 0 then 0 else netSubtotal
  , mbTaxMinor = Store.ceTaxMinor checkout
  , mbServiceMinor = Store.ceFeeMinor checkout
  , mbTipMinor = 0
  }
  where
    netSubtotal = Store.ceSubtotalMinor checkout - Store.ceDiscountMinor checkout

providerReference :: Checkout.PaymentProvider -> Text -> Text
providerReference provider attemptId = case provider of
  Checkout.ProviderPlaceToPay -> PlaceToPay.placeToPayReference scopedReference
  Checkout.ProviderPayPhone -> "TDF-" <> T.take 28 (sha256Text scopedReference)
  _ -> "TDF-" <> T.take 28 (sha256Text scopedReference)
  where
    scopedReference = Checkout.paymentProviderText provider <> ":" <> attemptId

-- | The merchant reference for a new attempt. PayPhone Button charges carry
-- the adapter's button prefix so their reconciliation uses the Button
-- confirmation; every other reference is 'providerReference'. Same length.
providerReferenceFor :: Checkout.PaymentProvider -> PaymentMethod -> Text -> Text
providerReferenceFor provider paymentMethod attemptId = case (provider, paymentMethod) of
  (Checkout.ProviderPayPhone, MethodCard) ->
    PayPhone.payPhoneButtonReferencePrefix <> T.take 27 (sha256Text scopedReference)
  _ -> providerReference provider attemptId
  where
    scopedReference = Checkout.paymentProviderText provider <> ":" <> attemptId

-- | What the buyer sees on the provider's page as the purchase description.
-- Spanish, since the hosted pages and certification are for Ecuador.
checkoutDescription :: Store.CheckoutExecution -> Text
checkoutDescription checkout = T.take 120 ("TDF Records - " <> purpose)
  where
    purpose = case Store.ceDomainType checkout of
      "event_ticket_order" -> "Entradas para evento"
      "service_booking" -> "Reserva de servicio"
      "course_registration" -> "Inscripción a curso"
      "merch_order" -> "Compra en la tienda"
      "music_download" -> "Descarga de música"
      "artist_tip" -> "Apoyo a artista"
      "domo" -> "Reserva del Domo"
      "domo_event_quote" -> "Cotización de evento en el Domo"
      "marketplace_sale" -> "Compra en el marketplace"
      "marketplace_rental" -> "Alquiler en el marketplace"
      "invoice" -> "Pago de factura"
      _ -> "Pago"

parseProvider :: Text -> Either Text Checkout.PaymentProvider
parseProvider rawProvider = case T.toLower (T.strip rawProvider) of
  "placetopay" -> Right Checkout.ProviderPlaceToPay
  "payphone" -> Right Checkout.ProviderPayPhone
  _ -> Left "Shared payment sessions support placetopay or payphone"

validatedUuid :: Text -> Text -> Either Text Text
validatedUuid field rawValue = maybe
  (Left (field <> " must be a UUID"))
  (Right . UUID.toText)
  (UUID.fromText (T.strip rawValue))

requireLookupToken :: Maybe Text -> AppM Text
requireLookupToken rawToken = case T.strip <$> rawToken of
  Just token
    | T.length token >= 16
    , T.length token <= 512
    , T.all (\character -> character >= '!' && character <= '~') token -> pure token
  _ -> throwError err404

requireIdempotencyKey :: Maybe Text -> AppM Text
requireIdempotencyKey rawKey = case T.strip <$> rawKey of
  Just key
    | T.length key >= 16
    , T.length key <= 128
    , T.all (\character -> character >= '!' && character <= '~') key -> pure key
  _ -> throwError (badRequest "Idempotency-Key must contain 16 to 128 visible ASCII characters")

requireUserAgent :: Maybe Text -> AppM Text
requireUserAgent rawUserAgent = case T.strip <$> rawUserAgent of
  Just userAgent
    | not (T.null userAgent)
    , T.length userAgent <= 512
    , T.all (\character -> character >= ' ' && character < '\DEL') userAgent -> pure userAgent
  _ -> throwError (badRequest "A valid User-Agent header is required")

-- | The transport-verified buyer address under the Datafast rule
-- (PAY-DATAFAST-001): the dedicated header, only from a proxy listed in
-- @DATAFAST_TRUSTED_PROXY_IPS@, or a public peer itself. 'Nothing' when it
-- cannot be established (unlisted proxy, invalid setting, reserved address).
verifiedBuyerAddress :: Maybe String -> ClientIP.DatafastClientRequest -> Maybe Text
verifiedBuyerAddress configured clientRequest =
  either (const Nothing) (Just . ClientIP.datafastClientIPText) $
    ClientIP.parseTrustedDatafastProxies configured
      >>= \policy -> ClientIP.resolveDatafastClientIP policy clientRequest

numericHost :: SockAddr -> IO (Either Text Text)
numericHost address = do
  result <- tryAny (getNameInfo [NI_NUMERICHOST] True False address)
  pure $ case result of
    Right (Just host, _) | not (null host) -> Right (T.pack host)
    _ -> Left "Unable to determine the payment client network address"

sha256Text :: Text -> Text
sha256Text value = TE.decodeUtf8
  (BAE.convertToBase BAE.Base16 (hash (TE.encodeUtf8 value) :: Digest SHA256))

outcomeCertaintyText :: ProviderOutcomeCertainty -> Text
outcomeCertaintyText certainty = case certainty of
  ProviderNotContacted -> "not_contacted"
  ProviderRejectedBeforeCreation -> "rejected_before_creation"
  ProviderConfirmedNoCharge -> "confirmed_no_charge"
  ProviderAmbiguous -> "ambiguous"
  ProviderSucceeded -> "succeeded"

badRequest :: Text -> ServerError
badRequest message = err400 { errBody = textBody message }

conflict :: Text -> ServerError
conflict message = err409 { errBody = textBody message }

unavailable :: ServerError
unavailable = err503

unavailableText :: Text -> ServerError
unavailableText message = unavailable { errBody = textBody message }

textBody :: Text -> BL.ByteString
textBody = BL.fromStrict . TE.encodeUtf8

-- Bind the return UI to a public checkout identifier, never its lookup token.
-- Place the server-owned selector first; existing configuration query/fragment
-- values are preserved and cannot override this selection in URLSearchParams.
providerReturnUrl :: Text -> Text -> Text
providerReturnUrl configured checkoutId =
  let (withoutFragment, fragment) = T.breakOn "#" configured
      (path, query) = T.breakOn "?" withoutFragment
      preserved = if T.null query then "" else "&" <> T.drop 1 query
  in path <> "?tdf_checkout=" <> checkoutId <> preserved <> fragment
