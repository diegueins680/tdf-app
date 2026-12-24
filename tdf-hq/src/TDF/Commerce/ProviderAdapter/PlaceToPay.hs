{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | PlaceToPay WebCheckout adapter built from the official session and
-- notification contracts. It performs no network I/O; the shared executor is
-- responsible for timeouts, TLS, inbox persistence, and redacted logging.
module TDF.Commerce.ProviderAdapter.PlaceToPay
  ( PlaceToPayConfig(..)
  , placeToPayAdapter
  , placeToPayReference
  , placeToPayBuyer
  , verifyPlaceToPayNotification
  , placeToPayApprovedAuthorization
  ) where

import           Control.Monad (unless, when)
import           Crypto.Hash (Digest, SHA256, hash)
import           Data.Aeson ((.:), (.:?), (.=), Value)
import qualified Data.Aeson as A
import           Data.Aeson.Types (Pair, Parser, parseEither, parseMaybe)
import           Data.ByteArray (constEq, convert)
import qualified Data.ByteArray.Encoding as BAE
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import           Data.Int (Int64)
import           Data.List (nub)
import           Data.Maybe (catMaybes, fromMaybe)
import           Data.Scientific (Scientific)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Char (isAlphaNum, isDigit, isLetter)
import           Data.Time (FormatTime, addUTCTime, defaultTimeLocale, formatTime)

import           TDF.Commerce.CheckoutStore
  ( CheckoutEnvironment(..), PaymentProvider(..) )
import           TDF.Commerce.ProviderAdapter
import           TDF.Commerce.ProviderCapabilities
  ( PaymentMethod, ProviderOutcomeCertainty(..) )
import           TDF.Invoice.BuyerIdentity (validCedula, validRuc)

data PlaceToPayConfig = PlaceToPayConfig
  { ptpEnvironment :: CheckoutEnvironment
  , ptpLogin       :: Text
  , ptpSecretKey   :: Text
  , ptpPaymentMethods :: [(PaymentMethod, Maybe Text)]
    -- ^ The methods this site offers. 'Nothing' sends no @paymentMethod@,
    -- so the buyer picks among the methods Placetopay enabled for the site
    -- (card, bank transfer, DeUna) on Placetopay's own page. A 'Just'
    -- restricts the session to those provider codes.
  }

placeToPayAdapter :: PlaceToPayConfig -> Either AdapterError ProviderAdapter
placeToPayAdapter config = do
  unless (validVisibleCredential (ptpLogin config))
    (Left (AdapterError "PlaceToPay login is missing or invalid."))
  unless (validVisibleCredential (ptpSecretKey config))
    (Left (AdapterError "PlaceToPay secret key is missing or invalid."))
  unless (all (maybe True validPaymentMethodRestriction . snd) (ptpPaymentMethods config))
    (Left (AdapterError "PlaceToPay payment-method configuration is invalid."))
  unless (length (map fst (ptpPaymentMethods config))
      == length (nub (map fst (ptpPaymentMethods config))))
    (Left (AdapterError "PlaceToPay payment-method configuration is ambiguous."))
  pure ProviderAdapter
    { adapterProvider = ProviderPlaceToPay
    , adapterBuildCreate = buildCreate config
    , adapterBuildQuery = \context locator _ -> do
        request <- buildQuery config context locator
        pure (Just (ProviderStatusQuery request (parseResponse config AdapterQuery locator)))
    , adapterBuildCancel = buildCancel config
    , adapterBuildCapture = \_ _ -> unsupportedOperation
    , adapterBuildVoid = \_ _ -> unsupportedOperation
    , adapterBuildRefund = \_ _ -> unsupportedOperation
    , adapterBuildSameDayReverse = buildReverse config
    , adapterBuildSettledStatusQuery = buildSettledStatusQuery config
    , adapterParseResponse = parseResponse config
    , adapterAssessNotification = verifyPlaceToPayNotification config
    }

placeToPayReference :: Text -> Text
placeToPayReference internalReference =
  "TDF-" <> T.take 28 (sha256Hex internalReference)

buildCreate
  :: PlaceToPayConfig
  -> AdapterContext
  -> CreatePayment
  -> Either AdapterError AdapterRequest
buildCreate config context payment = do
  validateContext context
  refuseSplitTransfers payment
  validateCreate payment
  validateUsdMoney (cpMoney payment)
  buyer <- placeToPayBuyer payment
  restriction <- maybe
    (Left (AdapterError "PlaceToPay is not configured for this payment method."))
    Right
    (lookup (cpPaymentMethod payment) (ptpPaymentMethods config))
  pure AdapterRequest
    { arProvider = ProviderPlaceToPay
    , arOperation = AdapterCreate
    , arMethod = AdapterPost
    , arUrl = placeToPayBaseUrl config <> "/api/session"
    , arHeaders = jsonHeaders
    , arBody = Just (A.object (restrictionField restriction <> ("buyer" .= buyer : fields)))
    , arRetryPolicy = QueryBeforeRetry
    }
  where
    restrictionField = maybe [] (\codes -> ["paymentMethod" .= codes])
    fields =
      [ "auth" .= authentication config context
      , "payment" .= paymentObject payment
      , "expiration" .= iso8601 (addUTCTime (20 * 60) (acNow context))
      , "returnUrl" .= cpReturnUrl payment
      , "ipAddress" .= cpIpAddress payment
      , "userAgent" .= cpUserAgent payment
      , "locale" .= ("es_EC" :: Text)
      ]
    -- No notificationUrl: WebCheckout has no such field for a one-time
    -- session. Placetopay registers the notification URL per site.

buildQuery
  :: PlaceToPayConfig
  -> AdapterContext
  -> PaymentLocator
  -> Either AdapterError AdapterRequest
buildQuery config context locator = do
  validateContext context
  validateRequestId (plExternalId locator)
  pure (authenticatedRequest config context AdapterQuery
    ("/api/session/" <> plExternalId locator) SafeReadRetry)

buildCancel
  :: PlaceToPayConfig
  -> AdapterContext
  -> PaymentLocator
  -> Either AdapterError AdapterRequest
buildCancel config context locator = do
  validateContext context
  validateRequestId (plExternalId locator)
  pure (authenticatedRequest config context AdapterCancel
    ("/api/session/" <> plExternalId locator <> "/cancel") QueryBeforeRetry)

-- | Post-capture read of a session TDF already verified as paid. It tells
-- whether its one approved transaction is still unreversed, and names that
-- transaction: 'adapterResultExternalId' is the transaction's
-- @internalReference@, the only identifier a reverse accepts. The session
-- status stays APPROVED after a reversal, so only the transaction's
-- @refunded@ flag is read as reversal evidence.
buildSettledStatusQuery
  :: PlaceToPayConfig
  -> AdapterContext
  -> PaymentLocator
  -> Either AdapterError ProviderStatusQuery
buildSettledStatusQuery config context locator = do
  request <- buildQuery config context locator
  pure (ProviderStatusQuery request (parseProviderValue (parseSettled locator)))

-- | Reverse of one approved transaction (POST /api/reverse with the
-- transaction's @internalReference@, as in Placetopay's redirection client).
-- Only the whole charge can be reversed. The locator's external ID is the
-- transaction reference that 'buildSettledStatusQuery' reported, never the
-- session request ID.
buildReverse
  :: PlaceToPayConfig
  -> AdapterContext
  -> PaymentMutation
  -> Either AdapterError AdapterRequest
buildReverse config context mutation = do
  validateContext context
  let locator = pmLocator mutation
  validateRequestId (plExternalId locator)
  unless (pmAmountMinor mutation == epAmountMinor (plExpected locator))
    (Left (AdapterError "PlaceToPay supports only a full reversal."))
  internalReference <- case reads (T.unpack (plExternalId locator)) :: [(Int64, String)] of
    [(value, "")] | value > 0 -> Right value
    _ -> Left (AdapterError "PlaceToPay transaction reference is invalid.")
  pure AdapterRequest
    { arProvider = ProviderPlaceToPay
    , arOperation = AdapterSameDayReverse
    , arMethod = AdapterPost
    , arUrl = placeToPayBaseUrl config <> "/api/reverse"
    , arHeaders = jsonHeaders
    , arBody = Just (A.object
        [ "auth" .= authentication config context
        , "internalReference" .= internalReference
        ])
    , arRetryPolicy = QueryBeforeRetry
    }

authenticatedRequest
  :: PlaceToPayConfig
  -> AdapterContext
  -> AdapterOperation
  -> Text
  -> AdapterRetryPolicy
  -> AdapterRequest
authenticatedRequest config context operation path retryPolicy = AdapterRequest
  { arProvider = ProviderPlaceToPay
  , arOperation = operation
  , arMethod = AdapterPost
  , arUrl = placeToPayBaseUrl config <> path
  , arHeaders = jsonHeaders
  , arBody = Just (A.object ["auth" .= authentication config context])
  , arRetryPolicy = retryPolicy
  }

authentication :: PlaceToPayConfig -> AdapterContext -> Value
authentication config context = A.object
  [ "login" .= ptpLogin config
  , "tranKey" .= tranKey config context
  , "nonce" .= TE.decodeUtf8 (B64.encode (acRawNonce context))
  , "seed" .= iso8601 (acNow context)
  ]

tranKey :: PlaceToPayConfig -> AdapterContext -> Text
tranKey config context = TE.decodeUtf8 (B64.encode digestBytes)
  where
    seed = TE.encodeUtf8 (iso8601 (acNow context))
    secret = TE.encodeUtf8 (ptpSecretKey config)
    digestBytes = convert
      (hash (acRawNonce context <> seed <> secret) :: Digest SHA256)

paymentObject :: CreatePayment -> Value
paymentObject payment = A.object
  [ "reference" .= cpReference payment
  , "description" .= cpDescription payment
  , "amount" .= A.object amountFields
  , "allowPartial" .= False
  , "subscribe" .= False
  ]
  where
    money = cpMoney payment
    amountFields =
      [ "currency" .= normalizedCurrency (mbCurrency money)
      , "total" .= minorToDecimal (mbTotalMinor money)
      ] <> taxFields money

taxFields :: MoneyBreakdown -> [Pair]
taxFields money
  | mbTaxMinor money == 0 = []
  | otherwise =
      [ "taxes" .=
          [ A.object
              [ "kind" .= ("valueAddedTax" :: Text)
              , "amount" .= minorToDecimal (mbTaxMinor money)
              , "base" .= minorToDecimal (mbTaxableBaseMinor money)
              ]
          ]
      ]

parseResponse
  :: PlaceToPayConfig
  -> AdapterOperation
  -> PaymentLocator
  -> Value
  -> Either AdapterError AdapterResult
parseResponse config operation locator value = case operation of
  AdapterCreate -> parseProviderValue (parseCreate config) value
  AdapterQuery -> parseProviderValue (parseQuery locator) value
  AdapterCancel -> parseProviderValue (parseCancel locator) value
  AdapterSameDayReverse -> parseProviderValue (parseReverse locator) value
  _ -> unsupportedOperation

parseCreate :: PlaceToPayConfig -> Value -> Parser AdapterResult
parseCreate config = A.withObject "PlaceToPay create response" $ \object -> do
  status <- parseStatus object
  unless (status == "OK") (fail "PlaceToPay did not create the session")
  requestId <- object .: "requestId" :: Parser Int64
  when (requestId <= 0) (fail "PlaceToPay returned an invalid request ID")
  processUrl <- object .: "processUrl"
  unless (validProcessUrl config processUrl)
    (fail "PlaceToPay returned a process URL outside the configured host")
  pure AdapterResult
    { adapterResultState = AdapterRequiresCustomerAction
    , adapterResultExternalId = T.pack (show requestId)
    , adapterResultRedirectUrl = Just processUrl
    , adapterResultAmountMinor = Nothing
    , adapterResultCurrency = Nothing
    , adapterResultCertainty = ProviderAmbiguous
    }

parseQuery :: PaymentLocator -> Value -> Parser AdapterResult
parseQuery locator = A.withObject "PlaceToPay query response" $ \object -> do
  requestId <- object .: "requestId" :: Parser Int64
  let requestIdText = T.pack (show requestId)
  unless (requestIdText == plExternalId locator)
    (fail "PlaceToPay request ID does not match the stored session")
  status <- parseStatus object
  request <- object .: "request"
  (reference, amountMinor, currency) <- parseRequestPayment request
  validateBindingParser (plExpected locator) reference amountMinor currency
  payments <- fromMaybe [] <$> object .:? "payment"
  transactionStatuses <- mapM (validateTransaction (plExpected locator)) payments
  let approvedCount = length (filter (== "APPROVED") transactionStatuses)
      fullyRejected = all (== "REJECTED") transactionStatuses
      (resultState, certainty) = placeToPayStatus status approvedCount fullyRejected
  when (status == "APPROVED" && (approvedCount /= 1
      || any (\value -> value /= "APPROVED" && value /= "REJECTED") transactionStatuses))
    (fail "PlaceToPay approval does not identify exactly one complete payment")
  pure AdapterResult
    { adapterResultState = resultState
    , adapterResultExternalId = requestIdText
    , adapterResultRedirectUrl = Nothing
    , adapterResultAmountMinor = Just amountMinor
    , adapterResultCurrency = Just currency
    , adapterResultCertainty = certainty
    }

parseCancel :: PaymentLocator -> Value -> Parser AdapterResult
parseCancel locator = A.withObject "PlaceToPay cancel response" $ \object -> do
  status <- parseStatus object
  unless (status == "OK") (fail "PlaceToPay did not confirm session cancellation")
  session <- object .: "session"
  result <- parseQuery locator session
  unless (adapterResultCertainty result == ProviderConfirmedNoCharge)
    (fail "PlaceToPay cancellation has no bound no-charge evidence")
  pure result { adapterResultState = AdapterCancelled }

-- | The stored session must still be the approved one, bound to the stored
-- reference, amount and currency, with exactly one approved transaction.
-- That transaction's explicit @refunded@ flag decides between paid and
-- reversed; an absent flag is not evidence of either.
parseSettled :: PaymentLocator -> Value -> Parser AdapterResult
parseSettled locator = A.withObject "PlaceToPay settled session" $ \object -> do
  requestId <- object .: "requestId" :: Parser Int64
  unless (T.pack (show requestId) == plExternalId locator)
    (fail "PlaceToPay request ID does not match the stored session")
  status <- parseStatus object
  unless (status == "APPROVED") (fail "PlaceToPay session is not an approved payment")
  request <- object .: "request"
  (reference, amountMinor, currency) <- parseRequestPayment request
  validateBindingParser (plExpected locator) reference amountMinor currency
  payments <- fromMaybe [] <$> object .:? "payment"
  approved <- catMaybes <$> mapM (settledTransaction (plExpected locator)) payments
  case approved of
    [(internalReference, refunded)] -> pure AdapterResult
      { adapterResultState = if refunded then AdapterReversed else AdapterSucceeded
      , adapterResultExternalId = T.pack (show internalReference)
      , adapterResultRedirectUrl = Nothing
      , adapterResultAmountMinor = Just amountMinor
      , adapterResultCurrency = Just currency
      , adapterResultCertainty = ProviderSucceeded
      }
    _ -> fail "PlaceToPay session does not identify exactly one approved payment"

settledTransaction :: ExpectedPayment -> Value -> Parser (Maybe (Int64, Bool))
settledTransaction expected = A.withObject "PlaceToPay settled transaction" $ \payment -> do
  status <- parseStatus payment
  if status /= "APPROVED" then pure Nothing else do
    refunded <- payment .:? "refunded" :: Parser (Maybe Bool)
    internalReference <- payment .: "internalReference" :: Parser Int64
    when (internalReference <= 0) (fail "PlaceToPay transaction identifier is invalid")
    reference <- payment .: "reference"
    amount <- payment .: "amount"
    A.withObject "PlaceToPay amount conversion" (\conversion -> do
      original <- conversion .: "from"
      settled <- conversion .: "to"
      settledAmount reference original
      settledAmount reference settled) amount
    maybe (fail "PlaceToPay transaction is missing reversal evidence")
      (\flag -> pure (Just (internalReference, flag))) refunded
  where
    settledAmount reference = A.withObject "PlaceToPay transaction amount" $ \amount -> do
      currency <- amount .: "currency"
      total <- amount .: "total" :: Parser Scientific
      minor <- maybe (fail "PlaceToPay transaction amount precision is invalid") pure
        (decimalToMinor total)
      validateBindingParser expected reference minor currency

-- | A reverse is confirmed only by an APPROVED answer. When the answer names
-- the resulting transaction, that transaction must be approved as well. Any
-- other answer proves nothing and leaves the refund to reconciliation.
parseReverse :: PaymentLocator -> Value -> Parser AdapterResult
parseReverse locator = A.withObject "PlaceToPay reverse response" $ \object -> do
  status <- parseStatus object
  unless (status == "APPROVED") (fail "PlaceToPay did not approve the reversal")
  payment <- object .:? "payment" :: Parser (Maybe Value)
  case payment of
    Just (A.Object transaction) -> do
      transactionStatus <- parseStatus transaction
      unless (transactionStatus == "APPROVED")
        (fail "PlaceToPay reversal transaction was not approved")
    _ -> pure ()
  pure AdapterResult
    { adapterResultState = AdapterReversed
    , adapterResultExternalId = plExternalId locator
    , adapterResultRedirectUrl = Nothing
    , adapterResultAmountMinor = Nothing
    , adapterResultCurrency = Nothing
    , adapterResultCertainty = ProviderSucceeded
    }

parseRequestPayment :: Value -> Parser (Text, Int64, Text)
parseRequestPayment = A.withObject "PlaceToPay request" $ \request -> do
  sessionType <- request .:? "type" :: Parser (Maybe Text)
  unless (sessionType == Nothing)
    (fail "PlaceToPay returned an unsupported session type")
  payment <- request .: "payment"
  A.withObject "PlaceToPay payment" (\paymentObject' -> do
    partial <- fromMaybe False <$> paymentObject' .:? "allowPartial"
    subscription <- fromMaybe False <$> paymentObject' .:? "subscribe"
    recurrence <- paymentObject' .:? "recurring" :: Parser (Maybe Value)
    dispersion <- fromMaybe [] <$> paymentObject' .:? "dispersion" :: Parser [Value]
    when (partial || subscription || recurrence /= Nothing || not (null dispersion))
      (fail "PlaceToPay returned an unsupported payment flow")
    reference <- paymentObject' .: "reference"
    amount <- paymentObject' .: "amount"
    A.withObject "PlaceToPay amount" (\amountObject -> do
      currency <- amountObject .: "currency"
      total <- amountObject .: "total" :: Parser Scientific
      amountMinor <- maybe
        (fail "PlaceToPay returned an amount with unsupported precision")
        pure
        (decimalToMinor total)
      pure (reference, amountMinor, normalizedCurrency currency)) amount) payment

-- Session request amounts describe what was requested, not what was paid.
-- Only one complete, unreversed USD sale is supported by this executor.
validateTransaction :: ExpectedPayment -> Value -> Parser Text
validateTransaction expected = A.withObject "PlaceToPay payment transaction" $ \payment -> do
  status <- parseStatus payment
  refunded <- payment .:? "refunded" :: Parser (Maybe Bool)
  when (refunded == Just True)
    (fail "PlaceToPay transaction was refunded and requires reconciliation")
  when (status == "APPROVED") $ do
    unless (refunded == Just False)
      (fail "PlaceToPay approval is missing reversal evidence")
    internalReference <- payment .: "internalReference" :: Parser Int64
    when (internalReference <= 0) (fail "PlaceToPay transaction identifier is invalid")
    reference <- payment .: "reference"
    amount <- payment .: "amount"
    A.withObject "PlaceToPay amount conversion" (\conversion -> do
      original <- conversion .: "from"
      settled <- conversion .: "to"
      validateAmount reference original
      validateAmount reference settled) amount
  pure status
  where
    validateAmount reference = A.withObject "PlaceToPay transaction amount" $ \amount -> do
      currency <- amount .: "currency"
      total <- amount .: "total" :: Parser Scientific
      minor <- maybe (fail "PlaceToPay transaction amount precision is invalid") pure
        (decimalToMinor total)
      validateBindingParser expected reference minor currency

-- | The authorization code of a session's one approved transaction, for the
-- buyer's payment history. It is display evidence only: it takes no part in
-- admitting a payment, which stays with the query parser. Nothing unless the
-- answer names exactly one approved transaction with a short printable code.
placeToPayApprovedAuthorization :: Value -> Maybe Text
placeToPayApprovedAuthorization value = do
  codes <- parseMaybe approvedCodes value
  case codes of
    [code] | not (T.null code), T.length code <= 64, T.all printable code -> Just code
    _ -> Nothing
  where
    printable character = character > ' ' && character <= '~'
    approvedCodes = A.withObject "PlaceToPay session" $ \object -> do
      payments <- fromMaybe [] <$> object .:? "payment" :: Parser [Value]
      catMaybes <$> mapM approvedCode payments
    approvedCode = A.withObject "PlaceToPay transaction" $ \payment -> do
      status <- parseStatus payment
      if status /= "APPROVED" then pure Nothing else do
        code <- payment .:? "authorization" :: Parser (Maybe Text)
        pure (Just (maybe "" T.strip code))

parseStatus :: A.Object -> Parser Text
parseStatus object = do
  status <- object .: "status"
  A.withObject "PlaceToPay status" (\statusObject -> statusObject .: "status") status

placeToPayStatus
  :: Text
  -> Int
  -> Bool
  -> (AdapterResultState, ProviderOutcomeCertainty)
placeToPayStatus status approvedCount fullyRejected
  | status == "APPROVED" && approvedCount == 1 =
      (AdapterSucceeded, ProviderSucceeded)
  | status == "REJECTED" && fullyRejected =
      (AdapterDeclined, ProviderConfirmedNoCharge)
  | (status == "EXPIRED" || status == "CANCELLED") && fullyRejected =
      (AdapterCancelled, ProviderConfirmedNoCharge)
  | status == "PENDING" || status == "PARTIAL" =
      (AdapterPending, ProviderAmbiguous)
  | otherwise = (AdapterUnknown, ProviderAmbiguous)

verifyPlaceToPayNotification
  :: PlaceToPayConfig
  -> Value
  -> Either AdapterError NotificationAssessment
verifyPlaceToPayNotification config = parseProviderValue parser
  where
    parser = A.withObject "PlaceToPay notification" $ \object -> do
      requestId <- object .: "requestId" :: Parser Int64
      statusValue <- object .: "status"
      (status, date) <- A.withObject "PlaceToPay notification status"
        (\statusObject -> (,) <$> statusObject .: "status" <*> statusObject .: "date")
        statusValue
      signature <- object .: "signature"
      unless ("sha256:" `T.isPrefixOf` T.toLower signature)
        (fail "PlaceToPay notification does not use SHA-256")
      let supplied = TE.encodeUtf8 (T.toLower (T.drop 7 signature))
          expected = TE.encodeUtf8 (sha256Hex
            (T.pack (show requestId) <> status <> date <> ptpSecretKey config))
      unless (expected `constEq` supplied)
        (fail "PlaceToPay notification signature is invalid")
      pure NotificationAssessment
        { notificationExternalId = T.pack (show requestId)
        , notificationMerchantReference = Nothing
        , notificationProviderStatus = Just status
        , notificationAuthenticated = True
        , notificationRequiresQuery = True
        }

validateBindingParser :: ExpectedPayment -> Text -> Int64 -> Text -> Parser ()
validateBindingParser expected reference amountMinor currency = do
  unless (reference == epReference expected)
    (fail "Provider payment reference does not match the order")
  unless (amountMinor == epAmountMinor expected)
    (fail "Provider payment amount does not match the order")
  unless (normalizedCurrency currency == normalizedCurrency (epCurrency expected))
    (fail "Provider payment currency does not match the order")

validateContext :: AdapterContext -> Either AdapterError ()
validateContext context
  | BS.null (acRawNonce context) = Left (AdapterError "A fresh PlaceToPay nonce is required.")
  | BS.length (acRawNonce context) < 16 = Left (AdapterError "PlaceToPay nonce is too short.")
  | otherwise = Right ()

validateCreate :: CreatePayment -> Either AdapterError ()
validateCreate payment
  | T.null (cpReference payment) || T.length (cpReference payment) > 32 =
      Left (AdapterError "PlaceToPay reference must contain 1 to 32 characters.")
  | T.null (T.strip (cpDescription payment)) =
      Left (AdapterError "Payment description is required.")
  | not (validHttpsUrl (cpReturnUrl payment)) =
      Left (AdapterError "PlaceToPay return URL must use HTTPS.")
  | T.null (T.strip (cpIpAddress payment)) || T.null (T.strip (cpUserAgent payment)) =
      Left (AdapterError "PlaceToPay requires the buyer IP address and user agent.")
  | otherwise = Right ()

-- | The certification checklist requires the buyer structure on every session:
-- name, surname, email, document type and number, and mobile. The messages are
-- shown to the buyer, so they say which field to fix.
placeToPayBuyer :: CreatePayment -> Either AdapterError Value
placeToPayBuyer payment = do
  PaymentBuyer{pbGivenName, pbSurname, pbEmail, pbDocumentType, pbDocument} <- maybe
    (Left (AdapterError "Ingresa nombre, apellido, correo, documento de identidad y celular para pagar con Placetopay."))
    Right (cpBuyer payment)
  let given = T.strip pbGivenName
      surname = T.strip pbSurname
      email = T.toLower (T.strip pbEmail)
      document = T.toUpper (T.filter (/= ' ') pbDocument)
  unless (validEmail email) (Left (AdapterError "Ingresa un correo electrónico válido."))
  let kind = T.toLower (T.strip pbDocumentType)
      company = kind == "ruc"
  -- Certification guide 3.5: a person's names take letters, accents, spaces and
  -- Ñ only; a company (RUC) sends its legal or trade name alone, digits allowed.
  if company
    then unless (validCompanyName given)
      (Left (AdapterError "Ingresa la razón social o nombre comercial."))
    else do
      unless (validPersonName given) (Left (AdapterError "Ingresa tu nombre, solo con letras."))
      unless (validPersonName surname) (Left (AdapterError "Ingresa tu apellido, solo con letras."))
  documentType <- case kind of
    "cedula" | validCedula document -> Right ("CI" :: Text)
             | otherwise -> Left (AdapterError "La cédula no es válida.")
    "ruc" | validRuc document -> Right "RUC"
          | otherwise -> Left (AdapterError "El RUC no es válido.")
    "passport" | T.length document >= 4 && T.length document <= 20 && T.all isAlphaNum document -> Right "PPN"
               | otherwise -> Left (AdapterError "El pasaporte no es válido.")
    _ -> Left (AdapterError "Elige cédula, RUC o pasaporte.")
  mobile <- maybe (Left (AdapterError "Ingresa tu número de celular.")) Right
    (placeToPayMobile (cpBuyerPhone payment) (cpBuyerCountryCode payment))
  pure (A.object (
    [ "name" .= given ]
    <> [ "surname" .= surname | not company ]
    <> [ "email" .= email
    , "documentType" .= documentType
    , "document" .= document
    , "mobile" .= mobile
    ]))
  where
    validPersonName value = not (T.null value) && T.length value <= 60
      && T.all (\c -> isLetter c || c == ' ' || c == '\'' || c == '-') value
    validCompanyName value = not (T.null value) && T.length value <= 120
      && T.all (\c -> isAlphaNum c || c `elem` (" .,&'-" :: String)) value
    validEmail value = case T.splitOn "@" value of
      [local, domain] -> not (T.null local) && T.length value <= 80
        && "." `T.isInfixOf` domain && not ("." `T.isPrefixOf` domain)
        && not ("." `T.isSuffixOf` domain) && not (T.any (== ' ') value)
      _ -> False

-- | International form without spaces. Ecuador's local leading zero is dropped
-- after the country code (+593 99… rather than +593 099…). An Ecuadorian
-- number that already carries 593 (11 or 12 digits; no national number that
-- long starts with 593) keeps only its national part, never sending it twice.
placeToPayMobile :: Maybe Text -> Maybe Text -> Maybe Text
placeToPayMobile rawPhone rawCountry = do
  phone <- T.filter isDigit <$> rawPhone
  let country = maybe "593" (T.filter isDigit) rawCountry
      withoutCode = case T.stripPrefix "593" phone of
        Just rest | T.length rest `elem` [8, 9] -> rest
        _ -> phone
      national = if country == "593" then T.dropWhile (== '0') withoutCode else phone
  if T.length national >= 7 && T.length national <= 12
      && not (T.null country) && T.length country <= 3
    then Just ("+" <> country <> national)
    else Nothing

validateRequestId :: Text -> Either AdapterError ()
validateRequestId requestId
  | T.null requestId || T.length requestId > 32 || not (T.all (`elem` ['0'..'9']) requestId) =
      Left (AdapterError "PlaceToPay request ID is invalid.")
  | otherwise = Right ()

validHttpsUrl :: Text -> Bool
validHttpsUrl url = "https://" `T.isPrefixOf` T.toLower url

validPaymentMethodRestriction :: Text -> Bool
validPaymentMethodRestriction value =
  not (T.null value)
    && T.length value <= 256
    && all validCode (T.splitOn "," value)
  where
    validCode code =
      not (T.null code)
        && T.length code <= 32
        && T.all (\character ->
          (character >= 'a' && character <= 'z')
            || (character >= '0' && character <= '9')
            || character == '_') code

validProcessUrl :: PlaceToPayConfig -> Text -> Bool
validProcessUrl config url = (placeToPayBaseUrl config <> "/") `T.isPrefixOf` url

placeToPayBaseUrl :: PlaceToPayConfig -> Text
placeToPayBaseUrl config = case ptpEnvironment config of
  CheckoutSandbox -> "https://checkout-test.placetopay.ec"
  CheckoutProduction -> "https://checkout.placetopay.ec"

jsonHeaders :: [(Text, SensitiveText)]
jsonHeaders = [("Content-Type", sensitiveText "application/json")]

iso8601 :: FormatTime time => time -> Text
iso8601 = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

sha256Hex :: Text -> Text
sha256Hex value = TE.decodeUtf8
  (BAE.convertToBase BAE.Base16 (hash (TE.encodeUtf8 value) :: Digest SHA256))

parseProviderValue :: (Value -> Parser result) -> Value -> Either AdapterError result
parseProviderValue parser value = case parseEither parser value of
  Left _ -> Left (AdapterError "PlaceToPay returned an invalid or mismatched response.")
  Right result -> Right result
