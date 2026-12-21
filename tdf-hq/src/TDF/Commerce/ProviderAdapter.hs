{-# LANGUAGE OverloadedStrings #-}

-- | Stable, provider-neutral boundary for remote payment integrations.
--
-- The types in this module deliberately contain no PAN, CVV, magnetic-stripe
-- data, or provider access tokens.  Provider SDKs/hosted checkout components
-- collect card data; the backend exchanges only provider references and
-- canonical integer-minor-unit amounts.
module TDF.Commerce.ProviderAdapter
  ( AdapterOperation(..)
  , AdapterHttpMethod(..)
  , AdapterRetryPolicy(..)
  , AdapterResultState(..)
  , AdapterError(..)
  , SensitiveText
  , sensitiveText
  , revealSensitiveText
  , AdapterRequest(..)
  , AdapterRequestSummary(..)
  , safeRequestSummary
  , AdapterContext(..)
  , MoneyBreakdown(..)
  , SplitTransfer(..)
  , PaymentBuyer(..)
  , CreatePayment(..)
  , ExpectedPayment(..)
  , PaymentLocator(..)
  , PaymentMutation(..)
  , AdapterResult(..)
  , NotificationAssessment(..)
  , ProviderStatusQuery(..)
  , ProviderAdapter(..)
  , minorToDecimal
  , decimalToMinor
  , normalizedCurrency
  , validateUsdMoney
  , validVisibleCredential
  , validProviderIdentifier
  , unsupportedOperation
  , refuseSplitTransfers
  ) where

import           Data.Aeson (Value)
import           Data.ByteString (ByteString)
import           Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit,
                            isPrint)
import           Data.Int (Int64)
import           Data.Scientific (Scientific, scientific, toBoundedInteger)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime)

import           TDF.Commerce.CheckoutStore (PaymentProvider)
import           TDF.Commerce.ProviderCapabilities
  ( PaymentMethod, ProviderOutcomeCertainty )

data AdapterOperation
  = AdapterCreate
  | AdapterQuery
  | AdapterCancel
  | AdapterCapture
  | AdapterVoid
  | AdapterRefund
  | AdapterSameDayReverse
  deriving (Eq, Ord, Show, Enum, Bounded)

data AdapterHttpMethod = AdapterGet | AdapterPost
  deriving (Eq, Ord, Show)

-- | Network retry policy.  A caller must reconcile before changing provider
-- whenever the outcome of a create request is ambiguous.
data AdapterRetryPolicy
  = ReuseStableReference
  | QueryBeforeRetry
  | SafeReadRetry
  | NeverRetryAutomatically
  deriving (Eq, Ord, Show)

data AdapterResultState
  = AdapterPending
  | AdapterRequiresCustomerAction
  | AdapterAuthorized
  | AdapterSucceeded
  | AdapterCancelled
  | AdapterDeclined
  | AdapterReversed
  | AdapterUnknown
  deriving (Eq, Ord, Show)

newtype AdapterError = AdapterError
  { adapterErrorPublicMessage :: Text
  } deriving (Eq, Show)

-- | Intentionally redacted when formatted.  Revealing is an explicit action
-- reserved for the HTTP executor.
newtype SensitiveText = SensitiveText Text
  deriving (Eq)

instance Show SensitiveText where
  show _ = "<redacted>"

sensitiveText :: Text -> SensitiveText
sensitiveText = SensitiveText

revealSensitiveText :: SensitiveText -> Text
revealSensitiveText (SensitiveText value) = value

-- | The request has no 'Show' instance because its JSON body can contain PII
-- and derived authentication material. Use 'safeRequestSummary' for logs.
data AdapterRequest = AdapterRequest
  { arProvider    :: PaymentProvider
  , arOperation   :: AdapterOperation
  , arMethod      :: AdapterHttpMethod
  , arUrl         :: Text
  , arHeaders     :: [(Text, SensitiveText)]
  , arBody        :: Maybe Value
  , arRetryPolicy :: AdapterRetryPolicy
  }

data AdapterRequestSummary = AdapterRequestSummary
  { arsProvider    :: PaymentProvider
  , arsOperation   :: AdapterOperation
  , arsMethod      :: AdapterHttpMethod
  , arsUrl         :: Text
  , arsHeaderNames :: [Text]
  , arsHasBody     :: Bool
  , arsRetryPolicy :: AdapterRetryPolicy
  } deriving (Eq, Show)

safeRequestSummary :: AdapterRequest -> AdapterRequestSummary
safeRequestSummary request = AdapterRequestSummary
  { arsProvider = arProvider request
  , arsOperation = arOperation request
  , arsMethod = arMethod request
  , arsUrl = arUrl request
  , arsHeaderNames = map fst (arHeaders request)
  , arsHasBody = maybe False (const True) (arBody request)
  , arsRetryPolicy = arRetryPolicy request
  }

data AdapterContext = AdapterContext
  { acNow      :: UTCTime
  , acRawNonce :: ByteString
  } deriving (Eq)

-- | All fields are integer minor units. The total must equal the component
-- sum, even for providers that accept the components independently.
data MoneyBreakdown = MoneyBreakdown
  { mbCurrency              :: Text
  , mbTotalMinor            :: Int64
  , mbWithoutTaxMinor       :: Int64
  , mbTaxableBaseMinor      :: Int64
  , mbTaxMinor              :: Int64
  , mbServiceMinor          :: Int64
  , mbTipMinor              :: Int64
  } deriving (Eq, Show)

-- | One recipient of a split charge (ADR 0136): part of the charge that the
-- provider pays out directly to a third party in the same operation, so the
-- platform never holds it. The identifier is personal data (an
-- identification number or a phone), so there is no 'Show' instance and no
-- adapter logs it. 'stByPhone' says which of the two the identifier is.
data SplitTransfer = SplitTransfer
  { stIdentifier  :: Text
  , stByPhone     :: Bool
  , stAmountMinor :: Int64
  } deriving (Eq)

-- | Buyer identity for providers whose contract requires it. Values are the
-- buyer's own trimmed input; each adapter validates what it needs.
data PaymentBuyer = PaymentBuyer
  { pbGivenName    :: Text
  , pbSurname      :: Text
  , pbEmail        :: Text
  , pbDocumentType :: Text
  , pbDocument     :: Text
  } deriving (Eq, Show)

data CreatePayment = CreatePayment
  { cpPaymentMethod    :: PaymentMethod
  , cpReference        :: Text
  , cpDescription      :: Text
  , cpMoney            :: MoneyBreakdown
  , cpReturnUrl        :: Text
  , cpNotificationUrl  :: Maybe Text
  , cpBuyerPhone       :: Maybe Text
  , cpBuyerCountryCode :: Maybe Text
  , cpBuyer            :: Maybe PaymentBuyer
    -- ^ Identity the buyer typed for a provider that requires it (PlaceToPay
    -- certification). Sent only to that provider; never part of the request
    -- fingerprint, so persisted operations keep their original identity.
  , cpIpAddress        :: Text
  , cpUserAgent        :: Text
  , cpTransfers        :: [SplitTransfer]
    -- ^ Split recipients. Empty for a charge the platform keeps whole. An
    -- adapter without a split operation must refuse a non-empty list rather
    -- than collect the recipients' part into the platform account.
  } deriving (Eq)

data ExpectedPayment = ExpectedPayment
  { epReference   :: Text
  , epAmountMinor :: Int64
  , epCurrency    :: Text
  } deriving (Eq, Show)

data PaymentLocator = PaymentLocator
  { plExternalId :: Text
  , plExpected   :: ExpectedPayment
  } deriving (Eq, Show)

data PaymentMutation = PaymentMutation
  { pmLocator          :: PaymentLocator
  , pmAmountMinor      :: Int64
  , pmProviderActionAt :: UTCTime
  } deriving (Eq, Show)

data AdapterResult = AdapterResult
  { adapterResultState       :: AdapterResultState
  , adapterResultExternalId  :: Text
  , adapterResultRedirectUrl :: Maybe Text
  , adapterResultAmountMinor :: Maybe Int64
  , adapterResultCurrency    :: Maybe Text
  , adapterResultCertainty   :: ProviderOutcomeCertainty
  } deriving (Eq, Show)

data NotificationAssessment = NotificationAssessment
  { notificationExternalId     :: Text
  , notificationMerchantReference :: Maybe Text
  , notificationProviderStatus :: Maybe Text
  , notificationAuthenticated  :: Bool
  , notificationRequiresQuery  :: Bool
  } deriving (Eq, Show)

-- | Keep the parser paired with the particular request it needs to verify.
data ProviderStatusQuery = ProviderStatusQuery
  { statusRequest :: AdapterRequest
  , parseStatusResponse :: Value -> Either AdapterError AdapterResult
  }

-- | A closed adapter value captures validated provider configuration. The
-- application can route and execute it without branching in product modules.
data ProviderAdapter = ProviderAdapter
  { adapterProvider           :: PaymentProvider
  , adapterBuildCreate        :: AdapterContext -> CreatePayment -> Either AdapterError AdapterRequest
    -- Nothing means a provider-issued transaction ID has not arrived yet.
  , adapterBuildQuery         :: AdapterContext -> PaymentLocator -> Maybe NotificationAssessment
                              -> Either AdapterError (Maybe ProviderStatusQuery)
  , adapterBuildCancel        :: AdapterContext -> PaymentLocator -> Either AdapterError AdapterRequest
  , adapterBuildCapture       :: AdapterContext -> PaymentMutation -> Either AdapterError AdapterRequest
  , adapterBuildVoid          :: AdapterContext -> PaymentLocator -> Either AdapterError AdapterRequest
  , adapterBuildRefund        :: AdapterContext -> PaymentMutation -> Either AdapterError AdapterRequest
  , adapterBuildSameDayReverse :: AdapterContext -> PaymentMutation -> Either AdapterError AdapterRequest
    -- | Post-capture status check of an already verified charge, keyed only
    -- by the immutable merchant reference. It detects a provider-side
    -- reversal that no notification announces; it is never capture evidence.
  , adapterBuildSettledStatusQuery :: AdapterContext -> PaymentLocator -> Either AdapterError ProviderStatusQuery
  , adapterParseResponse      :: AdapterOperation -> PaymentLocator -> Value -> Either AdapterError AdapterResult
  , adapterAssessNotification :: Value -> Either AdapterError NotificationAssessment
  }

minorToDecimal :: Int64 -> Scientific
minorToDecimal amountMinor = scientific (fromIntegral amountMinor) (-2)

decimalToMinor :: Scientific -> Maybe Int64
decimalToMinor amount = toBoundedInteger (amount * 100)

normalizedCurrency :: Text -> Text
normalizedCurrency = T.toUpper . T.strip

validateUsdMoney :: MoneyBreakdown -> Either AdapterError ()
validateUsdMoney money
  | normalizedCurrency (mbCurrency money) /= "USD" =
      Left (AdapterError "This provider account supports USD only.")
  | any (< 0) components =
      Left (AdapterError "Payment amounts cannot be negative.")
  | mbTotalMinor money <= 0 =
      Left (AdapterError "Payment total must be greater than zero.")
  | toInteger (mbTotalMinor money) /= sum (map toInteger components) =
      Left (AdapterError "Payment total does not match its amount components.")
  | otherwise = Right ()
  where
    components =
      [ mbWithoutTaxMinor money
      , mbTaxableBaseMinor money
      , mbTaxMinor money
      , mbServiceMinor money
      , mbTipMinor money
      ]

validVisibleCredential :: Text -> Bool
validVisibleCredential value =
  not (T.null value)
    && value == T.strip value
    && T.all (\character -> isAscii character && isPrint character) value

validProviderIdentifier :: Text -> Bool
validProviderIdentifier value =
  not (T.null value)
    && T.length value <= 128
    && T.all allowed value
  where
    allowed character =
      isAsciiLower character
        || isAsciiUpper character
        || isDigit character
        || character `elem` ("._-" :: String)

unsupportedOperation :: Either AdapterError value
unsupportedOperation = Left (AdapterError "Operation is not enabled for this provider adapter.")

-- | For adapters (or adapter methods) that cannot pay part of a charge out to
-- a third party: a split charge is refused before any request is built.
refuseSplitTransfers :: CreatePayment -> Either AdapterError ()
refuseSplitTransfers payment
  | null (cpTransfers payment) = Right ()
  | otherwise = Left (AdapterError "This payment method cannot split a charge with a third party.")
