{-# LANGUAGE OverloadedStrings #-}

module TDF.Commerce.ProviderCapabilityStore
  ( loadProviderActivations
  , loadCheckoutProviderActivations
  , PayPhoneTrialAdmission(..)
  , payPhoneTrialAdmission
  , configuredPayPhoneTrial
  , datafastTrialAdmission
  , configuredDatafastTrial
  ) where

import           Control.Monad.IO.Class (liftIO)
import           Data.Maybe (mapMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawSql)

import           System.Environment (lookupEnv)

import           TDF.Commerce.CheckoutStore
  ( CheckoutEnvironment(..)
  , PaymentProvider(..)
  , checkoutEnvironmentText
  )
import           TDF.Commerce.ProviderCapabilities
  ( ProviderActivation(..)
  , PaymentCapability
  , PaymentMethod(..), PaymentRouteRequest(..), ProductFlow(..)
  , paymentCapabilityFromText
  , paymentMethodFromText
  )

loadProviderActivations
  :: CheckoutEnvironment
  -> SqlPersistT IO [ProviderActivation]
loadProviderActivations environment = loadActivations NormalAdmission NormalAdmission environment

-- Only a token-authorized order view or create supplies the checkout UUID.
-- An empty or malformed setting closes PayPhone card admission in production.
data PayPhoneTrialAdmission = NormalAdmission | HideTrialCard | AdmitTrialCard
  deriving (Eq, Show)

payPhoneTrialAdmission :: Maybe Text -> Maybe Text -> PaymentRouteRequest -> PayPhoneTrialAdmission
payPhoneTrialAdmission (Just configured) checkout request
  | prEnvironment request == CheckoutProduction =
      case UUID.fromText configured of
        Just uuid | Just (UUID.toText uuid) == checkout
                  , UUID.toText uuid == configured
                  , prMethod request == MethodCard
                  , prFlow request == FlowEventTicket
                  , prAmountMinor request == 100
                  , prCurrency request == "USD" -> AdmitTrialCard
        _ -> HideTrialCard
payPhoneTrialAdmission _ _ _ = NormalAdmission

configuredPayPhoneTrial :: IO (Maybe Text)
configuredPayPhoneTrial = fmap T.pack <$> lookupEnv "PAYPHONE_CARD_TRIAL_CHECKOUT_ID"

-- Datafast's first production charge follows the same private trial: one
-- selected USD 1.00 ticket checkout may use the card form, and while the
-- setting is present no other checkout is offered Datafast cards.
datafastTrialAdmission :: Maybe Text -> Maybe Text -> PaymentRouteRequest -> PayPhoneTrialAdmission
datafastTrialAdmission = payPhoneTrialAdmission

configuredDatafastTrial :: IO (Maybe Text)
configuredDatafastTrial = fmap T.pack <$> lookupEnv "DATAFAST_CARD_TRIAL_CHECKOUT_ID"

loadCheckoutProviderActivations :: Maybe Text -> PaymentRouteRequest -> SqlPersistT IO [ProviderActivation]
loadCheckoutProviderActivations checkout request = do
  payPhone <- liftIO configuredPayPhoneTrial
  datafast <- liftIO configuredDatafastTrial
  loadActivations
    (payPhoneTrialAdmission payPhone checkout request)
    (datafastTrialAdmission datafast checkout request)
    (prEnvironment request)

loadActivations
  :: PayPhoneTrialAdmission -> PayPhoneTrialAdmission -> CheckoutEnvironment -> SqlPersistT IO [ProviderActivation]
loadActivations payPhoneAdmission datafastAdmission environment = do
  accountRows <- (rawSql
    "SELECT account.provider, account.enabled, account.credential_status,\
    \ account.contract_status, COALESCE(flag.enabled, FALSE), account.merchant_account_ref\
    \ FROM commerce_provider_account account\
    \ LEFT JOIN revenue_feature_flag flag\
    \   ON flag.flag_key = account.feature_flag_key\
    \  AND flag.environment = account.environment\
    \ WHERE account.environment = ?\
    \ ORDER BY account.provider"
    [PersistText (checkoutEnvironmentText environment)]
    :: SqlPersistT IO
        [(Single Text, Single Bool, Single Text, Single Text, Single Bool, Single (Maybe Text))])
  capabilityRows <- (rawSql
    "SELECT account.provider, capability.payment_method, capability.capability\
    \ FROM commerce_provider_account account\
    \ JOIN commerce_provider_capability capability\
    \   ON capability.provider_account_id = account.id\
    \ WHERE account.environment = ?\
    \ AND CASE WHEN capability.payment_method='card'\
    \  AND ((? AND account.provider='payphone') OR (? AND account.provider='datafast'))\
    \ THEN CASE account.provider WHEN 'payphone' THEN ? ELSE ? END\
    \ AND capability.capability IN ('one_time','server_verification')\
    \ AND capability.verification_status IN ('sandbox_verified','production_verified')\
    \ AND EXISTS (SELECT 1 FROM commerce_provider_capability confirmation\
    \   WHERE confirmation.provider_account_id = account.id AND confirmation.payment_method = 'card'\
    \   AND confirmation.capability = 'server_verification'\
    \   AND confirmation.verification_status IN ('sandbox_verified','production_verified'))\
    \ ELSE capability.verification_status = ? END\
    \ ORDER BY account.provider, capability.payment_method, capability.capability"
    [ PersistText (checkoutEnvironmentText environment)
    , PersistBool (payPhoneAdmission /= NormalAdmission)
    , PersistBool (datafastAdmission /= NormalAdmission)
    , PersistBool (payPhoneAdmission == AdmitTrialCard)
    , PersistBool (datafastAdmission == AdmitTrialCard)
    , PersistText (case environment of
        CheckoutSandbox -> "sandbox_verified"
        CheckoutProduction -> "production_verified")
    ]
    :: SqlPersistT IO [(Single Text, Single Text, Single Text)])
  pure
    [ ProviderActivation
        { paProvider = provider
        , paMerchantRef = merchantRef
        , paEnvironment = environment
        , paFeatureEnabled = enabled && (environment == CheckoutSandbox || featureEnabled)
        , paCredentialsValidated = credentialStatus == "validated"
        , paContractApproved = contractStatus == "approved"
        , paVerifiedMethods = methodsFor providerText capabilityRows
        , paVerifiedCapabilities = capabilitiesFor providerText capabilityRows
        , paVerifiedMethodCapabilities = methodCapabilitiesFor providerText capabilityRows
        }
    | ( Single providerText
      , Single enabled
      , Single credentialStatus
      , Single contractStatus
      , Single featureEnabled
      , Single merchantRef
      ) <- accountRows
    , Just provider <- [parseProvider providerText]
    ]

methodsFor
  :: Text
  -> [(Single Text, Single Text, Single Text)]
  -> [PaymentMethod]
methodsFor provider rows = mapMaybe paymentMethodFromText
  [ method
  | (Single rowProvider, Single method, _) <- rows
  , rowProvider == provider
  ]

capabilitiesFor
  :: Text
  -> [(Single Text, Single Text, Single Text)]
  -> [PaymentCapability]
capabilitiesFor provider rows = mapMaybe paymentCapabilityFromText
  [ capability
  | (Single rowProvider, _, Single capability) <- rows
  , rowProvider == provider
  ]

methodCapabilitiesFor
  :: Text
  -> [(Single Text, Single Text, Single Text)]
  -> [(PaymentMethod, PaymentCapability)]
methodCapabilitiesFor provider rows = mapMaybe parsePair
  [ (method, capability)
  | (Single rowProvider, Single method, Single capability) <- rows
  , rowProvider == provider
  ]
  where
    parsePair (method, capability) =
      (,) <$> paymentMethodFromText method <*> paymentCapabilityFromText capability

parseProvider :: Text -> Maybe PaymentProvider
parseProvider provider = case provider of
  "datafast" -> Just ProviderDatafast
  "paypal" -> Just ProviderPayPal
  "placetopay" -> Just ProviderPlaceToPay
  "payphone" -> Just ProviderPayPhone
  "stripe" -> Just ProviderStripe
  "bank_transfer" -> Just ProviderBankTransfer
  _ -> Nothing
