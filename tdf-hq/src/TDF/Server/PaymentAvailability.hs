{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Runtime availability for payment methods that have complete public
-- checkout handlers today. Database verification remains authoritative, while
-- this layer also detects removed or environment-mismatched runtime secrets.
module TDF.Server.PaymentAvailability
  ( ProductFlow(..)
  , availableImplementedPaymentMethods
  , availableCheckoutPaymentMethods
  , loadRuntimeReadyRoutes
  , loadRuntimeReadyRoutesForCheckout
  , publicPaymentRouteLabel
  , bankTransferInstructionsReady
  , bankTransferInstructions
  , payPhoneButtonSplitReady
  , payPhoneButtonConfirmationReady
  , payPhoneNotificationCapability
  , manualTransferInstructionsConfigured
  ) where

import           Control.Monad (filterM)
import           Control.Monad.Except (catchError)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, ask)
import           Data.Int (Int64)
import           Data.List (nub)
import           Data.Text (Text)
import qualified Data.Text as T
import           Database.Persist.Sql (runSqlPool)
import           Servant (Handler)
import           System.Environment (lookupEnv)

import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.ProviderCapabilities
import           TDF.Commerce.ProviderCapabilityStore
  ( loadCheckoutProviderActivations )
import qualified TDF.Commerce.ProviderEventStore as ProviderEvent
import qualified TDF.Commerce.ProviderExecutionStore as Execution
import           TDF.Commerce.ProviderRuntimeConfig
  ( runtimeProviderMethodConfigured )
import           TDF.DB (Env(..))
import qualified TDF.Server.ServiceStorefront as ServiceStorefront

type AppM = ReaderT Env Handler

-- | Return only labels backed by an enabled database route, complete runtime
-- configuration, and a public checkout executor. Hosted PlaceToPay and
-- PayPhone labels are intentionally provider-specific so clients cannot
-- silently substitute a different rail after an ambiguous attempt.
availableImplementedPaymentMethods
  :: Checkout.CheckoutEnvironment
  -> ProductFlow
  -> Int64
  -> Text
  -> Bool
  -> AppM [Text]
availableImplementedPaymentMethods = availableCheckoutPaymentMethods Nothing

availableCheckoutPaymentMethods
  :: Maybe Text -> Checkout.CheckoutEnvironment -> ProductFlow -> Int64 -> Text -> Bool -> AppM [Text]
availableCheckoutPaymentMethods checkout environment flow amountMinor currency allowManual = do
  routes <- concat <$> mapM (loadRuntimeReadyRoutesForCheckout checkout . requestFor)
    ( [ MethodCard
      , MethodPayPalWallet
      , MethodBankRedirect
      , MethodDeunaQr
      , MethodPayPhoneWallet
      ]
      <> [MethodManualBankTransfer | allowManual]
    )
  pure . nub $ [label | route <- routes, Just label <- [publicPaymentRouteLabel route]]
  where
    requestFor method = PaymentRouteRequest
      { prEnvironment = environment
      -- The hosted provider step collects the billing country. "ZZ" is the
      -- ISO user-assigned unknown-country code and cannot grant a country-
      -- specific capability in the current provider profiles.
      , prBuyerCountry = "ZZ"
      , prCurrency = currency
      , prAmountMinor = amountMinor
      , prMethod = method
      , prFlow = flow
      , prRequiredCapabilities = requiredCapabilities flow
      }

loadRuntimeReadyRoutes :: PaymentRouteRequest -> AppM [PaymentRoute]
loadRuntimeReadyRoutes = loadRuntimeReadyRoutesForCheckout Nothing

loadRuntimeReadyRoutesForCheckout :: Maybe Text -> PaymentRouteRequest -> AppM [PaymentRoute]
loadRuntimeReadyRoutesForCheckout checkout request = do
  Env{..} <- ask
  activations <- liftIO $ runSqlPool (loadCheckoutProviderActivations checkout request) envPool
  readyActivations <- filterM
    (runtimeReady (prEnvironment request) (prFlow request) (prMethod request)) activations
  pure (routePayments readyActivations (requireCheckoutCompletion request))

requiredCapabilities :: ProductFlow -> [PaymentCapability]
requiredCapabilities flow =
  [CapabilityOneTime]
    <> if flow == FlowMarketplace
      then
        [ CapabilityConnectedAccounts
        , CapabilitySplitSettlement
        , CapabilitySellerPayouts
        ]
      else []

runtimeReady :: Checkout.CheckoutEnvironment -> ProductFlow -> PaymentMethod -> ProviderActivation -> AppM Bool
runtimeReady environment flow method activation = case paProvider activation of
  Checkout.ProviderDatafast ->
    ((\(configured, _) -> ServiceStorefront.sdfEnvironment configured == environment
        && merchantMatches (ServiceStorefront.sdfEntityId configured))
      <$> ServiceStorefront.loadServiceDatafastCheckoutEnv)
      `catchError` const (pure False)
  Checkout.ProviderPayPal -> do
    configured <- ((\(_, _, _, configuredEnvironment, merchantRef) ->
        pure (configuredEnvironment == environment && merchantMatches merchantRef))
      =<< ServiceStorefront.loadPaypalEnvForService)
      `catchError` const (pure False)
    webhookId <- liftIO (nonEmptyEnv "PAYPAL_WEBHOOK_ID")
    inboxKey <- liftIO (minimumEnvLength 32 "COMMERCE_EVENT_ENCRYPTION_KEY")
    pure (configured && webhookId && inboxKey)
  Checkout.ProviderBankTransfer ->
    if merchantMatches "tdf-manual-settlement"
      then liftIO (manualTransferInstructionsConfigured flow)
      else pure False
  Checkout.ProviderPlaceToPay ->
    liftIO (runtimeProviderMethodConfigured environment Checkout.ProviderPlaceToPay
      method)
  Checkout.ProviderPayPhone -> do
    -- The Button ('MethodCard') is confirmed from its return through
    -- notification intake and an authoritative query, so the card route also
    -- needs both (ADR 0136); the wallet does not.
    configured <- liftIO (runtimeProviderMethodConfigured environment
      Checkout.ProviderPayPhone method)
    if configured && method == MethodCard
      then do
        codingPassword <- liftIO (nonEmptyEnv "PAYPHONE_CODING_PASSWORD")
        if payPhoneButtonSplitReady flow codingPassword
          then buttonConfirmationReady
          else pure False
      else pure configured
  Checkout.ProviderStripe -> pure False
  Checkout.ProviderCash -> pure False
  Checkout.ProviderPos -> pure False
  Checkout.ProviderCardano -> pure False
  where
    merchantMatches configured =
      not (T.null (T.strip configured)) && paMerchantRef activation == Just configured
    -- PayPhone reverses a Button payment that is not confirmed within five
    -- minutes (ADR 0136). The browser return and the provider callback both
    -- enter through notification intake, and the confirmation is an
    -- authoritative query, so the Button is offered only while intake accepts
    -- PayPhone notifications and can store them, and while the query worker
    -- runs and may query this account. Without intake a buyer could pay and
    -- have no confirmation path at all.
    buttonConfirmationReady = case paMerchantRef activation of
      Nothing -> pure False
      Just merchantRef -> do
        worker <- liftIO ((== Just "true") <$> lookupEnv "COMMERCE_PROVIDER_QUERY_RECOVERY_ENABLED")
        pool <- envPool <$> ask
        ready <- liftIO $ flip runSqlPool pool $ do
          installed <- Execution.providerQueryRecoveryInstalled
          if installed
            then Execution.queryRecoveryReady Checkout.ProviderPayPhone environment merchantRef
            else pure False
        -- A stored return is confirmed only by the inbox worker, whose flag
        -- has no sandbox bypass and is seeded disabled in production.
        intake <- liftIO $ flip runSqlPool pool $ do
          accepted <- Checkout.capabilityEnabledForEnvironment environment payPhoneNotificationCapability
          processed <- ProviderEvent.providerEventWorkerEnabled
            (Checkout.checkoutEnvironmentText environment)
          pure (accepted && processed)
        inboxKey <- liftIO (minimumEnvLength 32 "COMMERCE_EVENT_ENCRYPTION_KEY")
        pure (payPhoneButtonConfirmationReady worker ready intake inboxKey)

-- The feature flag PayPhone notification intake requires; see
-- 'TDF.Server.ProviderExecution.payPhoneNotification'.
payPhoneNotificationCapability :: Text
payPhoneNotificationCapability = "checkout.payphone.notifications"

-- A Button payment has a confirmation path only when every part of it is
-- available: the query worker, permission to query the account, notification
-- intake, and the key intake stores its events with.
payPhoneButtonConfirmationReady :: Bool -> Bool -> Bool -> Bool -> Bool
payPhoneButtonConfirmationReady queryWorker queryPermitted notificationIntake inboxKey =
  queryWorker && queryPermitted && notificationIntake && inboxKey

-- A marketplace Button charge always carries a split (ADR 0136), and the
-- adapter refuses a split without the store's coding password before any
-- provider call. Other flows charge the Button without a split.
payPhoneButtonSplitReady :: ProductFlow -> Bool -> Bool
payPhoneButtonSplitReady flow codingPasswordConfigured =
  flow /= FlowMarketplace || codingPasswordConfigured

-- Merchandise-specific instructions must never enable another product's rail.
bankTransferInstructionsReady :: ProductFlow -> Bool -> Bool -> Bool
bankTransferInstructionsReady flow commerceReady merchReady =
  commerceReady || (flow == FlowMerchandise && merchReady)

manualTransferInstructionsConfigured :: ProductFlow -> IO Bool
manualTransferInstructionsConfigured flow = do
  generic <- nonEmptyEnv "COMMERCE_BANK_TRANSFER_INSTRUCTIONS"
  merch <- if not generic && flow == FlowMerchandise
    then nonEmptyEnv "MERCH_BANK_TRANSFER_INSTRUCTIONS"
    else pure False
  pure (bankTransferInstructionsReady flow generic merch)

-- | The transfer instructions shown to a buyer of this product, from the same
-- variables that make the rail available: the shared ones, or for a store
-- order its own when the shared ones are not set.
bankTransferInstructions :: ProductFlow -> IO Text
bankTransferInstructions flow = do
  generic <- configured "COMMERCE_BANK_TRANSFER_INSTRUCTIONS"
  if T.null generic && flow == FlowMerchandise
    then configured "MERCH_BANK_TRANSFER_INSTRUCTIONS"
    else pure generic
  where
    configured name =
      T.take 2000 . T.strip . T.replace "\\n" "\n" . maybe "" T.pack <$> lookupEnv name

publicPaymentRouteLabel :: PaymentRoute -> Maybe Text
publicPaymentRouteLabel route = case (routeProvider route, routeMethod route) of
  (Checkout.ProviderDatafast, MethodCard) -> Just "datafast"
  (Checkout.ProviderPayPal, MethodPayPalWallet) -> Just "paypal"
  (Checkout.ProviderPlaceToPay, MethodCard) -> Just "placetopay_card"
  (Checkout.ProviderPlaceToPay, MethodBankRedirect) ->
    Just "placetopay_bank_redirect"
  (Checkout.ProviderPlaceToPay, MethodDeunaQr) -> Just "placetopay_deuna_qr"
  (Checkout.ProviderPayPhone, MethodPayPhoneWallet) -> Just "payphone_wallet"
  (Checkout.ProviderPayPhone, MethodCard) -> Just "payphone_card"
  (Checkout.ProviderBankTransfer, MethodManualBankTransfer) ->
    Just "bank_transfer"
  _ -> Nothing

nonEmptyEnv :: String -> IO Bool
nonEmptyEnv name = maybe False (not . T.null . T.strip . T.pack) <$> lookupEnv name

minimumEnvLength :: Int -> String -> IO Bool
minimumEnvLength minimumLength name =
  maybe False ((>= minimumLength) . T.length . T.strip . T.pack) <$> lookupEnv name
