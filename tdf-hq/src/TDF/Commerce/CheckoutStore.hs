{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module TDF.Commerce.CheckoutStore
  ( CheckoutEnvironment(..)
  , CheckoutCreation(..)
  , CheckoutLineCreation(..)
  , CheckoutReference(..)
  , PaymentProvider(..)
  , PaymentOperation(..)
  , PaymentAttemptStage(..)
  , PaymentAttemptCreation(..)
  , PaymentAttemptReference(..)
  , ProviderBindingCreation(..)
  , VerifiedPayment(..)
  , resolveCheckoutEnvironment
  , checkoutEnvironmentText
  , paymentProviderText
  , paymentOperationText
  , createCheckout
  , createCheckoutWithTax
  , createHoldingCheckout
  , createCheckoutWithLines
  , loadCheckoutEnvironment
  , beginPaymentAttempt
  , bindProviderResource
  , recordPaymentFailure
  , recordPaymentCancellation
  , recordPaymentProcessing
  , recordManualPaymentSelection
  , recordVerifiedPayment
  , recordVerifiedPaymentOrReconcile
  , verifiedPaymentNeedsReconciliation
  , recordApprovedManualPayment
  , validateApprovedManualPayment
  , recordReconciliationException
  , recordUnmatchedCaptureException
  , providerEnabledForEnvironment
  , domainEnabledForEnvironment
  , capabilityEnabledForEnvironment
  ) where

import           Control.Monad (when)
import           Control.Monad.IO.Class (liftIO)
import           Data.Aeson (Value, encode, object, (.=))
import qualified Data.Aeson.Key as AesonKey
import qualified Data.ByteString.Lazy as BL
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (UTCTime)
import           Data.UUID (toText)
import           Data.UUID.V4 (nextRandom)
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawExecute, rawSql)
import           TDF.Commerce.Money (checkedCheckoutSubtotals)

data CheckoutEnvironment
  = CheckoutSandbox
  | CheckoutProduction
  deriving (Eq, Show)

newtype CheckoutReference = CheckoutReference
  { checkoutReferenceId :: Text
  } deriving (Eq, Show)

data CheckoutCreation = CheckoutCreation
  { ccDomainType       :: Text
  , ccDomainOrderId    :: Text
  , ccEnvironment      :: CheckoutEnvironment
  , ccCurrency         :: Text
  , ccAmountMinor      :: Int64
  , ccCustomerEmail    :: Text
  , ccLookupTokenHash  :: Text
  , ccIdempotencyKey   :: Text
  , ccExpiresAt        :: UTCTime
  , ccProductType      :: Text
  , ccProductId        :: Text
  , ccProductVersion   :: Text
  , ccDescription      :: Text
  , ccSnapshot         :: Value
  , ccCorrelationId    :: Text
  }

data CheckoutLineCreation = CheckoutLineCreation
  { clProductType    :: Text
  , clProductId      :: Text
  , clProductVersion :: Text
  , clDescription    :: Text
  , clQuantity       :: Int
  , clUnitAmountMinor :: Int64
  , clSnapshot       :: Value
  }

data PaymentProvider
  = ProviderDatafast
  | ProviderPayPal
  | ProviderPlaceToPay
  | ProviderPayPhone
  | ProviderStripe
  | ProviderBankTransfer
  | ProviderCash
  | ProviderPos
  | ProviderCardano
  deriving (Eq, Show)

data PaymentOperation
  = OperationCreate
  | OperationAuthorize
  | OperationCapture
  | OperationManualVerify
  deriving (Eq, Show)

data PaymentAttemptStage
  = AttemptCreated
  | AttemptRequiresCustomerAction
  | AttemptProcessing
  | AttemptSucceeded
  | AttemptFailed
  | AttemptRequiresReview
  deriving (Eq, Show)

data PaymentAttemptCreation = PaymentAttemptCreation
  { pacCheckout       :: CheckoutReference
  , pacProvider       :: PaymentProvider
  , pacEnvironment    :: CheckoutEnvironment
  , pacOperation      :: PaymentOperation
  , pacAmountMinor    :: Int64
  , pacCurrency       :: Text
  , pacMerchantRef    :: Text
  , pacIdempotencyKey :: Text
  , pacCreatedAt      :: UTCTime
  , pacCorrelationId  :: Text
  }

newtype PaymentAttemptReference = PaymentAttemptReference
  { paymentAttemptReferenceId :: Text
  } deriving (Eq, Show)

data ProviderBindingCreation = ProviderBindingCreation
  { pbcAttempt          :: PaymentAttemptReference
  , pbcCheckout         :: CheckoutReference
  , pbcProvider         :: PaymentProvider
  , pbcEnvironment      :: CheckoutEnvironment
  , pbcMerchantRef      :: Text
  , pbcResourceType     :: Text
  , pbcProviderResource :: Text
  , pbcResourcePath     :: Maybe Text
  , pbcOrderReference   :: Text
  , pbcAmountMinor      :: Int64
  , pbcCurrency         :: Text
  , pbcStage            :: PaymentAttemptStage
  , pbcOccurredAt       :: UTCTime
  , pbcCorrelationId    :: Text
  }

data VerifiedPayment = VerifiedPayment
  { vpAttempt          :: PaymentAttemptReference
  , vpCheckout         :: CheckoutReference
  , vpProvider         :: PaymentProvider
  , vpEnvironment      :: CheckoutEnvironment
  , vpMerchantRef      :: Text
  , vpResourceType     :: Text
  , vpProviderResource :: Text
  , vpProviderResourcePath :: Maybe Text
  , vpOrderReference   :: Text
  , vpProviderReference :: Text
  , vpAmountMinor      :: Int64
  , vpCurrency         :: Text
  , vpEvidence         :: Text
  , vpOccurredAt       :: UTCTime
  , vpCorrelationId    :: Text
  }

resolveCheckoutEnvironment :: Maybe String -> Either Text CheckoutEnvironment
resolveCheckoutEnvironment rawEnvironment =
  case fmap (T.toLower . T.strip . T.pack) rawEnvironment of
    Nothing -> Right CheckoutSandbox
    Just value
      | value `elem` ["sandbox", "test"] -> Right CheckoutSandbox
      | value `elem` ["production", "prod", "live"] -> Right CheckoutProduction
      | otherwise -> Left "COMMERCE_CHECKOUT_ENV must be sandbox or production"

checkoutEnvironmentText :: CheckoutEnvironment -> Text
checkoutEnvironmentText CheckoutSandbox = "sandbox"
checkoutEnvironmentText CheckoutProduction = "production"

paymentProviderText :: PaymentProvider -> Text
paymentProviderText provider = case provider of
  ProviderDatafast -> "datafast"
  ProviderPayPal -> "paypal"
  ProviderPlaceToPay -> "placetopay"
  ProviderPayPhone -> "payphone"
  ProviderStripe -> "stripe"
  ProviderBankTransfer -> "bank_transfer"
  ProviderCash -> "cash"
  ProviderPos -> "pos"
  ProviderCardano -> "cardano"

paymentOperationText :: PaymentOperation -> Text
paymentOperationText operation = case operation of
  OperationCreate -> "create"
  OperationAuthorize -> "authorize"
  OperationCapture -> "capture"
  OperationManualVerify -> "manual_verify"

paymentAttemptStageText :: PaymentAttemptStage -> Text
paymentAttemptStageText stage = case stage of
  AttemptCreated -> "created"
  AttemptRequiresCustomerAction -> "requires_customer_action"
  AttemptProcessing -> "processing"
  AttemptSucceeded -> "succeeded"
  AttemptFailed -> "failed"
  AttemptRequiresReview -> "requires_review"

createCheckout :: CheckoutCreation -> SqlPersistT IO CheckoutReference
createCheckout creation@CheckoutCreation{..} =
  createCheckoutWithLines creation
    [ CheckoutLineCreation
        { clProductType = ccProductType
        , clProductId = ccProductId
        , clProductVersion = ccProductVersion
        , clDescription = ccDescription
        , clQuantity = 1
        , clUnitAmountMinor = ccAmountMinor
        , clSnapshot = ccSnapshot
        }
    ]

-- | Create a checkout whose immutable price is known but whose customer has
-- not yet accepted the versioned quote. Provider attempts must remain blocked
-- until the domain explicitly advances this checkout to awaiting_payment.
createHoldingCheckout :: CheckoutCreation -> SqlPersistT IO CheckoutReference
createHoldingCheckout creation@CheckoutCreation{..} =
  createCheckoutWithInitialStatus "holding" creation
    [ CheckoutLineCreation
        { clProductType = ccProductType
        , clProductId = ccProductId
        , clProductVersion = ccProductVersion
        , clDescription = ccDescription
        , clQuantity = 1
        , clUnitAmountMinor = ccAmountMinor
        , clSnapshot = ccSnapshot
        }
    ]

createCheckoutWithLines
  :: CheckoutCreation
  -> [CheckoutLineCreation]
  -> SqlPersistT IO CheckoutReference
createCheckoutWithLines creation checkoutLines =
  createCheckoutWithInitialStatus "awaiting_payment" creation checkoutLines

createCheckoutWithInitialStatus
  :: Text
  -> CheckoutCreation
  -> [CheckoutLineCreation]
  -> SqlPersistT IO CheckoutReference
createCheckoutWithInitialStatus initialStatus =
  createCheckoutWithStatusAndTax initialStatus 0

-- | Create a single-line checkout whose payable total already contains
-- 'taxMinor' of value-added tax. The header records the taxable base and the
-- tax separately so that a provider adapter can report the tax breakdown; the
-- line snapshot and the payable total are unchanged.
createCheckoutWithTax :: Int64 -> CheckoutCreation -> SqlPersistT IO CheckoutReference
createCheckoutWithTax taxMinor creation@CheckoutCreation{..} =
  createCheckoutWithStatusAndTax "awaiting_payment" taxMinor creation
    [ CheckoutLineCreation
        { clProductType = ccProductType
        , clProductId = ccProductId
        , clProductVersion = ccProductVersion
        , clDescription = ccDescription
        , clQuantity = 1
        , clUnitAmountMinor = ccAmountMinor
        , clSnapshot = ccSnapshot
        }
    ]

createCheckoutWithStatusAndTax
  :: Text
  -> Int64
  -> CheckoutCreation
  -> [CheckoutLineCreation]
  -> SqlPersistT IO CheckoutReference
createCheckoutWithStatusAndTax initialStatus taxMinor CheckoutCreation{..} checkoutLines = do
  when (initialStatus `notElem` ["holding", "awaiting_payment"]) $
    fail "Canonical checkout initial status is invalid"
  when (taxMinor < 0 || taxMinor > ccAmountMinor) $
    fail "Canonical checkout tax must be between zero and the payable total"
  subtotals <- either (fail . T.unpack) pure $
    checkedCheckoutSubtotals ccAmountMinor
      [(clQuantity line, clUnitAmountMinor line) | line <- checkoutLines]
  checkoutId <- liftIO (toText <$> nextRandom)
  rawExecute
    "INSERT INTO commerce_checkout_session (\
    \ id, domain_type, domain_order_id, status, environment, currency,\
    \ subtotal_minor, tax_minor, total_minor, customer_email, lookup_token_hash,\
    \ idempotency_key, expires_at, created_at, updated_at\
    \) VALUES (?::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NOW(), NOW())"
    [ PersistText checkoutId
    , PersistText ccDomainType
    , PersistText ccDomainOrderId
    , PersistText initialStatus
    , PersistText (checkoutEnvironmentText ccEnvironment)
    , PersistText (normalizeCurrency ccCurrency)
    , PersistInt64 (ccAmountMinor - taxMinor)
    , PersistInt64 taxMinor
    , PersistInt64 ccAmountMinor
    , PersistText (T.toLower (T.strip ccCustomerEmail))
    , PersistText ccLookupTokenHash
    , PersistText ccIdempotencyKey
    , PersistUTCTime ccExpiresAt
    ]
  mapM_ (insertCheckoutLine checkoutId) (zip3 [1 :: Int64 ..] checkoutLines subtotals)
  insertAudit
    checkoutId
    "checkout_created"
    Nothing
    (Just initialStatus)
    "system"
    ccCorrelationId
    ccSnapshot
  pure (CheckoutReference checkoutId)

insertCheckoutLine
  :: Text
  -> (Int64, CheckoutLineCreation, Int64)
  -> SqlPersistT IO ()
insertCheckoutLine checkoutId (lineNumber, CheckoutLineCreation{..}, subtotal) = do
  rawExecute
    "INSERT INTO commerce_checkout_line_item (\
    \ checkout_id, line_number, product_type, product_id, product_version,\
    \ description, quantity, unit_amount_minor, subtotal_minor, total_minor, snapshot\
    \) VALUES (?::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?::jsonb)"
    [ PersistText checkoutId
    , PersistInt64 lineNumber
    , PersistText clProductType
    , PersistText clProductId
    , PersistText clProductVersion
    , PersistText clDescription
    , PersistInt64 (fromIntegral clQuantity)
    , PersistInt64 clUnitAmountMinor
    , PersistInt64 subtotal
    , PersistInt64 subtotal
    , PersistText (jsonText clSnapshot)
    ]

loadCheckoutEnvironment
  :: CheckoutReference
  -> SqlPersistT IO (Either Text CheckoutEnvironment)
loadCheckoutEnvironment checkout = do
  rows <- rawSql
    "SELECT environment FROM commerce_checkout_session WHERE id = ?::uuid"
    [PersistText (checkoutReferenceId checkout)]
  pure $ case rows of
    [Single environment]
      | (environment :: Text) == "sandbox" -> Right CheckoutSandbox
      | environment == "production" -> Right CheckoutProduction
      | otherwise -> Left "Canonical checkout environment is invalid"
    [] -> Left "Canonical checkout was not found"
    _ -> Left "Canonical checkout environment is invalid or ambiguous"

beginPaymentAttempt
  :: PaymentAttemptCreation
  -> SqlPersistT IO (Either Text PaymentAttemptReference)
beginPaymentAttempt PaymentAttemptCreation{..}
  | pacAmountMinor <= 0 = pure (Left "Payment attempt amount must be positive")
  | otherwise = do
      attemptId <- liftIO (toText <$> nextRandom)
      created <- rawSql
        "INSERT INTO commerce_payment_attempt (\
        \ id, checkout_id, provider, environment, operation, status, amount_minor,\
        \ currency, merchant_account_ref, idempotency_key, created_at, updated_at\
        \) VALUES (?::uuid, ?::uuid, ?, ?, ?, 'created', ?, ?, ?, ?, ?, ?)\
        \ ON CONFLICT (provider, merchant_account_ref, operation, idempotency_key)\
        \ DO NOTHING RETURNING id::text"
        [ PersistText attemptId
        , PersistText (checkoutReferenceId pacCheckout)
        , PersistText (paymentProviderText pacProvider)
        , PersistText (checkoutEnvironmentText pacEnvironment)
        , PersistText (paymentOperationText pacOperation)
        , PersistInt64 pacAmountMinor
        , PersistText (normalizeCurrency pacCurrency)
        , PersistText pacMerchantRef
        , PersistText pacIdempotencyKey
        , PersistUTCTime pacCreatedAt
        , PersistUTCTime pacCreatedAt
        ]
      case created of
        [Single newAttemptId] -> do
          insertAudit
            (checkoutReferenceId pacCheckout)
            "payment_attempt_created"
            Nothing
            Nothing
            (paymentProviderText pacProvider)
            pacCorrelationId
            (attemptMetadata newAttemptId pacProvider pacOperation)
          pure (Right (PaymentAttemptReference newAttemptId))
        [] -> do
          existing <- rawSql
            "SELECT id::text FROM commerce_payment_attempt\
            \ WHERE checkout_id = ?::uuid AND provider = ? AND environment = ?\
            \ AND operation = ? AND amount_minor = ? AND currency = ?\
            \ AND merchant_account_ref = ? AND idempotency_key = ?"
            [ PersistText (checkoutReferenceId pacCheckout)
            , PersistText (paymentProviderText pacProvider)
            , PersistText (checkoutEnvironmentText pacEnvironment)
            , PersistText (paymentOperationText pacOperation)
            , PersistInt64 pacAmountMinor
            , PersistText (normalizeCurrency pacCurrency)
            , PersistText pacMerchantRef
            , PersistText pacIdempotencyKey
            ]
          case existing of
            [Single existingAttemptId] ->
              pure (Right (PaymentAttemptReference existingAttemptId))
            _ -> pure (Left "Payment idempotency key conflicts with another immutable attempt")
        _ -> pure (Left "Payment attempt idempotency lookup was ambiguous")

bindProviderResource
  :: ProviderBindingCreation
  -> SqlPersistT IO (Either Text ())
bindProviderResource binding@ProviderBindingCreation{..}
  | not (validProviderReference pbcProviderResource) =
      pure (Left "Provider resource reference is invalid")
  | T.null (T.strip pbcOrderReference) =
      pure (Left "Provider merchant order reference is required")
  | pbcStage `notElem` [AttemptRequiresCustomerAction, AttemptProcessing] =
      pure (Left "Provider resource binding requires a pending payment stage")
  | otherwise = do
      locked <- rawSql
        "SELECT attempt.id::text FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
        \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid FOR UPDATE OF checkout,attempt"
        [ PersistText (checkoutReferenceId pbcCheckout)
        , PersistText (paymentAttemptReferenceId pbcAttempt)
        ] :: SqlPersistT IO [Single Text]
      if locked == [Single (paymentAttemptReferenceId pbcAttempt)]
        then bindProviderResourceInTransaction binding
        else pure (Left "Provider resource does not match its checkout and attempt")

bindProviderResourceInTransaction :: ProviderBindingCreation -> SqlPersistT IO (Either Text ())
bindProviderResourceInTransaction ProviderBindingCreation{..} = do
  bindingId <- liftIO (toText <$> nextRandom)
  created <- (rawSql
    "INSERT INTO commerce_provider_binding (\
    \ id, payment_attempt_id, provider, environment, merchant_account_ref,\
    \ resource_type, provider_resource_id, provider_resource_path, merchant_reference,\
    \ amount_minor, currency, created_at\
    \) VALUES (?::uuid, ?::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)\
    \ ON CONFLICT (provider, environment, merchant_account_ref, resource_type, provider_resource_id)\
    \ DO NOTHING RETURNING id::text"
    [ PersistText bindingId
    , PersistText (paymentAttemptReferenceId pbcAttempt)
    , PersistText (paymentProviderText pbcProvider)
    , PersistText (checkoutEnvironmentText pbcEnvironment)
    , PersistText pbcMerchantRef
    , PersistText pbcResourceType
    , PersistText pbcProviderResource
    , maybe PersistNull PersistText pbcResourcePath
    , PersistText pbcOrderReference
    , PersistInt64 pbcAmountMinor
    , PersistText (normalizeCurrency pbcCurrency)
    , PersistUTCTime pbcOccurredAt
    ] :: SqlPersistT IO [Single Text])
  bindingMatches <- case created of
    [_] -> pure True
    [] -> do
      rows <- rawSql
        "SELECT EXISTS (\
        \ SELECT 1 FROM commerce_provider_binding binding\
        \ WHERE binding.payment_attempt_id = ?::uuid AND binding.provider = ?\
        \ AND binding.environment = ? AND binding.merchant_account_ref = ?\
        \ AND binding.resource_type = ? AND binding.provider_resource_id = ?\
        \ AND binding.provider_resource_path IS NOT DISTINCT FROM ?\
        \ AND binding.merchant_reference = ? AND binding.amount_minor = ?\
        \ AND binding.currency = ?)"
        [ PersistText (paymentAttemptReferenceId pbcAttempt)
        , PersistText (paymentProviderText pbcProvider)
        , PersistText (checkoutEnvironmentText pbcEnvironment)
        , PersistText pbcMerchantRef
        , PersistText pbcResourceType
        , PersistText pbcProviderResource
        , maybe PersistNull PersistText pbcResourcePath
        , PersistText pbcOrderReference
        , PersistInt64 pbcAmountMinor
        , PersistText (normalizeCurrency pbcCurrency)
        ]
      pure (rows == [Single True])
    _ -> pure False
  if not bindingMatches
    then pure (Left "Provider resource conflicts with an immutable binding")
    else do
      -- A resource binding is not authority to reopen terminal attempts or
      -- regress processing to customer action. Exact replays are read-only.
      advanced <- rawSql
        "UPDATE commerce_payment_attempt SET status = ?, updated_at = ?\
        \ WHERE id = ?::uuid AND checkout_id = ?::uuid\
        \ AND (status = 'created' OR (status = 'requires_customer_action' AND ? = 'processing'))\
        \ RETURNING id::text"
        [ PersistText (paymentAttemptStageText pbcStage)
        , PersistUTCTime pbcOccurredAt
        , PersistText (paymentAttemptReferenceId pbcAttempt)
        , PersistText (checkoutReferenceId pbcCheckout)
        , PersistText (paymentAttemptStageText pbcStage)
        ] :: SqlPersistT IO [Single Text]
      let checkoutStatus = case pbcStage of
            AttemptProcessing -> "processing"
            _ -> "awaiting_payment"
      when (not (null advanced)) $ rawExecute
        "UPDATE commerce_checkout_session SET status = ?, updated_at = ?\
        \ WHERE id = ?::uuid AND status NOT IN (\
        \ 'paid','cancelled','expired','partially_refunded','refunded','disputed','chargeback')"
        [ PersistText checkoutStatus
        , PersistUTCTime pbcOccurredAt
        , PersistText (checkoutReferenceId pbcCheckout)
        ]
      when (not (null created)) $ do
        currentStatuses <- rawSql
          "SELECT status FROM commerce_checkout_session WHERE id = ?::uuid"
          [PersistText (checkoutReferenceId pbcCheckout)]
        let currentCheckoutStatus = case currentStatuses of
              [Single status] -> Just status
              _ -> Nothing
        insertAudit
          (checkoutReferenceId pbcCheckout)
          "provider_resource_bound"
          Nothing
          currentCheckoutStatus
          (paymentProviderText pbcProvider)
          pbcCorrelationId
          (bindingMetadata pbcResourceType pbcProviderResource)
      pure (Right ())

recordPaymentFailure
  :: CheckoutReference
  -> PaymentAttemptReference
  -> PaymentProvider
  -> Text
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordPaymentFailure checkout attempt provider failureCode correlationId occurredAt = do
  -- Use the same checkout-before-attempt order as payment admission. In
  -- particular, capture uncertainty must not commit behind a stale rail guard.
  _ <- rawSql "SELECT id::text FROM commerce_checkout_session WHERE id = ?::uuid FOR UPDATE"
    [PersistText (checkoutReferenceId checkout)] :: SqlPersistT IO [Single Text]
  rawExecute
    "UPDATE commerce_payment_attempt\
    \ SET status = 'failed', failure_code = ?, failure_summary = ?, updated_at = ?\
    \ WHERE id = ?::uuid AND checkout_id = ?::uuid AND status <> 'succeeded'"
    [ PersistText (T.take 120 failureCode)
    , PersistText "Provider operation failed; inspect redacted operational logs."
    , PersistUTCTime occurredAt
    , PersistText (paymentAttemptReferenceId attempt)
    , PersistText (checkoutReferenceId checkout)
    ]
  rawExecute
    "UPDATE commerce_checkout_session SET status = 'failed', updated_at = ?\
    \ WHERE id = ?::uuid AND status IN ('awaiting_payment','processing')"
    [PersistUTCTime occurredAt, PersistText (checkoutReferenceId checkout)]
  insertAudit
    (checkoutReferenceId checkout)
    "payment_attempt_failed"
    Nothing
    (Just "failed")
    (paymentProviderText provider)
    correlationId
    (objectText "failure_code" (T.take 120 failureCode))

-- A provider-confirmed cancellation closes the attempt, not the order. Keep
-- an active checkout retryable; never reopen a closed checkout. Call only for
-- the first authoritative outcome, after the canonical intent transition.
recordPaymentCancellation
  :: CheckoutReference -> PaymentAttemptReference -> PaymentProvider
  -> Text -> UTCTime -> SqlPersistT IO ()
recordPaymentCancellation checkout attempt provider correlationId occurredAt = do
  rawExecute
    "UPDATE commerce_payment_attempt SET status='cancelled',\
    \ failure_code='provider_cancelled',failure_summary='Provider confirmed no completed charge.',\
    \ updated_at=? WHERE id=?::uuid AND checkout_id=?::uuid AND status <> 'succeeded'"
    [PersistUTCTime occurredAt, PersistText (paymentAttemptReferenceId attempt),
      PersistText (checkoutReferenceId checkout)]
  rawExecute
    "UPDATE commerce_checkout_session SET status='failed',updated_at=?\
    \ WHERE id=?::uuid AND status IN ('awaiting_payment','processing')"
    [PersistUTCTime occurredAt, PersistText (checkoutReferenceId checkout)]
  insertAudit (checkoutReferenceId checkout) "payment_attempt_cancelled"
    Nothing (Just "cancelled") (paymentProviderText provider) correlationId
    (objectText "failure_code" "provider_cancelled")

recordPaymentProcessing
  :: CheckoutReference
  -> PaymentAttemptReference
  -> PaymentProvider
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordPaymentProcessing checkout attempt provider correlationId occurredAt = do
  rawExecute
    "UPDATE commerce_payment_attempt SET status = 'processing', updated_at = ?\
    \ WHERE id = ?::uuid AND checkout_id = ?::uuid AND status <> 'succeeded'"
    [ PersistUTCTime occurredAt
    , PersistText (paymentAttemptReferenceId attempt)
    , PersistText (checkoutReferenceId checkout)
    ]
  rawExecute
    "UPDATE commerce_checkout_session SET status = 'processing', updated_at = ?\
    \ WHERE id = ?::uuid AND status IN ('awaiting_payment','processing','failed')"
    [PersistUTCTime occurredAt, PersistText (checkoutReferenceId checkout)]
  insertAudit
    (checkoutReferenceId checkout)
    "payment_processing"
    Nothing
    (Just "processing")
    (paymentProviderText provider)
    correlationId
    (objectText "attempt_id" (paymentAttemptReferenceId attempt))

recordManualPaymentSelection
  :: CheckoutReference
  -> PaymentAttemptReference
  -> PaymentProvider
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordManualPaymentSelection checkout attempt provider correlationId occurredAt = do
  rawExecute
    "UPDATE commerce_payment_attempt SET status = 'requires_review', updated_at = ?\
    \ WHERE id = ?::uuid AND checkout_id = ?::uuid AND status <> 'succeeded'"
    [ PersistUTCTime occurredAt
    , PersistText (paymentAttemptReferenceId attempt)
    , PersistText (checkoutReferenceId checkout)
    ]
  rawExecute
    "INSERT INTO commerce_manual_payment_evidence (\
    \ checkout_id, payment_attempt_id, status\
    \) VALUES (?::uuid, ?::uuid, 'awaiting_evidence')\
    \ ON CONFLICT (payment_attempt_id) DO NOTHING"
    [ PersistText (checkoutReferenceId checkout)
    , PersistText (paymentAttemptReferenceId attempt)
    ]
  rawExecute
    "UPDATE commerce_checkout_session SET status = 'awaiting_payment', updated_at = ?\
    \ WHERE id = ?::uuid AND status IN ('awaiting_payment','failed')"
    [PersistUTCTime occurredAt, PersistText (checkoutReferenceId checkout)]
  insertAudit
    (checkoutReferenceId checkout)
    "manual_payment_selected"
    Nothing
    (Just "awaiting_payment")
    "customer"
    correlationId
    (objectText "provider" (paymentProviderText provider))

-- | PAY-CAPTURE-RECON-001: admit an authoritative provider payment, or leave
-- an open reconciliation exception for it in the same transaction. Money the
-- provider reports as captured is never only an error response: it is either
-- a verified checkout payment or an open exception (deduplicated by the open
-- reconciliation fingerprint). Non-authoritative evidence is not money and
-- records nothing.
recordVerifiedPaymentOrReconcile :: VerifiedPayment -> SqlPersistT IO (Either Text Bool)
recordVerifiedPaymentOrReconcile payment@VerifiedPayment{..} = do
  result <- recordVerifiedPayment payment
  when (verifiedPaymentNeedsReconciliation payment result) $
    recordReconciliationException vpProvider vpEnvironment vpMerchantRef
      "verified_payment_not_admitted" vpOrderReference vpProviderResource
      vpAmountMinor Nothing vpCurrency vpOccurredAt
  pure result

-- | The pure decision of 'recordVerifiedPaymentOrReconcile'.
verifiedPaymentNeedsReconciliation :: VerifiedPayment -> Either Text Bool -> Bool
verifiedPaymentNeedsReconciliation VerifiedPayment{..} result =
  vpEvidence `elem` ["server_to_server", "signature_verified_webhook"]
    && vpAmountMinor > 0
    && either (const True) (const False) result

recordVerifiedPayment :: VerifiedPayment -> SqlPersistT IO (Either Text Bool)
recordVerifiedPayment payment@VerifiedPayment{..}
  | vpEvidence `notElem` ["server_to_server", "signature_verified_webhook"] =
      pure (Left "Payment evidence is not authoritative")
  | vpAmountMinor <= 0 = pure (Left "Verified amount must be positive")
  | otherwise = do
      paymentStates <- (rawSql
        "SELECT checkout.status, attempt.status, checkout.paid_minor = checkout.total_minor,\
        \ checkout.paid_minor = 0 AND checkout.refunded_minor = 0\
        \ FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt\
        \   ON attempt.checkout_id = checkout.id\
        \ JOIN commerce_provider_binding binding\
        \   ON binding.payment_attempt_id = attempt.id\
        \ WHERE checkout.id = ?::uuid AND attempt.id = ?::uuid\
        \ AND checkout.domain_order_id = ?\
        \ AND checkout.environment = ? AND attempt.environment = checkout.environment\
        \ AND checkout.total_minor = ? AND attempt.amount_minor = checkout.total_minor\
        \ AND checkout.currency = ? AND attempt.currency = checkout.currency\
        \ AND attempt.provider = ? AND attempt.merchant_account_ref = ?\
        \ AND binding.provider = attempt.provider\
        \ AND binding.environment = attempt.environment\
        \ AND binding.merchant_account_ref = attempt.merchant_account_ref\
        \ AND binding.resource_type = ? AND binding.provider_resource_id = ?\
        \ AND binding.provider_resource_path IS NOT DISTINCT FROM ?\
        \ AND binding.merchant_reference = ?\
        \ AND binding.amount_minor = checkout.total_minor\
        \ AND binding.currency = checkout.currency\
        \ AND checkout.status IN ('awaiting_payment','processing','failed','paid',\
        \ 'partially_refunded','refunded','disputed','chargeback')\
        \ FOR UPDATE OF checkout, attempt"
        [ PersistText (checkoutReferenceId vpCheckout)
        , PersistText (paymentAttemptReferenceId vpAttempt)
        , PersistText vpOrderReference
        , PersistText (checkoutEnvironmentText vpEnvironment)
        , PersistInt64 vpAmountMinor
        , PersistText (normalizeCurrency vpCurrency)
        , PersistText (paymentProviderText vpProvider)
        , PersistText vpMerchantRef
        , PersistText vpResourceType
        , PersistText vpProviderResource
        , maybe PersistNull PersistText vpProviderResourcePath
        , PersistText vpProviderReference
        ] :: SqlPersistT IO [(Single Text, Single Text, Single Bool, Single Bool)])
      case paymentStates of
        [(Single currentStatus, Single attemptStatus, Single fullyPaid, Single unpaid)] ->
          completeVerifiedPayment payment currentStatus attemptStatus fullyPaid unpaid
        [] -> pure (Left "Verified payment does not match the stored checkout and provider binding")
        _ -> pure (Left "Verified payment matched multiple immutable bindings")

-- | Finalize a manual settlement only after an independently reviewed evidence
-- row and its immutable provider binding agree with the checkout. Customer
-- submission alone can never reach this function's success path.
recordApprovedManualPayment :: VerifiedPayment -> SqlPersistT IO (Either Text Bool)
recordApprovedManualPayment payment@VerifiedPayment{..}
  | Left validationError <- validateApprovedManualPayment payment =
      pure (Left validationError)
  | otherwise = do
      paymentStates <- (rawSql
        "SELECT checkout.status, attempt.status, checkout.paid_minor = checkout.total_minor,\
        \ checkout.paid_minor = 0 AND checkout.refunded_minor = 0\
        \ FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id = checkout.id\
        \ JOIN commerce_provider_binding binding ON binding.payment_attempt_id = attempt.id\
        \ JOIN commerce_manual_payment_evidence evidence\
        \   ON evidence.checkout_id = checkout.id\
        \  AND evidence.payment_attempt_id = attempt.id\
        \ WHERE checkout.id = ?::uuid AND attempt.id = ?::uuid\
        \ AND checkout.domain_order_id = ?\
        \ AND checkout.environment = ? AND attempt.environment = checkout.environment\
        \ AND checkout.total_minor = ? AND attempt.amount_minor = checkout.total_minor\
        \ AND checkout.currency = ? AND attempt.currency = checkout.currency\
        \ AND attempt.provider = ? AND attempt.operation = 'manual_verify'\
        \ AND attempt.merchant_account_ref = ?\
        \ AND binding.provider = attempt.provider\
        \ AND binding.environment = attempt.environment\
        \ AND binding.merchant_account_ref = attempt.merchant_account_ref\
        \ AND binding.resource_type = 'manual_evidence'\
        \ AND binding.provider_resource_id = evidence.id::text\
        \ AND binding.provider_resource_id = ?\
        \ AND binding.provider_resource_path IS NOT DISTINCT FROM ?\
        \ AND binding.merchant_reference = ?\
        \ AND binding.amount_minor = checkout.total_minor\
        \ AND binding.currency = checkout.currency\
        \ AND evidence.status = 'approved'\
        \ AND evidence.submitted_amount_minor = checkout.total_minor\
        \ AND evidence.currency = checkout.currency\
        \ AND evidence.submitted_by IS NOT NULL\
        \ AND evidence.reviewed_by IS NOT NULL\
        \ AND evidence.reviewed_by <> evidence.submitted_by\
        \ AND evidence.reviewed_at IS NOT NULL\
        \ AND checkout.status IN ('awaiting_payment','processing','failed','paid',\
        \ 'partially_refunded','refunded','disputed','chargeback')\
        \ FOR UPDATE OF checkout, attempt, evidence"
        [ PersistText (checkoutReferenceId vpCheckout)
        , PersistText (paymentAttemptReferenceId vpAttempt)
        , PersistText vpOrderReference
        , PersistText (checkoutEnvironmentText vpEnvironment)
        , PersistInt64 vpAmountMinor
        , PersistText (normalizeCurrency vpCurrency)
        , PersistText (paymentProviderText vpProvider)
        , PersistText vpMerchantRef
        , PersistText vpProviderResource
        , maybe PersistNull PersistText vpProviderResourcePath
        , PersistText vpProviderReference
        ] :: SqlPersistT IO [(Single Text, Single Text, Single Bool, Single Bool)])
      case paymentStates of
        [(Single currentStatus, Single attemptStatus, Single fullyPaid, Single unpaid)] ->
          completeVerifiedPayment payment currentStatus attemptStatus fullyPaid unpaid
        [] -> pure (Left "Approved manual payment does not match immutable evidence and binding")
        _ -> pure (Left "Approved manual payment matched multiple immutable evidence rows")

validateApprovedManualPayment :: VerifiedPayment -> Either Text ()
validateApprovedManualPayment VerifiedPayment{..}
  | vpEvidence /= "staff_verified_manual" =
      Left "Manual payment evidence is not staff verified"
  | vpProvider `notElem` [ProviderBankTransfer, ProviderCash, ProviderPos] =
      Left "Manual payment provider is invalid"
  | vpResourceType /= "manual_evidence" =
      Left "Manual payment binding type is invalid"
  | vpAmountMinor <= 0 = Left "Verified amount must be positive"
  | otherwise = Right ()

completeVerifiedPayment
  :: VerifiedPayment
  -> Text
  -> Text
  -> Bool
  -> Bool
  -> SqlPersistT IO (Either Text Bool)
completeVerifiedPayment payment@VerifiedPayment{..} currentStatus attemptStatus fullyPaid unpaid = do
  ledgerStatus <- existingLedgerStatus vpAttempt
  receiptMatch <- existingReceiptMatch payment
  case ledgerStatus of
    Just status | status /= "posted" ->
      pure (Left "Existing payment ledger transaction is not posted")
    _ | receiptMatch == Just False ->
      pure (Left "Existing payment receipt conflicts with verified payment")
    _ | currentStatus `elem` ["paid", "partially_refunded", "refunded", "disputed", "chargeback"] ->
      -- An original capture remains historical evidence after a refund/dispute.
      -- Acknowledging it must not update timestamps, reopen fulfillment, clear
      -- refunds or reissue a voided receipt. Partial legacy evidence needs review.
      pure $ if fullyPaid && attemptStatus == "succeeded"
          && ledgerStatus == Just "posted" && receiptMatch == Just True
        then Right False
        else Left "Existing captured payment requires reconciliation"
    _ | not unpaid || attemptStatus == "succeeded" || ledgerStatus /= Nothing || receiptMatch /= Nothing ->
      pure (Left "Existing payment evidence requires reconciliation")
    _ -> do
      rawExecute
        "UPDATE commerce_payment_attempt\
        \ SET status = 'succeeded', failure_code = NULL, failure_summary = NULL, updated_at = ?\
        \ WHERE id = ?::uuid"
        [PersistUTCTime vpOccurredAt, PersistText (paymentAttemptReferenceId vpAttempt)]
      rawExecute
        "UPDATE commerce_checkout_session\
        \ SET status = 'paid', paid_minor = total_minor, paid_at = COALESCE(paid_at, ?), updated_at = ?\
        \ WHERE id = ?::uuid"
        [ PersistUTCTime vpOccurredAt
        , PersistUTCTime vpOccurredAt
        , PersistText (checkoutReferenceId vpCheckout)
        ]
      when (ledgerStatus == Nothing) (postPaymentLedger payment)
      ensurePaymentReceipt payment
      let newlyPaid = currentStatus /= "paid"
      when newlyPaid $
        insertAudit
          (checkoutReferenceId vpCheckout)
          "payment_verified"
          (Just currentStatus)
          (Just "paid")
          (paymentProviderText vpProvider)
          vpCorrelationId
          (objectText "evidence" vpEvidence)
      pure (Right newlyPaid)

recordReconciliationException
  :: PaymentProvider
  -> CheckoutEnvironment
  -> Text
  -> Text
  -> Text
  -> Text
  -> Int64
  -> Maybe Int64
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordReconciliationException provider environment merchantRef exceptionType internalRef providerRef expectedAmount =
  recordReconciliationExceptionWithExpected provider environment merchantRef exceptionType internalRef providerRef (Just expectedAmount)

-- A verified external change can precede any local capture binding. Preserve a
-- durable capture-scoped fence independently of the inbox's finite retry budget.
-- The expected amount is unknown, not an invented zero or a financial posting.
recordUnmatchedCaptureException
  :: PaymentProvider -> CheckoutEnvironment -> Text -> Text -> Text -> Int64
  -> Text -> UTCTime -> SqlPersistT IO ()
recordUnmatchedCaptureException provider environment merchantRef exceptionType captureId actualAmount =
  recordReconciliationExceptionWithExpected provider environment merchantRef exceptionType
    ("unmatched-capture:" <> captureId) captureId Nothing (Just actualAmount)

recordReconciliationExceptionWithExpected
  :: PaymentProvider -> CheckoutEnvironment -> Text -> Text -> Text -> Text
  -> Maybe Int64 -> Maybe Int64 -> Text -> UTCTime -> SqlPersistT IO ()
recordReconciliationExceptionWithExpected provider environment merchantRef exceptionType internalRef providerRef expectedAmount actualAmount currency detectedAt = do
  exceptionId <- liftIO (toText <$> nextRandom)
  rawExecute
    "INSERT INTO commerce_reconciliation_exception (\
    \ id, provider, environment, merchant_account_ref, exception_type,\
    \ internal_reference, provider_reference, expected_amount_minor,\
    \ actual_amount_minor, currency, status, detected_at\
    \) VALUES (?::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'open', ?)\
    \ ON CONFLICT DO NOTHING"
    [ PersistText exceptionId
    , PersistText (paymentProviderText provider)
    , PersistText (checkoutEnvironmentText environment)
    , PersistText merchantRef
    , PersistText (T.take 120 exceptionType)
    , PersistText internalRef
    , PersistText providerRef
    , maybe PersistNull PersistInt64 expectedAmount
    , maybe PersistNull PersistInt64 actualAmount
    , PersistText (normalizeCurrency currency)
    , PersistUTCTime detectedAt
    ]

providerEnabledForEnvironment
  :: CheckoutEnvironment
  -> PaymentProvider
  -> SqlPersistT IO Bool
providerEnabledForEnvironment CheckoutSandbox _ = pure True
providerEnabledForEnvironment CheckoutProduction provider = do
  rows <- rawSql
    "SELECT enabled FROM revenue_feature_flag\
    \ WHERE flag_key = ? AND environment = 'production'"
    [PersistText ("checkout." <> paymentProviderText provider)]
  pure (rows == [Single True])

domainEnabledForEnvironment
  :: CheckoutEnvironment
  -> Text
  -> SqlPersistT IO Bool
domainEnabledForEnvironment CheckoutSandbox _ = pure True
domainEnabledForEnvironment CheckoutProduction domainKey = do
  rows <- rawSql
    "SELECT enabled FROM revenue_feature_flag\
    \ WHERE flag_key = ? AND environment = 'production'"
    [PersistText ("commerce." <> domainKey)]
  pure (rows == [Single True])

capabilityEnabledForEnvironment
  :: CheckoutEnvironment
  -> Text
  -> SqlPersistT IO Bool
capabilityEnabledForEnvironment CheckoutSandbox _ = pure True
capabilityEnabledForEnvironment CheckoutProduction flagKey = do
  rows <- rawSql
    "SELECT enabled FROM revenue_feature_flag\
    \ WHERE flag_key = ? AND environment = 'production'"
    [PersistText flagKey]
  pure (rows == [Single True])

postPaymentLedger :: VerifiedPayment -> SqlPersistT IO ()
postPaymentLedger VerifiedPayment{..} = do
  ledgerId <- liftIO (toText <$> nextRandom)
  domainRows <- (rawSql
    "SELECT domain_type FROM commerce_checkout_session WHERE id = ?::uuid"
    [PersistText (checkoutReferenceId vpCheckout)]
    :: SqlPersistT IO [Single Text])
  let eventTicketCheckout = domainRows == [Single "event_ticket_order"]
  rawExecute
    "INSERT INTO commerce_ledger_transaction (\
    \ id, transaction_type, source_type, source_id, status, effective_at,\
    \ correlation_id, created_by\
    \) VALUES (?::uuid, 'payment_capture', 'payment_attempt', ?, 'draft', ?, ?, ?)"
    [ PersistText ledgerId
    , PersistText (paymentAttemptReferenceId vpAttempt)
    , PersistUTCTime vpOccurredAt
    , PersistText vpCorrelationId
    , PersistText (paymentProviderText vpProvider <> "_server_verification")
    ]
  rawExecute
    "INSERT INTO commerce_ledger_entry (\
    \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
    \) SELECT ?::uuid, ?, domain_type, domain_order_id, currency, total_minor,\
    \ 'Verified provider payment' FROM commerce_checkout_session WHERE id = ?::uuid"
    [ PersistText ledgerId
    , PersistText ("cash." <> paymentProviderText vpProvider)
    , PersistText (checkoutReferenceId vpCheckout)
    ]
  case domainRows of
    [Single "event_ticket_order"] -> rawExecute
      "INSERT INTO commerce_ledger_entry (\
      \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
      \) SELECT ?::uuid, 'revenue.event_ticket_order', checkout.domain_type,\
      \ checkout.domain_order_id, checkout.currency, -runtime.platform_fee_minor,\
      \ 'Ticket platform fees recognized on verified payment'\
      \ FROM commerce_checkout_session checkout\
      \ JOIN event_ticket_checkout_runtime runtime ON runtime.checkout_id = checkout.id\
      \ WHERE checkout.id = ?::uuid AND runtime.platform_fee_minor > 0"
      [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
    [Single "artist_tip"] -> rawExecute
      "INSERT INTO commerce_ledger_entry (\
      \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
      \) SELECT ?::uuid, part.account_code, 'artist_tip', tip.id::text, tip.currency,\
      \ -part.amount_minor, part.memo FROM artist_tip_charge tip\
      \ JOIN commerce_checkout_session checkout ON checkout.id=tip.checkout_id\
      \ CROSS JOIN LATERAL (VALUES\
      \ ('revenue.artist_tip',tip.platform_fee_minor,'Platform share of verified tip'),\
      \ ('liability.artist_payable',tip.artist_amount_minor,'Artist share of verified tip'),\
      \ ('liability.processing_fee_payable',tip.processing_fee_minor,'Processor share of verified tip')\
      \ ) AS part(account_code,amount_minor,memo)\
      \ WHERE checkout.id=?::uuid AND checkout.domain_order_id=tip.id::text\
      \ AND checkout.currency=tip.currency AND checkout.total_minor=tip.amount_minor\
      \ AND tip.status='paid' AND part.amount_minor>0"
      [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
    _ -> rawExecute
      "INSERT INTO commerce_ledger_entry (\
      \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
      \) SELECT ?::uuid, 'revenue.' || domain_type, domain_type, domain_order_id,\
      \ currency,\
      \ -CASE WHEN domain_type = 'marketplace_rental' THEN COALESCE((\
      \   SELECT rental_charge_usd_cents FROM marketplace_rental_order_runtime\
      \   WHERE order_id::text = domain_order_id\
      \ ), total_minor) ELSE total_minor END,\
      \ 'Revenue recognized on verified payment'\
      \ FROM commerce_checkout_session WHERE id = ?::uuid"
      [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
  rawExecute
    "INSERT INTO commerce_ledger_entry (\
    \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
    \) SELECT ?::uuid, 'liability.marketplace_rental_deposit', checkout.domain_type,\
    \ checkout.domain_order_id, checkout.currency, -runtime.security_deposit_usd_cents,\
    \ 'Refundable rental deposit collected'\
    \ FROM commerce_checkout_session checkout\
    \ JOIN marketplace_rental_order_runtime runtime\
    \   ON runtime.checkout_id = checkout.id\
    \ WHERE checkout.id = ?::uuid AND runtime.security_deposit_usd_cents > 0"
    [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
  when eventTicketCheckout $ do
    rawExecute
      "INSERT INTO commerce_ledger_entry (\
      \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
      \) SELECT ?::uuid, 'liability.event_organizer_payable', checkout.domain_type,\
      \ checkout.domain_order_id, checkout.currency, -runtime.organizer_payable_minor,\
      \ 'Organizer proceeds accrued; not yet settled'\
      \ FROM commerce_checkout_session checkout\
      \ JOIN event_ticket_checkout_runtime runtime\
      \   ON runtime.checkout_id = checkout.id\
      \ WHERE checkout.id = ?::uuid AND runtime.organizer_payable_minor > 0"
      [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
    rawExecute
      "INSERT INTO commerce_ledger_entry (\
      \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
      \) SELECT ?::uuid, 'liability.sales_tax', checkout.domain_type,\
      \ checkout.domain_order_id, checkout.currency, -runtime.tax_minor,\
      \ 'Ticket tax collected pending configured invoicing and remittance'\
      \ FROM commerce_checkout_session checkout\
      \ JOIN event_ticket_checkout_runtime runtime\
      \   ON runtime.checkout_id = checkout.id\
      \ WHERE checkout.id = ?::uuid AND runtime.tax_minor > 0"
      [PersistText ledgerId, PersistText (checkoutReferenceId vpCheckout)]
  rawExecute
    "UPDATE commerce_ledger_transaction SET status = 'posted' WHERE id = ?::uuid"
    [PersistText ledgerId]

ensurePaymentReceipt :: VerifiedPayment -> SqlPersistT IO ()
ensurePaymentReceipt VerifiedPayment{..} = do
  receiptId <- liftIO (toText <$> nextRandom)
  rawExecute
    "INSERT INTO commerce_receipt (\
    \ id, checkout_id, receipt_number, kind, adapter, external_reference,\
    \ amount_minor, currency, issued_at\
    \) VALUES (?::uuid, ?::uuid, ?, 'payment_receipt', ?, ?, ?, ?, ?)\
    \ ON CONFLICT DO NOTHING"
    [ PersistText receiptId
    , PersistText (checkoutReferenceId vpCheckout)
    , PersistText (receiptNumber vpCheckout)
    , PersistText (paymentProviderText vpProvider)
    , PersistText vpProviderResource
    , PersistInt64 vpAmountMinor
    , PersistText (normalizeCurrency vpCurrency)
    , PersistUTCTime vpOccurredAt
    ]

existingLedgerStatus
  :: PaymentAttemptReference
  -> SqlPersistT IO (Maybe Text)
existingLedgerStatus attempt = do
  rows <- rawSql
    "SELECT status FROM commerce_ledger_transaction\
    \ WHERE source_type = 'payment_attempt' AND source_id = ?\
    \ AND transaction_type = 'payment_capture'"
    [PersistText (paymentAttemptReferenceId attempt)]
  case rows of
    [] -> pure Nothing
    [Single status] -> pure (Just status)
    _ -> pure (Just "ambiguous")

-- Include voided receipts: they cannot be silently replaced and still identify
-- the original capture. This is not a claim that a voided receipt is valid.
existingReceiptMatch :: VerifiedPayment -> SqlPersistT IO (Maybe Bool)
existingReceiptMatch VerifiedPayment{..} = do
  rows <- rawSql
    "SELECT amount_minor = ? AND currency = ? AND receipt_number = ?\
    \ AND adapter = ? AND external_reference IS NOT DISTINCT FROM ?\
    \ FROM commerce_receipt\
    \ WHERE checkout_id = ?::uuid AND kind = 'payment_receipt' FOR SHARE"
    [ PersistInt64 vpAmountMinor
    , PersistText (normalizeCurrency vpCurrency)
    , PersistText (receiptNumber vpCheckout)
    , PersistText (paymentProviderText vpProvider)
    , PersistText vpProviderResource
    , PersistText (checkoutReferenceId vpCheckout)
    ]
  pure $ case rows of
    [] -> Nothing
    [Single matches] -> Just matches
    _ -> Just False

insertAudit
  :: Text
  -> Text
  -> Maybe Text
  -> Maybe Text
  -> Text
  -> Text
  -> Value
  -> SqlPersistT IO ()
insertAudit checkoutId eventType fromStatus toStatus actorType correlationId metadata =
  rawExecute
    "INSERT INTO commerce_checkout_audit_event (\
    \ checkout_id, event_type, from_status, to_status, actor_type, correlation_id, metadata\
    \) VALUES (?::uuid, ?, ?, ?, ?, ?, ?::jsonb)"
    [ PersistText checkoutId
    , PersistText eventType
    , maybe PersistNull PersistText fromStatus
    , maybe PersistNull PersistText toStatus
    , PersistText actorType
    , PersistText correlationId
    , PersistText (jsonText metadata)
    ]

attemptMetadata :: Text -> PaymentProvider -> PaymentOperation -> Value
attemptMetadata attemptId provider operation =
  objectPairs
    [ ("attempt_id", attemptId)
    , ("provider", paymentProviderText provider)
    , ("operation", paymentOperationText operation)
    ]

bindingMetadata :: Text -> Text -> Value
bindingMetadata resourceType resourceId =
  objectPairs
    [ ("resource_type", resourceType)
    , ("provider_resource_id", resourceId)
    ]

objectText :: Text -> Text -> Value
objectText key value = objectPairs [(key, value)]

objectPairs :: [(Text, Text)] -> Value
objectPairs pairs = object
  [ AesonKey.fromText key .= value
  | (key, value) <- pairs
  ]

jsonText :: Value -> Text
jsonText = TE.decodeUtf8 . BL.toStrict . encode

receiptNumber :: CheckoutReference -> Text
receiptNumber = ("TDF-RCPT-" <>) . T.toUpper . T.filter (/= '-') . checkoutReferenceId

normalizeCurrency :: Text -> Text
normalizeCurrency = T.toUpper . T.strip

validProviderReference :: Text -> Bool
validProviderReference value =
  let normalized = T.strip value
  in not (T.null normalized)
      && T.length normalized <= 256
      && T.all (\character ->
        character >= '!' && character <= '~' && character /= '/' && character /= '\\') normalized
