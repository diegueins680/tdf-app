{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Durable state around remote provider calls. The store intentionally keeps
-- only non-sensitive identifiers and an encrypted hosted-checkout URL; raw
-- request/response payloads and credentials never cross this boundary.
module TDF.Commerce.ProviderExecutionStore
  ( CheckoutExecution(..)
  , BoundProviderPayment(..)
  , ProviderOperationReference(..)
  , ProviderOperationRecord(..)
  , ProviderOperationPreparation(..)
  , ProviderOperationClaim(..)
  , loadAuthorizedCheckout
  , lockCheckoutSplit
  , loadReadyMerchantAccount
  , merchOrderPaymentRefusal
  , merchOrderBankTransferRefusal
  , merchOrderRailRefusal
  , merchRailDecision
  , merchRailSwitch
  , MerchRail(..)
  
  , MerchRailFacts(..)
  , loadAttemptProviderReference
  , prepareProviderOperation
  , claimProviderOperation
  , recordCreateResult
  , recordAmbiguousOperation
  , authorizeCreateOperation
  , loadOperationReceipt
  , listCheckoutCreateAttempts
  , recordProviderAuthorizationCode
  , loadProviderAuthorizationCode
  , expediteWatchedPlaceToPayQuery
  , watchedPlaceToPayQueryAttempts
  , watchedPlaceToPayQuerySpacingSeconds
  , loadAuthorizedCreateOperation
  , loadAuthorizedCreateReplay
  , providerCreateRequestFingerprint
  , loadBoundProviderPayment
  , loadNotificationPayment
  , recordReconciledCreateResult
  , reviewClosedCheckoutApproval
  , validateNoChargeObservation
  , ProviderQueryClaim(..)
  , providerQueryRecoveryInstalled
  , reserveProviderQueryBudget
  , enqueueProviderQueries
  , claimProviderQuery
  , loadQueryClaimPayment
  , lockLiveProviderQuery
  , queryRecoveryReady
  , queryAuthorityPredicate
  , finishProviderQuery
  , providerQueryRetryDelaySeconds
  , providerQueryOperationTerminal
  ) where

import           Control.Monad (forM_, when)
import           Control.Monad.IO.Class (liftIO)
import           Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteArray.Encoding as BAE
import qualified Data.ByteString as BS
import           Data.Int (Int64)
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (UTCTime)
import           Data.UUID (toText)
import           Data.UUID.V4 (nextRandom)
import qualified Data.UUID.V5 as UUID5
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql
  ( Single(..), SqlPersistT, rawExecute, rawSql, transactionSave, transactionUndo )

import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.ProviderAdapter
  ( AdapterOperation(..), AdapterResult(..), AdapterResultState(..), SplitTransfer(..) )
import           TDF.Commerce.ProviderAdapter.PayPhone (payPhoneButtonReferencePrefix)
import           TDF.Commerce.ProviderCapabilities
  ( PaymentMethod, paymentMethodText, ProviderOutcomeCertainty(..) )

data CheckoutExecution = CheckoutExecution
  { ceCheckout       :: Checkout.CheckoutReference
  , ceDomainOrderId  :: Text
  , ceDomainType     :: Text
  , ceEnvironment    :: Checkout.CheckoutEnvironment
  , ceCurrency       :: Text
  , ceSubtotalMinor  :: Int64
  , ceDiscountMinor  :: Int64
  , ceTaxMinor       :: Int64
  , ceFeeMinor       :: Int64
  , ceTotalMinor     :: Int64
  , ceCustomerEmail  :: Text
  } deriving (Eq, Show)

-- | ADR 0136: the split recipients of a checkout, read under a row lock so
-- the caller can check them again inside the transaction that records the
-- payment attempt. Only marketplace agreement charges and PayPhone artist tips
-- (ADR 0137, 'lockArtistTipSplit') are split; every other domain keeps its
-- charge whole. An agreement charge is payable only while it
-- is pending, through the payment provider it was frozen for, for the exact
-- amount and currency of its checkout. Its service-provider part goes to the
-- recipient frozen on the charge; a part of zero needs no recipient.
lockCheckoutSplit
  :: CheckoutExecution -> Checkout.PaymentProvider
  -> SqlPersistT IO (Either Text [SplitTransfer])
lockCheckoutSplit checkout provider
  | ceDomainType checkout == "artist_tip" = lockArtistTipSplit checkout provider
  | ceDomainType checkout /= "marketplace_agreement" = pure (Right [])
  | otherwise = do
      -- Lock order of the marketplace (ADR 0136): agreement, then charge. The
      -- agreement paths that cancel, expire or replace a charge take the same
      -- order and check for a live attempt under the agreement lock, so they
      -- either see the attempt this transaction records or wait for it.
      agreement <- rawSql
        "SELECT agreement.status,payment.kind FROM marketplace_agreement agreement\
        \ JOIN marketplace_agreement_payment payment ON payment.agreement_id=agreement.id\
        \ WHERE payment.checkout_id=?::uuid AND payment.id::text=? FOR UPDATE OF agreement"
        [ PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))
        , PersistText (ceDomainOrderId checkout)
        ] :: SqlPersistT IO [(Single Text, Single Text)]
      case agreement of
        [(Single status, Single kind)]
          | kind == "deposit" && status == "pending_deposit" -> lockCharge
          | kind == "balance" && status == "balance_due" -> lockCharge
          | otherwise -> pure (Left "This agreement is no longer waiting for this charge")
        _ -> pure (Left "This agreement charge is not available")
  where
    lockCharge = do
      rows <- rawSql
        "SELECT payment.status,payment.provider,payment.amount_minor,payment.currency,\
        \ payment.payout_identifier_type,payment.payout_identifier,payment.provider_amount_minor\
        \ FROM marketplace_agreement_payment payment\
        \ WHERE payment.checkout_id=?::uuid AND payment.id::text=? FOR UPDATE"
        [ PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))
        , PersistText (ceDomainOrderId checkout)
        ] :: SqlPersistT IO [(Single Text, Single Text, Single Int64, Single Text, Single Text, Single Text, Single Int64)]
      pure $ case rows of
        [(Single status, Single chargeProvider, Single amount, Single currency,
            Single recipientKind, Single recipient, Single providerAmount)]
          | status /= "pending" -> Left "This agreement charge is no longer payable"
          | chargeProvider /= Checkout.paymentProviderText provider ->
              Left "This agreement charge was prepared for another payment provider"
          | amount /= ceTotalMinor checkout || currency /= ceCurrency checkout ->
              Left "This agreement charge does not match its checkout"
          | providerAmount == 0 -> Right []
          | recipientKind == "identification" -> Right [SplitTransfer recipient False providerAmount]
          | recipientKind == "phone" -> Right [SplitTransfer recipient True providerAmount]
          | otherwise -> Left "This agreement charge cannot be paid out through this provider"
        _ -> Left "This agreement charge is not available"

-- | ADR 0137: a PayPhone artist tip is payable only while it is pending and
-- its checkout has not expired, through the provider it was frozen for, for
-- the exact amount and currency of its checkout. The artist's part goes to
-- the recipient frozen on the tip and is always positive. Admission and
-- verified-payment reconciliation both lock the checkout before the tip.
lockArtistTipSplit
  :: CheckoutExecution -> Checkout.PaymentProvider
  -> SqlPersistT IO (Either Text [SplitTransfer])
lockArtistTipSplit checkout provider = do
  _ <- rawSql "SELECT id::text FROM commerce_checkout_session WHERE id=?::uuid FOR UPDATE"
    [PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))] :: SqlPersistT IO [Single Text]
  rows <- rawSql
    "SELECT CASE WHEN tip.expires_at<=now() THEN 'expired' ELSE tip.status END,\
    \ tip.provider,tip.amount_minor,tip.currency,\
    \ tip.payout_identifier_type,tip.payout_identifier,tip.artist_amount_minor\
    \ FROM artist_tip_charge tip\
    \ WHERE tip.checkout_id=?::uuid AND tip.id::text=? FOR UPDATE"
    [ PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))
    , PersistText (ceDomainOrderId checkout)
    ] :: SqlPersistT IO [(Single Text, Single Text, Single Int64, Single Text, Single Text, Single Text, Single Int64)]
  pure $ case rows of
    [(Single status, Single tipProvider, Single amount, Single currency,
        Single recipientKind, Single recipient, Single artistAmount)]
      | status /= "pending" -> Left "This tip is no longer payable"
      | tipProvider /= Checkout.paymentProviderText provider ->
          Left "This tip was prepared for another payment provider"
      | amount /= ceTotalMinor checkout || currency /= ceCurrency checkout ->
          Left "This tip does not match its checkout"
      | artistAmount <= 0 -> Left "This tip cannot be paid out through this provider"
      | recipientKind == "identification" -> Right [SplitTransfer recipient False artistAmount]
      | recipientKind == "phone" -> Right [SplitTransfer recipient True artistAmount]
      | otherwise -> Left "This tip cannot be paid out through this provider"
    _ -> Left "This tip is not available"

-- | Immutable identifiers and expected money loaded from the provider
-- binding. This is the only input accepted by authoritative reconciliation;
-- callback-supplied amounts, currencies, and order references are ignored.
data BoundProviderPayment = BoundProviderPayment
  { bppCheckout            :: Checkout.CheckoutReference
  , bppDomainOrderId       :: Text
  , bppAttempt             :: Checkout.PaymentAttemptReference
  , bppPaymentIntentId     :: Text
  , bppProvider            :: Checkout.PaymentProvider
  , bppEnvironment         :: Checkout.CheckoutEnvironment
  , bppMerchantRef         :: Text
  , bppResourceType        :: Text
  , bppProviderResourceId  :: Text
  , bppProviderResourcePath :: Maybe Text
  , bppProviderReference   :: Text
  , bppAmountMinor         :: Int64
  , bppCurrency            :: Text
  } deriving (Eq, Show)

data ProviderQueryClaim = ProviderQueryClaim
  { pqcOperationId :: Text
  , pqcLeaseToken :: Text
  , pqcAttemptCount :: Int
  , pqcProvider :: Checkout.PaymentProvider
  , pqcEnvironment :: Checkout.CheckoutEnvironment
  , pqcMerchantRef :: Text
  , pqcResourceId :: Text
  , pqcProviderReference :: Text
  } deriving (Eq, Show)

providerQueryRecoveryInstalled :: SqlPersistT IO Bool
providerQueryRecoveryInstalled = do
  rows <- rawSql
    "SELECT to_regclass('commerce_provider_query_job') IS NOT NULL\
    \ AND to_regclass('commerce_provider_query_budget') IS NOT NULL" []
  pure (rows == [Single True])

-- Reserve before any remote status query. No implicit retry and no caller
-- clock: all replicas/consumers share the database's clock and atomic UPSERT.
-- Missing schema is an error, never an unmetered fallback.
reserveProviderQueryBudget
  :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> SqlPersistT IO Bool
reserveProviderQueryBudget provider environment = do
  rows <- rawSql
    "INSERT INTO commerce_provider_query_budget(provider,environment,next_query_at)\
    \ VALUES (?,?,clock_timestamp()+INTERVAL '10 seconds')\
    \ ON CONFLICT (provider,environment) DO UPDATE\
    \ SET next_query_at=clock_timestamp()+INTERVAL '10 seconds'\
    \ WHERE commerce_provider_query_budget.next_query_at <= clock_timestamp()\
    \ RETURNING provider"
    (providerEnvironmentParameters provider environment) :: SqlPersistT IO [Single Text]
  pure (length rows == 1)

-- The recovery flag is exact in BOTH environments (no sandbox bypass).
-- These locks must be held through the financial application and job outcome.
queryRecoveryReady
  :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> Text -> SqlPersistT IO Bool
queryRecoveryReady provider environment merchantRef = do
  rows <- rawSql
    ("SELECT account.merchant_account_ref FROM commerce_provider_account account\
     \ JOIN revenue_feature_flag flag ON flag.environment=account.environment\
     \ AND flag.flag_key='checkout.provider_query_recovery'\
     \ WHERE account.provider=? AND account.environment=? AND account.merchant_account_ref=?\
     \ AND " <> queryAuthorityPredicate <> " FOR SHARE OF account,flag")
    (providerEnvironmentParameters provider environment <> [PersistText merchantRef])
    :: SqlPersistT IO [Single Text]
  pure (rows == [Single merchantRef])

-- | Expects the tables aliased as @account@ and @flag@.
queryAuthorityPredicate :: Text
queryAuthorityPredicate =
  "flag.enabled AND account.enabled AND account.status='ready'\
  \ AND account.contract_status='approved' AND account.credential_status='validated'\
  \ AND account.settlement_currency='USD'"

enqueueProviderQueries
  :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> SqlPersistT IO Int
enqueueProviderQueries provider environment = do
  rows <- rawSql
    ("INSERT INTO commerce_provider_query_job(operation_id)\
     \ SELECT operation.id FROM commerce_provider_operation operation\
     \ JOIN commerce_provider_account account ON account.provider=operation.provider\
     \ AND account.environment=operation.environment\
     \ AND account.merchant_account_ref=operation.merchant_account_ref\
     \ JOIN revenue_feature_flag flag ON flag.environment=account.environment\
     \ AND flag.flag_key='checkout.provider_query_recovery'\
     \ WHERE operation.provider=? AND operation.environment=? AND operation.operation='create'\
     \ AND operation.provider_resource_id IS NOT NULL AND operation.outcome_certainty='ambiguous'\
     \ AND " <> queryAuthorityPredicate <>
     " AND EXISTS (SELECT 1 FROM commerce_provider_binding binding\
     \ WHERE binding.payment_attempt_id=operation.payment_attempt_id\
     \ AND binding.provider=operation.provider AND binding.environment=operation.environment\
     \ AND binding.merchant_account_ref=operation.merchant_account_ref\
     \ AND binding.merchant_reference=operation.provider_reference\
     \ AND binding.provider_resource_id=operation.provider_resource_id)\
     \ AND NOT EXISTS (SELECT 1 FROM commerce_provider_query_job job WHERE job.operation_id=operation.id)\
     \ ORDER BY operation.created_at,operation.id LIMIT 100\
     \ ON CONFLICT DO NOTHING RETURNING operation_id::text")
    (providerEnvironmentParameters provider environment) :: SqlPersistT IO [Single Text]
  forM_ rows $ \(Single operationId) -> queryJobAudit operationId "query_job_enqueued" "pending"
  pure (length rows)

-- Claim one job per transaction, reserving its query budget before incrementing
-- attempts. Budget contention cannot burn attempts or fan out remote requests.
claimProviderQuery
  :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment
  -> SqlPersistT IO (Maybe ProviderQueryClaim)
claimProviderQuery provider environment = do
  rows <- rawSql
    ("SELECT job.operation_id::text,job.attempt_count,operation.merchant_account_ref,\
     \ operation.provider_resource_id,operation.provider_reference\
     \ FROM commerce_provider_query_job job\
     \ JOIN commerce_provider_operation operation ON operation.id=job.operation_id\
     \ JOIN commerce_provider_account account ON account.provider=operation.provider\
     \ AND account.environment=operation.environment\
     \ AND account.merchant_account_ref=operation.merchant_account_ref\
     \ JOIN revenue_feature_flag flag ON flag.environment=account.environment\
     \ AND flag.flag_key='checkout.provider_query_recovery'\
     \ WHERE operation.provider=? AND operation.environment=? AND " <> queryAuthorityPredicate <>
     " AND ((job.status IN ('pending','retry') AND job.next_attempt_at<=clock_timestamp())\
     \ OR (job.status='processing' AND job.lease_expires_at<=clock_timestamp()))\
     \ ORDER BY job.next_attempt_at,job.operation_id LIMIT 1 FOR UPDATE OF job SKIP LOCKED")
    (providerEnvironmentParameters provider environment)
    :: SqlPersistT IO [(Single Text, Single Int, Single Text, Single Text, Single Text)]
  case rows of
    [(Single operationId, Single attempts, Single merchantRef, Single resource, Single reference)] -> do
      -- A scheduled Button check without a return ID makes no provider request.
      let awaitsReturn = provider == Checkout.ProviderPayPhone && payPhoneButtonReferencePrefix `T.isPrefixOf` reference
      granted <- if attempts >= 24 || awaitsReturn then pure True else reserveProviderQueryBudget provider environment
      if not granted then pure Nothing else do
        lease <- liftIO (toText <$> nextRandom)
        let nextAttempt = min 24 (attempts + 1)
            claim = ProviderQueryClaim operationId lease nextAttempt provider environment
              merchantRef resource reference
        rawExecute
          "UPDATE commerce_provider_query_job SET status='processing',attempt_count=?,\
          \ lease_token=?::uuid,lease_expires_at=clock_timestamp()+INTERVAL '2 minutes',\
          \ last_attempt_at=clock_timestamp() WHERE operation_id=?::uuid"
          [PersistInt64 (fromIntegral nextAttempt),PersistText lease,PersistText operationId]
        queryJobAudit operationId "query_job_claimed" "processing"
        if attempts >= 24
          then finishProviderQuery claim "dead_letter" "retry_exhausted" >> pure Nothing
          else pure (Just claim)
    _ -> pure Nothing

loadQueryClaimPayment :: ProviderQueryClaim -> SqlPersistT IO (Either Text BoundProviderPayment)
loadQueryClaimPayment claim = loadBoundProviderPayment
  (pqcProvider claim) (pqcEnvironment claim) (pqcMerchantRef claim)
  (pqcResourceId claim) (Just (pqcProviderReference claim))

-- Check the database clock AFTER acquiring the row lock. A timestamp evaluated
-- before a lock wait cannot authorize a response from an expired lease.
lockLiveProviderQuery :: ProviderQueryClaim -> SqlPersistT IO Bool
lockLiveProviderQuery claim = do
  locked <- rawSql
    "SELECT operation_id::text FROM commerce_provider_query_job\
    \ WHERE operation_id=?::uuid AND lease_token=?::uuid AND status='processing' FOR UPDATE"
    (queryClaimParameters claim) :: SqlPersistT IO [Single Text]
  if null locked then pure False else do
    rows <- rawSql
      "SELECT lease_expires_at>clock_timestamp() FROM commerce_provider_query_job\
      \ WHERE operation_id=?::uuid AND lease_token=?::uuid AND status='processing'"
      (queryClaimParameters claim)
    pure (rows == [Single True])

providerQueryOperationTerminal :: ProviderQueryClaim -> SqlPersistT IO Bool
providerQueryOperationTerminal claim = do
  rows <- rawSql
    "SELECT status IN ('succeeded','confirmed_no_charge') FROM commerce_provider_operation\
    \ WHERE id=?::uuid FOR UPDATE" [PersistText (pqcOperationId claim)]
  pure (rows == [Single True])

-- Button jobs wait locally for a return or notification. The inbox worker
-- confirms the returned transaction. An exhausted wait opens a manual review.
providerQueryRetryDelaySeconds :: Text -> Int -> Int
providerQueryRetryDelaySeconds reference attempt
  | payPhoneButtonReferencePrefix `T.isPrefixOf` reference = 60
  | otherwise = min 3600 (30 * (2 ^ min 7 (max 0 (attempt - 1))))

-- Call only while holding the validated lease row lock. A lease that expires
-- during this short transaction cannot be stolen until the commit completes.
finishProviderQuery :: ProviderQueryClaim -> Text -> Text -> SqlPersistT IO ()
finishProviderQuery claim requestedStatus code = do
  let status = if requestedStatus == "retry" && pqcAttemptCount claim >= 24
        then "dead_letter" else requestedStatus
      delaySeconds = providerQueryRetryDelaySeconds (pqcProviderReference claim) (pqcAttemptCount claim)
  rows <- rawSql
    "UPDATE commerce_provider_query_job SET status=?,lease_token=NULL,lease_expires_at=NULL,\
    \ next_attempt_at=clock_timestamp()+(? * INTERVAL '1 second'),last_error_code=?,\
    \ completed_at=CASE WHEN ? IN ('completed','dead_letter') THEN clock_timestamp() ELSE NULL END\
    \ WHERE operation_id=?::uuid AND lease_token=?::uuid AND status='processing'\
    \ RETURNING operation_id::text"
    ([PersistText status,PersistInt64 (fromIntegral delaySeconds),PersistText code,PersistText status]
      <> queryClaimParameters claim) :: SqlPersistT IO [Single Text]
  when (not (null rows)) $ do
    queryJobAudit (pqcOperationId claim) "query_job_finished" status
    when (status == "dead_letter") $ rawExecute
      "INSERT INTO commerce_reconciliation_exception(provider,environment,merchant_account_ref,\
      \ exception_type,internal_reference,provider_reference,expected_amount_minor,currency,status,detected_at)\
      \ SELECT operation.provider,operation.environment,operation.merchant_account_ref,\
      \ 'scheduled_query_requires_review',attempt.checkout_id::text,operation.provider_resource_id,\
      \ attempt.amount_minor,attempt.currency,'open',clock_timestamp()\
      \ FROM commerce_provider_operation operation\
      \ JOIN commerce_payment_attempt attempt ON attempt.id=operation.payment_attempt_id\
      \ WHERE operation.id=?::uuid AND NOT EXISTS (\
      \ SELECT 1 FROM commerce_reconciliation_exception review\
      \ WHERE review.exception_type='verified_payment_on_closed_checkout'\
      \ AND review.provider=operation.provider AND review.environment=operation.environment\
      \ AND review.merchant_account_ref=operation.merchant_account_ref\
      \ AND review.internal_reference=attempt.checkout_id::text\
      \ AND review.provider_reference=operation.provider_resource_id\
      \ AND review.actual_amount_minor=attempt.amount_minor AND review.currency=attempt.currency)\
      \ ON CONFLICT DO NOTHING"
      [PersistText (pqcOperationId claim)]

queryJobAudit :: Text -> Text -> Text -> SqlPersistT IO ()
queryJobAudit operationId event status = rawExecute
  "INSERT INTO commerce_checkout_audit_event(checkout_id,event_type,to_status,actor_type,correlation_id,metadata)\
  \ SELECT attempt.checkout_id,?,?, 'system','provider-query-job:'||job.operation_id::text,\
  \ jsonb_build_object('attempt_count',job.attempt_count,'lease_token',job.lease_token,\
  \ 'outcome_code',job.last_error_code) FROM commerce_provider_query_job job\
  \ JOIN commerce_provider_operation operation ON operation.id=job.operation_id\
  \ JOIN commerce_payment_attempt attempt ON attempt.id=operation.payment_attempt_id\
  \ WHERE job.operation_id=?::uuid"
  [PersistText event,PersistText status,PersistText operationId]

providerEnvironmentParameters :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> [PersistValue]
providerEnvironmentParameters provider environment =
  [PersistText (Checkout.paymentProviderText provider),PersistText (Checkout.checkoutEnvironmentText environment)]

queryClaimParameters :: ProviderQueryClaim -> [PersistValue]
queryClaimParameters claim = [PersistText (pqcOperationId claim),PersistText (pqcLeaseToken claim)]

newtype ProviderOperationReference = ProviderOperationReference
  { providerOperationReferenceId :: Text
  } deriving (Eq, Show)

data ProviderOperationRecord = ProviderOperationRecord
  { porReference          :: ProviderOperationReference
  , porAttempt            :: Checkout.PaymentAttemptReference
  , porProvider           :: Checkout.PaymentProvider
  , porStatus             :: Text
  , porOutcomeCertainty   :: ProviderOutcomeCertainty
  , porProviderResourceId :: Maybe Text
  , porRedirectUrl        :: Maybe Text
  } deriving (Eq, Show)

data ProviderOperationPreparation = ProviderOperationPreparation
  { popAttempt         :: Checkout.PaymentAttemptReference
  , popProvider        :: Checkout.PaymentProvider
  , popEnvironment     :: Checkout.CheckoutEnvironment
  , popMerchantRef     :: Text
  , popProviderReference :: Text
  , popOperation       :: AdapterOperation
  , popIdempotencyKey  :: Text
  , popRequestSha256   :: Text
  , popOccurredAt      :: UTCTime
  }

data ProviderOperationClaim
  = ProviderOperationClaimed ProviderOperationReference
  | ProviderOperationKnown ProviderOperationRecord
  | ProviderOperationBusy
  deriving (Eq, Show)

loadAuthorizedCheckout
  :: Text
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text CheckoutExecution)
loadAuthorizedCheckout checkoutId lookupTokenHash now = do
  rows <- rawSql
    "SELECT domain_order_id, domain_type, environment, currency, subtotal_minor,\
    \ discount_minor, tax_minor, fee_minor, total_minor, customer_email\
    \ FROM commerce_checkout_session\
    \ WHERE id = ?::uuid AND lookup_token_hash = ?\
    \ AND status IN ('awaiting_payment','processing','failed') AND expires_at > ?"
    [ PersistText checkoutId
    , PersistText lookupTokenHash
    , PersistUTCTime now
    ] :: SqlPersistT IO
      [(Single Text, Single Text, Single Text, Single Text, Single Int64,
        Single Int64, Single Int64, Single Int64, Single Int64, Single Text)]
  pure $ case rows of
    [(Single orderId, Single domainType, Single environment, Single currency,
      Single subtotalMinor, Single discountMinor, Single taxMinor,
      Single feeMinor, Single totalMinor, Single customerEmail)] -> do
        parsedEnvironment <- checkoutEnvironmentFromText environment
        Right CheckoutExecution
          { ceCheckout = Checkout.CheckoutReference checkoutId
          , ceDomainOrderId = orderId
          , ceDomainType = domainType
          , ceEnvironment = parsedEnvironment
          , ceCurrency = currency
          , ceSubtotalMinor = subtotalMinor
          , ceDiscountMinor = discountMinor
          , ceTaxMinor = taxMinor
          , ceFeeMinor = feeMinor
          , ceTotalMinor = totalMinor
          , ceCustomerEmail = customerEmail
          }
    [] -> Left "Checkout was not found, is expired, or cannot accept payment"
    _ -> Left "Checkout authorization lookup was ambiguous"

-- | The payment rails of a store order. Each has its own switch and its own
-- place in the rule that an order is paid by one rail only.
data MerchRail
  = MerchRailHosted
    -- ^ A hosted card or wallet page run by the provider (MKT-MERCH-PAY-001).
  | MerchRailBankTransfer
    -- ^ A transfer that staff confirm (MKT-MERCH-TRANSFER-001).
  | MerchRailPayPal
    -- ^ PayPal: creating the order the buyer approves (MKT-MERCH-PAYPAL-001).
  | MerchRailPayPalCapture
    -- ^ PayPal: taking the money of an order the buyer approved.
  | MerchRailDatafast
    -- ^ The Datafast card form (MKT-MERCH-DATAFAST-001).
  deriving (Eq, Show)

-- | What the database says about a store order when a rail asks to be used.
data MerchRailFacts = MerchRailFacts
  { mrfCheckoutStatus    :: Text
  , mrfCommercialStatus  :: Text
  , mrfPaymentStatus     :: Text
  , mrfSwitchesOn        :: Int64
    -- ^ How many of the checkout switch, the runtime switch and the rail's own
    -- switch are on in the checkout's environment.
  , mrfStockHeld         :: Bool
  , mrfTransferChosen    :: Bool
  , mrfOtherRailInFlight :: Bool
    -- ^ A payment on another rail has started and has no final answer.
  , mrfWithinHold        :: Bool
    -- ^ The order's hold has not ended (for a transfer, its own longer hold).
  , mrfPilotOpen         :: Bool
  , mrfCaptureWindowOpen :: Bool
    -- ^ The stock stays held long enough to take an approved payment.
  } deriving (Eq, Show)

merchRailSwitch :: MerchRail -> Text
merchRailSwitch rail = case rail of
  MerchRailHosted -> "merch.checkout.hosted"
  MerchRailBankTransfer -> "merch.checkout.manual"
  MerchRailPayPal -> "merch.checkout.paypal"
  MerchRailPayPalCapture -> "merch.checkout.paypal"
  MerchRailDatafast -> "merch.checkout.datafast"

-- | The provider whose own attempts never block the rail. A hosted payment
-- has several providers and is fenced by the shared payment runtime instead.
merchRailProvider :: MerchRail -> Text
merchRailProvider rail = case rail of
  MerchRailHosted -> ""
  MerchRailBankTransfer -> "bank_transfer"
  MerchRailPayPal -> "paypal"
  MerchRailPayPalCapture -> "paypal"
  MerchRailDatafast -> "datafast"

-- | The decision of 'merchOrderRailRefusal', apart from its reads. The same
-- rules hold for every rail: the switches, the payout pilot (ADR 0140,
-- decision 5), one payment per order, held stock, and one rail per order.
merchRailDecision :: MerchRail -> MerchRailFacts -> Maybe Text
merchRailDecision rail MerchRailFacts{..}
  | mrfSwitchesOn /= 3 = Just $ case rail of
      MerchRailHosted -> "Online payment for store orders is not enabled"
      MerchRailBankTransfer -> "Bank transfer for store orders is not enabled"
      MerchRailPayPal -> "PayPal for store orders is not enabled"
      MerchRailPayPalCapture -> "PayPal for store orders is not enabled"
      MerchRailDatafast -> "Datafast for store orders is not enabled"
  | not mrfPilotOpen = Just "Online payment is not open for this store"
  | mrfCheckoutStatus == "failed" || mrfPaymentStatus == "failed" =
      Just "The payment for this order failed and its items were released. Start a new order"
  | mrfCheckoutStatus `notElem` ["awaiting_payment", "processing"]
      || mrfCommercialStatus /= "created" || mrfPaymentStatus /= "pending" =
      Just "This order cannot accept a payment"
  | not mrfStockHeld = Just "The items of this order are no longer reserved. Start a new order"
  | rail /= MerchRailBankTransfer && mrfTransferChosen =
      Just "This order is being paid by bank transfer"
  | rail /= MerchRailHosted && mrfOtherRailInFlight =
      Just "Another payment for this order is in progress. Wait for its result"
  | rail == MerchRailHosted && mrfOtherRailInFlight =
      Just "Another payment for this order is in progress. Finish it or wait for its result"
  | otherwise = case rail of
      MerchRailHosted -> Nothing
      MerchRailPayPalCapture
        | mrfCaptureWindowOpen -> Nothing
        | otherwise -> Just "This order expired before PayPal was confirmed. Start a new order"
      _ | mrfWithinHold -> Nothing
        | otherwise -> Just "This order expired. Start a new order"

-- | MKT-MERCH-PAY-001. Why a merch order cannot start a hosted payment now, or
-- 'Nothing' when it can. A merch order is payable once: when a payment fails,
-- the database releases its stock and marks the order failed, so a second
-- attempt on the same order would sell stock that is no longer reserved. The
-- buyer starts a new order instead. The switches are read for the checkout's
-- own environment and have no sandbox bypass. TDF collects for a store only
-- while its merchant invitation's payout pilot lasts (ADR 0140, decision 5).
-- An order whose buyer chose a bank transfer is paid by that transfer only
-- (MKT-MERCH-TRANSFER-001), and an order being paid with PayPal or Datafast
-- is paid by that rail only.
merchOrderPaymentRefusal :: Text -> SqlPersistT IO (Maybe Text)
merchOrderPaymentRefusal = merchOrderRailRefusal MerchRailHosted

-- | MKT-MERCH-TRANSFER-001. Why a merch order cannot be paid by bank transfer
-- now, or 'Nothing' when it can. The same rules as a hosted payment, with the
-- transfer's own switch. Choosing the transfer again is allowed while its hold
-- lasts; choosing it under another payment that has no final answer is not.
merchOrderBankTransferRefusal :: Text -> SqlPersistT IO (Maybe Text)
merchOrderBankTransferRefusal = merchOrderRailRefusal MerchRailBankTransfer

-- | Why a store order cannot use a rail now, or 'Nothing' when it can. It
-- locks the checkout row, so run inside the transaction that records the
-- payment attempt nothing it read can change before the attempt exists.
--
-- A payment on another rail blocks this one once the buyer can act on it
-- (the provider holds an order or a card form for it) or it is being
-- processed or reviewed. A hosted attempt also blocks from the moment it is
-- recorded, as before. A PayPal or Datafast attempt that never reached the
-- provider blocks nothing: the provider holds nothing the buyer could pay.
merchOrderRailRefusal :: MerchRail -> Text -> SqlPersistT IO (Maybe Text)
merchOrderRailRefusal rail checkoutId = do
  rows <- rawSql
    "SELECT checkout.status, placed.commercial_status, placed.payment_status,\
    \ (SELECT count(*) FROM revenue_feature_flag flag\
    \   WHERE flag.environment = checkout.environment AND flag.enabled\
    \   AND flag.flag_key IN ('merch.checkout','merch.checkout.runtime_ready',?)),\
    \ NOT EXISTS (SELECT 1 FROM merch_inventory_reservation reservation\
    \   WHERE reservation.checkout_id = checkout.id AND reservation.status <> 'active'),\
    \ EXISTS (SELECT 1 FROM merch_order_bank_transfer transfer WHERE transfer.checkout_id = checkout.id),\
    \ EXISTS (SELECT 1 FROM commerce_payment_attempt attempt\
    \   WHERE attempt.checkout_id = checkout.id AND attempt.provider <> ?\
    \   AND (? OR attempt.provider IN ('paypal','datafast'))\
    \   AND (attempt.status IN ('requires_customer_action','processing','requires_review')\
    \     OR (attempt.status = 'created' AND attempt.provider NOT IN ('paypal','datafast')))),\
    \ checkout.expires_at > now() OR EXISTS (SELECT 1 FROM merch_order_bank_transfer transfer\
    \   WHERE transfer.checkout_id = checkout.id AND transfer.hold_expires_at > now()),\
    \ merch_store_payout_pilot_open(placed.store_id, now()),\
    \ checkout.expires_at + interval '25 minutes' > now()\
    \ FROM commerce_checkout_session checkout\
    \ JOIN merch_order placed ON placed.checkout_id = checkout.id AND placed.id::text = checkout.domain_order_id\
    \ WHERE checkout.id = ?::uuid AND checkout.domain_type = 'merch_order'\
    \ FOR UPDATE OF checkout"
    [ PersistText (merchRailSwitch rail)
    , PersistText (merchRailProvider rail)
    , PersistBool (rail /= MerchRailHosted)
    , PersistText checkoutId
    ]
    :: SqlPersistT IO
      [( Single Text, Single Text, Single Text, Single Int64, Single Bool
       , Single Bool, Single Bool, Single Bool, Single Bool, Single Bool )]
  pure $ case rows of
    [( Single status, Single commercial, Single payment, Single switches, Single stockHeld
     , Single transferChosen, Single otherRailInFlight, Single withinHold, Single pilotOpen
     , Single captureWindowOpen )] ->
      merchRailDecision rail MerchRailFacts
        { mrfCheckoutStatus = status
        , mrfCommercialStatus = commercial
        , mrfPaymentStatus = payment
        , mrfSwitchesOn = switches
        , mrfStockHeld = stockHeld
        , mrfTransferChosen = transferChosen
        , mrfOtherRailInFlight = otherRailInFlight
        , mrfWithinHold = withinHold
        , mrfPilotOpen = pilotOpen
        , mrfCaptureWindowOpen = captureWindowOpen
        }
    _ -> Just "This order cannot accept a payment"

loadReadyMerchantAccount
  :: Checkout.CheckoutEnvironment
  -> Checkout.PaymentProvider
  -> SqlPersistT IO (Either Text Text)
loadReadyMerchantAccount environment provider = do
  rows <- rawSql
    "SELECT account.merchant_account_ref FROM commerce_provider_account account\
    \ LEFT JOIN revenue_feature_flag flag\
    \   ON flag.flag_key = account.feature_flag_key\
    \  AND flag.environment = account.environment\
    \ WHERE account.environment = ? AND account.provider = ?\
    \ AND account.enabled = TRUE AND account.status = 'ready'\
    \ AND account.contract_status = 'approved'\
    \ AND account.credential_status = 'validated'\
    \ AND account.settlement_currency = 'USD'\
    \ AND account.merchant_account_ref IS NOT NULL\
    \ AND (? = 'sandbox' OR COALESCE(flag.enabled, FALSE))"
    [ PersistText (Checkout.checkoutEnvironmentText environment)
    , PersistText (Checkout.paymentProviderText provider)
    , PersistText (Checkout.checkoutEnvironmentText environment)
    ] :: SqlPersistT IO [Single Text]
  pure $ case rows of
    [Single merchantRef]
      | not (T.null (T.strip merchantRef)) -> Right merchantRef
    [] -> Left "Payment provider account is not operationally ready"
    _ -> Left "Payment provider account readiness is ambiguous"

prepareProviderOperation
  :: ProviderOperationPreparation
  -> SqlPersistT IO (Either Text ProviderOperationRecord)
prepareProviderOperation preparation@ProviderOperationPreparation{..}
  | not (validIdempotencyKey popIdempotencyKey) =
      pure (Left "Provider operation idempotency key is invalid")
  | not (validSha256 popRequestSha256) =
      pure (Left "Provider operation request fingerprint is invalid")
  | not (validProviderReference popProviderReference) =
      pure (Left "Provider operation reference is invalid")
  | popProvider `notElem` [Checkout.ProviderPlaceToPay, Checkout.ProviderPayPhone] =
      pure (Left "Provider executor does not support this provider")
  | popOperation /= AdapterCreate =
      pure (Left "Only create operations can be prepared by this checkout endpoint")
  | otherwise = do
      operationId <- liftIO (toText <$> nextRandom)
      inserted <- rawSql
        "INSERT INTO commerce_provider_operation (\
        \ id, payment_attempt_id, provider, environment, merchant_account_ref,\
        \ provider_reference,\
        \ operation, idempotency_key, request_sha256, status, outcome_certainty,\
        \ created_at, updated_at\
        \) SELECT ?::uuid, attempt.id, ?, ?, ?, ?, ?, ?, ?, 'prepared',\
        \ 'not_contacted', ?, ? FROM commerce_payment_attempt attempt\
        \ WHERE attempt.id = ?::uuid AND attempt.provider = ?\
        \ AND attempt.environment = ? AND attempt.merchant_account_ref = ?\
        \ ON CONFLICT DO NOTHING RETURNING id::text"
        [ PersistText operationId
        , PersistText (Checkout.paymentProviderText popProvider)
        , PersistText (Checkout.checkoutEnvironmentText popEnvironment)
        , PersistText popMerchantRef
        , PersistText popProviderReference
        , PersistText (adapterOperationText popOperation)
        , PersistText popIdempotencyKey
        , PersistText popRequestSha256
        , PersistUTCTime popOccurredAt
        , PersistUTCTime popOccurredAt
        , PersistText (Checkout.paymentAttemptReferenceId popAttempt)
        , PersistText (Checkout.paymentProviderText popProvider)
        , PersistText (Checkout.checkoutEnvironmentText popEnvironment)
        , PersistText popMerchantRef
        ] :: SqlPersistT IO [Single Text]
      case inserted of
        [Single _] -> loadOperationByPreparation preparation
        [] -> loadOperationByPreparation preparation
        _ -> pure (Left "Provider operation insert was ambiguous")

-- Preserve the provider reference of an existing operation across upgrades.
-- This is called only after the canonical attempt's immutable fields match.
loadAttemptProviderReference
  :: Checkout.PaymentAttemptReference
  -> SqlPersistT IO (Either Text (Maybe Text))
loadAttemptProviderReference attempt = do
  rows <- rawSql
    "SELECT provider_reference FROM commerce_provider_operation\
    \ WHERE payment_attempt_id = ?::uuid AND operation = 'create'"
    [PersistText (Checkout.paymentAttemptReferenceId attempt)]
    :: SqlPersistT IO [Single Text]
  pure $ case rows of
    [] -> Right Nothing
    [Single reference] -> Right (Just reference)
    _ -> Left "Provider operation reference lookup was ambiguous"

claimProviderOperation
  :: ProviderOperationReference
  -> UTCTime
  -> Text
  -> SqlPersistT IO (Either Text ProviderOperationClaim)
claimProviderOperation operationRef now encryptionKey
  | not (validEncryptionKey encryptionKey) =
      pure (Left "Provider operation encryption key is invalid")
  | otherwise = do
      claimed <- rawSql
        "UPDATE commerce_provider_operation SET status = 'in_flight',\
        \ outcome_certainty = 'ambiguous', started_at = ?, updated_at = ?\
        \ WHERE id = ?::uuid AND status = 'prepared' RETURNING id::text"
        [ PersistUTCTime now
        , PersistUTCTime now
        , PersistText (providerOperationReferenceId operationRef)
        ] :: SqlPersistT IO [Single Text]
      case claimed of
        [_] -> pure (Right (ProviderOperationClaimed operationRef))
        [] -> do
          loaded <- loadOperation operationRef encryptionKey
          pure $ case loaded of
            Left problem -> Left problem
            Right record
              | porStatus record == "in_flight" -> Right ProviderOperationBusy
              | otherwise -> Right (ProviderOperationKnown record)
        _ -> pure (Left "Provider operation claim was ambiguous")

recordCreateResult
  :: ProviderOperationReference
  -> CheckoutExecution
  -> Checkout.PaymentAttemptReference
  -> Checkout.PaymentProvider
  -> Text
  -> Text
  -> Text
  -> AdapterResult
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ProviderOperationRecord)
recordCreateResult operationRef checkout attempt provider merchantRef providerReference
    encryptionKey result correlationId now
  | adapterResultState result `notElem`
      [AdapterRequiresCustomerAction, AdapterPending] =
      pure (Left "Provider create returned an unsupported terminal state")
  | not (validEncryptionKey encryptionKey) =
      pure (Left "Provider operation encryption key is invalid")
  | otherwise = do
      transactionSave
      let stage = case adapterResultState result of
            AdapterRequiresCustomerAction -> Checkout.AttemptRequiresCustomerAction
            _ -> Checkout.AttemptProcessing
          operationStatus = case adapterResultState result of
            AdapterRequiresCustomerAction -> "requires_customer_action"
            _ -> "processing"
          resourceType = case provider of
            Checkout.ProviderPlaceToPay -> "session"
            Checkout.ProviderPayPhone -> "sale"
            _ -> "payment"
          resourcePath = case provider of
            Checkout.ProviderPlaceToPay -> Just ("/api/session/" <> adapterResultExternalId result)
            Checkout.ProviderPayPhone
              -- A Button binding holds the opaque preparation ID, not a sale.
              | payPhoneButtonReferencePrefix `T.isPrefixOf` providerReference -> Nothing
              | otherwise -> Just ("/api/Sale/" <> adapterResultExternalId result)
            _ -> Nothing
      binding <- Checkout.bindProviderResource Checkout.ProviderBindingCreation
        { Checkout.pbcAttempt = attempt
        , Checkout.pbcCheckout = ceCheckout checkout
        , Checkout.pbcProvider = provider
        , Checkout.pbcEnvironment = ceEnvironment checkout
        , Checkout.pbcMerchantRef = merchantRef
        , Checkout.pbcResourceType = resourceType
        , Checkout.pbcProviderResource = adapterResultExternalId result
        , Checkout.pbcResourcePath = resourcePath
        , Checkout.pbcOrderReference = providerReference
        , Checkout.pbcAmountMinor = ceTotalMinor checkout
        , Checkout.pbcCurrency = ceCurrency checkout
        , Checkout.pbcStage = stage
        , Checkout.pbcOccurredAt = now
        , Checkout.pbcCorrelationId = correlationId
        }
      case binding of
        Left problem -> transactionUndo >> pure (Left problem)
        Right () -> do
          updated <- rawSql
            "UPDATE commerce_provider_operation SET status = ?, outcome_certainty = ?,\
            \ provider_resource_id = COALESCE(provider_resource_id, ?),\
            \ redirect_url_ciphertext = CASE WHEN ?::text IS NULL THEN NULL\
            \   ELSE pgp_sym_encrypt(?::text, ?, 'cipher-algo=aes256,compress-algo=1') END,\
            \ completed_at = ?, updated_at = ?, last_error_code = NULL\
            \ WHERE id = ?::uuid AND status = 'in_flight'\
            \ AND (provider_resource_id IS NULL OR provider_resource_id = ?)\
            \ RETURNING id::text"
            [ PersistText operationStatus
            , PersistText (outcomeCertaintyText (adapterResultCertainty result))
            , PersistText (adapterResultExternalId result)
            , maybe PersistNull PersistText (adapterResultRedirectUrl result)
            , maybe PersistNull PersistText (adapterResultRedirectUrl result)
            , PersistText encryptionKey
            , PersistUTCTime now
            , PersistUTCTime now
            , PersistText (providerOperationReferenceId operationRef)
            , PersistText (adapterResultExternalId result)
            ] :: SqlPersistT IO [Single Text]
          case updated of
            [_] -> do
              loaded <- loadOperation operationRef encryptionKey
              case loaded of
                Left problem -> transactionUndo >> pure (Left problem)
                Right completed -> transactionSave >> pure (Right completed)
            [] -> transactionUndo >>
              pure (Left "Provider operation changed concurrently")
            _ -> transactionUndo >>
              pure (Left "Provider operation completion was ambiguous")

recordAmbiguousOperation
  :: ProviderOperationReference
  -> CheckoutExecution
  -> Checkout.PaymentAttemptReference
  -> Checkout.PaymentProvider
  -> Text
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordAmbiguousOperation operationRef checkout attempt provider errorCode correlationId now = do
  rawExecute
    "UPDATE commerce_provider_operation SET status = 'ambiguous',\
    \ outcome_certainty = 'ambiguous', last_error_code = ?, completed_at = ?, updated_at = ?\
    \ WHERE id = ?::uuid AND status = 'in_flight'"
    [ PersistText (safeErrorCode errorCode)
    , PersistUTCTime now
    , PersistUTCTime now
    , PersistText (providerOperationReferenceId operationRef)
    ]
  rawExecute
    "UPDATE commerce_payment_attempt SET status = 'requires_review',\
    \ failure_code = ?, failure_summary = 'Provider outcome is ambiguous; reconcile before retry or fallback.',\
    \ updated_at = ? WHERE id = ?::uuid AND status <> 'succeeded'"
    [ PersistText (safeErrorCode errorCode)
    , PersistUTCTime now
    , PersistText (Checkout.paymentAttemptReferenceId attempt)
    ]
  rawExecute
    "UPDATE commerce_checkout_session SET status = 'processing', updated_at = ?\
    \ WHERE id = ?::uuid AND status IN ('awaiting_payment','processing','failed')"
    [ PersistUTCTime now
    , PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))
    ]
  rawExecute
    "INSERT INTO commerce_checkout_audit_event (\
    \ checkout_id, event_type, from_status, to_status, actor_type, correlation_id, metadata\
    \) VALUES (?::uuid, 'provider_outcome_ambiguous', NULL, 'processing', 'system', ?,\
    \ jsonb_build_object('provider', ?, 'operation_id', ?))"
    [ PersistText (Checkout.checkoutReferenceId (ceCheckout checkout))
    , PersistText correlationId
    , PersistText (Checkout.paymentProviderText provider)
    , PersistText (providerOperationReferenceId operationRef)
    ]

-- Authorize a polling read before consulting decryption configuration. Completed
-- or expired checkouts remain readable; this is not admission for a new charge.
authorizeCreateOperation
  :: Text -> Text -> Text
  -> SqlPersistT IO (Either Text ProviderOperationReference)
authorizeCreateOperation checkoutId attemptId lookupTokenHash = do
  refs <- rawSql
    "SELECT operation.id::text FROM commerce_provider_operation operation\
    \ JOIN commerce_payment_attempt attempt ON attempt.id = operation.payment_attempt_id\
    \ JOIN commerce_checkout_session checkout ON checkout.id = attempt.checkout_id\
    \ WHERE checkout.id = ?::uuid AND attempt.id = ?::uuid\
    \ AND checkout.lookup_token_hash = ? AND operation.operation = 'create'"
    [ PersistText checkoutId
    , PersistText attemptId
    , PersistText lookupTokenHash
    ] :: SqlPersistT IO [Single Text]
  pure $ case refs of
    [Single operationId] -> Right (ProviderOperationReference operationId)
    [] -> Left "Provider operation was not found"
    _ -> Left "Provider operation lookup was ambiguous"

loadAuthorizedCreateOperation
  :: Text
  -> Text
  -> Text
  -> Text
  -> SqlPersistT IO (Either Text ProviderOperationRecord)
loadAuthorizedCreateOperation checkoutId attemptId lookupTokenHash encryptionKey
  | not (validEncryptionKey encryptionKey) =
      pure (Left "Provider operation encryption key is invalid")
  | otherwise = do
      authorized <- authorizeCreateOperation checkoutId attemptId lookupTokenHash
      case authorized of
        Right operationRef -> loadOperation operationRef encryptionKey
        Left err -> pure (Left err)

-- | Authenticate and validate an exact request replay without checking whether
-- a NEW charge may be started. Account suspension and checkout expiry must not
-- hide an already contacted provider's durable outcome. This function never
-- claims an operation, mutates payment state, or contacts a provider.
loadAuthorizedCreateReplay
  :: Text -> Text -> Checkout.PaymentProvider -> PaymentMethod -> Text
  -> Maybe Text -> Maybe Text -> Text
  -> SqlPersistT IO (Either Text (Maybe ProviderOperationRecord))
loadAuthorizedCreateReplay checkoutId lookupTokenHash provider method idempotencyKey
    buyerPhone buyerCountryCode encryptionKey = do
  rows <- rawSql
    "SELECT operation.id::text, operation.provider_reference, operation.request_sha256,\
    \ checkout.total_minor, checkout.currency, COALESCE(\
    \ operation.provider = attempt.provider AND operation.environment = attempt.environment\
    \ AND operation.merchant_account_ref = attempt.merchant_account_ref\
    \ AND operation.idempotency_key = attempt.idempotency_key\
    \ AND attempt.operation = 'create' AND attempt.environment = checkout.environment\
    \ AND attempt.amount_minor = checkout.total_minor AND attempt.currency = checkout.currency\
    \ AND intent.checkout_id = checkout.id\
    \ AND intent.provider = attempt.provider AND intent.amount_minor = attempt.amount_minor\
    \ AND intent.currency = attempt.currency AND intent.payment_method = ?\
    \ AND intent.capture_method = 'automatic', FALSE)\
    \ FROM commerce_provider_operation operation\
    \ JOIN commerce_payment_attempt attempt ON attempt.id = operation.payment_attempt_id\
    \ JOIN commerce_checkout_session checkout ON checkout.id = attempt.checkout_id\
    \ LEFT JOIN commerce_payment_intent intent ON intent.id = attempt.payment_intent_id\
    \ WHERE checkout.id = ?::uuid AND checkout.lookup_token_hash = ?\
    \ AND operation.provider = ? AND operation.operation = 'create'\
    \ AND operation.idempotency_key = ?"
    [ PersistText (paymentMethodText method), PersistText checkoutId
    , PersistText lookupTokenHash, PersistText (Checkout.paymentProviderText provider)
    , PersistText idempotencyKey
    ] :: SqlPersistT IO
      [(Single Text, Single Text, Single Text, Single Int64, Single Text, Single Bool)]
  case rows of
    [] -> pure (Right Nothing)
    [(Single operationId, Single reference, Single fingerprint, Single amount,
        Single currency, Single bindingsMatch)]
      | not bindingsMatch || fingerprint /= providerCreateRequestFingerprint
          (Checkout.CheckoutReference checkoutId) provider method reference amount currency
          buyerPhone buyerCountryCode ->
          pure (Left "Provider operation replay conflicts with immutable fields")
      | not (validEncryptionKey encryptionKey) ->
          pure (Left "Provider operation encryption key is invalid")
      | otherwise -> fmap Just <$> loadOperation
          (ProviderOperationReference operationId) encryptionKey
    _ -> pure (Left "Provider operation replay lookup was ambiguous")

-- Keep the original fingerprint byte format for already persisted operations.
-- Both creation and recovery normalize contact fields identically; neither
-- credentials, mutable account configuration, IP nor User-Agent are identity.
providerCreateRequestFingerprint
  :: Checkout.CheckoutReference -> Checkout.PaymentProvider -> PaymentMethod
  -> Text -> Int64 -> Text -> Maybe Text -> Maybe Text -> Text
providerCreateRequestFingerprint checkout provider method reference amount currency phone country =
  TE.decodeUtf8 (BAE.convertToBase BAE.Base16 (hash (TE.encodeUtf8 identity) :: Digest SHA256))
  where
    identity = T.intercalate "|"
      [ Checkout.checkoutReferenceId checkout, Checkout.paymentProviderText provider
      , paymentMethodText method, paymentMethodText method, reference, T.pack (show amount)
      , T.toUpper currency, fromMaybe "" (T.strip <$> phone), fromMaybe "" (T.strip <$> country)
      ]

-- A Button notification carries a transaction ID, whereas its immutable
-- binding stores the opaque preparation ID. Resolve that existing binding
-- by the merchant's original reference, scoped to the account and environment.
loadNotificationPayment
  :: Checkout.PaymentProvider -> Checkout.CheckoutEnvironment -> Text -> Text -> Maybe Text
  -> SqlPersistT IO (Either Text BoundProviderPayment)
loadNotificationPayment provider environment merchantRef externalId reference
  | provider == Checkout.ProviderPayPhone
  , Just ref <- reference
  , payPhoneButtonReferencePrefix `T.isPrefixOf` ref = do
      rows <- rawSql
        "SELECT provider_resource_id FROM commerce_provider_binding\
        \ WHERE provider = 'payphone' AND environment = ? AND merchant_account_ref = ?\
        \ AND resource_type = 'sale' AND merchant_reference = ? LIMIT 2"
        [ PersistText (Checkout.checkoutEnvironmentText environment)
        , PersistText merchantRef, PersistText ref ] :: SqlPersistT IO [Single Text]
      case rows of
        [Single prepareId] -> loadBoundProviderPayment provider environment merchantRef prepareId reference
        _ -> pure (Left "PayPhone Button callback does not identify a unique payment")
  | otherwise = loadBoundProviderPayment provider environment merchantRef externalId reference

loadBoundProviderPayment
  :: Checkout.PaymentProvider
  -> Checkout.CheckoutEnvironment
  -> Text
  -> Text
  -> Maybe Text
  -> SqlPersistT IO (Either Text BoundProviderPayment)
loadBoundProviderPayment provider environment merchantRef providerResource
    callbackReference = do
  rows <- rawSql
    "SELECT checkout.id::text, checkout.domain_order_id, attempt.id::text,\
    \ attempt.payment_intent_id::text, binding.resource_type,\
    \ binding.provider_resource_path, binding.merchant_reference,\
    \ binding.amount_minor, binding.currency\
    \ FROM commerce_provider_binding binding\
    \ JOIN commerce_payment_attempt attempt ON attempt.id = binding.payment_attempt_id\
    \ JOIN commerce_payment_intent intent ON intent.id = attempt.payment_intent_id\
    \ JOIN commerce_checkout_session checkout ON checkout.id = attempt.checkout_id\
    \ WHERE binding.provider = ? AND binding.environment = ?\
    \ AND binding.merchant_account_ref = ? AND binding.provider_resource_id = ?\
    \ AND (?::text IS NULL OR binding.merchant_reference = ?)\
    \ AND ((binding.provider = 'placetopay' AND binding.resource_type = 'session')\
    \   OR (binding.provider = 'payphone' AND binding.resource_type = 'sale'))\
    \ AND attempt.provider = binding.provider\
    \ AND attempt.environment = binding.environment\
    \ AND attempt.merchant_account_ref = binding.merchant_account_ref\
    \ AND checkout.environment = binding.environment\
    \ AND attempt.amount_minor = checkout.total_minor\
    \ AND binding.amount_minor = checkout.total_minor\
    \ AND attempt.currency = checkout.currency\
    \ AND binding.currency = checkout.currency\
    \ AND intent.checkout_id = checkout.id\
    \ AND intent.provider = binding.provider\
    \ AND intent.amount_minor = checkout.total_minor\
    \ AND intent.currency = checkout.currency"
    [ PersistText (Checkout.paymentProviderText provider)
    , PersistText (Checkout.checkoutEnvironmentText environment)
    , PersistText merchantRef
    , PersistText providerResource
    , maybe PersistNull PersistText callbackReference
    , maybe PersistNull PersistText callbackReference
    ] :: SqlPersistT IO
      [(Single Text, Single Text, Single Text, Single Text, Single Text,
        Single (Maybe Text), Single Text, Single Int64, Single Text)]
  pure $ case rows of
    [(Single checkoutId, Single domainOrderId, Single attemptId,
      Single intentId, Single resourceType, Single resourcePath,
      Single providerReference, Single amountMinor, Single currency)] ->
        Right BoundProviderPayment
          { bppCheckout = Checkout.CheckoutReference checkoutId
          , bppDomainOrderId = domainOrderId
          , bppAttempt = Checkout.PaymentAttemptReference attemptId
          , bppPaymentIntentId = intentId
          , bppProvider = provider
          , bppEnvironment = environment
          , bppMerchantRef = merchantRef
          , bppResourceType = resourceType
          , bppProviderResourceId = providerResource
          , bppProviderResourcePath = resourcePath
          , bppProviderReference = providerReference
          , bppAmountMinor = amountMinor
          , bppCurrency = currency
          }
    [] -> Left "Provider callback does not match an immutable payment binding"
    _ -> Left "Provider callback matched multiple immutable payment bindings"

-- Called only after authenticating/rebinding a no-charge query and locking its
-- operation. True means coherent terminal financial history already exists and
-- MUST NOT be rewritten (including legacy cancelled intents/failed attempts).
-- False permits a first transition. Neither result authorizes another charge.
validateNoChargeObservation :: BoundProviderPayment -> SqlPersistT IO (Either Text Bool)
validateNoChargeObservation payment = do
  rows <- rawSql
    "SELECT intent.status,attempt.status,intent.authorized_minor,intent.captured_minor,\
    \ intent.refunded_minor,EXISTS (SELECT 1 FROM commerce_ledger_transaction txn\
    \ WHERE txn.source_id=attempt.id::text AND txn.status='posted')\
    \ FROM commerce_payment_attempt attempt\
    \ JOIN commerce_payment_intent intent ON intent.id=attempt.payment_intent_id\
    \ WHERE attempt.id=?::uuid AND intent.id=?::uuid AND attempt.checkout_id=?::uuid\
    \ AND intent.checkout_id=attempt.checkout_id AND attempt.provider=?\
    \ AND intent.provider=attempt.provider AND attempt.environment=?\
    \ AND attempt.merchant_account_ref=? AND attempt.amount_minor=?\
    \ AND intent.amount_minor=attempt.amount_minor AND attempt.currency=?\
    \ AND intent.currency=attempt.currency FOR UPDATE OF intent,attempt"
    [ PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
    , PersistText (bppPaymentIntentId payment)
    , PersistText (Checkout.checkoutReferenceId (bppCheckout payment))
    , PersistText (Checkout.paymentProviderText (bppProvider payment))
    , PersistText (Checkout.checkoutEnvironmentText (bppEnvironment payment))
    , PersistText (bppMerchantRef payment), PersistInt64 (bppAmountMinor payment)
    , PersistText (bppCurrency payment)
    ] :: SqlPersistT IO
      [(Single Text, Single Text, Single Int64, Single Int64, Single Int64, Single Bool)]
  pure $ case rows of
    [(Single intentStatus, Single attemptStatus, Single authorized,
      Single captured, Single refunded, Single posted)]
      | authorized /= 0 || captured /= 0 || refunded /= 0 || posted ->
          Left "No-charge evidence conflicts with recorded financial amounts"
      | intentStatus `elem` ["failed", "cancelled"] ->
          if attemptStatus `elem` ["failed", "cancelled"] then Right True
          else Left "No-charge terminal intent and attempt disagree"
      | intentStatus `elem` ["requires_payment_method", "requires_customer_action", "processing"]
          && attemptStatus `elem` ["created", "requires_customer_action", "processing",
              "failed", "cancelled", "expired", "requires_review"] -> Right False
      | otherwise -> Left "No-charge evidence conflicts with the payment lifecycle"
    _ -> Left "No-charge evidence does not match its payment binding"

-- | Called only after an authenticated query has matched a reloaded immutable
-- binding. A closed checkout cannot consume inventory or recognize a capture.
-- Keep exact observed money in a review record instead. This is NOT a ledger,
-- settlement, receipt, refund instruction or permission to release a hold.
--
-- Lock order matches reconciliation: operation, then checkout/attempt. The
-- deterministic primary key also deduplicates across callbacks and job leases.
-- Once evidence exists, later status queries cannot release it, even if an
-- operator changes the exception's workflow status or reopens the checkout.
reviewClosedCheckoutApproval
  :: BoundProviderPayment -> AdapterResult -> Text -> UTCTime
  -> SqlPersistT IO (Either Text Bool)
reviewClosedCheckoutApproval payment result correlation now = do
  operations <- rawSql
    "SELECT id::text FROM commerce_provider_operation\
    \ WHERE payment_attempt_id=?::uuid AND operation='create'\
    \ AND provider=? AND environment=? AND merchant_account_ref=?\
    \ AND provider_resource_id=? AND provider_reference=? FOR UPDATE"
    [ PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
    , PersistText (Checkout.paymentProviderText (bppProvider payment))
    , PersistText (Checkout.checkoutEnvironmentText (bppEnvironment payment))
    , PersistText (bppMerchantRef payment), PersistText (bppProviderResourceId payment)
    , PersistText (bppProviderReference payment)
    ] :: SqlPersistT IO [Single Text]
  case operations of
    [Single operationId] -> do
      states <- rawSql
        "SELECT checkout.status FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
        \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid\
        \ AND checkout.total_minor=? AND checkout.currency=?\
        \ AND attempt.amount_minor=checkout.total_minor AND attempt.currency=checkout.currency\
        \ FOR UPDATE OF checkout,attempt"
        [ PersistText (Checkout.checkoutReferenceId (bppCheckout payment))
        , PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
        , PersistInt64 (bppAmountMinor payment), PersistText (bppCurrency payment)
        ] :: SqlPersistT IO [Single Text]
      case states of
        [Single checkoutStatus] -> do
          let exceptionId = closedCheckoutApprovalId operationId
              scope =
                [ PersistText (Checkout.paymentProviderText (bppProvider payment))
                , PersistText (Checkout.checkoutEnvironmentText (bppEnvironment payment))
                , PersistText (bppMerchantRef payment)
                , PersistText (Checkout.checkoutReferenceId (bppCheckout payment))
                , PersistText (bppProviderResourceId payment)
                , PersistInt64 (bppAmountMinor payment), PersistInt64 (bppAmountMinor payment)
                , PersistText (bppCurrency payment)
                ]
              matches = rawSql
                "SELECT COALESCE(provider=? AND environment=? AND merchant_account_ref=?\
                \ AND internal_reference=? AND provider_reference=?\
                \ AND expected_amount_minor=? AND actual_amount_minor=? AND currency=?\
                \ AND exception_type='verified_payment_on_closed_checkout',FALSE)\
                \ FROM commerce_reconciliation_exception WHERE id=?::uuid FOR SHARE"
                (scope <> [PersistText exceptionId]) :: SqlPersistT IO [Single Bool]
          existing <- matches
          case existing of
            [Single True] -> pure (Right True)
            [] | checkoutStatus `elem` ["expired", "cancelled"]
                && adapterResultState result == AdapterSucceeded -> do
              inserted <- rawSql
                "INSERT INTO commerce_reconciliation_exception(id,exception_type,provider,environment,\
                \ merchant_account_ref,internal_reference,provider_reference,expected_amount_minor,\
                \ actual_amount_minor,currency,status,detected_at)\
                \ VALUES (?::uuid,'verified_payment_on_closed_checkout',?,?,?,?,?,?,?,?,'open',?)\
                \ ON CONFLICT (id) DO NOTHING RETURNING id::text"
                ([PersistText exceptionId] <> scope <> [PersistUTCTime now])
                :: SqlPersistT IO [Single Text]
              verified <- matches
              if verified /= [Single True]
                then pure (Left "Closed checkout approval evidence conflicts with its binding")
                else do
                  when (not (null inserted)) $ rawExecute
                    "INSERT INTO commerce_checkout_audit_event(checkout_id,event_type,from_status,\
                    \ to_status,actor_type,correlation_id,metadata,created_at)\
                    \ VALUES (?::uuid,'verified_payment_on_closed_checkout',?,?,'provider',?,\
                    \ jsonb_build_object('exception_id',?::text,'attempt_id',?::text,\
                    \ 'operation_id',?::text,'evidence','server_to_server'),?)"
                    [ PersistText (Checkout.checkoutReferenceId (bppCheckout payment))
                    , PersistText checkoutStatus, PersistText checkoutStatus, PersistText correlation
                    , PersistText exceptionId
                    , PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
                    , PersistText operationId, PersistUTCTime now
                    ]
                  pure (Right True)
            [] -> pure (Right False)
            _ -> pure (Left "Closed checkout approval evidence conflicts with its binding")
        _ -> pure (Left "Closed checkout review does not match its payment binding")
    _ -> pure (Left "Provider create operation was not found for reconciliation")

-- A versioned name in the URL UUID namespace, not an authentication token.
-- Only canonical operation IDs loaded from PostgreSQL are passed here.
closedCheckoutApprovalId :: Text -> Text
closedCheckoutApprovalId operationId = toText $ UUID5.generateNamed UUID5.namespaceURL $
  BS.unpack (TE.encodeUtf8 ("urn:tdf:payment-review:closed-checkout:v1:" <> operationId))

recordReconciledCreateResult
  :: BoundProviderPayment
  -> AdapterResult
  -> UTCTime
  -> SqlPersistT IO (Either Text ())
recordReconciledCreateResult payment result now =
  case reconciledOperationState result of
    Left problem -> pure (Left problem)
    Right (nextStatus, certainty) -> do
      current <- rawSql
        "SELECT status, outcome_certainty FROM commerce_provider_operation\
        \ WHERE payment_attempt_id = ?::uuid AND operation = 'create'\
        \ AND provider_resource_id = ? FOR UPDATE"
        [ PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
        , PersistText (bppProviderResourceId payment)
        ] :: SqlPersistT IO [(Single Text, Single Text)]
      case current of
        [] -> pure (Left "Provider create operation was not found for reconciliation")
        [(Single currentStatus, Single currentCertainty)]
          | currentStatus `elem` ["succeeded", "confirmed_no_charge"] ->
              if currentStatus == nextStatus
                  && currentCertainty == outcomeCertaintyText certainty
                then pure (Right ())
                else pure (Left "Provider reconciliation conflicts with a terminal operation")
          | otherwise -> do
              updated <- rawSql
                "UPDATE commerce_provider_operation SET status = ?, outcome_certainty = ?,\
                \ last_error_code = NULL, completed_at = ?, updated_at = ?\
                \ WHERE payment_attempt_id = ?::uuid AND operation = 'create'\
                \ AND provider_resource_id = ? AND status = ? RETURNING id::text"
                [ PersistText nextStatus
                , PersistText (outcomeCertaintyText certainty)
                , PersistUTCTime now
                , PersistUTCTime now
                , PersistText (Checkout.paymentAttemptReferenceId (bppAttempt payment))
                , PersistText (bppProviderResourceId payment)
                , PersistText currentStatus
                ] :: SqlPersistT IO [Single Text]
              pure $ case updated of
                [_] -> Right ()
                [] -> Left "Provider create operation changed concurrently"
                _ -> Left "Provider create operation reconciliation was ambiguous"
        _ -> pure (Left "Provider create operation lookup was ambiguous")

reconciledOperationState
  :: AdapterResult
  -> Either Text (Text, ProviderOutcomeCertainty)
reconciledOperationState result = case adapterResultState result of
  AdapterSucceeded -> Right ("succeeded", ProviderSucceeded)
  AdapterDeclined -> Right ("confirmed_no_charge", ProviderConfirmedNoCharge)
  AdapterCancelled -> Right ("confirmed_no_charge", ProviderConfirmedNoCharge)
  AdapterPending -> Right ("processing", ProviderAmbiguous)
  AdapterRequiresCustomerAction -> Right ("requires_customer_action", ProviderAmbiguous)
  AdapterUnknown -> Right ("ambiguous", ProviderAmbiguous)
  AdapterAuthorized -> Left "Provider query returned an unsupported authorization state"
  AdapterReversed -> Left "Provider query returned an unsupported reversal state"

-- | Merchant reference, attempt amount and currency, and the operation's last
-- change, for a buyer-facing payment summary. Callers authorize first.
-- | A buyer watching the return page should not wait out the scheduled
-- backoff (30 s, 60 s, 120 s, ...) of a Placetopay check that ran while they
-- were still on the provider's page. An authorized read brings the next
-- scheduled check forward to at most 'watchedPlaceToPayQuerySpacingSeconds'
-- after the previous one (or after the job was queued, whose first check is
-- otherwise 30 s away), for the first 'watchedPlaceToPayQueryAttempts'
-- checks only. It never moves a check earlier than that, never touches a
-- leased, completed or dead-lettered job, and changes no payment state; the
-- per-provider query budget still spaces every request to Placetopay.
watchedPlaceToPayQueryAttempts :: Int
watchedPlaceToPayQueryAttempts = 6

watchedPlaceToPayQuerySpacingSeconds :: Int
watchedPlaceToPayQuerySpacingSeconds = 15

expediteWatchedPlaceToPayQuery :: ProviderOperationReference -> SqlPersistT IO Bool
expediteWatchedPlaceToPayQuery operationRef = do
  rows <- rawSql
    "UPDATE commerce_provider_query_job job\
    \ SET next_attempt_at=GREATEST(COALESCE(job.last_attempt_at,job.created_at)+(? * INTERVAL '1 second'),clock_timestamp())\
    \ FROM commerce_provider_operation operation\
    \ WHERE job.operation_id=?::uuid AND operation.id=job.operation_id\
    \ AND operation.provider='placetopay' AND operation.operation='create'\
    \ AND operation.outcome_certainty='ambiguous'\
    \ AND job.status IN ('pending','retry') AND job.attempt_count<?\
    \ AND job.next_attempt_at>GREATEST(COALESCE(job.last_attempt_at,job.created_at)+(? * INTERVAL '1 second'),clock_timestamp())\
    \ RETURNING job.operation_id::text"
    [ PersistInt64 (fromIntegral watchedPlaceToPayQuerySpacingSeconds)
    , PersistText (providerOperationReferenceId operationRef)
    , PersistInt64 (fromIntegral watchedPlaceToPayQueryAttempts)
    , PersistInt64 (fromIntegral watchedPlaceToPayQuerySpacingSeconds)
    ] :: SqlPersistT IO [Single Text]
  pure (not (null rows))

loadOperationReceipt
  :: ProviderOperationReference
  -> SqlPersistT IO (Maybe (Text, Int64, Text, UTCTime))
loadOperationReceipt operationRef = do
  rows <- rawSql
    "SELECT operation.provider_reference, attempt.amount_minor, attempt.currency, operation.updated_at\
    \ FROM commerce_provider_operation operation\
    \ JOIN commerce_payment_attempt attempt ON attempt.id = operation.payment_attempt_id\
    \ WHERE operation.id = ?::uuid"
    [PersistText (providerOperationReferenceId operationRef)]
    :: SqlPersistT IO [(Single Text, Single Int64, Single Text, Single UTCTime)]
  pure $ case rows of
    [(Single reference, Single amount, Single currency, Single updatedAt)] ->
      Just (reference, amount, currency, updatedAt)
    _ -> Nothing

-- | Every payment attempt of a checkout that reached a provider, newest
-- first, for the buyer's payment history. Nothing when the lookup token does
-- not open this checkout.
listCheckoutCreateAttempts :: Text -> Text -> SqlPersistT IO (Maybe [Text])
listCheckoutCreateAttempts checkoutId lookupTokenHash = do
  checkouts <- rawSql
    "SELECT id::text FROM commerce_checkout_session\
    \ WHERE id = ?::uuid AND lookup_token_hash = ?"
    [PersistText checkoutId, PersistText lookupTokenHash] :: SqlPersistT IO [Single Text]
  case checkouts of
    [_] -> do
      attempts <- rawSql
        "SELECT attempt.id::text FROM commerce_payment_attempt attempt\
        \ JOIN commerce_provider_operation operation\
        \   ON operation.payment_attempt_id = attempt.id AND operation.operation = 'create'\
        \ WHERE attempt.checkout_id = ?::uuid\
        \ GROUP BY attempt.id, attempt.created_at HAVING count(*) = 1\
        \ ORDER BY attempt.created_at DESC, attempt.id LIMIT 50"
        [PersistText checkoutId] :: SqlPersistT IO [Single Text]
      pure (Just [attemptId | Single attemptId <- attempts])
    _ -> pure Nothing

-- | Keep the provider's authorization code of a payment that is already
-- recorded as succeeded. The first code stands; the code changes no state.
recordProviderAuthorizationCode
  :: Checkout.PaymentAttemptReference -> Checkout.PaymentProvider -> Text -> SqlPersistT IO ()
recordProviderAuthorizationCode attempt provider code = rawExecute
  "INSERT INTO commerce_provider_authorization_code(payment_attempt_id, authorization_code)\
  \ SELECT attempt.id, ? FROM commerce_payment_attempt attempt\
  \ WHERE attempt.id = ?::uuid AND attempt.status = 'succeeded' AND attempt.provider = ?\
  \ ON CONFLICT (payment_attempt_id) DO NOTHING"
  [ PersistText code
  , PersistText (Checkout.paymentAttemptReferenceId attempt)
  , PersistText (Checkout.paymentProviderText provider)
  ]

loadProviderAuthorizationCode :: Checkout.PaymentAttemptReference -> SqlPersistT IO (Maybe Text)
loadProviderAuthorizationCode attempt = do
  rows <- rawSql
    "SELECT authorization_code FROM commerce_provider_authorization_code\
    \ WHERE payment_attempt_id = ?::uuid"
    [PersistText (Checkout.paymentAttemptReferenceId attempt)] :: SqlPersistT IO [Single Text]
  pure $ case rows of
    [Single code] -> Just code
    _ -> Nothing

loadOperationByPreparation
  :: ProviderOperationPreparation
  -> SqlPersistT IO (Either Text ProviderOperationRecord)
loadOperationByPreparation ProviderOperationPreparation{..} = do
  rows <- rawSql
    "SELECT id::text, status, outcome_certainty, provider_resource_id\
    \ FROM commerce_provider_operation WHERE payment_attempt_id = ?::uuid\
    \ AND operation = ? AND idempotency_key = ?\
    \ AND provider = ? AND environment = ? AND merchant_account_ref = ?\
    \ AND provider_reference = ?\
    \ AND request_sha256 = ?"
    [ PersistText (Checkout.paymentAttemptReferenceId popAttempt)
    , PersistText (adapterOperationText popOperation)
    , PersistText popIdempotencyKey
    , PersistText (Checkout.paymentProviderText popProvider)
    , PersistText (Checkout.checkoutEnvironmentText popEnvironment)
    , PersistText popMerchantRef
    , PersistText popProviderReference
    , PersistText popRequestSha256
    ] :: SqlPersistT IO [(Single Text, Single Text, Single Text, Single (Maybe Text))]
  pure $ case rows of
    [(Single operationId, Single status, Single certainty, Single resourceId)] -> do
      parsedCertainty <- outcomeCertaintyFromText certainty
      Right ProviderOperationRecord
        { porReference = ProviderOperationReference operationId
        , porAttempt = popAttempt
        , porProvider = popProvider
        , porStatus = status
        , porOutcomeCertainty = parsedCertainty
        , porProviderResourceId = resourceId
        , porRedirectUrl = Nothing
        }
    [] -> Left "Provider operation idempotency key conflicts with immutable fields"
    _ -> Left "Provider operation idempotency lookup was ambiguous"

-- Stop handing out the Button page ten minutes after preparation. A link
-- withheld locally does not prove provider expiry or authorize another charge.
loadOperation
  :: ProviderOperationReference
  -> Text
  -> SqlPersistT IO (Either Text ProviderOperationRecord)
loadOperation operationRef encryptionKey = do
  rows <- rawSql
    "SELECT operation.payment_attempt_id::text, operation.provider,\
    \ CASE WHEN review.id IS NOT NULL THEN 'ambiguous' ELSE operation.status END,\
    \ CASE WHEN review.id IS NOT NULL THEN 'ambiguous' ELSE operation.outcome_certainty END,\
    \ operation.provider_resource_id,\
    \ CASE WHEN review.id IS NOT NULL OR operation.redirect_url_ciphertext IS NULL THEN NULL\
    \   WHEN left(operation.provider_reference, ?) = ?\
    \     AND operation.created_at < now() - interval '10 minutes' THEN NULL\
    \   ELSE pgp_sym_decrypt(operation.redirect_url_ciphertext, ?) END\
    \ FROM commerce_provider_operation operation\
    \ LEFT JOIN commerce_reconciliation_exception review ON review.id=?::uuid\
    \ WHERE operation.id = ?::uuid"
    [ PersistInt64 (fromIntegral (T.length payPhoneButtonReferencePrefix))
    , PersistText payPhoneButtonReferencePrefix
    , PersistText encryptionKey
    , PersistText (closedCheckoutApprovalId (providerOperationReferenceId operationRef))
    , PersistText (providerOperationReferenceId operationRef)
    ] :: SqlPersistT IO
      [(Single Text, Single Text, Single Text, Single Text,
        Single (Maybe Text), Single (Maybe Text))]
  pure $ case rows of
    [(Single attemptId, Single provider, Single status, Single certainty,
      Single resourceId, Single redirectUrl)] -> do
        parsedProvider <- paymentProviderFromText provider
        parsedCertainty <- outcomeCertaintyFromText certainty
        Right ProviderOperationRecord
          { porReference = operationRef
          , porAttempt = Checkout.PaymentAttemptReference attemptId
          , porProvider = parsedProvider
          , porStatus = status
          , porOutcomeCertainty = parsedCertainty
          , porProviderResourceId = resourceId
          , porRedirectUrl = redirectUrl
          }
    [] -> Left "Provider operation was not found"
    _ -> Left "Provider operation lookup was ambiguous"

adapterOperationText :: AdapterOperation -> Text
adapterOperationText operation = case operation of
  AdapterCreate -> "create"
  AdapterQuery -> "query"
  AdapterCancel -> "cancel"
  AdapterCapture -> "capture"
  AdapterVoid -> "void"
  AdapterRefund -> "refund"
  AdapterSameDayReverse -> "same_day_reverse"

outcomeCertaintyText :: ProviderOutcomeCertainty -> Text
outcomeCertaintyText certainty = case certainty of
  ProviderNotContacted -> "not_contacted"
  ProviderRejectedBeforeCreation -> "rejected_before_creation"
  ProviderConfirmedNoCharge -> "confirmed_no_charge"
  ProviderAmbiguous -> "ambiguous"
  ProviderSucceeded -> "succeeded"

outcomeCertaintyFromText :: Text -> Either Text ProviderOutcomeCertainty
outcomeCertaintyFromText certainty = case certainty of
  "not_contacted" -> Right ProviderNotContacted
  "rejected_before_creation" -> Right ProviderRejectedBeforeCreation
  "confirmed_no_charge" -> Right ProviderConfirmedNoCharge
  "ambiguous" -> Right ProviderAmbiguous
  "succeeded" -> Right ProviderSucceeded
  _ -> Left "Stored provider outcome certainty is invalid"

checkoutEnvironmentFromText :: Text -> Either Text Checkout.CheckoutEnvironment
checkoutEnvironmentFromText environment = case environment of
  "sandbox" -> Right Checkout.CheckoutSandbox
  "production" -> Right Checkout.CheckoutProduction
  _ -> Left "Stored checkout environment is invalid"

paymentProviderFromText :: Text -> Either Text Checkout.PaymentProvider
paymentProviderFromText provider = case provider of
  "placetopay" -> Right Checkout.ProviderPlaceToPay
  "payphone" -> Right Checkout.ProviderPayPhone
  _ -> Left "Stored provider operation provider is invalid"

validIdempotencyKey :: Text -> Bool
validIdempotencyKey value =
  T.length value >= 16 && T.length value <= 128
    && T.all (\character -> character >= '!' && character <= '~') value

validSha256 :: Text -> Bool
validSha256 value =
  T.length value == 64
    && T.all (\character -> character `elem` (['0'..'9'] <> ['a'..'f'])) value

validProviderReference :: Text -> Bool
validProviderReference value =
  not (T.null value)
    && T.length value <= 128
    && T.all (\character ->
      (character >= '0' && character <= '9')
        || (character >= 'A' && character <= 'Z')
        || (character >= 'a' && character <= 'z')
        || character `elem` ("._-" :: String)) value

validEncryptionKey :: Text -> Bool
validEncryptionKey value =
  let normalized = T.strip value
  in T.length normalized >= 32 && T.length normalized <= 256
      && T.all (\character -> character >= '!' && character <= '~') normalized

safeErrorCode :: Text -> Text
safeErrorCode = T.take 120 . T.filter (\character ->
  (character >= '0' && character <= '9')
    || (character >= 'A' && character <= 'Z')
    || (character >= 'a' && character <= 'z')
    || character `elem` ("-_.:" :: String))
