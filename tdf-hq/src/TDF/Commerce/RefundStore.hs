{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Commerce.RefundStore
  ( RefundCreation(..)
  , RefundAllocation(..)
  , RefundReference(..)
  , RefundRecord(..)
  , VerifiedRefund(..)
  , requestSingleLineRefund
  , requestAllocatedRefund
  , approveRefundRequest
  , cancelRefundRequest
  , approveRefundForProcessing
  , recordRefundPending
  , recordRefundFailure
  , recordVerifiedRefund
  , loadRefund
  , listCheckoutRefunds
  , validateRefundAmount
  , validateRefundReason
  , ticketRefundComponents
  ) where

import           Control.Monad (when)
import           Control.Monad.IO.Class (liftIO)
import           Data.Char (isAsciiLower, isDigit)
import           Data.Int (Int64)
import           Data.List (sortOn)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime)
import           Data.UUID (toText)
import           Data.UUID.V4 (nextRandom)
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawExecute, rawSql)

import           TDF.Commerce.CheckoutStore
  ( CheckoutEnvironment
  , CheckoutReference(..)
  , PaymentAttemptReference(..)
  , PaymentProvider
  , checkoutEnvironmentText
  , paymentProviderText
  )
import qualified TDF.Commerce.PaymentIntentStore as Intent
import           TDF.Commerce.StateMachine (PaymentEvent(..))

newtype RefundReference = RefundReference
  { refundReferenceId :: Text
  } deriving (Eq, Show)

data RefundCreation = RefundCreation
  { rcCheckout       :: CheckoutReference
  , rcPaymentAttempt :: PaymentAttemptReference
  , rcProvider       :: PaymentProvider
  , rcEnvironment    :: CheckoutEnvironment
  , rcMerchantRef    :: Text
  , rcAmountMinor    :: Int64
  , rcCurrency       :: Text
  , rcReasonCode     :: Text
  , rcIdempotencyKey :: Text
  , rcRequestedBy    :: Int64
  , rcCreatedAt      :: UTCTime
  }

data RefundAllocation = RefundAllocation
  { raLineItemId :: Text
  , raAmountMinor :: Int64
  } deriving (Eq, Show)

data RefundRecord = RefundRecord
  { rrReference        :: RefundReference
  , rrCheckout         :: CheckoutReference
  , rrPaymentAttempt   :: PaymentAttemptReference
  , rrProvider         :: Text
  , rrEnvironment      :: Text
  , rrMerchantRef      :: Text
  , rrProviderRefundId :: Maybe Text
  , rrStatus           :: Text
  , rrAmountMinor      :: Int64
  , rrCurrency         :: Text
  , rrReasonCode       :: Text
  , rrIdempotencyKey   :: Text
  , rrRequestedBy      :: Int64
  , rrApprovedBy       :: Maybe Int64
  , rrCreatedAt        :: UTCTime
  , rrCompletedAt      :: Maybe UTCTime
  } deriving (Eq, Show)

data VerifiedRefund = VerifiedRefund
  { vrRefund          :: RefundReference
  , vrProviderRefund  :: Text
  , vrAmountMinor     :: Int64
  , vrCurrency        :: Text
  , vrOccurredAt      :: UTCTime
  , vrCorrelationId   :: Text
  }

requestSingleLineRefund
  :: RefundCreation
  -> SqlPersistT IO (Either Text RefundRecord)
requestSingleLineRefund creation@RefundCreation{..} = do
  lineItems <- (rawSql
    "SELECT id::text FROM commerce_checkout_line_item\
    \ WHERE checkout_id = ?::uuid ORDER BY line_number"
    [PersistText (checkoutReferenceId rcCheckout)]
    :: SqlPersistT IO [Single Text])
  case lineItems of
    [Single lineItemId] -> requestAllocatedRefund creation
      [RefundAllocation lineItemId rcAmountMinor]
    _ -> pure (Left "Service refund requires exactly one immutable checkout line")

requestAllocatedRefund
  :: RefundCreation
  -> [RefundAllocation]
  -> SqlPersistT IO (Either Text RefundRecord)
requestAllocatedRefund creation@RefundCreation{..} allocations
  | rcRequestedBy <= 0 = pure (Left "Refund requester must be an authenticated party")
  | not (validIdempotencyKey rcIdempotencyKey) =
      pure (Left "Refund Idempotency-Key must contain 16 to 128 visible ASCII characters")
  | null allocations = pure (Left "Refund requires at least one immutable line allocation")
  | any invalidAllocation allocations =
      pure (Left "Refund allocations require unique UUID line IDs and positive amounts")
  | sum (map (toInteger . raAmountMinor) allocations) /= toInteger rcAmountMinor =
      pure (Left "Refund allocations must equal the requested amount")
  | otherwise = case validateRefundReason rcReasonCode of
      Left message -> pure (Left message)
      Right reason -> do
        activeRows <- (rawSql
          "SELECT EXISTS (SELECT 1 FROM commerce_refund_reason_code\
          \ WHERE reason_code = ? AND active)"
          [PersistText reason] :: SqlPersistT IO [Single Bool])
        case activeRows of
          [Single True] -> requestAgainstPayment reason
          _ -> pure (Left "Refund reason code is not active")
  where
    requestAgainstPayment reason = do
      paymentRows <- (rawSql
        "SELECT checkout.paid_minor, checkout.refunded_minor, checkout.currency\
        \ FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id = checkout.id\
        \ WHERE checkout.id = ?::uuid AND attempt.id = ?::uuid\
        \ AND attempt.status = 'succeeded' AND attempt.provider = ?\
        \ AND attempt.environment = ? AND attempt.merchant_account_ref = ?\
        \ FOR UPDATE OF checkout"
        [ PersistText (checkoutReferenceId rcCheckout)
        , PersistText (paymentAttemptReferenceId rcPaymentAttempt)
        , PersistText (paymentProviderText rcProvider)
        , PersistText (checkoutEnvironmentText rcEnvironment)
        , PersistText rcMerchantRef
        ] :: SqlPersistT IO [(Single Int64, Single Int64, Single Text)])
      case paymentRows of
        [(Single paidMinor, Single refundedMinor, Single storedCurrency)] -> do
          replay <- loadIdempotentRefund creation { rcReasonCode = reason } allocations
          case replay of
            Left message -> pure (Left message)
            Right (Just record) -> pure (Right record)
            Right Nothing -> do
              reservedRows <- (rawSql
                "SELECT COALESCE(SUM(amount_minor), 0) FROM commerce_refund\
                \ WHERE checkout_id = ?::uuid\
                \ AND status IN ('requested','approved','processing','failed')"
                [PersistText (checkoutReferenceId rcCheckout)] :: SqlPersistT IO [Single Int64])
              let reservedMinor = case reservedRows of
                    [Single amount] -> amount
                    _ -> paidMinor
                  requestedCurrency = normalizeCurrency rcCurrency
              case validateRefundAmount
                    paidMinor refundedMinor reservedMinor rcAmountMinor
                    storedCurrency requestedCurrency of
                Left message -> pure (Left message)
                Right () -> do
                  allocationResult <- validateLineAllocations rcCheckout allocations
                  case allocationResult of
                    Left message -> pure (Left message)
                    Right () -> insertOrReplay allocations creation { rcReasonCode = reason }
        [] -> pure (Left "Refund does not match a succeeded canonical payment")
        _ -> pure (Left "Refund payment binding is ambiguous")
    invalidAllocation allocation =
      raAmountMinor allocation <= 0 || UUID.fromText (raLineItemId allocation) == Nothing
        || length (filter
          (\candidate -> raLineItemId candidate == raLineItemId allocation)
          allocations) /= 1

approveRefundRequest
  :: RefundReference
  -> Int64
  -> UTCTime
  -> SqlPersistT IO (Either Text (RefundRecord, Bool))
approveRefundRequest refundRef approver now
  | approver <= 0 = pure (Left "Refund approver must be an authenticated party")
  | otherwise = do
      records <- loadRefundForUpdate refundRef
      case records of
        [record]
          | rrStatus record == "approved" -> pure (Right (record, False))
          | rrStatus record == "cancelled" -> pure (Left "Cancelled refund cannot be approved")
          | rrRequestedBy record == approver ->
              pure (Left "Refund approval requires a different authenticated party")
          | rrStatus record == "requested" -> do
              rawExecute
                "UPDATE commerce_refund SET status = 'approved', approved_by = ?,\
                \ updated_at = ? WHERE id = ?::uuid AND status = 'requested'"
                [ PersistInt64 approver
                , PersistUTCTime now
                , PersistText (refundReferenceId refundRef)
                ]
              updated <- loadRefund refundRef
              maybe
                (pure (Left "Approved refund could not be reloaded"))
                (\value -> pure (Right (value, True)))
                updated
          | otherwise -> pure (Left "Refund is not awaiting approval")
        [] -> pure (Left "Refund was not found")
        _ -> pure (Left "Refund lookup was ambiguous")

cancelRefundRequest
  :: RefundReference
  -> Int64
  -> UTCTime
  -> SqlPersistT IO (Either Text (RefundRecord, Bool))
cancelRefundRequest refundRef actor now
  | actor <= 0 = pure (Left "Refund cancellation requires an authenticated party")
  | otherwise = do
      records <- loadRefundForUpdate refundRef
      case records of
        [record]
          | rrStatus record == "cancelled" -> pure (Right (record, False))
          | rrStatus record == "failed" ->
              pure (Left "Historical failed refund requires reconciliation before release")
          | rrStatus record == "requested" || rrStatus record == "approved" -> do
              rawExecute
                "UPDATE commerce_refund SET status='cancelled',updated_at=?\
                \ WHERE id=?::uuid AND status IN ('requested','approved')"
                [PersistUTCTime now, PersistText (refundReferenceId refundRef)]
              updated <- loadRefund refundRef
              maybe
                (pure (Left "Cancelled refund could not be reloaded"))
                (\value -> pure (Right (value, True)))
                updated
          | rrStatus record == "succeeded" ->
              pure (Left "Succeeded refund evidence is immutable")
          | otherwise -> pure
              (Left "Refund cannot be cancelled while provider processing is active")
        [] -> pure (Left "Refund was not found")
        _ -> pure (Left "Refund lookup was ambiguous")

-- | A committed processing row is a non-expiring execution fence, not a retry lease.
-- The caller may contact the provider only when the returned permit is True.
-- Historical failed rows may represent ambiguous verification and need reconciliation.
approveRefundForProcessing
  :: RefundReference
  -> Int64
  -> UTCTime
  -> SqlPersistT IO (Either Text (RefundRecord, Bool))
approveRefundForProcessing refundRef approver now
  | approver <= 0 = pure (Left "Refund approver must be an authenticated party")
  | otherwise = do
      records <- loadRefundForUpdate refundRef
      case records of
        [record]
          | rrStatus record == "succeeded" -> pure (Right (record, False))
          | rrStatus record == "cancelled" -> pure (Left "Cancelled refund cannot be approved")
          | rrRequestedBy record == approver ->
              pure (Left "Refund approval requires a different authenticated party")
          | rrStatus record == "processing" -> pure (Right (record, False))
          | rrStatus record == "failed" ->
              pure (Left "Historical failed refund requires reconciliation before re-execution")
          | rrStatus record == "requested" || rrStatus record == "approved" -> do
              let approvedBy = case rrApprovedBy record of
                    Just existing -> existing
                    Nothing -> approver
              when (rrStatus record == "requested") $
                rawExecute
                  "UPDATE commerce_refund SET status = 'approved', approved_by = ?,\
                  \ updated_at = ? WHERE id = ?::uuid AND status = 'requested'"
                  [ PersistInt64 approvedBy
                  , PersistUTCTime now
                  , PersistText (refundReferenceId refundRef)
                  ]
              rawExecute
                "UPDATE commerce_refund SET status = 'processing', approved_by = ?,\
                \ failure_code = NULL, failure_summary = NULL, updated_at = ?\
                \ WHERE id = ?::uuid AND status = 'approved'"
                [ PersistInt64 approvedBy
                , PersistUTCTime now
                , PersistText (refundReferenceId refundRef)
                ]
              updated <- loadRefund refundRef
              maybe
                (pure (Left "Approved refund could not be reloaded"))
                (\value -> pure (Right (value, True)))
                updated
          | otherwise -> pure (Left "Refund is not in an approvable state")
        [] -> pure (Left "Refund was not found")
        _ -> pure (Left "Refund lookup was ambiguous")

recordRefundPending
  :: RefundReference
  -> Text
  -> UTCTime
  -> SqlPersistT IO (Either Text ())
recordRefundPending refundRef providerRefundId now
  | not (validProviderReference providerRefundId) =
      pure (Left "Provider refund ID is invalid")
  | otherwise = do
      rawExecute
        "UPDATE commerce_refund SET status = 'processing', provider_refund_id = ?,\
        \ updated_at = ? WHERE id = ?::uuid\
        \ AND status = 'processing'\
        \ AND (provider_refund_id IS NULL OR provider_refund_id = ?)"
        [ PersistText providerRefundId
        , PersistUTCTime now
        , PersistText (refundReferenceId refundRef)
        , PersistText providerRefundId
        ]
      compatible <- providerRefundIsCompatible refundRef providerRefundId
      pure $ if compatible
        then Right ()
        else Left "Provider refund ID conflicts with immutable refund evidence"

-- | Compatibility name: failure to verify a refund is not proof that it failed.
-- Keep its reservation and execution fence; only authoritative reconciliation
-- may release funds. Callers supply fixed diagnostic codes, never provider payloads.
recordRefundFailure
  :: RefundReference
  -> Text
  -> UTCTime
  -> SqlPersistT IO ()
recordRefundFailure refundRef failureCode now =
  rawExecute
    "UPDATE commerce_refund SET failure_code = ?,\
    \ failure_summary = 'Refund outcome requires reconciliation; funds remain reserved.',\
    \ updated_at = ? WHERE id = ?::uuid AND status = 'processing'"
    [ PersistText (T.take 120 failureCode)
    , PersistUTCTime now
    , PersistText (refundReferenceId refundRef)
    ]

recordVerifiedRefund
  :: VerifiedRefund
  -> SqlPersistT IO (Either Text Bool)
recordVerifiedRefund verified@VerifiedRefund{..}
  | not (validProviderReference vrProviderRefund) =
      pure (Left "Verified provider refund ID is invalid")
  | vrAmountMinor <= 0 = pure (Left "Verified refund amount must be positive")
  | otherwise = do
      records <- loadRefundForUpdate vrRefund
      case records of
        [record]
          | rrAmountMinor record /= vrAmountMinor ->
              pure (Left "Provider refund amount does not match the immutable request")
          | rrCurrency record /= normalizeCurrency vrCurrency ->
              pure (Left "Provider refund currency does not match the immutable request")
          | rrStatus record == "succeeded" ->
              pure $ if rrProviderRefundId record == Just vrProviderRefund
                then Right False
                else Left "Succeeded refund conflicts with another provider refund ID"
          | rrStatus record /= "processing" ->
              pure (Left "Refund is not awaiting verified provider completion")
          | maybe False (/= vrProviderRefund) (rrProviderRefundId record) ->
              pure (Left "Provider refund ID conflicts with existing evidence")
          | otherwise -> do
              canonical <- advanceCanonicalRefund record verified
              case canonical of
                Left problem -> pure (Left problem)
                Right () -> do
                  -- No recoverable Left follows the intent mutation. SQL failures
                  -- must escape and roll back the entire caller-owned transaction.
                  rawExecute
                    "UPDATE commerce_refund SET status = 'succeeded', provider_refund_id = ?,\
                    \ failure_code = NULL, failure_summary = NULL, completed_at = ?, updated_at = ?\
                    \ WHERE id = ?::uuid"
                    [ PersistText vrProviderRefund
                    , PersistUTCTime vrOccurredAt
                    , PersistUTCTime vrOccurredAt
                    , PersistText (refundReferenceId vrRefund)
                    ]
                  rawExecute
                    "UPDATE commerce_checkout_session\
                    \ SET refunded_minor = refunded_minor + ?,\
                    \ status = CASE WHEN refunded_minor + ? = paid_minor\
                    \   THEN 'refunded' ELSE 'partially_refunded' END,\
                    \ updated_at = ? WHERE id = ?::uuid"
                    [ PersistInt64 vrAmountMinor
                    , PersistInt64 vrAmountMinor
                    , PersistUTCTime vrOccurredAt
                    , PersistText (checkoutReferenceId (rrCheckout record))
                    ]
                  postRefundLedger record vrProviderRefund vrOccurredAt vrCorrelationId
                  ensureCreditNote record vrProviderRefund vrOccurredAt
                  insertRefundAudit record vrOccurredAt vrCorrelationId
                  pure (Right True)
        [] -> pure (Left "Refund was not found")
        _ -> pure (Left "Refund lookup was ambiguous")

-- Lock the checkout before its intent, matching capture's financial lock order.
-- Exact aggregate checks deliberately refuse historical projection drift: a
-- verified new refund is not authority to reinterpret older refunds or disputes.
-- Legacy NULL intent links stay NULL; explicit backfill belongs to a separate review.
advanceCanonicalRefund :: RefundRecord -> VerifiedRefund -> SqlPersistT IO (Either Text ())
advanceCanonicalRefund record VerifiedRefund{..} = do
  bindings <- rawSql
    "SELECT attempt.payment_intent_id::text,checkout.paid_minor,checkout.refunded_minor\
    \ FROM commerce_checkout_session checkout\
    \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
    \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid AND attempt.status='succeeded'\
    \ AND attempt.provider=? AND attempt.environment=? AND attempt.merchant_account_ref=?\
    \ AND attempt.currency=? AND checkout.currency=attempt.currency\
    \ AND checkout.environment=attempt.environment\
    \ AND checkout.status IN ('paid','partially_refunded')\
    \ FOR UPDATE OF checkout,attempt"
    [ PersistText (checkoutReferenceId (rrCheckout record))
    , PersistText (paymentAttemptReferenceId (rrPaymentAttempt record))
    , PersistText (rrProvider record), PersistText (rrEnvironment record)
    , PersistText (rrMerchantRef record), PersistText (rrCurrency record)
    ] :: SqlPersistT IO [(Single (Maybe Text), Single Int64, Single Int64)]
  case bindings of
    [(Single intentId, Single paid, Single refunded)] -> do
      -- Use a fresh READ COMMITTED statement after acquiring the lock. A scalar
      -- subquery in the waiting lock statement can retain the pre-wait snapshot.
      totals <- rawSql
        "SELECT COALESCE(SUM(amount_minor),0)=? FROM commerce_refund\
        \ WHERE checkout_id=?::uuid AND status='succeeded'"
        [PersistInt64 refunded, PersistText (checkoutReferenceId (rrCheckout record))]
        :: SqlPersistT IO [Single Bool]
      if totals /= [Single True]
        then pure (Left "Refund checkout totals require reconciliation")
        else case validateRefundAmount paid refunded 0 vrAmountMinor (rrCurrency record) vrCurrency of
          Left problem -> pure (Left problem)
          Right () -> case intentId of
            Nothing -> pure (Right ())
            Just value -> advance value
    _ -> pure (Left "Refund checkout evidence requires reconciliation")
  where
    advance intentId = do
      matching <- rawSql
        "SELECT intent.id::text FROM commerce_payment_intent intent\
        \ JOIN commerce_payment_attempt attempt ON attempt.payment_intent_id=intent.id\
        \ WHERE intent.id=?::uuid AND attempt.id=?::uuid\
        \ AND intent.checkout_id=attempt.checkout_id AND intent.provider=attempt.provider\
        \ AND intent.amount_minor=attempt.amount_minor AND intent.currency=attempt.currency\
        \ AND intent.captured_minor=attempt.amount_minor\
        \ AND intent.refunded_minor=(SELECT COALESCE(SUM(amount_minor),0)\
        \ FROM commerce_refund WHERE payment_attempt_id=attempt.id AND status='succeeded')\
        \ FOR UPDATE OF intent"
        [ PersistText intentId
        , PersistText (paymentAttemptReferenceId (rrPaymentAttempt record))
        ] :: SqlPersistT IO [Single Text]
      case matching of
        [_] -> fmap (fmap (const ())) $ Intent.transitionPaymentIntent
          (Intent.PaymentIntentReference intentId) (PaymentRefundVerified vrAmountMinor)
          "provider" vrCorrelationId vrOccurredAt
        _ -> pure (Left "Refund canonical intent evidence requires reconciliation")

loadRefund
  :: RefundReference
  -> SqlPersistT IO (Maybe RefundRecord)
loadRefund refundRef = do
  records <- refundRows
    "WHERE refund.id = ?::uuid"
    [PersistText (refundReferenceId refundRef)]
  pure $ case records of
    [record] -> Just record
    _ -> Nothing

listCheckoutRefunds
  :: CheckoutReference
  -> SqlPersistT IO [RefundRecord]
listCheckoutRefunds checkout =
  refundRows
    "WHERE refund.checkout_id = ?::uuid ORDER BY refund.created_at DESC, refund.id DESC"
    [PersistText (checkoutReferenceId checkout)]

validateRefundAmount
  :: Int64
  -> Int64
  -> Int64
  -> Int64
  -> Text
  -> Text
  -> Either Text ()
validateRefundAmount
    paidMinor refundedMinor reservedMinor requestedMinor storedCurrency requestedCurrency
  | requestedMinor <= 0 = Left "Refund amount must be positive"
  | normalizeCurrency storedCurrency /= normalizeCurrency requestedCurrency =
      Left "Refund currency does not match the captured payment"
  | refundedMinor < 0 || reservedMinor < 0 || paidMinor <= 0 =
      Left "Stored refund balance is invalid"
  | toInteger requestedMinor + toInteger refundedMinor + toInteger reservedMinor
      > toInteger paidMinor =
      Left "Refund amount exceeds the unreserved captured balance"
  | otherwise = Right ()

validateRefundReason :: Text -> Either Text Text
validateRefundReason rawReason
  | T.length reason < 2 || T.length reason > 64 =
      Left "Refund reason code must contain 2 to 64 characters"
  | not (isAsciiLower (T.head reason)) =
      Left "Refund reason code must begin with a lowercase letter"
  | not (T.all
      (\character -> isAsciiLower character || isDigit character || character == '_') reason) =
      Left "Refund reason code contains unsupported characters"
  | otherwise = Right reason
  where
    reason = T.toLower (T.strip rawReason)

insertOrReplay
  :: [RefundAllocation]
  -> RefundCreation
  -> SqlPersistT IO (Either Text RefundRecord)
insertOrReplay allocations RefundCreation{..} = do
  refundId <- liftIO (toText <$> nextRandom)
  inserted <- (rawSql
    "INSERT INTO commerce_refund (\
    \ id, checkout_id, payment_attempt_id, provider, environment, merchant_account_ref,\
    \ status, amount_minor, currency, reason_code, idempotency_key, requested_by,\
    \ created_at, updated_at\
    \) VALUES (?::uuid, ?::uuid, ?::uuid, ?, ?, ?, 'requested', ?, ?, ?, ?, ?, ?, ?)\
    \ ON CONFLICT (payment_attempt_id, idempotency_key) DO NOTHING RETURNING id::text"
    [ PersistText refundId
    , PersistText (checkoutReferenceId rcCheckout)
    , PersistText (paymentAttemptReferenceId rcPaymentAttempt)
    , PersistText (paymentProviderText rcProvider)
    , PersistText (checkoutEnvironmentText rcEnvironment)
    , PersistText rcMerchantRef
    , PersistInt64 rcAmountMinor
    , PersistText (normalizeCurrency rcCurrency)
    , PersistText rcReasonCode
    , PersistText rcIdempotencyKey
    , PersistInt64 rcRequestedBy
    , PersistUTCTime rcCreatedAt
    , PersistUTCTime rcCreatedAt
    ] :: SqlPersistT IO [Single Text])
  resolvedId <- case inserted of
    [Single newId] -> do
      mapM_ (insertAllocation newId) allocations
      pure (Right newId)
    [] -> do
      existing <- (rawSql
        "SELECT id::text FROM commerce_refund\
        \ WHERE payment_attempt_id = ?::uuid AND idempotency_key = ?\
        \ AND checkout_id = ?::uuid AND provider = ? AND environment = ?\
        \ AND merchant_account_ref = ? AND amount_minor = ? AND currency = ?\
        \ AND reason_code = ? AND requested_by = ?"
        [ PersistText (paymentAttemptReferenceId rcPaymentAttempt)
        , PersistText rcIdempotencyKey
        , PersistText (checkoutReferenceId rcCheckout)
        , PersistText (paymentProviderText rcProvider)
        , PersistText (checkoutEnvironmentText rcEnvironment)
        , PersistText rcMerchantRef
        , PersistInt64 rcAmountMinor
        , PersistText (normalizeCurrency rcCurrency)
        , PersistText rcReasonCode
        , PersistInt64 rcRequestedBy
        ] :: SqlPersistT IO [Single Text])
      case existing of
        [Single existingId] -> do
          matches <- allocationSnapshotMatches existingId allocations
          pure $ if matches
            then Right existingId
            else Left "Refund idempotency key conflicts with another immutable request"
        _ -> pure (Left "Refund idempotency key conflicts with another immutable request")
    _ -> pure (Left "Refund insert returned an ambiguous result")
  case resolvedId of
    Left message -> pure (Left message)
    Right value -> do
      record <- loadRefund (RefundReference value)
      maybe (pure (Left "Refund could not be loaded")) (pure . Right) record
  where
    insertAllocation :: Text -> RefundAllocation -> SqlPersistT IO ()
    insertAllocation refundId RefundAllocation{..} = rawExecute
      "INSERT INTO commerce_refund_allocation (refund_id, line_item_id, amount_minor)\
      \ VALUES (?::uuid, ?::uuid, ?)"
      [PersistText refundId, PersistText raLineItemId, PersistInt64 raAmountMinor]

loadIdempotentRefund
  :: RefundCreation
  -> [RefundAllocation]
  -> SqlPersistT IO (Either Text (Maybe RefundRecord))
loadIdempotentRefund RefundCreation{..} allocations = do
  existing <- (rawSql
    "SELECT id::text FROM commerce_refund\
    \ WHERE payment_attempt_id = ?::uuid AND idempotency_key = ?"
    [ PersistText (paymentAttemptReferenceId rcPaymentAttempt)
    , PersistText rcIdempotencyKey
    ] :: SqlPersistT IO [Single Text])
  case existing of
    [] -> pure (Right Nothing)
    [Single existingId] -> do
      coreMatches <- (rawSql
        "SELECT EXISTS(SELECT 1 FROM commerce_refund WHERE id=?::uuid\
        \ AND checkout_id=?::uuid AND provider=? AND environment=?\
        \ AND merchant_account_ref=? AND amount_minor=? AND currency=?\
        \ AND reason_code=? AND requested_by=?)"
        [ PersistText existingId
        , PersistText (checkoutReferenceId rcCheckout)
        , PersistText (paymentProviderText rcProvider)
        , PersistText (checkoutEnvironmentText rcEnvironment)
        , PersistText rcMerchantRef
        , PersistInt64 rcAmountMinor
        , PersistText (normalizeCurrency rcCurrency)
        , PersistText rcReasonCode
        , PersistInt64 rcRequestedBy
        ] :: SqlPersistT IO [Single Bool])
      allocationMatches <- allocationSnapshotMatches existingId allocations
      if coreMatches /= [Single True] || not allocationMatches
        then pure (Left "Refund idempotency key conflicts with another immutable request")
        else do
          record <- loadRefund (RefundReference existingId)
          pure $ maybe
            (Left "Refund could not be loaded")
            (Right . Just)
            record
    _ -> pure (Left "Refund idempotency state is ambiguous")

allocationSnapshotMatches :: Text -> [RefundAllocation] -> SqlPersistT IO Bool
allocationSnapshotMatches refundId expected = do
  rows <- (rawSql
    "SELECT line_item_id::text,amount_minor FROM commerce_refund_allocation\
    \ WHERE refund_id=?::uuid ORDER BY line_item_id"
    [PersistText refundId] :: SqlPersistT IO [(Single Text, Single Int64)])
  let actual = [RefundAllocation lineId amount | (Single lineId, Single amount) <- rows]
  pure (sortOn raLineItemId actual == sortOn raLineItemId expected)

validateLineAllocations
  :: CheckoutReference
  -> [RefundAllocation]
  -> SqlPersistT IO (Either Text ())
validateLineAllocations checkout allocations = do
  rows <- (rawSql
    "SELECT item.id::text,item.total_minor,coalesce(sum(allocation.amount_minor)\
    \ FILTER (WHERE refund.status IN ('requested','approved','processing','failed','succeeded')),0)\
    \ FROM commerce_checkout_line_item item\
    \ LEFT JOIN commerce_refund_allocation allocation ON allocation.line_item_id=item.id\
    \ LEFT JOIN commerce_refund refund ON refund.id=allocation.refund_id\
    \ WHERE item.checkout_id=?::uuid AND item.id=ANY(?::uuid[])\
    \ GROUP BY item.id,item.total_minor ORDER BY item.id"
    [ PersistText (checkoutReferenceId checkout)
    , PersistArray (map (PersistText . raLineItemId) allocations)
    ] :: SqlPersistT IO [(Single Text, Single Int64, Single Int64)])
  let requested = sortOn raLineItemId allocations
      available = sortOn fst
        [(lineId, toInteger total - toInteger committed)
        | (Single lineId, Single total, Single committed) <- rows]
  pure $ if length rows /= length allocations
    then Left "Refund allocation does not belong to the immutable checkout"
    else if and (zipWith allocationFits requested available)
      then Right ()
      else Left "Refund allocation exceeds an immutable line balance"
  where
    allocationFits requested (lineId, available) =
      raLineItemId requested == lineId
        && toInteger (raAmountMinor requested) <= available

loadRefundForUpdate :: RefundReference -> SqlPersistT IO [RefundRecord]
loadRefundForUpdate refundRef =
  refundRows
    "WHERE refund.id = ?::uuid FOR UPDATE OF refund"
    [PersistText (refundReferenceId refundRef)]

refundRows :: Text -> [PersistValue] -> SqlPersistT IO [RefundRecord]
refundRows suffix params = do
  rows <- (rawSql
    ("SELECT refund.id::text, refund.checkout_id::text, refund.payment_attempt_id::text,\
     \ refund.provider, refund.environment, refund.merchant_account_ref,\
     \ refund.provider_refund_id, refund.status, refund.amount_minor, refund.currency,\
     \ refund.reason_code, refund.idempotency_key, refund.requested_by, refund.approved_by,\
     \ refund.created_at, refund.completed_at FROM commerce_refund refund " <> suffix)
    params :: SqlPersistT IO
      [( Single Text, Single Text, Single Text, Single (Maybe Text)
       , Single (Maybe Text), Single (Maybe Text), Single (Maybe Text), Single Text
       , Single Int64, Single Text, Single Text, Single Text, Single Int64
       , Single (Maybe Int64), Single UTCTime, Single (Maybe UTCTime)
       )])
  pure (map toRecord rows)
  where
    toRecord
      ( Single refundId, Single checkoutId, Single attemptId, Single mProvider
      , Single mEnvironment, Single mMerchantRef, Single providerRefundId, Single status
      , Single amount, Single currency, Single reason, Single idempotencyKey
      , Single requestedBy, Single approvedBy, Single createdAt, Single completedAt
      ) = RefundRecord
          { rrReference = RefundReference refundId
          , rrCheckout = CheckoutReference checkoutId
          , rrPaymentAttempt = PaymentAttemptReference attemptId
          , rrProvider = maybe "legacy" id mProvider
          , rrEnvironment = maybe "legacy" id mEnvironment
          , rrMerchantRef = maybe "legacy" id mMerchantRef
          , rrProviderRefundId = providerRefundId
          , rrStatus = status
          , rrAmountMinor = amount
          , rrCurrency = currency
          , rrReasonCode = reason
          , rrIdempotencyKey = idempotencyKey
          , rrRequestedBy = requestedBy
          , rrApprovedBy = approvedBy
          , rrCreatedAt = createdAt
          , rrCompletedAt = completedAt
          }

providerRefundIsCompatible :: RefundReference -> Text -> SqlPersistT IO Bool
providerRefundIsCompatible refundRef providerRefundId = do
  rows <- (rawSql
    "SELECT provider_refund_id = ? FROM commerce_refund\
    \ WHERE id = ?::uuid AND status IN ('processing','succeeded')"
    [ PersistText providerRefundId
    , PersistText (refundReferenceId refundRef)
    ] :: SqlPersistT IO [Single (Maybe Bool)])
  pure (rows == [Single (Just True)])

postRefundLedger :: RefundRecord -> Text -> UTCTime -> Text -> SqlPersistT IO ()
postRefundLedger record providerRefundId occurredAt correlationId = do
  ledgerId <- liftIO (toText <$> nextRandom)
  created <- (rawSql
    "INSERT INTO commerce_ledger_transaction (\
    \ id, transaction_type, source_type, source_id, status, effective_at,\
    \ correlation_id, created_by\
    \) VALUES (?::uuid, 'payment_refund', 'refund', ?, 'draft', ?, ?, ?)\
    \ ON CONFLICT (source_type, source_id, transaction_type) DO NOTHING\
    \ RETURNING id::text"
    [ PersistText ledgerId
    , PersistText (refundReferenceId (rrReference record))
    , PersistUTCTime occurredAt
    , PersistText correlationId
    , PersistText (rrProvider record <> "_verified_refund")
    ] :: SqlPersistT IO [Single Text])
  case created of
    [Single newLedgerId] -> do
      domains <- rawSql
        "SELECT domain_type FROM commerce_checkout_session WHERE id=?::uuid"
        [PersistText (checkoutReferenceId (rrCheckout record))]
        :: SqlPersistT IO [Single Text]
      if domains == [Single "event_ticket_order"]
        then postTicketRefundComponents record newLedgerId
        else do
          rawExecute
            "INSERT INTO commerce_ledger_entry (\
            \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
            \) SELECT ?::uuid, CASE WHEN domain_type IN ('domo_event_quote','merch_order')\
            \ THEN 'revenue.' || domain_type ELSE 'revenue.service_storefront' END, domain_type, domain_order_id,\
            \ ?, ?, 'Verified provider refund' FROM commerce_checkout_session\
            \ WHERE id = ?::uuid"
            [ PersistText newLedgerId
            , PersistText (rrCurrency record)
            , PersistInt64 (rrAmountMinor record)
            , PersistText (checkoutReferenceId (rrCheckout record))
            ]
      rawExecute
        "INSERT INTO commerce_ledger_entry (\
        \ transaction_id, account_code, domain_type, domain_id, currency, amount_minor, memo\
        \) SELECT ?::uuid, ?, domain_type, domain_order_id, ?, ?, ?\
        \ FROM commerce_checkout_session WHERE id = ?::uuid"
        [ PersistText newLedgerId
        , PersistText ("cash." <> rrProvider record)
        , PersistText (rrCurrency record)
        , PersistInt64 (negate (rrAmountMinor record))
        , PersistText ("Provider refund " <> providerRefundId)
        , PersistText (checkoutReferenceId (rrCheckout record))
        ]
      rawExecute
        "UPDATE commerce_ledger_transaction SET status = 'posted' WHERE id = ?::uuid"
        [PersistText newLedgerId]
    _ -> pure ()

-- Cumulative allocation makes partial refunds independent of retry count and
-- conserves every cent at full refund. Allocate tax first, then fees from the
-- remaining amount; the organizer receives the remainder. Hierarchical integer
-- division keeps every component monotone (independent rounding can make a
-- one-cent refund debit two cents). Integer intermediates avoid Int64 overflow.
ticketRefundComponents
  :: Int64 -> Int64 -> Int64 -> Int64 -> Int64
  -> Either Text (Int64, Int64, Int64)
ticketRefundComponents total fee tax previous amount
  | total <= 0 || fee < 0 || tax < 0 || previous < 0 || amount <= 0 =
      Left "Ticket refund balances must be nonnegative with a positive amount"
  | toInteger fee + toInteger tax > toInteger total =
      Left "Ticket refund components exceed the captured total"
  | toInteger previous + toInteger amount > toInteger total =
      Left "Ticket refund exceeds the captured remainder"
  | otherwise =
      let (beforeFee, beforeTax, beforeOrganizer) = allocated (toInteger previous)
          (afterFee, afterTax, afterOrganizer) = allocated (toInteger previous + toInteger amount)
      in Right (fromInteger (afterFee - beforeFee), fromInteger (afterTax - beforeTax),
                fromInteger (afterOrganizer - beforeOrganizer))
  where
    allocated value =
      let refundedTax = toInteger tax * value `div` toInteger total
          remaining = value - refundedTax
          nonTaxTotal = toInteger total - toInteger tax
          refundedFee = if nonTaxTotal == 0 then 0
            else toInteger fee * remaining `div` nonTaxTotal
      in (refundedFee, refundedTax, remaining - refundedFee)

-- Called after canonical completion inside the SAME caller-owned transaction.
-- Any evidence mismatch raises, rolling back the refund, intent, receipt and
-- journal together. Never post a ticket refund to service-storefront revenue.
postTicketRefundComponents :: RefundRecord -> Text -> SqlPersistT IO ()
postTicketRefundComponents record ledgerId = do
  rows <- rawSql
    "SELECT checkout.paid_minor,checkout.refunded_minor,runtime.platform_fee_minor,\
    \ runtime.tax_minor,runtime.organizer_payable_minor\
    \ FROM commerce_checkout_session checkout\
    \ JOIN event_ticket_checkout_runtime runtime ON runtime.checkout_id=checkout.id\
    \ WHERE checkout.id=?::uuid AND checkout.domain_type='event_ticket_order'"
    [checkoutParameter]
    :: SqlPersistT IO [(Single Int64,Single Int64,Single Int64,Single Int64,Single Int64)]
  case rows of
    [(Single total,Single refunded,Single fee,Single tax,Single organizer)] -> do
      when (toInteger fee + toInteger tax + toInteger organizer /= toInteger total || organizer < 0) $
        fail "Ticket refund snapshot does not conserve the captured balance"
      when (refunded < rrAmountMinor record || refunded > total) $
        fail "Ticket refund aggregate does not match its current verified amount"
      let previous = refunded - rrAmountMinor record
      (refundFee,refundTax,refundOrganizer) <-
        either (fail . T.unpack) pure (ticketRefundComponents total fee tax previous (rrAmountMinor record))
      capture <- rawSql
        "SELECT entry.account_code,SUM(entry.amount_minor)::bigint\
        \ FROM commerce_ledger_transaction txn JOIN commerce_ledger_entry entry ON entry.transaction_id=txn.id\
        \ WHERE txn.source_type='payment_attempt' AND txn.source_id=?\
        \ AND txn.transaction_type='payment_capture' AND txn.status='posted'\
        \ AND entry.currency=? GROUP BY entry.account_code ORDER BY entry.account_code"
        [PersistText (paymentAttemptReferenceId (rrPaymentAttempt record)),PersistText (rrCurrency record)]
        :: SqlPersistT IO [(Single Text,Single Int64)]
      let expectedCapture = sortOn fst $ (cashAccount,total) :
            [(account,negate value) | (account,value) <- components fee tax organizer, value > 0]
      when (map (\(Single account,Single amount) -> (account,amount)) capture /= expectedCapture) $
        fail "Ticket refund does not match its posted capture components"
      previousComponents <- if previous == 0 then pure (0,0,0)
        else either (fail . T.unpack) pure (ticketRefundComponents total fee tax 0 previous)
      prior <- rawSql
        "SELECT entry.account_code,SUM(entry.amount_minor)::bigint\
        \ FROM commerce_refund refund JOIN commerce_ledger_transaction txn\
        \ ON txn.source_type='refund' AND txn.source_id=refund.id::text\
        \ JOIN commerce_ledger_entry entry ON entry.transaction_id=txn.id\
        \ WHERE refund.checkout_id=?::uuid AND refund.id<>?::uuid\
        \ AND refund.status='succeeded' AND txn.transaction_type='payment_refund' AND txn.status='posted'\
        \ AND entry.currency=? GROUP BY entry.account_code HAVING SUM(entry.amount_minor)<>0 ORDER BY entry.account_code"
        [checkoutParameter,PersistText (refundReferenceId (rrReference record)),PersistText (rrCurrency record)]
        :: SqlPersistT IO [(Single Text,Single Int64)]
      let (priorFee,priorTax,priorOrganizer) = previousComponents
          expectedPrior = sortOn fst $ [(cashAccount,negate previous) | previous > 0] <>
            [(account,value) | (account,value) <- components priorFee priorTax priorOrganizer, value > 0]
      when (map (\(Single account,Single amount) -> (account,amount)) prior /= expectedPrior) $
        fail "Ticket refund history requires financial reconciliation"
      mapM_ postComponent (filter ((> 0) . snd) (components refundFee refundTax refundOrganizer))
    _ -> fail "Ticket refund requires exactly one immutable ticket checkout snapshot"
  where
    checkoutParameter = PersistText (checkoutReferenceId (rrCheckout record))
    cashAccount = "cash." <> rrProvider record
    components fee tax organizer =
      [("revenue.event_ticket_order",fee),("liability.sales_tax",tax),
       ("liability.event_organizer_payable",organizer)]
    postComponent :: (Text,Int64) -> SqlPersistT IO ()
    postComponent (account,amount) = rawExecute
      "INSERT INTO commerce_ledger_entry(transaction_id,account_code,domain_type,domain_id,currency,amount_minor,memo)\
      \ SELECT ?::uuid,?,domain_type,domain_order_id,currency,?,'Verified ticket refund component'\
      \ FROM commerce_checkout_session WHERE id=?::uuid"
      [PersistText ledgerId,PersistText account,PersistInt64 amount,checkoutParameter]

ensureCreditNote :: RefundRecord -> Text -> UTCTime -> SqlPersistT IO ()
ensureCreditNote record providerRefundId occurredAt = do
  receiptId <- liftIO (toText <$> nextRandom)
  rawExecute
    "INSERT INTO commerce_receipt (\
    \ id, checkout_id, refund_id, receipt_number, kind, adapter, external_reference,\
    \ amount_minor, currency, issued_at\
    \) VALUES (?::uuid, ?::uuid, ?::uuid, ?, 'credit_note', ?, ?, ?, ?, ?)\
    \ ON CONFLICT DO NOTHING"
    [ PersistText receiptId
    , PersistText (checkoutReferenceId (rrCheckout record))
    , PersistText (refundReferenceId (rrReference record))
    , PersistText (creditNoteNumber (rrReference record))
    , PersistText (rrProvider record)
    , PersistText providerRefundId
    , PersistInt64 (rrAmountMinor record)
    , PersistText (rrCurrency record)
    , PersistUTCTime occurredAt
    ]

insertRefundAudit :: RefundRecord -> UTCTime -> Text -> SqlPersistT IO ()
insertRefundAudit record _occurredAt correlationId =
  rawExecute
    "INSERT INTO commerce_checkout_audit_event (\
    \ checkout_id, event_type, from_status, to_status, actor_type, correlation_id, metadata\
    \) VALUES (?::uuid, 'refund_verified', NULL,\
    \ CASE WHEN (SELECT refunded_minor = paid_minor FROM commerce_checkout_session\
    \   WHERE id = ?::uuid) THEN 'refunded' ELSE 'partially_refunded' END,\
    \ ?, ?, jsonb_build_object('refund_id', ?, 'amount_minor', ?))"
    [ PersistText (checkoutReferenceId (rrCheckout record))
    , PersistText (checkoutReferenceId (rrCheckout record))
    , PersistText (rrProvider record)
    , PersistText correlationId
    , PersistText (refundReferenceId (rrReference record))
    , PersistInt64 (rrAmountMinor record)
    ]

creditNoteNumber :: RefundReference -> Text
creditNoteNumber =
  ("TDF-CN-" <>) . T.toUpper . T.filter (/= '-') . refundReferenceId

normalizeCurrency :: Text -> Text
normalizeCurrency = T.toUpper . T.strip

validIdempotencyKey :: Text -> Bool
validIdempotencyKey value =
  let normalized = T.strip value
  in T.length normalized >= 16
      && T.length normalized <= 128
      && T.all (\character -> character >= '!' && character <= '~') normalized

validProviderReference :: Text -> Bool
validProviderReference value =
  let normalized = T.strip value
  in not (T.null normalized)
      && T.length normalized <= 256
      && T.all (\character ->
        (character >= '0' && character <= '9')
          || (character >= 'A' && character <= 'Z')
          || (character >= 'a' && character <= 'z')
          || character `elem` ("-_." :: String)) normalized
