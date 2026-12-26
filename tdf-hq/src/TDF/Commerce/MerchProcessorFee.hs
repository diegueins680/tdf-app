{-# LANGUAGE OverloadedStrings #-}

-- | MKT-MERCH-FEE-001 (ADR 0141). What the payment processor charged for a
-- store order. The cost is a recorded fact with a source, or it is unknown;
-- it is never derived from a rate. It comes out of the seller's payout
-- (ADR 0140), so an order whose cost is unknown cannot enter a settlement.
--
-- Every change is one row of @merch_order_processor_fee@; database triggers
-- admit it and copy it to the order. The recorders here add only rows the
-- database will admit, so recording a cost never fails the payment it
-- belongs to.
module TDF.Commerce.MerchProcessorFee
  ( ProcessorFeeSource(..)
  , processorFeeSourceText
  , parseProviderMoney
  , providerReportedFee
  , paypalRefundFeeReturned
  , sellerNetAfterFee
  , settlementOrderNet
  , recordProviderReportedFee
  , recordNoProcessorFee
  , StaffFeeRefusal(..)
  , staffFeeRefusalMessage
  , recordStaffProcessorFee
  ) where

import           Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawSql)

data ProcessorFeeSource
  = FeeProviderReported
  -- ^ The provider's own answer about this payment carried the cost.
  | FeeStaffRecorded
  -- ^ Staff read it from the provider's statement at reconciliation.
  | FeeNone
  -- ^ The payment method has no processor (a bank transfer to TDF's account).
  deriving (Eq, Show, Enum, Bounded)

processorFeeSourceText :: ProcessorFeeSource -> Text
processorFeeSourceText FeeProviderReported = "provider_reported"
processorFeeSourceText FeeStaffRecorded = "staff_recorded"
processorFeeSourceText FeeNone = "no_fee"

-- | A provider's decimal amount as integer minor units. Exactly digits with at
-- most two decimals: no sign, exponent, spaces or fraction of a cent. Zero is
-- an amount.
parseProviderMoney :: Text -> Maybe Int64
parseProviderMoney value
  | T.length value > 22 = Nothing
  | otherwise = do
      (whole, fraction) <- case T.splitOn "." value of
        [w] -> Just (w, "00")
        [w, f] | T.length f == 1 -> Just (w, f <> "0")
        [w, f] | T.length f == 2 -> Just (w, f)
        _ -> Nothing
      if digits whole && digits fraction then Just () else Nothing
      (amount, rest) <- either (const Nothing) Just (TR.decimal (whole <> fraction))
      if T.null rest && amount <= toInteger (maxBound :: Int64)
        then Just (fromInteger (amount :: Integer))
        else Nothing
  where
    digits text = not (T.null text) && T.all (\character -> character >= '0' && character <= '9') text

-- | The cost a provider reported for a payment, if it can be taken as a fact:
-- stated in the order's currency, readable, and not above the payment itself.
-- Anything else leaves the cost unknown for staff to record.
providerReportedFee :: Text -> Int64 -> Maybe (Text, Text) -> Maybe Int64
providerReportedFee orderCurrency paidMinor reported = do
  (value, currency) <- reported
  if T.toUpper (T.strip currency) == T.toUpper (T.strip orderCurrency) then Just () else Nothing
  fee <- parseProviderMoney (T.strip value)
  if fee <= paidMinor then Just fee else Nothing

-- | What PayPal's record of a refund says about its own fee: the part it gave
-- back with this refund (@seller_payable_breakdown.paypal_fee@). Nothing when
-- the record does not say, says it in another currency, or says more than the
-- refund itself. The caller records exactly this; no amount is assumed.
paypalRefundFeeReturned :: Text -> Int64 -> Value -> Maybe Int64
paypalRefundFeeReturned currency refundMinor (Object refund) = do
  Object breakdown <- KeyMap.lookup "seller_payable_breakdown" refund
  Object fee <- KeyMap.lookup "paypal_fee" breakdown
  String value <- KeyMap.lookup "value" fee
  String reportedCurrency <- KeyMap.lookup "currency_code" fee
  providerReportedFee currency refundMinor (Just (value, reportedCurrency))
paypalRefundFeeReturned _ _ _ = Nothing

-- | What the seller is owed for an order once its processor cost is known.
-- The first argument is the order's total less TDF's commission.
sellerNetAfterFee :: Int64 -> Int64 -> Either Text Int64
sellerNetAfterFee netBeforeFee fee
  | fee < 0 = Left "A processor cost cannot be negative"
  | netBeforeFee < 0 = Left "The order's amount before its processor cost is invalid"
  | fee > netBeforeFee = Left "The processor cost exceeds what the seller is owed for this order"
  | otherwise = Right (netBeforeFee - fee)

-- | One order's line in a settlement: what the seller is owed, less what was
-- refunded to the buyer, plus the commission TDF gave back on that refund.
-- It can be negative: the seller then owes it against the same settlement.
settlementOrderNet :: Int64 -> Int64 -> Int64 -> Integer
settlementOrderNet sellerNet refunded adjusted =
  toInteger sellerNet - toInteger refunded + toInteger adjusted

admissible :: Text
admissible =
  " FROM merch_order placed WHERE placed.id=?::uuid AND placed.payment_status IN ('paid','partially_refunded','refunded')\
  \ AND placed.processor_fee_status='unknown' AND placed.settlement_status IN ('not_ready','ready')"

-- | Record the cost a provider reported for the payment of an order. True
-- when it was recorded now. It never replaces a cost that is already known.
recordProviderReportedFee :: Text -> Text -> Text -> Int64 -> Text -> SqlPersistT IO Bool
recordProviderReportedFee orderId provider providerReference feeMinor currency = do
  rows <- rawSql
    ("INSERT INTO merch_order_processor_fee(order_id,source,amount_minor,currency,provider,provider_reference)\
     \ SELECT placed.id,'provider_reported',?,placed.currency,?,?" <> admissible <>
     " AND placed.currency=? AND ?>=0 AND ?<=placed.product_subtotal_minor-placed.discount_minor\
     \+placed.shipping_minor+placed.tax_minor-placed.tdf_commission_minor RETURNING seq")
    [ PersistInt64 feeMinor, PersistText provider, PersistText providerReference, PersistText orderId
    , PersistText (T.toUpper (T.strip currency)), PersistInt64 feeMinor, PersistInt64 feeMinor
    ] :: SqlPersistT IO [Single Int64]
  pure (not (null rows))

-- | Record that the payment of an order had no processor: its cost is zero
-- because a source says so, not by default.
recordNoProcessorFee :: Text -> Text -> SqlPersistT IO Bool
recordNoProcessorFee orderId provider = do
  rows <- rawSql
    ("INSERT INTO merch_order_processor_fee(order_id,source,amount_minor,currency,provider)\
     \ SELECT placed.id,'no_fee',0,placed.currency,?" <> admissible <> " RETURNING seq")
    [PersistText provider, PersistText orderId] :: SqlPersistT IO [Single Int64]
  pure (not (null rows))

data StaffFeeRefusal
  = StaffFeeOrderMissing
  | StaffFeeNotPaid
  | StaffFeeProviderReported
  | StaffFeeInSettlement
  | StaffFeeAboveNet
  deriving (Eq, Show)

staffFeeRefusalMessage :: StaffFeeRefusal -> Text
staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"
staffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"
staffFeeRefusalMessage StaffFeeProviderReported =
  "The processor cost of this order was reported by its payment method and is not edited by hand"
staffFeeRefusalMessage StaffFeeInSettlement =
  "This order is already in a settlement; its processor cost can no longer change"
staffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"

-- | Record the cost staff read from the provider's statement. Right True when
-- a row was written, Right False when the same cost was already recorded. A
-- cost staff recorded can be corrected, up or down, until the order enters a
-- settlement.
recordStaffProcessorFee :: Text -> Int64 -> Text -> Maybe Text -> Int64 -> SqlPersistT IO (Either StaffFeeRefusal Bool)
recordStaffProcessorFee orderId feeMinor evidenceReference note actor = do
  current <- rawSql
    "SELECT payment_status,processor_fee_status,processor_fee_minor,settlement_status,\
    \ product_subtotal_minor-discount_minor+shipping_minor+tax_minor-tdf_commission_minor\
    \ FROM merch_order WHERE id=?::uuid FOR UPDATE"
    [PersistText orderId]
    :: SqlPersistT IO [(Single Text, Single Text, Single Int64, Single Text, Single Int64)]
  case current of
    [(Single payment, Single status, Single recorded, Single settlement, Single netBeforeFee)]
      | payment `notElem` ["paid", "partially_refunded", "refunded"] -> pure (Left StaffFeeNotPaid)
      | status `notElem` ["unknown", "staff_recorded"] -> pure (Left StaffFeeProviderReported)
      | status == "staff_recorded" && recorded == feeMinor -> pure (Right False)
      | settlement `notElem` ["not_ready", "ready"] -> pure (Left StaffFeeInSettlement)
      | either (const True) (const False) (sellerNetAfterFee netBeforeFee feeMinor) -> pure (Left StaffFeeAboveNet)
      | otherwise -> do
          rows <- rawSql
            "INSERT INTO merch_order_processor_fee(order_id,source,amount_minor,currency,evidence_reference,note,recorded_by)\
            \ SELECT placed.id,'staff_recorded',?,placed.currency,?,?,? FROM merch_order placed WHERE placed.id=?::uuid\
            \ RETURNING seq"
            [ PersistInt64 feeMinor, PersistText evidenceReference, maybe PersistNull PersistText note
            , PersistInt64 actor, PersistText orderId
            ] :: SqlPersistT IO [Single Int64]
          pure (Right (not (null rows)))
    _ -> pure (Left StaffFeeOrderMissing)
