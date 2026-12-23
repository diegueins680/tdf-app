{-# LANGUAGE OverloadedStrings #-}

module TDF.Commerce.Merch
  ( MerchMoney(..)
  , calculateMerchMoney
  , checkedMerchSubtotals
  , MerchDiscountTerms(..)
  , discountForTerms
  , allocateMerchDiscount
  , discountLeavesAmountToPay
  , normalizeDiscountCode
  , validProductTransition
  , validFulfillmentTransition
  , isUnpaidOrderCancellable
  , validSellerIssueTransition
  , validStaffIssueTransition
  , validateMerchSlug
  , validateSku
  , validateQuantity
  , validateCheckoutText
  , allowedProductCategories
  ) where

import           Data.Char (isAsciiLower, isDigit, isControl)
import           Data.Int (Int64)
import           Data.List (sortOn)
import           Data.Set (Set)
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as T

data MerchMoney = MerchMoney
  { merchProductSubtotalMinor :: Int64
  , merchDiscountMinor        :: Int64
  , merchTaxMinor             :: Int64
  , merchShippingMinor        :: Int64
  , merchProcessorFeeMinor    :: Int64
  , merchCommissionBps        :: Int
  , merchCommissionMinor      :: Int64
  , merchSellerNetMinor       :: Int64
  , merchTotalMinor           :: Int64
  } deriving (Eq, Show)

-- Validate the server-loaded snapshot before using its total in shipping rules
-- or persisting order/checkout lines. Free lines may accompany a paid product.
checkedMerchSubtotals :: [(Int64, Int64)] -> Either Text (Int64, [Int64])
checkedMerchSubtotals rows
  | null rows = Left "Cart has no purchasable items"
  | any (\(quantity, price) -> quantity < 1 || quantity > 100 || price < 0) rows =
      Left "Merchandise quantity or price is invalid"
  | total <= 0 || total > toInteger (maxBound :: Int64) =
      Left "Merchandise subtotal exceeds supported storage or is not positive"
  | otherwise = Right (fromInteger total, map fromInteger amounts)
  where
    amounts = [toInteger quantity * toInteger price | (quantity, price) <- rows]
    total = sum amounts

calculateMerchMoney
  :: Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> Int -> Either Text MerchMoney
calculateMerchMoney subtotal discount tax shipping processorFee commissionBps
  | subtotal <= 0 = Left "Product subtotal must be positive"
  | discount < 0 || discount > subtotal = Left "Discount must be between zero and product subtotal"
  | tax < 0 = Left "Tax cannot be negative"
  | shipping < 0 = Left "Shipping cannot be negative"
  | processorFee < 0 = Left "Processor fee cannot be negative"
  | commissionBps < 0 || commissionBps > 10000 = Left "Commission must be between 0 and 10000 basis points"
  | sellerNet < 0 = Left "Seller net cannot be negative"
  | total <= 0 || total > toInteger (maxBound :: Int64) = Left "Payable total exceeds supported storage or is not positive"
  | sellerNet > toInteger (maxBound :: Int64) = Left "Seller net exceeds supported storage"
  | otherwise = Right MerchMoney
      { merchProductSubtotalMinor = subtotal
      , merchDiscountMinor = discount
      , merchTaxMinor = tax
      , merchShippingMinor = shipping
      , merchProcessorFeeMinor = processorFee
      , merchCommissionBps = commissionBps
      , merchCommissionMinor = fromInteger commission
      , merchSellerNetMinor = fromInteger sellerNet
      , merchTotalMinor = fromInteger total
      }
  where
    commissionBase = toInteger subtotal - toInteger discount
    commission = commissionBase * toInteger commissionBps `div` 10000
    total = commissionBase + toInteger tax + toInteger shipping
    sellerNet = total - commission - toInteger processorFee

validProductTransition :: Text -> Text -> Bool
validProductTransition fromStatus toStatus
  | fromStatus == toStatus = True
  | otherwise = toStatus `Set.member` fromMaybeEmpty fromStatus transitions
  where
    transitions :: [(Text, Set Text)]
    transitions =
      [ ("draft", Set.fromList ["pending_review","archived"])
      , ("pending_review", Set.fromList ["draft","published","rejected","archived"])
      , ("published", Set.fromList ["sold_out","paused","archived"])
      , ("sold_out", Set.fromList ["published","paused","archived"])
      , ("paused", Set.fromList ["published","pending_review","archived"])
      , ("rejected", Set.fromList ["draft","archived"])
      , ("archived", Set.empty)
      ]
    fromMaybeEmpty key = maybe Set.empty id . lookup key

validFulfillmentTransition :: Text -> Text -> Bool
validFulfillmentTransition fromStatus toStatus
  | fromStatus == toStatus = True
  | otherwise = toStatus `Set.member` fromMaybeEmpty fromStatus transitions
  where
    transitions :: [(Text, Set Text)]
    transitions =
      [ ("pending", Set.fromList ["preparing","cancelled","problem"])
      , ("preparing", Set.fromList ["ready_for_pickup","shipped","cancelled","problem"])
      , ("ready_for_pickup", Set.fromList ["delivered","cancelled","problem"])
      , ("shipped", Set.fromList ["delivered","problem","return_requested"])
      , ("delivered", Set.fromList ["return_requested","problem"])
      , ("return_requested", Set.fromList ["returned","problem"])
      , ("problem", Set.fromList ["preparing","ready_for_pickup","shipped","delivered","cancelled","return_requested","returned"])
      , ("returned", Set.empty)
      , ("cancelled", Set.empty)
      ]
    fromMaybeEmpty key = maybe Set.empty id . lookup key

-- | Buyer cancellation is deliberately narrow: it is only available while
-- neither payment processing nor seller fulfillment has begun. Paid orders
-- use the independently reviewed issue/refund lifecycle instead.
isUnpaidOrderCancellable :: Text -> Text -> Text -> Text -> Bool
isUnpaidOrderCancellable commercial payment fulfillment checkout =
  commercial == "created"
    && payment == "pending"
    && fulfillment == "pending"
    && checkout `elem` ["holding", "awaiting_payment"]

-- | Sellers may triage operational cases, but financial, fraud, and dispute
-- decisions always move to staff review. Terminal cases cannot be reopened.
validSellerIssueTransition :: Text -> Text -> Text -> Bool
validSellerIssueTransition issueType fromStatus toStatus
  | fromStatus `Set.member` terminalIssueStatuses = False
  | fromStatus == "staff_review" = False
  | toStatus == fromStatus = False
  | issueType `Set.member` staffOnlyIssueTypes =
      toStatus `Set.member` Set.fromList ["seller_review", "awaiting_buyer", "staff_review"]
  | otherwise = toStatus `Set.member` Set.fromList
      ["seller_review", "awaiting_buyer", "staff_review", "resolved", "rejected"]

-- | Staff can progress or close a case, but terminal evidence remains final.
validStaffIssueTransition :: Text -> Text -> Bool
validStaffIssueTransition fromStatus toStatus =
  fromStatus `Set.notMember` terminalIssueStatuses
    && toStatus /= fromStatus
    && toStatus `Set.member` Set.fromList
      ["staff_review", "awaiting_buyer", "resolved", "rejected", "cancelled"]

terminalIssueStatuses :: Set Text
terminalIssueStatuses = Set.fromList ["resolved", "rejected", "cancelled"]

staffOnlyIssueTypes :: Set Text
staffOnlyIssueTypes = Set.fromList ["cancellation", "refund", "dispute", "fraud"]

validateMerchSlug :: Text -> Either Text Text
validateMerchSlug raw
  | T.length slug < 2 || T.length slug > 120 = Left "Slug must contain 2 to 120 characters"
  | not (isAtom (T.head slug)) = Left "Slug must start with a lowercase letter or number"
  | T.any (not . isSlugCharacter) slug = Left "Slug may contain only lowercase letters, numbers, and single hyphens"
  | "--" `T.isInfixOf` slug || T.last slug == '-' = Left "Slug may not contain repeated or trailing hyphens"
  | otherwise = Right slug
  where
    slug = T.strip raw
    isAtom ch = isAsciiLower ch || isDigit ch
    isSlugCharacter ch = isAtom ch || ch == '-'

validateSku :: Text -> Either Text Text
validateSku raw
  | T.null sku || T.length sku > 120 = Left "SKU must contain 1 to 120 characters"
  | T.any isControl sku = Left "SKU must not contain control characters"
  | T.any (not . isSkuCharacter) sku = Left "SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes"
  | otherwise = Right sku
  where
    sku = T.strip raw
    isSkuCharacter ch =
      (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z') || isDigit ch
        || ch `elem` (" ._-/" :: String)

validateQuantity :: Int -> Either Text Int
validateQuantity quantity
  | quantity < 1 || quantity > 100 = Left "Quantity must be between 1 and 100"
  | otherwise = Right quantity

validateCheckoutText :: Text -> Int -> Text -> Either Text Text
validateCheckoutText fieldName maxLength raw
  | T.null value = Left (fieldName <> " is required")
  | T.length value > maxLength = Left (fieldName <> " is too long")
  | T.any isControl value = Left (fieldName <> " must not contain control characters")
  | otherwise = Right value
  where value = T.strip raw

allowedProductCategories :: Set Text
allowedProductCategories = Set.fromList
  [ "apparel", "vinyl", "cd", "cassette", "poster", "accessory"
  , "limited_edition", "bundle", "other"
  ]

-- | MKT-MERCH-DISCOUNT-001. The terms a seller fixed when creating a code.
data MerchDiscountTerms
  = MerchPercentDiscount Int      -- ^ basis points, 1 to 10000
  | MerchFixedDiscount Int64      -- ^ minor units, positive
  deriving (Eq, Show)

-- | The discount on a product subtotal. Shipping is never discounted. A
-- percentage rounds down, in the buyer's disfavour by less than one cent, so a
-- discount never exceeds what the seller agreed to; a fixed amount is capped at
-- the subtotal. 'Nothing' means the terms or the subtotal are invalid.
discountForTerms :: MerchDiscountTerms -> Int64 -> Maybe Int64
discountForTerms terms subtotal
  | subtotal <= 0 = Nothing
  | otherwise = case terms of
      MerchPercentDiscount bps
        | bps >= 1 && bps <= 10000 ->
            Just (fromInteger (toInteger subtotal * toInteger bps `div` 10000))
      MerchFixedDiscount amount
        | amount > 0 -> Just (min amount subtotal)
      _ -> Nothing

-- | Splits an order discount across its lines in proportion to each line's
-- subtotal, so every line carries its share and the shares add up exactly.
-- Remaining cents go to the lines with the largest remainders, earliest first.
-- No line receives more than its own subtotal.
allocateMerchDiscount :: Int64 -> [Int64] -> Either Text [Int64]
allocateMerchDiscount discount lineSubtotals
  | any (< 0) lineSubtotals = Left "Line subtotals cannot be negative"
  | discount < 0 || toInteger discount > total = Left "Discount must be between zero and the product subtotal"
  | discount == 0 = Right (map (const 0) lineSubtotals)
  | otherwise = Right (map fromInteger shares)
  where
    total = sum (map toInteger lineSubtotals)
    exact = [ (toInteger line * toInteger discount) `divMod` total | line <- lineSubtotals ]
    floors = map fst exact
    leftover = toInteger discount - sum floors
    ranked = take (fromInteger leftover)
      [ index | (_, index) <- sortOn (\(remainder, index) -> (negate remainder, index))
                                [ (remainder, index) | ((_, remainder), index) <- zip exact [0 :: Int ..], remainder > 0 ] ]
    shares = [ base + (if index `elem` ranked then 1 else 0) | (base, index) <- zip floors [0 :: Int ..] ]

-- | Codes are compared in upper case without surrounding space. 3 to 32
-- characters: letters, digits and hyphens, not starting with a hyphen.
normalizeDiscountCode :: Text -> Either Text Text
normalizeDiscountCode raw
  | T.length code < 3 || T.length code > 32 = Left "A discount code has 3 to 32 characters"
  | T.head code == '-' = Left "A discount code cannot start with a hyphen"
  | T.all allowed code = Right code
  | otherwise = Left "A discount code uses only letters, digits and hyphens"
  where
    code = T.toUpper (T.strip raw)
    allowed character = isDigit character || (character >= 'A' && character <= 'Z') || character == '-'

-- | MKT-MERCH-DISCOUNT-001. An order needs an amount to pay: there is no
-- zero-total order. A code that covers every product is therefore refused when
-- the chosen delivery is free, with its own message, before the money rules
-- answer with a generic one. Delivery is only known at checkout, so the
-- discount preview cannot decide this.
discountLeavesAmountToPay :: Int64 -> Int64 -> Int64 -> Either Text ()
discountLeavesAmountToPay subtotal discount shipping
  | discount > 0 && toInteger subtotal - toInteger discount + toInteger shipping <= 0 =
      Left "This discount code covers the whole purchase with the chosen delivery; an order needs an amount to pay"
  | otherwise = Right ()
