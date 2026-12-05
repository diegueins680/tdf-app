{-# LANGUAGE OverloadedStrings #-}
-- | Pure admission and fee rules for public artist tips (PAY-TIP-001).
--
-- The route @POST /fans/artists/{artistId}/tips@ addresses the artist by the
-- same 'PartyId' as every sibling @/fans/artists/{artistId}@ route and as the
-- public 'apArtistId'. A tip is admitted only for an artist that the public
-- directory currently lists and whose payout onboarding is complete; the
-- destination account is always the addressed artist's own account.
--
-- This module performs no IO. The handler gathers the evidence, these
-- functions decide, and the handler maps each rejection to one HTTP status.
module TDF.Commerce.ArtistTip
  ( ArtistDirectoryVisibility (..)
  , TipRejection (..)
  , artistDirectoryVisibilityFromCounts
  , artistPubliclyListed
  , admitArtistTip
  , payoutTransfersReady
  , artistTipPlatformFeeBps
  , artistTipPlatformFeeCents
  , TipReplay (..)
  , validateTipIdempotencyKey
  , tipRequestFingerprint
  , decideTipReplay
    -- * PayPhone split tips (ADR 0137)
  , artistTipPayPhoneMinMinor
  , artistTipPayPhoneMaxMinor
  , PayPhoneTipRejection (..)
  , artistTipPayPhoneSplit
  , allowedTipChargeTransition
  , artistTipLookupToken
  , artistTipLookupTokenHash
  , artistTipEffectiveStatus
  ) where

import           Crypto.Hash (Digest, SHA256, hash)
import           Data.Char (isAscii, isAlphaNum)
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import           TDF.Directory.Policy
  ( AgreementPaymentSplit (..)
  , ProcessingFeePayer (..)
  , agreementPaymentSplit
  , agreementProcessingFee
  )
import           TDF.Profiles.ArtistVisibility
  ( ArtistDirectoryVisibility (..)
  , artistDirectoryVisibilityFromCounts
  , artistPubliclyListed
  )

data TipRejection
  = TipArtistNotFound
    -- ^ no artist profile for the addressed party
  | TipArtistNotListed
    -- ^ the artist exists but the public directory does not list it
  | TipPayoutNotReady
    -- ^ listed artist without a completed payout account
  deriving (Eq, Show)

-- | Decide admission and the destination account.
--
-- The first argument is the addressed artist's profile evidence: 'Nothing'
-- when the party has no artist profile, otherwise its stored payout account.
-- A blank stored account is not a completed onboarding.
admitArtistTip
  :: Maybe (Maybe Text)
  -> ArtistDirectoryVisibility
  -> Either TipRejection Text
admitArtistTip Nothing _ = Left TipArtistNotFound
admitArtistTip (Just storedAccount) visibility
  | not (artistPubliclyListed visibility) = Left TipArtistNotListed
  | otherwise =
      case T.strip <$> storedAccount of
        Just account | not (T.null account) -> Right account
        _ -> Left TipPayoutNotReady

-- | A stored payout account only proves the onboarding link was generated.
-- The account can receive a destination charge once Stripe reports its
-- recipient @stripe_transfers@ capability as @active@; any other status, or
-- no status at all, means onboarding is unfinished or the account is
-- restricted.
payoutTransfersReady :: Maybe Text -> Bool
payoutTransfersReady status = (T.toLower . T.strip <$> status) == Just "active"

-- | Platform share in basis points (10%).
artistTipPlatformFeeBps :: Int
artistTipPlatformFeeBps = 1000

-- | Platform fee in minor units, rounded down so the artist never receives
-- less than the exact share. For every validated amount (1..99,999,999) the
-- product stays far inside 'Int', and @0 <= fee < amount@.
artistTipPlatformFeeCents :: Int -> Int
artistTipPlatformFeeCents amountCents =
  (amountCents * artistTipPlatformFeeBps) `div` 10000

-- | Request-level idempotency (PAY-TIP-001). The client may send an
-- @Idempotency-Key@; the same key with the same request replays the stored
-- tip, the same key with a different request is a conflict, and a key whose
-- earlier attempt never obtained a PaymentIntent or already failed cannot be
-- replayed into a new charge.
data TipReplay
  = TipCreateNew
    -- ^ no stored tip for this key: create one
  | TipReplayIntent Text
    -- ^ same request: answer with the stored PaymentIntent
  | TipReplayInProgress
    -- ^ same request, still waiting for the provider: retry with the same key
  | TipReplayConflict Text
    -- ^ the key cannot be honoured; the text is the public reason
  deriving (Eq, Show)

-- | Keys are 1..128 ASCII letters, digits, hyphens or underscores, so they are
-- safe in logs, indexes and provider metadata.
validateTipIdempotencyKey :: Text -> Either Text Text
validateTipIdempotencyKey raw
  | T.null raw || T.length raw > 128 =
      Left "Idempotency-Key must contain 1 to 128 characters"
  | not (T.all allowed raw) =
      Left "Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores"
  | otherwise = Right raw
  where
    allowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')

-- | Canonical fingerprint of the request the key is bound to. Every field is
-- length-prefixed so no two different requests share a fingerprint text.
tipRequestFingerprint
  :: Int64 -> Int -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Text
tipRequestFingerprint artistPartyId amountCents currency tipperName tipperEmail message =
  T.pack (show (hash (TE.encodeUtf8 canonical) :: Digest SHA256))
  where
    canonical = T.intercalate "\n" (map field
      [ T.pack (show artistPartyId), T.pack (show amountCents), T.toLower (T.strip currency)
      , opt tipperName, opt tipperEmail, opt message ])
    opt = maybe "-" ("+" <>)
    field value = T.pack (show (T.length value)) <> ":" <> value

-- | Decide what a keyed request does, given the stored row for that key, if
-- any: its fingerprint, PaymentIntent id and status.
decideTipReplay :: Text -> Maybe (Text, Maybe Text, Text) -> TipReplay
decideTipReplay _ Nothing = TipCreateNew
decideTipReplay fingerprint (Just (storedFingerprint, storedIntent, storedStatus))
  | storedFingerprint /= fingerprint =
      TipReplayConflict "Idempotency-Key was already used for a different tip request"
  | storedStatus == "failed" =
      TipReplayConflict "The earlier attempt with this Idempotency-Key failed; use a new key"
  | otherwise = case storedIntent of
      Just intentId | not (T.null intentId) -> TipReplayIntent intentId
      -- No PaymentIntent stored yet: the original request is still waiting
      -- for the provider and may succeed, so a new key would double-charge.
      _ -> TipReplayInProgress


-- | ADR 0137 limits for a PayPhone tip, in USD cents: USD 1.00 to USD 500.00.
-- The minimum leaves the artist a positive share after the platform fee and
-- the default processor fee.
artistTipPayPhoneMinMinor, artistTipPayPhoneMaxMinor :: Int64
artistTipPayPhoneMinMinor = 100
artistTipPayPhoneMaxMinor = 50000

data PayPhoneTipRejection
  = TipAmountOutOfRange
    -- ^ outside 'artistTipPayPhoneMinMinor' .. 'artistTipPayPhoneMaxMinor'
  | TipCurrencyNotSupported
    -- ^ PayPhone tips are USD only
  | TipFeeRuleInvalid
    -- ^ the stored processor fee rule cannot be applied
  | TipNothingForArtist
    -- ^ after the fees the artist would receive nothing
  deriving (Eq, Show)

-- | ADR 0137 frozen split of a PayPhone tip. Arguments: who bears the
-- processor fee, the fee rule (basis points and fixed part), the currency and
-- the amount. The platform keeps 'artistTipPlatformFeeBps' rounded down
-- ('artistTipPlatformFeeCents'); the processor fee is the agreement rule
-- (basis points rounded up plus the fixed part); the artist receives the
-- rest, which must be positive. The parts always add up to the amount.
artistTipPayPhoneSplit
  :: ProcessingFeePayer -> Int -> Int64 -> Text -> Int64
  -> Either PayPhoneTipRejection AgreementPaymentSplit
artistTipPayPhoneSplit payer feeBps feeFixed currency amount
  | T.toUpper (T.strip currency) /= "USD" = Left TipCurrencyNotSupported
  | amount < artistTipPayPhoneMinMinor || amount > artistTipPayPhoneMaxMinor = Left TipAmountOutOfRange
  | otherwise = do
      fee <- maybe (Left TipFeeRuleInvalid) Right (agreementProcessingFee feeBps feeFixed amount)
      let platformDue = fromIntegral (artistTipPlatformFeeCents (fromIntegral amount))
      parts <- maybe (Left TipFeeRuleInvalid) Right (agreementPaymentSplit payer fee platformDue amount)
      if splitProviderAmountMinor parts > 0 then Right parts else Left TipNothingForArtist

-- | ADR 0137: every PayPhone tip state change belongs to this relation; it
-- mirrors @artist_tip_charge_transition_allowed@ in the database. A tip that
-- expired and still received verified money becomes paid, because PayPhone
-- already split the charge. Paid and failed tips never move again.
allowedTipChargeTransition :: Text -> Text -> Bool
allowedTipChargeTransition from to =
  from == to || (from, to) `elem`
    [ ("pending", "paid"), ("pending", "failed"), ("pending", "expired"), ("expired", "paid") ]

-- | The lookup token that lets the fan pay and follow one PayPhone tip. It is
-- derived from the fan's Idempotency-Key, which only the fan holds, so a
-- retried request answers with the same token; only its hash is stored (on
-- the canonical checkout).
artistTipLookupToken :: Int64 -> Text -> Text
artistTipLookupToken artistPartyId key =
  sha256Hex ("artist-tip-lookup:" <> T.pack (show artistPartyId) <> ":" <> key)

artistTipLookupTokenHash :: Text -> Text
artistTipLookupTokenHash = sha256Hex

-- | What the fan sees: a pending tip past its checkout expiry reads as
-- expired even before anything rewrites the row.
artistTipEffectiveStatus :: Bool -> Text -> Text
artistTipEffectiveStatus pastExpiry status
  | status == "pending" && pastExpiry = "expired"
  | otherwise = status

sha256Hex :: Text -> Text
sha256Hex value = T.pack (show (hash (TE.encodeUtf8 value) :: Digest SHA256))
