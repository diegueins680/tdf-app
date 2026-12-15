{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Server.PayPhoneArtistTips
  ( artistTipsPayPhoneFlag
  , artistTipOptions
  , createPayPhoneArtistTip
  , payPhoneArtistTipStatus
  ) where

import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (addUTCTime, getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Database.Persist (PersistValue(..), toPersistValue)
import Database.Persist.Sql (Single(..), SqlPersistT, rawExecute, rawSql, toSqlKey)
import Servant
import System.Environment (lookupEnv)

import TDF.API.Types (ArtistTipRequest(..))
import qualified TDF.CMS.Models as CMS
import qualified TDF.Commerce.ArtistTip as ArtistTip
import qualified TDF.Commerce.CheckoutStore as Checkout
import TDF.Directory.Policy (AgreementPaymentSplit(..), ProcessingFeePayer(..))
import qualified TDF.Profiles.ArtistVisibility as ArtistVisibility
import TDF.Server.DirectoryStore

-- ---------------------------------------------------------------------------
-- ADR 0137: artist tips with the PayPhone split. A tip is a canonical checkout
-- of domain artist_tip; the fan pays it through the provider execution routes
-- with the lookup token this module returns. Nothing here calls PayPhone.
-- ---------------------------------------------------------------------------

artistTipsPayPhoneFlag :: Text
artistTipsPayPhoneFlag = "fans.artist_tips_payphone"

-- The PayPhone recipients of an artist: the ready PayPhone payout account of
-- each of its public directory identities (the identities of
-- TDF.Profiles.ArtistVisibility that are published, public, allowed and not
-- merged), with the processor fee rule. A tip needs exactly one.
artistTipRecipientsSql :: Text
artistTipRecipientsSql =
  "SELECT jsonb_build_object('artistProfileId',artist.id,'profileId',profile.id,'artistName',profile.public_name,\
  \'accountId',account.id,'identifierType',account.identifier_type,'identifier',account.identifier,\
  \'feeBps',rule.fee_bps,'feeFixedMinor',rule.fee_fixed_minor,'payer',rule.payer) \
  \FROM artist_profile artist \
  \JOIN directory_profile profile ON (profile.subject_party_id=artist.artist_party_id \
  \  OR profile.id IN (SELECT link.profile_id FROM directory_legacy_link link \
  \    WHERE link.legacy_kind='artist_profile' AND link.legacy_id=artist.id::text)) \
  \ AND profile.profile_status='published' AND profile.visibility='public' \
  \ AND profile.moderation_status='allowed' AND profile.canonical_profile_id IS NULL \
  \JOIN marketplace_payout_account account ON account.profile_id=profile.id \
  \ AND account.provider='payphone' AND account.status='ready' \
  \JOIN marketplace_payment_fee_rule rule ON rule.provider=account.provider \
  \WHERE artist.artist_party_id=? ORDER BY profile.id"

-- A hidden or absent artist answers 404, exactly like the other public
-- artist routes (ART-PUBLIC-VISIBILITY-001).
requireListedTipArtist :: Int64 -> AppM ()
requireListedTipArtist artistId = do
  when (artistId <= 0) $ throwError err400 {errBody="artistId must be a positive integer"}
  listed <- runDB (ArtistVisibility.artistPartyPubliclyListed (toSqlKey artistId))
  unless listed $ throwError err404 {errBody="Artist profile not found"}

-- What the public profile needs to offer a tip: which rails take one now and,
-- for PayPhone, the limits and the fee rule the split will freeze. The Stripe
-- answer only says the artist stored a connected account; the Stripe route
-- still checks that the account can receive transfers.
artistTipOptions :: Int64 -> AppM Value
artistTipOptions artistId = do
  requireListedTipArtist artistId
  enabled <- marketplaceFeatureEnabled artistTipsPayPhoneFlag
  recipients <- if enabled then jsonRows artistTipRecipientsSql [PersistInt64 artistId] else pure []
  stripeRows <- runDB (rawSql
    "SELECT TRUE FROM artist_profile WHERE artist_party_id=? AND nullif(btrim(stripe_account_id),'') IS NOT NULL"
    [PersistInt64 artistId] :: SqlPersistT IO [Single Bool])
  let recipient = case recipients of [single] -> Just single; _ -> Nothing
  pure $ object
    [ "artistId" .= artistId
    , "payphone" .= object
        [ "available" .= isJust recipient
        , "currency" .= ("USD" :: Text)
        , "minAmountMinor" .= ArtistTip.artistTipPayPhoneMinMinor
        , "maxAmountMinor" .= ArtistTip.artistTipPayPhoneMaxMinor
        , "platformFeeBps" .= ArtistTip.artistTipPlatformFeeBps
        , "processingFeeBps" .= (recipient >>= valueInt "feeBps")
        , "processingFeeFixedMinor" .= (recipient >>= valueInt64 "feeFixedMinor")
        , "processingFeePayer" .= (recipient >>= valueText "payer")
        ]
    , "stripe" .= object [ "available" .= not (null stripeRows) ]
    ]

-- The public projection of a PayPhone tip. The recipient identification is
-- never returned.
artistTipProjectionSql :: Text
artistTipProjectionSql =
  "SELECT jsonb_build_object('tipId',tip.id,'artistId',tip.artist_party_id,\
  \'status',CASE WHEN tip.status='pending' AND tip.expires_at<=now() THEN 'expired' ELSE tip.status END,\
  \'provider',tip.provider,'amountMinor',tip.amount_minor,'currency',tip.currency,\
  \'platformFeeMinor',tip.platform_fee_minor,'processingFeeMinor',tip.processing_fee_minor,\
  \'processingFeePayer',tip.processing_fee_payer,'artistAmountMinor',tip.artist_amount_minor,\
  \'checkoutId',tip.checkout_id,'expiresAt',tip.expires_at,'paidAt',tip.paid_at,'createdAt',tip.created_at) \
  \FROM artist_tip_charge tip "

-- POST /fans/artists/{artistId}/tips/payphone (ADR 0137). The fan names the
-- amount; the split and the recipient are frozen here and a canonical checkout
-- of domain artist_tip is created for them. The Idempotency-Key is required:
-- the same key with the same request answers with the same tip and lookup
-- token, with another request it is a conflict. Nothing is stored when the
-- artist cannot take a PayPhone tip.
createPayPhoneArtistTip :: Int64 -> Maybe Text -> ArtistTipRequest -> AppM Value
createPayPhoneArtistTip artistId rawKey ArtistTipRequest{..} = do
  enabled <- marketplaceFeatureEnabled artistTipsPayPhoneFlag
  unless enabled $ throwError err503 {errBody="Tips with PayPhone are not available right now"}
  requireListedTipArtist artistId
  key <- case rawKey of
    Nothing -> throwError err400 {errBody="Idempotency-Key is required"}
    Just raw -> either (\problem -> throwError err400 {errBody=BL.fromStrict (TE.encodeUtf8 problem)}) pure
      (ArtistTip.validateTipIdempotencyKey (T.strip raw))
  email <- case T.toLower . T.strip <$> atrTipperEmail of
    Just value | not (T.null value) -> pure value
    _ -> throwError err400 {errBody="tipperEmail is required to pay with PayPhone"}
  let amount = fromIntegral atrAmountCents :: Int64
      currency = T.toUpper (T.strip atrCurrency)
      fingerprint = ArtistTip.tipRequestFingerprint artistId atrAmountCents currency
        atrTipperName (Just email) atrMessage
      lookupToken = ArtistTip.artistTipLookupToken artistId key
      lookupHash = ArtistTip.artistTipLookupTokenHash lookupToken
      respond tip = pure (object ["tip" .= tip, "lookupToken" .= lookupToken])
  configured <- liftIO (lookupEnv "COMMERCE_CHECKOUT_ENV")
  environment <- either (const (throwError err500 {errBody="checkout environment is not configured"})) pure
    (Checkout.resolveCheckoutEnvironment configured)
  tipId <- liftIO nextRandom
  now <- liftIO getCurrentTime
  let tipText = UUID.toText tipId
      expiresAt = addUTCTime (2 * 3600) now
  outcome <- runDB $ do
    -- Serialise requests with the same key so a retry never creates a second
    -- tip; the unique index is the backstop.
    _ <- rawSql "SELECT 1::bigint FROM pg_advisory_xact_lock(hashtextextended(?,0))"
      [PersistText ("artist-tip:" <> T.pack (show artistId) <> ":" <> key)] :: SqlPersistT IO [Single Int64]
    existing <- rawSql "SELECT tip.id,tip.request_sha256 FROM artist_tip_charge tip WHERE tip.artist_party_id=? AND tip.idempotency_key=?"
      [PersistInt64 artistId,PersistText key] :: SqlPersistT IO [(Single UUID, Single Text)]
    case existing of
      [(Single storedId, Single storedFingerprint)]
        | storedFingerprint == fingerprint -> pure (Right storedId)
        | otherwise -> pure (Left err409 {errBody="Idempotency-Key was already used for a different tip request"})
      _ -> do
        recipients <- rawSql artistTipRecipientsSql [PersistInt64 artistId] :: SqlPersistT IO [Single CMS.AesonValue]
        case [CMS.unAesonValue value | Single value <- recipients] of
          [recipient] -> do
            let payer = if valueText "payer" recipient == Just "platform" then FeePaidByPlatform else FeePaidByProvider
                frozen = do
                  feeBps <- maybe (Left ArtistTip.TipFeeRuleInvalid) Right (valueInt "feeBps" recipient)
                  feeFixed <- maybe (Left ArtistTip.TipFeeRuleInvalid) Right (valueInt64 "feeFixedMinor" recipient)
                  ArtistTip.artistTipPayPhoneSplit payer feeBps feeFixed currency amount
                fields = (,,,,,) <$> valueInt64 "artistProfileId" recipient <*> valueUuid "profileId" recipient
                  <*> valueUuid "accountId" recipient <*> valueText "identifierType" recipient
                  <*> valueText "identifier" recipient <*> Just (fromMaybe "" (valueText "artistName" recipient))
            case (frozen, fields) of
              (Left ArtistTip.TipCurrencyNotSupported, _) ->
                pure (Left err400 {errBody="PayPhone tips are available in USD only"})
              (Left ArtistTip.TipAmountOutOfRange, _) ->
                pure (Left err400 {errBody="Tip amount must be between USD 1.00 and USD 500.00"})
              (Left ArtistTip.TipNothingForArtist, _) ->
                pure (Left err400 {errBody="Tip amount is too small to reach the artist after fees"})
              (Left ArtistTip.TipFeeRuleInvalid, _) ->
                pure (Left err503 {errBody="Tips with PayPhone are not available right now"})
              (_, Nothing) -> pure (Left err503 {errBody="Tips with PayPhone are not available right now"})
              (Right parts, Just (artistProfileId, profileId, accountId, recipientKind, recipientValue, artistName)) -> do
                let payerText = case payer of
                      FeePaidByPlatform -> "platform" :: Text
                      FeePaidByProvider -> "provider"
                checkout <- Checkout.createCheckout Checkout.CheckoutCreation
                  { Checkout.ccDomainType = "artist_tip"
                  , Checkout.ccDomainOrderId = tipText
                  , Checkout.ccEnvironment = environment
                  , Checkout.ccCurrency = currency
                  , Checkout.ccAmountMinor = amount
                  , Checkout.ccCustomerEmail = email
                  , Checkout.ccLookupTokenHash = lookupHash
                  , Checkout.ccIdempotencyKey = "artist-tip:" <> tipText
                  , Checkout.ccExpiresAt = expiresAt
                  , Checkout.ccProductType = "artist_tip"
                  , Checkout.ccProductId = T.pack (show artistId)
                  , Checkout.ccProductVersion = "payphone-split-v1"
                  , Checkout.ccDescription = T.take 140 ("Propina para " <> (if T.null artistName then "el artista" else artistName))
                  , Checkout.ccSnapshot = object
                      [ "tipId" .= tipText
                      , "artistId" .= artistId
                      , "provider" .= ("payphone" :: Text)
                      , "platformFeeMinor" .= splitPlatformFeeMinor parts
                      , "processingFeeMinor" .= splitProcessingFeeMinor parts
                      , "artistAmountMinor" .= splitProviderAmountMinor parts
                      ]
                  , Checkout.ccCorrelationId = "artist-tip:" <> tipText
                  }
                rawExecute "INSERT INTO artist_tip_charge(id,artist_party_id,artist_profile_id,directory_profile_id,provider,amount_minor,currency,platform_fee_minor,processing_fee_minor,processing_fee_payer,artist_amount_minor,payout_account_id,payout_identifier_type,payout_identifier,checkout_id,tipper_email,tipper_name,message,idempotency_key,request_sha256,expires_at) VALUES (?,?,?,?,'payphone',?,?,?,?,?,?,?,?,?,?::uuid,?,?,?,?,?,?)"
                  [ toPersistValue tipId, PersistInt64 artistId, PersistInt64 artistProfileId, toPersistValue profileId
                  , PersistInt64 amount, PersistText currency
                  , PersistInt64 (splitPlatformFeeMinor parts), PersistInt64 (splitProcessingFeeMinor parts), PersistText payerText
                  , PersistInt64 (splitProviderAmountMinor parts), toPersistValue accountId, PersistText recipientKind, PersistText recipientValue
                  , PersistText (Checkout.checkoutReferenceId checkout), PersistText email
                  , optionalText atrTipperName, optionalText atrMessage, PersistText key, PersistText fingerprint
                  , PersistUTCTime expiresAt ]
                pure (Right tipId)
          -- Zero or several public identities with a ready PayPhone account:
          -- the recipient would be a guess, so no PayPhone tip.
          _ -> pure (Left err409 {errBody="Este artista aún no recibe propinas"})
  storedId <- either throwError pure outcome
  tip <- jsonOne err500 (artistTipProjectionSql <> "WHERE tip.id=?") [toPersistValue storedId]
  respond tip

-- GET /fans/artists/{artistId}/tips/payphone/{tipId} (ADR 0137): the state of
-- one tip for whoever holds its lookup token. Anything else answers 404.
payPhoneArtistTipStatus :: Int64 -> Text -> Maybe Text -> AppM Value
payPhoneArtistTipStatus artistId rawTipId rawToken = do
  tipId <- maybe (throwError err404) pure (UUID.fromText (T.strip rawTipId))
  token <- case T.strip <$> rawToken of
    Just value | not (T.null value) -> pure value
    _ -> throwError err404
  jsonOne err404
    (artistTipProjectionSql <> "JOIN commerce_checkout_session checkout ON checkout.id=tip.checkout_id \
      \WHERE tip.id=? AND tip.artist_party_id=? AND checkout.lookup_token_hash=?")
    [toPersistValue tipId, PersistInt64 artistId, PersistText (ArtistTip.artistTipLookupTokenHash token)]
