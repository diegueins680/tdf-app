{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Server.Merch
  ( merchPublicServer
  , merchProtectedServer
  , allocateRefundAcrossLines
  ) where

import           Codec.Picture (DynamicImage(..), Image, PixelRGB8, convertRGB8, decodeImage, generateImage, imageHeight, imageWidth, pixelAt, saveJpgImage)
import           Control.Exception (SomeException, try)
import           Control.Monad (forM, forM_, unless, when)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, asks)
import           Crypto.Hash (Digest, SHA256, hash)
import           Data.Aeson (ToJSON, Value(..), encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Char (isControl, isSpace)
import           Data.Int (Int64)
import           Data.List (isPrefixOf, nub, sort, zip4)
import           Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (Day, UTCTime(..), addUTCTime, getCurrentTime)
import           Data.Time.Format.ISO8601 (iso8601ParseM)
import           Data.UUID (UUID)
import qualified Data.UUID as UUID
import           Data.UUID.V4 (nextRandom)
import           Database.Persist (PersistValue(..), toPersistValue)
import           Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, rawExecute, rawSql, runSqlPool)
import           Servant
import           Servant.Multipart (FileData(..))
import           System.Directory (canonicalizePath, createDirectoryIfMissing, emptyPermissions, getFileSize, makeAbsolute, removeFile, setOwnerReadable, setOwnerSearchable, setOwnerWritable, setPermissions)
import           System.Environment (lookupEnv)
import           System.FilePath ((</>), addTrailingPathSeparator, normalise, takeExtension)

import           TDF.API.Merch
import           TDF.API.Types (DatafastCheckoutDTO, PaypalCreateDTO)
import           TDF.Auth (AuthedUser(..), hasStrictAdminAccess)
import qualified TDF.CMS.Models as CMS
import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.DatafastBuyer (DatafastCheckoutRequest)
import           TDF.Commerce.DatafastClientIP (DatafastClientRequest)
import           TDF.Commerce.Merch
import qualified TDF.Commerce.RefundStore as Refund
import           TDF.Config (assetsRootDir)
import           TDF.DB (Env(..))
import qualified TDF.Server.MerchBankTransfer as BankTransfer
import qualified TDF.Server.MerchProviderPayments as ProviderPayments
import           TDF.Server.MerchRefundExecution (merchRefundExecutionServer, refundSelectSql, refuseSettlementWithOpenRefund, refuseUnknownProcessorFees)
import qualified TDF.Server.PaymentAvailability as PaymentAvailability

type AppM = ReaderT Env Handler

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

runCheckoutDB :: SqlPersistT IO a -> AppM a
runCheckoutDB action = do
  pool <- asks envPool
  outcome <- liftIO (tryAny (runSqlPool action pool))
  either (const (throwError err409 { errBody = "Cart, price, or stock changed; refresh and retry" })) pure outcome

runFinancialDB :: SqlPersistT IO a -> AppM a
runFinancialDB action = do
  pool <- asks envPool
  outcome <- liftIO (tryAny (runSqlPool action pool))
  either (const (throwError err409
    { errBody = "Refund state changed concurrently; reload and retry" })) pure outcome

tryAny :: IO a -> IO (Either SomeException a)
tryAny = try

scaleImageNearest :: Int -> Int -> Image PixelRGB8 -> Image PixelRGB8
scaleImageNearest targetWidth targetHeight source = generateImage sample targetWidth targetHeight
  where
    sourceWidth = imageWidth source
    sourceHeight = imageHeight source
    sample x y = pixelAt source
      (min (sourceWidth - 1) (x * sourceWidth `div` targetWidth))
      (min (sourceHeight - 1) (y * sourceHeight `div` targetHeight))

jsonRows :: Text -> [PersistValue] -> AppM [Value]
jsonRows statement params = do
  rows <- runDB (rawSql statement params :: SqlPersistT IO [Single CMS.AesonValue])
  pure [CMS.unAesonValue value | Single value <- rows]

jsonOne :: ServerError -> Text -> [PersistValue] -> AppM Value
jsonOne missing statement params =
  jsonRows statement params >>= maybe (throwError missing) pure . listToMaybe

jsonText :: ToJSON value => value -> Text
jsonText = TE.decodeUtf8 . BL.toStrict . encode

hashText :: Text -> Text
hashText input = T.pack (show (hash (TE.encodeUtf8 input) :: Digest SHA256))

uuidText :: UUID -> Text
uuidText = UUID.toText

currentPartyId :: AuthedUser -> Int64
currentPartyId = fromSqlKey . auPartyId

optionalText :: Maybe Text -> PersistValue
optionalText = maybe PersistNull PersistText

optionalInt :: Maybe Int -> PersistValue
optionalInt = maybe PersistNull (PersistInt64 . fromIntegral)

optionalInt64 :: Maybe Int64 -> PersistValue
optionalInt64 = maybe PersistNull PersistInt64

optionalUuid :: Maybe UUID -> PersistValue
optionalUuid = maybe PersistNull toPersistValue

appendMerchAudit
  :: AuthedUser -> Text -> Maybe UUID -> Text -> Text -> Text -> Value -> SqlPersistT IO ()
appendMerchAudit user actorType storeId action entityType entityId afterState =
  rawExecute
    "INSERT INTO merch_audit_event(store_id,actor_party_id,actor_type,action,entity_type,entity_id,correlation_id,after_state) VALUES(?::uuid,?,?,?,?,?,gen_random_uuid()::text,?::jsonb)"
    [ optionalUuid storeId, PersistInt64 (currentPartyId user), PersistText actorType
    , PersistText action, PersistText entityType, PersistText entityId
    , PersistText (jsonText afterState)
    ]

requiredSafeText :: Text -> Int -> Text -> AppM Text
requiredSafeText field maxLength raw =
  either (throwError . badRequest) pure (validateCheckoutText field maxLength raw)

badRequest :: Text -> ServerError
badRequest message = err400 { errBody = BL.fromStrict (TE.encodeUtf8 message) }

conflict :: Text -> ServerError
conflict message = err409 { errBody = BL.fromStrict (TE.encodeUtf8 message) }

requireIdempotencyKey :: Maybe Text -> AppM Text
requireIdempotencyKey raw = do
  key <- requiredSafeText "Idempotency-Key" 200 (fromMaybe "" raw)
  when (T.length key < 8) $ throwError (badRequest "Idempotency-Key must contain at least 8 characters")
  pure key

featureEnvironment :: IO Text
featureEnvironment = do
  raw <- lookupEnv "APP_ENV"
  pure $ case fmap (T.toLower . T.strip . T.pack) raw of
    Just "production" -> "production"
    Just "prod" -> "production"
    Just "staging" -> "staging"
    _ -> "sandbox"

reputationEnvironment :: IO Text
reputationEnvironment = do
  raw <- lookupEnv "COMMERCE_CHECKOUT_ENV"
  pure $ case fmap (T.toLower . T.strip . T.pack) raw of
    Just "production" -> "production"
    Just "staging" -> "staging"
    _ -> "development"

featureEnabled :: Text -> AppM Bool
featureEnabled key = do
  environment <- liftIO featureEnvironment
  rows <- runDB (rawSql
    "SELECT enabled FROM revenue_feature_flag WHERE flag_key=? AND environment=?"
    [PersistText key, PersistText environment] :: SqlPersistT IO [Single Bool])
  pure (rows == [Single True])

requireFeature :: Text -> AppM ()
requireFeature key = do
  enabled <- featureEnabled key
  unless enabled $ throwError err503
    { errBody = BL.fromStrict . TE.encodeUtf8 $
        "Feature " <> key <> " is not enabled in this environment"
    }

-- | Hosted provider methods (the provider's own card or wallet page) that the
-- shared payment runtime can run for a merch order. MKT-MERCH-PAY-001.
merchHostedMethodLabels :: [Text]
merchHostedMethodLabels =
  [ "payphone_card", "payphone_wallet"
  , "placetopay_card", "placetopay_bank_redirect", "placetopay_deuna_qr"
  ]

-- | Datafast, PayPal, manual transfer and hosted providers, in that order.
-- Each needs the checkout switch, the runtime switch, its own switch and a
-- provider that is ready for the merchandise flow.
merchPaymentMethodAvailability :: AppM (Bool, Bool, Bool, Bool)
merchPaymentMethodAvailability = do
  checkoutEnabled <- featureEnabled "merch.checkout"
  runtimeReady <- featureEnabled "merch.checkout.runtime_ready"
  datafastFlag <- featureEnabled "merch.checkout.datafast"
  paypalFlag <- featureEnabled "merch.checkout.paypal"
  manualFlag <- featureEnabled "merch.checkout.manual"
  hostedFlag <- featureEnabled "merch.checkout.hosted"
  rawEnvironment <- liftIO (lookupEnv "COMMERCE_CHECKOUT_ENV")
  methods <- case Checkout.resolveCheckoutEnvironment rawEnvironment of
    Left _ -> pure []
    Right environment ->
      PaymentAvailability.availableImplementedPaymentMethods
        environment PaymentAvailability.FlowMerchandise 1 "USD" True
  pure
    ( checkoutEnabled && runtimeReady && datafastFlag && "datafast" `elem` methods
    , checkoutEnabled && runtimeReady && paypalFlag && "paypal" `elem` methods
    , checkoutEnabled && runtimeReady && manualFlag && "bank_transfer" `elem` methods
    , checkoutEnabled && runtimeReady && hostedFlag && any (`elem` methods) merchHostedMethodLabels
    )

requireConfiguredPaymentMethod :: AppM ()
requireConfiguredPaymentMethod = do
  (datafastAvailable, paypalAvailable, manualAvailable, hostedAvailable) <- merchPaymentMethodAvailability
  unless (datafastAvailable || paypalAvailable || manualAvailable || hostedAvailable) $
    throwError err503
      { errBody = "Merch checkout has no enabled and fully configured payment method"
      }

merchCapabilities :: AppM Value
merchCapabilities = do
  environment <- liftIO featureEnvironment
  pairs <- forM capabilityFlags $ \key -> do
    enabled <- featureEnabled key
    pure (key, enabled)
  (datafastAvailable, paypalAvailable, manualAvailable, hostedAvailable) <- merchPaymentMethodAvailability
  let enabled key = fromMaybe False (lookup key pairs)
      checkoutAvailable = datafastAvailable || paypalAvailable || manualAvailable || hostedAvailable
  pure $ object
    [ "environment" .= environment
    , "market" .= object ["countryCode" .= ("EC" :: Text), "currency" .= ("USD" :: Text)]
    , "features" .= object
        [ "storefronts" .= enabled "merch.storefronts"
        , "sellerApplications" .= enabled "merch.seller_applications"
        , "publicCatalog" .= enabled "merch.public_catalog"
        , "checkout" .= checkoutAvailable
        , "refundOperations" .= enabled "merch.refunds"
        , "disputeMonitoring" .= enabled "merch.disputes"
        , "reviews" .= enabled "merch.reviews"
        , "notifications" .= enabled "merch.notifications"
        , "experimental" .= enabled "merch.experimental"
        ]
    , "paymentMethods" .= object
        [ "datafast" .= datafastAvailable
        , "paypal" .= paypalAvailable
        , "bankTransfer" .= manualAvailable
        , "hosted" .= hostedAvailable
        ]
    , "automaticPayouts" .= False
    , "message" .= ("Artist merch is pilot-gated. Availability reflects both flags and configured provider capabilities." :: Text)
    ]
  where
    capabilityFlags =
      [ "merch.storefronts", "merch.seller_applications", "merch.public_catalog"
      , "merch.checkout", "merch.checkout.runtime_ready", "merch.checkout.datafast", "merch.checkout.paypal"
      , "merch.checkout.manual", "merch.checkout.hosted", "merch.reviews", "merch.notifications"
      , "merch.refunds", "merch.disputes", "merch.experimental"
      ]

merchPublicServer :: ServerT MerchPublicAPI AppM
merchPublicServer =
       merchCapabilities
  :<|> listPublicStorefronts
  :<|> getPublicStorefront
  :<|> getPublicProduct
  :<|> createCart
  :<|> getCart
  :<|> putCartItem
  :<|> deleteCartItem
  :<|> checkoutCart
  :<|> getPublicOrder
  :<|> createPublicIssue
  :<|> cancelPublicOrder
  :<|> previewCartDiscount
  :<|> selectOrderBankTransfer
  :<|> submitOrderBankTransferEvidence
  :<|> createOrderPaypalOrder
  :<|> captureOrderPaypalOrder
  :<|> createOrderDatafastCheckout
  :<|> confirmOrderDatafastPayment

listPublicStorefronts :: Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> AppM [Value]
listPublicStorefronts rawQuery rawCategory rawLimit rawOffset = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  environment <- liftIO reputationEnvironment
  let query = T.take 160 (T.strip (fromMaybe "" rawQuery))
      category = T.toLower . T.strip <$> rawCategory
      limit = min 50 (max 1 (fromMaybe 24 rawLimit))
      offset = min 5000 (max 0 (fromMaybe 0 rawOffset))
  when (maybe False (`Set.notMember` allowedProductCategories) category) $
    throwError (badRequest "Unsupported merch category")
  jsonRows
    "WITH input AS (SELECT ?::text AS query, ?::text AS category, ?::text AS reputation_environment)\
    \ SELECT jsonb_build_object(\
    \ 'id',store.id,'slug',store.slug,'displayName',store.display_name,\
    \ 'description',store.description,'coverImageUrl',store.cover_image_url,\
    \ 'logoImageUrl',store.logo_image_url,'countryCode',store.country_code,\
    \ 'currency',store.currency,'discovery',jsonb_build_object(\
    \   'newStore',NOT EXISTS(SELECT 1 FROM merch_reputation_aggregate aggregate WHERE aggregate.subject_kind='store' AND aggregate.subject_id=store.id AND aggregate.publication_state='published'),\
    \   'explorationEligible',store_record.activated_at >= now()-INTERVAL '90 days' OR NOT EXISTS(SELECT 1 FROM merch_reputation_aggregate aggregate WHERE aggregate.subject_kind='store' AND aggregate.subject_id=store.id AND aggregate.publication_state='published')),\
    \ 'profile',jsonb_build_object(\
    \   'id',store.directory_profile_id,'slug',store.profile_slug,'name',store.profile_name,\
    \   'url','/directorio/'||store.profile_slug),\
    \ 'products',(SELECT coalesce(jsonb_agg(jsonb_build_object(\
    \   'id',product.id,'slug',product.slug,'name',product.name,'category',product.category,\
    \   'status',product.status,'availabilityMode',product.availability_mode,\
    \   'priceFromMinor',product.price_from_minor,'currency',product.currency,\
    \   'available',coalesce(product.available,FALSE),'imageUrl',CASE WHEN product.primary_image_object_key IS NULL THEN NULL ELSE '/assets/serve/'||product.primary_image_object_key END\
    \ ) ORDER BY product.published_at DESC,product.id),'[]'::jsonb)\
    \ FROM merch_public_product product WHERE product.store_id=store.id\
    \   AND (input.category IS NULL OR product.category=input.category)),\
    \ 'community',jsonb_build_object('profileUrl','/directorio/'||store.profile_slug,'canFollow',TRUE,'canRequestCollaboration',TRUE)\
    \) FROM merch_public_storefront store\
    \ JOIN merch_store store_record ON store_record.id=store.id\
    \ CROSS JOIN input\
    \ CROSS JOIN LATERAL (SELECT 1.0::numeric\
    \   + CASE WHEN input.query='' THEN 0 WHEN directory_normalize_text(store.display_name)=directory_normalize_text(input.query) THEN 1.0 WHEN directory_normalize_text(store.display_name) LIKE directory_normalize_text(input.query)||'%' THEN 0.75 ELSE 0.5 END\
    \   + CASE WHEN EXISTS(SELECT 1 FROM merch_public_product available_product WHERE available_product.store_id=store.id AND coalesce(available_product.available,FALSE)) THEN 0.25 ELSE 0 END\
    \   + CASE WHEN input.category IS NOT NULL THEN 0.15 ELSE 0 END\
    \   + CASE WHEN store_record.activated_at >= now()-INTERVAL '90 days' OR NOT EXISTS(SELECT 1 FROM merch_reputation_aggregate aggregate WHERE aggregate.subject_kind='store' AND aggregate.subject_id=store.id AND aggregate.publication_state='published') THEN 0.20 ELSE 0 END AS base_score) ranking\
    \ WHERE (input.query='' OR directory_normalize_text(store.display_name||' '||coalesce(store.description,''))\
    \   LIKE '%'||directory_normalize_text(input.query)||'%')\
    \ AND (input.category IS NULL OR EXISTS(SELECT 1 FROM merch_public_product product WHERE product.store_id=store.id AND product.category=input.category))\
    \ ORDER BY ranking.base_score+merch_reputation_search_contribution(store.id,ranking.base_score,input.reputation_environment) DESC,\
    \   store.display_name,store.id LIMIT ? OFFSET ?"
    [ PersistText query, optionalText category, PersistText environment
    , PersistInt64 (fromIntegral limit), PersistInt64 (fromIntegral offset)
    ]

getPublicStorefront :: Text -> AppM Value
getPublicStorefront rawSlug = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  slug <- either (throwError . badRequest) pure (validateMerchSlug rawSlug)
  jsonOne err404
    "SELECT jsonb_build_object(\
    \ 'id',store.id,'slug',store.slug,'displayName',store.display_name,'description',store.description,\
    \ 'coverImageUrl',store.cover_image_url,'logoImageUrl',store.logo_image_url,\
    \ 'countryCode',store.country_code,'currency',store.currency,\
    \ 'canonicalUrl','/tienda/'||store.slug,\
    \ 'profile',jsonb_build_object('id',store.directory_profile_id,'slug',store.profile_slug,'name',store.profile_name,'url','/directorio/'||store.profile_slug),\
    \ 'policies',(SELECT jsonb_build_object('shipping',policy.shipping_policy,'returns',policy.return_policy,'preorder',policy.preorder_policy,'version',policy.version) FROM merch_store_policy policy WHERE policy.store_id=store.id AND policy.status='active'),\
    \ 'shippingZones',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',zone.id,'name',zone.name,'deliveryMethod',zone.delivery_method,'rateMinor',zone.rate_minor,'freeShippingMinMinor',zone.free_shipping_min_minor,'estimatedMinDays',zone.estimated_min_days,'estimatedMaxDays',zone.estimated_max_days) ORDER BY zone.name),'[]'::jsonb) FROM merch_shipping_zone zone WHERE zone.store_id=store.id AND zone.active),\
    \ 'products',(SELECT coalesce(jsonb_agg(jsonb_build_object(\
    \   'id',product.id,'storeId',product.store_id,'slug',product.slug,'name',product.name,\
    \   'description',product.description,'category',product.category,'status',product.status,\
    \   'availabilityMode',product.availability_mode,'preorderReleaseAt',product.preorder_release_at,\
    \   'buyerLimit',product.buyer_limit,'priceFromMinor',product.price_from_minor,\
    \   'currency',product.currency,'available',coalesce(product.available,FALSE),\
    \   'imageUrl',CASE WHEN product.primary_image_object_key IS NULL THEN NULL ELSE '/assets/serve/'||product.primary_image_object_key END\
    \ ) ORDER BY product.published_at DESC,product.id),'[]'::jsonb) FROM merch_public_product product WHERE product.store_id=store.id),\
    \ 'community',jsonb_build_object('profileUrl','/directorio/'||store.profile_slug,'canFollow',TRUE,'canRequestCollaboration',TRUE)\
    \) FROM merch_public_storefront store WHERE store.slug=?"
    [PersistText slug]

getPublicProduct :: Text -> Text -> AppM Value
getPublicProduct rawStoreSlug rawProductSlug = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  storeSlug <- either (throwError . badRequest) pure (validateMerchSlug rawStoreSlug)
  productSlug <- either (throwError . badRequest) pure (validateMerchSlug rawProductSlug)
  reviewsEnabled <- featureEnabled "merch.reviews"
  jsonOne err404
    "SELECT jsonb_build_object(\
    \ 'id',product.id,'storeId',product.store_id,'storeSlug',store.slug,'storeName',store.display_name,\
    \ 'slug',product.slug,'name',product.name,'description',product.description,'category',product.category,\
    \ 'status',product.status,'availabilityMode',product.availability_mode,'preorderReleaseAt',product.preorder_release_at,\
    \ 'buyerLimit',product.buyer_limit,'leadTimeDays',(SELECT source.lead_time_days FROM merch_product source WHERE source.id=product.id),'canonicalUrl','/tienda/'||store.slug||'/producto/'||product.slug,\
    \ 'images',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',image.id,'url','/assets/serve/'||image.object_key,'variants',image.variants,'altText',image.alt_text,'sortOrder',image.sort_order) ORDER BY image.sort_order,image.id),'[]'::jsonb) FROM merch_product_image image WHERE image.product_id=product.id AND image.deleted_at IS NULL AND image.scan_status='clean' AND image.moderation_status='allowed'),\
    \ 'variants',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',variant.id,'sku',variant.sku,'name',variant.name,'optionValues',variant.option_values,'priceMinor',variant.price_minor,'compareAtPriceMinor',variant.compare_at_price_minor,'currency',variant.currency,'weightGrams',variant.weight_grams,'stockMode',variant.stock_mode,'availableQuantity',CASE WHEN variant.stock_mode='made_to_order' THEN NULL ELSE greatest(0,variant.stock_on_hand-variant.stock_sold-variant.stock_reserved) END,'available',variant.stock_mode='made_to_order' OR variant.stock_on_hand-variant.stock_sold-variant.stock_reserved>0) ORDER BY variant.created_at,variant.id),'[]'::jsonb) FROM merch_product_variant variant WHERE variant.product_id=product.id AND variant.active),\
    \ 'related',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',related.id,'slug',related.slug,'name',related.name,'priceFromMinor',related.price_from_minor,'currency',related.currency,'imageUrl',CASE WHEN related.primary_image_object_key IS NULL THEN NULL ELSE '/assets/serve/'||related.primary_image_object_key END) ORDER BY related.published_at DESC),'[]'::jsonb) FROM (SELECT candidate.* FROM merch_public_product candidate WHERE candidate.store_id=product.store_id AND candidate.id<>product.id ORDER BY (candidate.category=product.category) DESC,candidate.published_at DESC LIMIT 4) related),\
    \ 'reviews',CASE WHEN ? THEN (SELECT coalesce(jsonb_agg(jsonb_build_object('id',review.id,'rating',review.rating,'body',review.body,'createdAt',review.created_at) ORDER BY review.created_at DESC),'[]'::jsonb) FROM merch_review review WHERE review.product_id=product.id AND review.status='published') ELSE '[]'::jsonb END,\
    \ 'reviewsEnabled',?\
    \) FROM merch_public_product product JOIN merch_public_storefront store ON store.id=product.store_id WHERE store.slug=? AND product.slug=?"
    [PersistBool reviewsEnabled, PersistBool reviewsEnabled, PersistText storeSlug, PersistText productSlug]

createCart :: MerchCartCreateRequest -> AppM Value
createCart MerchCartCreateRequest{..} = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  storeSlug <- either (throwError . badRequest) pure (validateMerchSlug mccStoreSlug)
  storeRows <- runDB (rawSql
    "SELECT id::text,currency FROM merch_public_storefront WHERE slug=?"
    [PersistText storeSlug] :: SqlPersistT IO [(Single Text,Single Text)])
  (storeId,currency) <- case storeRows of
    [(Single storeId,Single currency)] -> pure (storeId,currency)
    _ -> throwError err404
  cartId <- liftIO nextRandom
  token <- uuidText <$> liftIO nextRandom
  runDB $ rawExecute
    "INSERT INTO merch_cart(id,store_id,lookup_token_hash,currency) VALUES(?::uuid,?::uuid,?,?)"
    [PersistText (uuidText cartId),PersistText storeId,PersistText (hashText token),PersistText currency]
  loadCart cartId token (Just token)

requireLookupToken :: Text -> Maybe Text -> AppM Text
requireLookupToken label raw =
  requiredSafeText label 300 (fromMaybe "" raw)

loadCart :: UUID -> Text -> Maybe Text -> AppM Value
loadCart cartId token exposedToken =
  jsonOne err404
    "SELECT jsonb_build_object(\
    \ 'id',cart.id,'storeId',cart.store_id,'storeSlug',store.slug,'storeName',store.display_name,\
    \ 'status',cart.status,'currency',cart.currency,'expiresAt',cart.expires_at,'lookupToken',?::text,\
    \ 'items',(SELECT coalesce(jsonb_agg(jsonb_build_object('variantId',variant.id,'productId',product.id,'productSlug',product.slug,'productName',product.name,'variantName',variant.name,'sku',variant.sku,'quantity',item.quantity,'unitPriceMinor',variant.price_minor,'subtotalMinor',item.quantity::bigint*variant.price_minor,'available',variant.stock_mode='made_to_order' OR variant.stock_on_hand-variant.stock_sold-variant.stock_reserved>=item.quantity) ORDER BY item.created_at,item.variant_id),'[]'::jsonb) FROM merch_cart_item item JOIN merch_product_variant variant ON variant.id=item.variant_id JOIN merch_product product ON product.id=variant.product_id WHERE item.cart_id=cart.id),\
    \ 'productSubtotalMinor',(SELECT coalesce(sum(item.quantity::bigint*variant.price_minor),0) FROM merch_cart_item item JOIN merch_product_variant variant ON variant.id=item.variant_id WHERE item.cart_id=cart.id),\
    \ 'totalMinor',(SELECT coalesce(sum(item.quantity::bigint*variant.price_minor),0) FROM merch_cart_item item JOIN merch_product_variant variant ON variant.id=item.variant_id WHERE item.cart_id=cart.id)\
    \) FROM merch_cart cart JOIN merch_store store ON store.id=cart.store_id\
    \ WHERE cart.id=?::uuid AND cart.lookup_token_hash=?"
    [optionalText exposedToken,PersistText (uuidText cartId),PersistText (hashText token)]

getCart :: UUID -> Maybe Text -> AppM Value
getCart cartId rawToken = do
  token <- requireLookupToken "X-Cart-Lookup-Token" rawToken
  loadCart cartId token Nothing

putCartItem :: UUID -> Maybe Text -> MerchCartItemRequest -> AppM Value
putCartItem cartId rawToken MerchCartItemRequest{..} = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  token <- requireLookupToken "X-Cart-Lookup-Token" rawToken
  quantity <- either (throwError . badRequest) pure (validateQuantity mciQuantity)
  updated <- runDB (rawSql
    "WITH cart AS (SELECT id,store_id FROM merch_cart WHERE id=?::uuid AND lookup_token_hash=? AND status='active' AND expires_at>now()),\
    \ eligible AS (SELECT variant.id FROM cart JOIN merch_product product ON product.store_id=cart.store_id JOIN merch_product_variant variant ON variant.product_id=product.id WHERE variant.id=?::uuid AND variant.active AND product.status='published' AND (variant.stock_mode='made_to_order' OR variant.stock_on_hand-variant.stock_sold-variant.stock_reserved>=?)),\
    \ inserted AS (INSERT INTO merch_cart_item(cart_id,variant_id,quantity) SELECT cart.id,eligible.id,? FROM cart CROSS JOIN eligible ON CONFLICT(cart_id,variant_id) DO UPDATE SET quantity=EXCLUDED.quantity,updated_at=now() RETURNING 1) SELECT count(*) FROM inserted"
    [PersistText (uuidText cartId),PersistText (hashText token),PersistText (uuidText mciVariantId),PersistInt64 (fromIntegral quantity),PersistInt64 (fromIntegral quantity)]
    :: SqlPersistT IO [Single Int64])
  unless (updated == [Single 1]) $ throwError (conflict "Variant is unavailable, belongs to another seller, or stock changed")
  loadCart cartId token Nothing

deleteCartItem :: UUID -> UUID -> Maybe Text -> AppM Value
deleteCartItem cartId variantId rawToken = do
  token <- requireLookupToken "X-Cart-Lookup-Token" rawToken
  runDB $ rawExecute
    "DELETE FROM merch_cart_item item USING merch_cart cart WHERE item.cart_id=cart.id AND cart.id=?::uuid AND cart.lookup_token_hash=? AND item.variant_id=?::uuid AND cart.status='active'"
    [PersistText (uuidText cartId),PersistText (hashText token),PersistText (uuidText variantId)]
  loadCart cartId token Nothing

type CheckoutLineRow =
  ( Single Text, Single Text, Single Text, Single Text, Single Text
  , Single Int64, Single Int64, Single Int64, Single Int64, Single (Maybe Int)
  )

checkoutCart :: UUID -> Maybe Text -> Maybe Text -> MerchCheckoutRequest -> AppM Value
checkoutCart cartId rawToken rawIdempotency request@MerchCheckoutRequest{..} = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  requireFeature "merch.checkout"
  requireConfiguredPaymentMethod
  token <- requireLookupToken "X-Cart-Lookup-Token" rawToken
  idempotencyKey <- requireIdempotencyKey rawIdempotency
  recipient <- validateRecipient mcoRecipient
  when (fromMaybe False mcoCreateAccount) $
    throwError (badRequest "Account creation is offered after checkout and requires explicit password or federated identity consent")
  when (maybe False (`notElem` ["es","en"]) mcoLocale) $
    throwError (badRequest "locale must be es or en")
  now <- liftIO getCurrentTime
  -- The payment session takes the checkout environment (sandbox or
  -- production), like every other checkout. The app environment used for
  -- feature flags can also be "staging", which a payment session cannot hold.
  rawCheckoutEnvironment <- liftIO (lookupEnv "COMMERCE_CHECKOUT_ENV")
  environment <- case Checkout.resolveCheckoutEnvironment rawCheckoutEnvironment of
    Right resolved -> pure (Checkout.checkoutEnvironmentText resolved)
    Left _ -> throwError err503 { errBody = "Checkout is not configured in this environment" }
  orderId <- liftIO nextRandom
  checkoutId <- liftIO nextRandom
  let expiresAt = addUTCTime (20 * 60) now
      requestHash = hashText (uuidText cartId <> ":" <> idempotencyKey <> ":" <> jsonText request)
  result <- runCheckoutDB $ do
    cartRows <- (rawSql
      "SELECT cart.store_id::text,cart.currency,cart.status FROM merch_cart cart WHERE cart.id=?::uuid AND cart.lookup_token_hash=? AND cart.expires_at>now() FOR UPDATE"
      [PersistText (uuidText cartId),PersistText (hashText token)]
      :: SqlPersistT IO [(Single Text,Single Text,Single Text)])
    case cartRows of
      [(Single storeId,Single currency,Single cartStatus)]
        | cartStatus `elem` ["active","checkout_started","converted"] -> do
        existing <- (rawSql
          "SELECT id::text,create_request_sha256 FROM merch_order WHERE store_id=?::uuid AND create_idempotency_key=?"
          [PersistText storeId,PersistText idempotencyKey]
          :: SqlPersistT IO [(Single Text,Single Text)])
        case existing of
          [(Single existingId,Single existingHash)]
            | existingHash == requestHash -> pure (Right existingId)
            | otherwise -> pure (Left "Idempotency-Key conflicts with another checkout request")
          []
            | cartStatus == "converted" -> pure (Left "Cart is missing, expired, or no longer editable")
            | otherwise -> createCheckoutRows now expiresAt environment cartId token mcoShippingZoneId orderId checkoutId storeId currency recipient requestHash idempotencyKey mcoDiscountCode
          _ -> pure (Left "Checkout idempotency state is ambiguous")
      _ -> pure (Left "Cart is missing, expired, or no longer editable")
  orderIdText <- either (throwError . conflict) pure result
  loadedId <- maybe (throwError (conflict "Stored checkout order id is invalid")) pure (UUID.fromText orderIdText)
  loadOrder loadedId token (Just token)

validateRecipient :: MerchRecipientRequest -> AppM MerchRecipientRequest
validateRecipient recipient@MerchRecipientRequest{..} = do
  _ <- requiredSafeText "recipient.name" 200 mrrName
  email <- requiredSafeText "recipient.email" 320 mrrEmail
  unless ("@" `T.isInfixOf` email && "." `T.isInfixOf` T.dropWhile (/='@') email) $
    throwError (badRequest "recipient.email is invalid")
  country <- requiredSafeText "recipient.countryCode" 2 mrrCountryCode
  when (T.toUpper country /= "EC") $ throwError (badRequest "The merch pilot currently supports delivery in Ecuador only")
  _ <- requiredSafeText "recipient.city" 120 mrrCity
  _ <- requiredSafeText "recipient.addressLine1" 300 mrrAddressLine1
  forM_ [mrrPhone,mrrSubdivision,mrrAddressLine2,mrrPostalCode,mrrDeliveryNote] $ \value ->
    forM_ value $ \txt -> when (T.length txt > 500 || T.any isControl txt) $
      throwError (badRequest "Recipient optional fields contain unsupported content")
  let subdivision = mrrSubdivision >>= \value ->
        let normalized = T.strip value
        in if T.null normalized then Nothing else Just normalized
  pure recipient
    { mrrEmail = T.toLower email
    , mrrCountryCode = "EC"
    , mrrSubdivision = subdivision
    }

createCheckoutRows
  :: UTCTime -> UTCTime -> Text -> UUID -> Text -> UUID -> UUID -> UUID -> Text -> Text -> MerchRecipientRequest
  -> Text -> Text -> Maybe Text -> SqlPersistT IO (Either Text Text)
createCheckoutRows now expiresAt environment cartId token shippingZoneId orderId checkoutId storeId currency recipient requestHash idempotencyKey rawDiscountCode = do
  -- Serialise buyer-limit evaluation for this seller/email pair. This prevents
  -- concurrent checkout intents from each observing the same remaining limit.
  _ <- (rawSql "SELECT 1 FROM pg_advisory_xact_lock(hashtextextended(?,0))"
    [PersistText (storeId <> ":" <> T.toLower (mrrEmail recipient))]
    :: SqlPersistT IO [Single Int])
  linesFound <- (rawSql
    "SELECT variant.id::text,product.id::text,product.name,variant.name,variant.sku,variant.price_minor,item.quantity::bigint,variant.version,product.version,product.buyer_limit\
    \ FROM merch_cart_item item JOIN merch_product_variant variant ON variant.id=item.variant_id\
    \ JOIN merch_product product ON product.id=variant.product_id\
    \ JOIN merch_store store ON store.id=product.store_id\
    \ WHERE item.cart_id=?::uuid AND product.store_id=?::uuid AND product.status='published' AND variant.active\
    \ AND store.application_status='approved' AND store.operational_status='active'\
    \ ORDER BY variant.id FOR UPDATE OF variant"
    [PersistText (uuidText cartId),PersistText storeId] :: SqlPersistT IO [CheckoutLineRow])
  -- The cart is locked by checkoutCart; bind lines to its unique active cart by
  -- the caller's idempotency transaction. A second seller can never enter due
  -- to merch_cart_item_store_trigger and the repeated store predicate.
  if null linesFound then pure (Left "Cart has no purchasable items") else do
    buyerLimitExceeded <- (rawSql
      "SELECT EXISTS(\
      \ SELECT 1 FROM merch_cart_item item\
      \ JOIN merch_product_variant variant ON variant.id=item.variant_id\
      \ JOIN merch_product product ON product.id=variant.product_id\
      \ WHERE item.cart_id=?::uuid AND product.buyer_limit IS NOT NULL AND (\
      \   item.quantity + coalesce((SELECT sum(line.quantity) FROM merch_order_line line\
      \     JOIN merch_order prior_order ON prior_order.id=line.order_id\
      \     WHERE line.product_id=product.id AND lower(prior_order.customer_email)=lower(?)\
      \       AND prior_order.commercial_status<>'cancelled'\
      \       AND prior_order.payment_status NOT IN ('failed','cancelled')),0)\
      \ ) > product.buyer_limit)"
      [PersistText (uuidText cartId), PersistText (mrrEmail recipient)]
      :: SqlPersistT IO [Single Bool])
    when (buyerLimitExceeded == [Single True]) $
      liftIO (ioError (userError "A per-buyer product limit would be exceeded"))
    (subtotal, lineSubtotals) <- either (liftIO . ioError . userError . T.unpack) pure $
      checkedMerchSubtotals [(quantity, price) | (_,_,_,_,_,Single price,Single quantity,_,_,_) <- linesFound]
    zoneRows <- (rawSql
      "SELECT zone.delivery_method,CASE WHEN zone.free_shipping_min_minor IS NOT NULL AND ? >= zone.free_shipping_min_minor THEN 0 ELSE zone.rate_minor END,zone.id::text\
      \ FROM merch_shipping_zone zone WHERE zone.id=?::uuid AND zone.store_id=?::uuid AND zone.active\
      \ AND upper(zone.country_code)=upper(?)\
      \ AND (cardinality(zone.subdivision_codes)=0 OR (?::text IS NOT NULL AND EXISTS (\
      \   SELECT 1 FROM unnest(zone.subdivision_codes) configured(code)\
      \   WHERE upper(btrim(configured.code))=upper(btrim(?::text)))))"
      [ PersistInt64 subtotal, PersistText (uuidText shippingZoneId), PersistText storeId
      , PersistText (mrrCountryCode recipient), optionalText (mrrSubdivision recipient)
      , optionalText (mrrSubdivision recipient)
      ]
      :: SqlPersistT IO [(Single Text,Single Int64,Single Text)])
    policyRows <- (rawSql
      "SELECT id::text,version,shipping_policy,return_policy,preorder_policy FROM merch_store_policy WHERE store_id=?::uuid AND status='active'"
      [PersistText storeId]
      :: SqlPersistT IO [(Single Text,Single Int64,Single Text,Single Text,Single (Maybe Text))])
    commissionRows <- (rawSql "SELECT merch_calculate_commission_bps(?::uuid,?)"
      [PersistText storeId,PersistUTCTime now] :: SqlPersistT IO [Single Int])
    -- The code row is locked first so that concurrent checkouts count its uses
    -- one after another and a usage cap cannot be exceeded.
    discountOutcome <- case rawDiscountCode >>= nonBlank of
      Nothing -> pure (Right Nothing)
      Just rawCode -> fmap Just <$> resolveDiscountCode True now storeId rawCode subtotal
    case (discountOutcome,zoneRows,policyRows,commissionRows) of
      (Left message,_,_,_) -> pure (Left message)
      (Right appliedDiscount,[(Single shippingMethod,Single shipping,Single zoneId)],[(Single policyId,Single policyVersion,Single shippingPolicy,Single returnPolicy,Single preorderPolicy)],[Single commissionBps]) -> do
        let discount = maybe 0 appliedDiscountMinor appliedDiscount
        case (,) <$> (discountLeavesAmountToPay subtotal discount shipping *> calculateMerchMoney subtotal discount 0 shipping 0 commissionBps) <*> allocateMerchDiscount discount lineSubtotals of
          Left message -> pure (Left message)
          Right (money, lineDiscounts) -> do
            let orderIdText = uuidText orderId
                checkoutIdText = uuidText checkoutId
                orderNumber = "TDF-MERCH-" <> T.toUpper (T.take 12 (T.filter (/='-') orderIdText))
                recipientSnapshot = toJSON recipient
                shippingSnapshot = object ["zoneId" .= zoneId,"deliveryMethod" .= shippingMethod,"rateMinor" .= shipping]
                policySnapshot = object ["id" .= policyId,"version" .= policyVersion,"shipping" .= shippingPolicy,"returns" .= returnPolicy,"preorder" .= preorderPolicy]
                commissionSnapshot = object ["basis" .= ("product_subtotal_after_discount" :: Text),"commissionBps" .= commissionBps]
            rawExecute
              "INSERT INTO merch_order(id,order_number,store_id,cart_id,customer_email,customer_name,customer_phone,lookup_token_hash,currency,product_subtotal_minor,discount_minor,tax_minor,shipping_minor,processor_fee_minor,tdf_commission_bps,tdf_commission_minor,seller_net_minor,total_minor,shipping_method,shipping_zone_snapshot,recipient_snapshot,policy_snapshot,commission_snapshot,create_idempotency_key,create_request_sha256)\
              \ VALUES(?::uuid,?,?::uuid,?::uuid,?,?,?,?,?, ?,?,0,?,0,?,?,?,?,?,?::jsonb,?::jsonb,?::jsonb,?::jsonb,?,?)"
              [ PersistText orderIdText,PersistText orderNumber,PersistText storeId,PersistText (uuidText cartId)
              , PersistText (mrrEmail recipient),PersistText (mrrName recipient),optionalText (mrrPhone recipient)
              , PersistText (hashText token),PersistText currency,PersistInt64 (merchProductSubtotalMinor money)
              , PersistInt64 (merchDiscountMinor money)
              , PersistInt64 (merchShippingMinor money),PersistInt64 (fromIntegral (merchCommissionBps money))
              , PersistInt64 (merchCommissionMinor money),PersistInt64 (merchSellerNetMinor money),PersistInt64 (merchTotalMinor money)
              , PersistText shippingMethod,PersistText (jsonText shippingSnapshot),PersistText (jsonText recipientSnapshot)
              , PersistText (jsonText policySnapshot),PersistText (jsonText commissionSnapshot)
              , PersistText idempotencyKey,PersistText requestHash
              ]
            forM_ appliedDiscount $ \applied -> rawExecute
              "INSERT INTO merch_discount_redemption(order_id,discount_code_id,store_id,code,discount_minor,terms_snapshot) VALUES(?::uuid,?::uuid,?::uuid,?,?,?::jsonb)"
              [ PersistText orderIdText, PersistText (appliedDiscountCodeId applied), PersistText storeId
              , PersistText (appliedDiscountCode applied), PersistInt64 (appliedDiscountMinor applied)
              , PersistText (jsonText (appliedDiscountTerms applied)) ]
            forM_ (zip4 [1 :: Int64 ..] linesFound lineSubtotals lineDiscounts) $ \(lineNumber,(Single variantId,Single productId,Single productName,Single variantName,Single sku,Single price,Single quantity,Single variantVersion,Single productVersion,_),lineSubtotal,lineDiscount) -> do
              let productSnapshot = object ["id" .= productId,"name" .= productName,"version" .= productVersion]
                  variantSnapshot = object ["id" .= variantId,"name" .= variantName,"sku" .= sku,"version" .= variantVersion]
              rawExecute
                "INSERT INTO merch_order_line(order_id,line_number,product_id,variant_id,quantity,unit_price_minor,subtotal_minor,discount_minor,total_minor,product_snapshot,variant_snapshot,policy_snapshot) VALUES(?::uuid,?,?::uuid,?::uuid,?,?,?,?,?,?::jsonb,?::jsonb || jsonb_build_object('optionValues',(SELECT variant.option_values FROM merch_product_variant variant WHERE variant.id=?::uuid)),?::jsonb)"
                [PersistText orderIdText,PersistInt64 lineNumber,PersistText productId,PersistText variantId,PersistInt64 quantity,PersistInt64 price,PersistInt64 lineSubtotal,PersistInt64 lineDiscount,PersistInt64 (lineSubtotal-lineDiscount),PersistText (jsonText productSnapshot),PersistText (jsonText variantSnapshot),PersistText variantId,PersistText (jsonText policySnapshot)]
            rawExecute
              "INSERT INTO commerce_checkout_session(id,domain_type,domain_order_id,status,environment,currency,subtotal_minor,discount_minor,fee_minor,total_minor,customer_email,lookup_token_hash,idempotency_key,expires_at) VALUES(?::uuid,'merch_order',?,'awaiting_payment',?,?,?,?,?,?,?,?,?,?)"
              [PersistText checkoutIdText,PersistText orderIdText,PersistText environment,PersistText currency,PersistInt64 (merchProductSubtotalMinor money),PersistInt64 (merchDiscountMinor money),PersistInt64 (merchShippingMinor money),PersistInt64 (merchTotalMinor money),PersistText (mrrEmail recipient),PersistText (hashText token),PersistText idempotencyKey,PersistUTCTime expiresAt]
            forM_ (zip4 [1 :: Int64 ..] linesFound lineSubtotals lineDiscounts) $ \(lineNumber,(Single variantId,_,Single productName,Single variantName,Single sku,Single price,Single quantity,Single variantVersion,_,_),lineSubtotal,lineDiscount) -> do
              rawExecute
                "INSERT INTO commerce_checkout_line_item(checkout_id,line_number,product_type,product_id,product_version,description,quantity,unit_amount_minor,subtotal_minor,discount_minor,total_minor,snapshot) VALUES(?::uuid,?,'merch_variant',?,?,?, ?,?,?,?,?,?::jsonb)"
                [PersistText checkoutIdText,PersistInt64 lineNumber,PersistText variantId,PersistText (T.pack (show variantVersion)),PersistText (productName<>" — "<>variantName),PersistInt64 quantity,PersistInt64 price,PersistInt64 lineSubtotal,PersistInt64 lineDiscount,PersistInt64 (lineSubtotal-lineDiscount),PersistText (jsonText (object ["sku" .= sku,"storeId" .= storeId]))]
            when (shipping > 0) $ rawExecute
              "INSERT INTO commerce_checkout_line_item(checkout_id,line_number,product_type,product_id,product_version,description,quantity,unit_amount_minor,subtotal_minor,total_minor,snapshot) VALUES(?::uuid,?,'merch_shipping',?,'1','Envío',1,?,?,?,?::jsonb)"
              [PersistText checkoutIdText,PersistInt64 (fromIntegral (length linesFound+1)),PersistText zoneId,PersistInt64 shipping,PersistInt64 shipping,PersistInt64 shipping,PersistText (jsonText shippingSnapshot)]
            rawExecute "UPDATE merch_order SET checkout_id=?::uuid WHERE id=?::uuid" [PersistText checkoutIdText,PersistText orderIdText]
            let reservations = [object ["variantId" .= variantId,"quantity" .= quantity] | (Single variantId,_,_,_,_,_,Single quantity,_,_,_) <- linesFound]
            _ <- (rawSql "SELECT id::text FROM merch_reserve_stock(?::uuid,?::uuid,?::jsonb,?)"
              [PersistText orderIdText,PersistText checkoutIdText,PersistText (jsonText reservations),PersistUTCTime expiresAt]
              :: SqlPersistT IO [Single Text])
            rawExecute "UPDATE merch_cart SET status='converted',updated_at=now() WHERE id IN (SELECT cart_id FROM merch_order WHERE id=?::uuid)" [PersistText orderIdText]
            rawExecute "INSERT INTO merch_fulfillment_event(order_id,event_type,metadata) VALUES(?::uuid,'order_created',?::jsonb)" [PersistText orderIdText,PersistText (jsonText (object ["paymentStatus" .= ("pending"::Text)]))]
            pure (Right orderIdText)
      _ -> pure (Left "An active shipping zone, store policy, and commission policy are required")

nonBlank :: Text -> Maybe Text
nonBlank raw = let trimmed = T.strip raw in if T.null trimmed then Nothing else Just trimmed

data AppliedDiscount = AppliedDiscount
  { appliedDiscountCodeId :: Text
  , appliedDiscountCode   :: Text
  , appliedDiscountMinor  :: Int64
  , appliedDiscountTerms  :: Value
  }

discountNotValid :: Text
discountNotValid = "This discount code is not valid for this purchase"

-- | MKT-MERCH-DISCOUNT-001. Decides whether a store's code applies to a product
-- subtotal right now. With @lock@ the code row is locked for the rest of the
-- transaction and its uses are counted afterwards, in a fresh statement, so
-- concurrent checkouts cannot both take the last use. Unknown, inactive,
-- not-yet-valid, expired and exhausted codes share one message.
resolveDiscountCode :: Bool -> UTCTime -> Text -> Text -> Int64 -> SqlPersistT IO (Either Text AppliedDiscount)
resolveDiscountCode lock now storeId rawCode subtotal =
  case normalizeDiscountCode rawCode of
    Left _ -> pure (Left discountNotValid)
    Right code -> do
      rows <- (rawSql
        ("SELECT id::text,discount_kind,percent_bps,amount_minor,max_redemptions,min_subtotal_minor,\
         \ (active AND (starts_at IS NULL OR starts_at<=?) AND (ends_at IS NULL OR ends_at>?))\
         \ FROM merch_discount_code WHERE store_id=?::uuid AND code=?" <> (if lock then " FOR UPDATE" else ""))
        [PersistUTCTime now, PersistUTCTime now, PersistText storeId, PersistText code]
        :: SqlPersistT IO [(Single Text, Single Text, Single (Maybe Int), Single (Maybe Int64), Single (Maybe Int), Single Int64, Single Bool)])
      case rows of
        [(Single codeId, Single kind, Single percentBps, Single amountMinor, Single maxRedemptions, Single minSubtotal, Single True)] -> do
          uses <- (rawSql "SELECT merch_discount_code_uses(?::uuid)" [PersistText codeId] :: SqlPersistT IO [Single Int64])
          let terms = case (kind, percentBps, amountMinor) of
                ("percent", Just bps, _) -> Just (MerchPercentDiscount bps)
                ("fixed", _, Just amount) -> Just (MerchFixedDiscount amount)
                _ -> Nothing
              exhausted = case (maxRedemptions, uses) of
                (Just cap, [Single used]) -> used >= fromIntegral cap
                (Nothing, [Single _]) -> False
                _ -> True
          pure $ case terms >>= (`discountForTerms` subtotal) of
            _ | exhausted -> Left discountNotValid
            _ | subtotal < minSubtotal ->
                  Left ("This discount code needs a minimum purchase of USD " <> minorText minSubtotal)
            Just discount | discount > 0 -> Right AppliedDiscount
              { appliedDiscountCodeId = codeId
              , appliedDiscountCode = code
              , appliedDiscountMinor = discount
              , appliedDiscountTerms = object
                  [ "kind" .= kind, "percentBps" .= percentBps, "amountMinor" .= amountMinor
                  , "minSubtotalMinor" .= minSubtotal, "maxRedemptions" .= maxRedemptions ]
              }
            _ -> Left discountNotValid
        _ -> pure (Left discountNotValid)
  where
    minorText amount =
      let (units, cents) = amount `divMod` 100
      in T.pack (show units) <> "." <> T.justifyRight 2 '0' (T.pack (show cents))

-- | Shows a buyer what a code would take off the cart, without reserving a use.
-- The order is created with the same rule; this answer is not a promise if the
-- cart or the code changes before checkout.
previewCartDiscount :: UUID -> Maybe Text -> MerchDiscountPreviewRequest -> AppM Value
previewCartDiscount cartId rawToken MerchDiscountPreviewRequest{..} = do
  requireFeature "merch.storefronts"
  requireFeature "merch.public_catalog"
  token <- requireLookupToken "X-Cart-Lookup-Token" rawToken
  now <- liftIO getCurrentTime
  outcome <- runDB $ do
    carts <- (rawSql
      "SELECT cart.store_id::text,coalesce((SELECT sum(item.quantity::bigint*variant.price_minor)::bigint FROM merch_cart_item item JOIN merch_product_variant variant ON variant.id=item.variant_id WHERE item.cart_id=cart.id),0)\
      \ FROM merch_cart cart WHERE cart.id=?::uuid AND cart.lookup_token_hash=? AND cart.status='active' AND cart.expires_at>now()"
      [PersistText (uuidText cartId), PersistText (hashText token)]
      :: SqlPersistT IO [(Single Text, Single Int64)])
    case carts of
      [(Single storeId, Single subtotal)] -> Just . (,) subtotal <$> resolveDiscountCode False now storeId mdpCode subtotal
      _ -> pure Nothing
  case outcome of
    Nothing -> throwError err404
    Just (_, Left message) -> throwError (conflict message)
    Just (subtotal, Right applied) -> pure $ object
      [ "code" .= appliedDiscountCode applied
      , "productSubtotalMinor" .= subtotal
      , "discountMinor" .= appliedDiscountMinor applied
      , "discountedSubtotalMinor" .= (subtotal - appliedDiscountMinor applied)
      ]

-- Buyer capability responses intentionally omit recipient_snapshot and direct
-- contact fields. Sellers load those operational details through separately
-- authorized store-scoped endpoints.
loadOrder :: UUID -> Text -> Maybe Text -> AppM Value
loadOrder orderId token exposedToken = do
  instructions <- liftIO (PaymentAvailability.bankTransferInstructions PaymentAvailability.FlowMerchandise)
  jsonOne err404
    "SELECT jsonb_build_object(\
    \ 'id',order_record.id,'orderNumber',order_record.order_number,'storeId',order_record.store_id,\
    \ 'storeName',store.display_name,'storeSlug',store.slug,'currency',order_record.currency,\
    \ 'productSubtotalMinor',order_record.product_subtotal_minor,'discountMinor',order_record.discount_minor,\
    \ 'taxMinor',order_record.tax_minor,'shippingMinor',order_record.shipping_minor,'totalMinor',order_record.total_minor,\
    \ 'commercialStatus',order_record.commercial_status,'paymentStatus',order_record.payment_status,\
    \ 'fulfillmentStatus',order_record.fulfillment_status,'refundStatus',order_record.refund_status,\
    \ 'disputeStatus',order_record.dispute_status,'shippingMethod',order_record.shipping_method,\
    \ 'policies',order_record.policy_snapshot,\
    \ 'discountCode',(SELECT redemption.code FROM merch_discount_redemption redemption WHERE redemption.order_id=order_record.id),\
    \ 'payment',(SELECT jsonb_build_object('checkoutId',checkout.id,'checkoutStatus',checkout.status,'expiresAt',checkout.expires_at,\
    \   'inProgress',merch_checkout_payment_in_flight(checkout.id),\
    \   'payable',checkout.status='awaiting_payment' AND checkout.expires_at>now() AND order_record.commercial_status='created' AND order_record.payment_status='pending'\
    \     AND NOT EXISTS(SELECT 1 FROM merch_order_bank_transfer chosen WHERE chosen.order_id=order_record.id),\
    \   'rail',(SELECT CASE WHEN attempt.provider IN ('paypal','datafast') THEN attempt.provider ELSE 'hosted' END\
    \     FROM commerce_payment_attempt attempt WHERE attempt.checkout_id=checkout.id AND attempt.provider<>'bank_transfer'\
    \     AND checkout.status IN ('awaiting_payment','processing')\
    \     AND (attempt.status IN ('requires_customer_action','processing','requires_review')\
    \       OR (attempt.status='created' AND attempt.provider NOT IN ('paypal','datafast')))\
    \     ORDER BY attempt.created_at,attempt.id LIMIT 1),\
    \   'datafastEligible',checkout.subtotal_minor=checkout.total_minor AND checkout.discount_minor=0\
    \     AND checkout.tax_minor=0 AND checkout.fee_minor=0\
    \     AND NOT EXISTS(SELECT 1 FROM commerce_checkout_line_item item WHERE item.checkout_id=checkout.id\
    \       AND NOT (item.subtotal_minor::numeric=item.quantity::numeric*item.unit_amount_minor::numeric\
    \         AND item.total_minor=item.subtotal_minor AND item.discount_minor=0 AND item.tax_minor=0 AND item.fee_minor=0)))\
    \   FROM commerce_checkout_session checkout WHERE checkout.id=order_record.checkout_id),\
    \ 'bankTransfer',(SELECT jsonb_build_object('instructions',?::text,'paymentReference',order_record.order_number,\
    \   'amountMinor',order_record.total_minor,'currency',order_record.currency,'evidenceStatus',evidence.status,\
    \   'customerReference',evidence.customer_reference,'holdExpiresAt',transfer.hold_expires_at,\
    \   'reviewNotes',CASE WHEN evidence.status='rejected' THEN evidence.review_notes END)\
    \   FROM merch_order_bank_transfer transfer\
    \   JOIN commerce_payment_attempt attempt ON attempt.checkout_id=transfer.checkout_id AND attempt.provider='bank_transfer' AND attempt.operation='manual_verify'\
    \   JOIN commerce_manual_payment_evidence evidence ON evidence.payment_attempt_id=attempt.id AND evidence.checkout_id=transfer.checkout_id\
    \   WHERE transfer.order_id=order_record.id),\
    \ 'lookupToken',?::text,'createdAt',order_record.created_at,'updatedAt',order_record.updated_at,\
    \ 'lines',(SELECT jsonb_agg(jsonb_build_object('id',line.id,'quantity',line.quantity,'unitPriceMinor',line.unit_price_minor,'subtotalMinor',line.subtotal_minor,'discountMinor',line.discount_minor,'totalMinor',line.total_minor,'product',line.product_snapshot,'variant',line.variant_snapshot) ORDER BY line.line_number) FROM merch_order_line line WHERE line.order_id=order_record.id),\
    \ 'shipment',(SELECT jsonb_build_object('carrier',shipment.carrier,'trackingNumber',shipment.tracking_number,'trackingUrl',shipment.tracking_url,'status',shipment.status,'shippedAt',shipment.shipped_at,'deliveredAt',shipment.delivered_at) FROM merch_shipment shipment WHERE shipment.order_id=order_record.id ORDER BY shipment.created_at DESC LIMIT 1),\
    \ 'timeline',(SELECT coalesce(jsonb_agg(jsonb_build_object('eventType',event.event_type,'fromStatus',event.from_status,'toStatus',event.to_status,'publicNote',event.public_note,'createdAt',event.created_at) ORDER BY event.created_at,event.id),'[]'::jsonb) FROM merch_fulfillment_event event WHERE event.order_id=order_record.id),\
    \ 'issues',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',issue.id,'issueType',issue.issue_type,'status',issue.status,'message',issue.public_message,'resolution',issue.resolution,'createdAt',issue.created_at,'updatedAt',issue.updated_at) ORDER BY issue.created_at,issue.id),'[]'::jsonb) FROM merch_order_issue issue WHERE issue.order_id=order_record.id)\
    \) FROM merch_order order_record JOIN merch_store store ON store.id=order_record.store_id\
    \ WHERE order_record.id=?::uuid AND order_record.lookup_token_hash=?"
    [PersistText instructions,optionalText exposedToken,PersistText (uuidText orderId),PersistText (hashText token)]

getPublicOrder :: UUID -> Maybe Text -> AppM Value
getPublicOrder orderId rawToken = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  loadOrder orderId token Nothing

createPublicIssue :: UUID -> Maybe Text -> Maybe Text -> MerchIssueRequest -> AppM Value
createPublicIssue orderId rawToken rawIdempotency MerchIssueRequest{..} = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  idempotency <- requireIdempotencyKey rawIdempotency
  message <- requiredSafeText "message" 5000 mirMessage
  let allowed = ["general","address","stock","shipping","damaged","missing","cancellation","return","refund","dispute"]
      issueType = T.toLower (T.strip mirIssueType)
      fingerprint = hashText (issueType <> ":" <> message)
  unless (issueType `elem` allowed) $ throwError (badRequest "Unsupported issueType")
  issueId <- liftIO nextRandom
  created <- runDB (rawSql
    "INSERT INTO merch_order_issue(id,order_id,opened_by_type,issue_type,public_message,idempotency_key,request_sha256)\
    \ SELECT ?::uuid,order_record.id,'buyer',?,?,?,? FROM merch_order order_record WHERE order_record.id=?::uuid AND order_record.lookup_token_hash=?\
    \ ON CONFLICT(order_id,idempotency_key) DO UPDATE SET idempotency_key=EXCLUDED.idempotency_key\
    \ WHERE merch_order_issue.request_sha256=EXCLUDED.request_sha256\
    \ RETURNING jsonb_build_object('id',id,'orderId',order_id,'issueType',issue_type,'status',status,'message',public_message,'createdAt',created_at)"
    [PersistText (uuidText issueId),PersistText issueType,PersistText message,PersistText idempotency,PersistText fingerprint,PersistText (uuidText orderId),PersistText (hashText token)]
    :: SqlPersistT IO [Single CMS.AesonValue])
  case created of
    [Single value] -> pure (CMS.unAesonValue value)
    _ -> do
      authorized <- runDB (rawSql "SELECT TRUE FROM merch_order WHERE id=?::uuid AND lookup_token_hash=?"
        [PersistText (uuidText orderId), PersistText (hashText token)] :: SqlPersistT IO [Single Bool])
      if null authorized then throwError err404 else throwError (conflict "Idempotency-Key conflicts with another issue request")

cancelPublicOrder :: UUID -> Maybe Text -> Maybe Text -> MerchCancellationRequest -> AppM Value
cancelPublicOrder orderId rawToken rawIdempotency MerchCancellationRequest{..} = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  idempotency <- requireIdempotencyKey rawIdempotency
  reason <- requiredSafeText "reason" 2000 mcrReason
  when (T.length reason < 10) $ throwError (badRequest "reason must contain at least 10 characters")
  let fingerprint = hashText ("cancellation:" <> reason)
  outcome <- (runDB $ do
    orderRows <- (rawSql
      "SELECT checkout.id::text,order_record.commercial_status,order_record.payment_status,order_record.fulfillment_status,checkout.status FROM merch_order order_record JOIN commerce_checkout_session checkout ON checkout.id=order_record.checkout_id WHERE order_record.id=?::uuid AND order_record.lookup_token_hash=? FOR UPDATE OF order_record,checkout"
      [PersistText (uuidText orderId),PersistText (hashText token)]
      :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Text,Single Text)])
    case orderRows of
      [] -> pure (Left "not_found")
      [(Single checkoutId,Single commercial,Single payment,Single fulfillment,Single checkoutStatus)] -> do
        existing <- (rawSql
          "SELECT request_sha256 FROM merch_order_issue WHERE order_id=?::uuid AND idempotency_key=?"
          [PersistText (uuidText orderId),PersistText idempotency]
          :: SqlPersistT IO [Single Text])
        case existing of
          [Single existingFingerprint]
            | existingFingerprint == fingerprint && commercial == "cancelled" -> pure (Right ())
            | otherwise -> pure (Left "idempotency_conflict")
          []
            | not (isUnpaidOrderCancellable commercial payment fulfillment checkoutStatus) ->
                pure (Left "not_cancellable")
            | otherwise -> do
              -- A payment that has started and has no final answer could still
              -- succeed; cancelling under it would release stock that was paid for.
              inFlight <- (rawSql "SELECT merch_checkout_payment_in_flight(?::uuid)" [PersistText checkoutId]
                :: SqlPersistT IO [Single Bool])
              if inFlight /= [Single False] then pure (Left "payment_in_progress") else do
                issueId <- liftIO nextRandom
                rawExecute
                  "INSERT INTO merch_order_issue(id,order_id,opened_by_type,issue_type,status,public_message,resolution,idempotency_key,request_sha256,closed_at) VALUES(?::uuid,?::uuid,'buyer','cancellation','resolved',?,'Cancelled by the buyer before payment processing began',?,?,now())"
                  [PersistText (uuidText issueId),PersistText (uuidText orderId),PersistText reason,PersistText idempotency,PersistText fingerprint]
                rawExecute
                  "UPDATE commerce_checkout_session SET status='cancelled',updated_at=now() WHERE id=?::uuid AND status IN ('holding','awaiting_payment')"
                  [PersistText checkoutId]
                rawExecute
                  "UPDATE merch_order SET commercial_status='cancelled',fulfillment_status='cancelled',cancelled_at=now(),updated_at=now() WHERE id=?::uuid"
                  [PersistText (uuidText orderId)]
                rawExecute
                  "INSERT INTO merch_fulfillment_event(order_id,event_type,from_status,to_status,public_note) VALUES(?::uuid,'cancellation_requested',?,'cancelled',?), (?::uuid,'cancelled',?,'cancelled','Cancelled before payment processing began')"
                  [ PersistText (uuidText orderId),PersistText fulfillment,PersistText reason
                  , PersistText (uuidText orderId),PersistText fulfillment
                  ]
                rawExecute
                  "INSERT INTO merch_audit_event(store_id,actor_type,action,entity_type,entity_id,correlation_id,after_state) SELECT store_id,'buyer','order.cancelled_before_payment','order',id::text,?::text,jsonb_build_object('commercialStatus','cancelled','paymentStatus','cancelled','fulfillmentStatus','cancelled') FROM merch_order WHERE id=?::uuid"
                  [PersistText idempotency,PersistText (uuidText orderId)]
                pure (Right ())
          _ -> pure (Left "idempotency_conflict")
      _ -> pure (Left "invalid_state")) :: AppM (Either Text ())
  case outcome of
    Left "not_found" -> throwError err404
    Left "idempotency_conflict" -> throwError (conflict "Idempotency-Key conflicts with another cancellation request")
    Left "payment_in_progress" -> throwError (conflict "A payment for this order is in progress. Wait for its result before cancelling")
    Left "not_cancellable" -> throwError (conflict "Only an unpaid order can be cancelled before payment processing or fulfillment begins; request help for every other case")
    Left _ -> throwError err500 { errBody = "Order cancellation invariant violated" }
    Right () -> loadOrder orderId token Nothing

-- MKT-MERCH-TRANSFER-001. The journey lives in "TDF.Server.MerchBankTransfer";
-- here the caller is checked and the order is read back.
selectOrderBankTransfer :: UUID -> Maybe Text -> AppM Value
selectOrderBankTransfer orderId rawToken = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  BankTransfer.selectTransfer orderId (hashText token)
  loadOrder orderId token Nothing

submitOrderBankTransferEvidence :: UUID -> Maybe Text -> MerchBankTransferEvidenceRequest -> AppM Value
submitOrderBankTransferEvidence orderId rawToken payload = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  BankTransfer.reportTransfer orderId (hashText token) payload
  loadOrder orderId token Nothing

-- MKT-MERCH-PAYPAL-001 and MKT-MERCH-DATAFAST-001. The journeys live in
-- "TDF.Server.MerchProviderPayments"; here the caller is checked and the order
-- is read back.
createOrderPaypalOrder :: UUID -> Maybe Text -> AppM PaypalCreateDTO
createOrderPaypalOrder orderId rawToken = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  ProviderPayments.createPaypalOrder orderId (hashText token)

captureOrderPaypalOrder :: UUID -> Maybe Text -> MerchPaypalCaptureRequest -> AppM Value
captureOrderPaypalOrder orderId rawToken payload = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  ProviderPayments.capturePaypalOrder orderId (hashText token) payload
  loadOrder orderId token Nothing

createOrderDatafastCheckout
  :: UUID -> Maybe Text -> DatafastCheckoutRequest -> DatafastClientRequest -> AppM DatafastCheckoutDTO
createOrderDatafastCheckout orderId rawToken payload clientRequest = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  ProviderPayments.createDatafastCheckout orderId (hashText token) payload clientRequest

confirmOrderDatafastPayment :: UUID -> Maybe Text -> Text -> AppM Value
confirmOrderDatafastPayment orderId rawToken resourcePath = do
  token <- requireLookupToken "X-Order-Lookup-Token" rawToken
  ProviderPayments.confirmDatafastPayment orderId (hashText token) resourcePath
  loadOrder orderId token Nothing

listAdminBankTransfers :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminBankTransfers user rawStatus = requireAdmin user >> BankTransfer.listTransfers rawStatus

reviewAdminBankTransfer :: AuthedUser -> UUID -> MerchBankTransferReviewRequest -> AppM Value
reviewAdminBankTransfer user orderId payload = do
  requireAdmin user
  BankTransfer.reviewTransfer user
    (\storeId action entityId -> appendMerchAudit user "staff" storeId action "order" entityId) orderId payload

merchProtectedServer :: AuthedUser -> ServerT MerchProtectedAPI AppM
merchProtectedServer user =
       addFavorite user
  :<|> removeFavorite user
  :<|> listSellerStores user
  :<|> submitStoreApplication user
  :<|> updateStore user
  :<|> listMembers user
  :<|> inviteMember user
  :<|> updateMember user
  :<|> createPolicy user
  :<|> createShippingZone user
  :<|> listManagedProducts user
  :<|> createProduct user
  :<|> updateProduct user
  :<|> updateProductStatus user
  :<|> uploadProductImage user
  :<|> updateVariantStock user
  :<|> listSellerOrders user
  :<|> listSellerIssues user
  :<|> updateSellerIssue user
  :<|> updateFulfillment user
  :<|> listAdminStores user
  :<|> reviewStore user
  :<|> listAdminProducts user
  :<|> reviewProduct user
  :<|> listAdminIssues user
  :<|> updateAdminIssue user
  :<|> listAdminRefunds user
  :<|> createAdminRefund user
  :<|> reviewAdminRefund user
  :<|> listAdminDisputes user
  :<|> createSettlement user
  :<|> updateSettlementStatus user
  :<|> listAdminSettlements user
  :<|> listSettlementEligibleOrders user
  :<|> recordSettlementPayment user
  :<|> getMerchantInvitationGrant user
  :<|> redeemMerchantInvitation user
  :<|> listMerchantInvitations user
  :<|> createMerchantInvitation user
  :<|> revokeMerchantInvitation user
  :<|> reorderProductImages user
  :<|> deleteProductImage user
  :<|> listDiscountCodes user
  :<|> createDiscountCode user
  :<|> setDiscountCodeActive user
  :<|> getSellerPayoutProfile user
  :<|> putSellerPayoutProfile user
  :<|> getAdminPayoutProfile user
  :<|> verifyPayoutProfile user
  :<|> listAdminBankTransfers user
  :<|> reviewAdminBankTransfer user
  :<|> merchRefundExecutionServer user

addFavorite :: AuthedUser -> UUID -> AppM NoContent
addFavorite user productId = do
  requireFeature "merch.public_catalog"
  runDB $ rawExecute
    "INSERT INTO merch_favorite(party_id,product_id) SELECT ?,product.id FROM merch_public_product product WHERE product.id=?::uuid ON CONFLICT DO NOTHING"
    [PersistInt64 (currentPartyId user),PersistText (uuidText productId)]
  pure NoContent

removeFavorite :: AuthedUser -> UUID -> AppM NoContent
removeFavorite user productId = do
  runDB $ rawExecute "DELETE FROM merch_favorite WHERE party_id=? AND product_id=?::uuid"
    [PersistInt64 (currentPartyId user),PersistText (uuidText productId)]
  pure NoContent

requireAdmin :: AuthedUser -> AppM ()
requireAdmin user = unless (hasStrictAdminAccess user) (throwError err403)

requireStorePermission :: AuthedUser -> UUID -> Text -> AppM ()
requireStorePermission user storeId permission = do
  allowed <- hasStorePermission user storeId permission
  unless allowed $ throwError err403

hasStorePermission :: AuthedUser -> UUID -> Text -> AppM Bool
hasStorePermission user storeId permission = do
  column <- case permission of
    "catalog" -> pure "can_catalog"
    "stock" -> pure "can_stock"
    "orders" -> pure "can_orders"
    "fulfillment" -> pure "can_fulfillment"
    "finance" -> pure "can_finance"
    "settings" -> pure "can_settings"
    _ -> throwError err500 { errBody = "Unknown merch permission" }
  rows <- runDB (rawSql
    ("SELECT TRUE FROM merch_store_member WHERE store_id=?::uuid AND party_id=? AND invitation_status='accepted' AND "<>column<>"=TRUE")
    [PersistText (uuidText storeId),PersistInt64 (currentPartyId user)] :: SqlPersistT IO [Single Bool])
  pure (rows == [Single True])

listSellerStores :: AuthedUser -> AppM [Value]
listSellerStores user = jsonRows
  "SELECT jsonb_build_object('id',store.id,'profileId',store.directory_profile_id,'slug',store.slug,'displayName',store.display_name,'description',store.description,'applicationStatus',store.application_status,'operationalStatus',store.operational_status,'reviewerNotes',store.reviewer_notes,'version',store.version,'permissions',jsonb_build_object('catalog',member.can_catalog,'stock',member.can_stock,'orders',member.can_orders,'fulfillment',member.can_fulfillment,'finance',member.can_finance,'settings',member.can_settings),'setup',jsonb_build_object('hasActivePolicy',EXISTS(SELECT 1 FROM merch_store_policy policy WHERE policy.store_id=store.id AND policy.status='active'),'activeShippingZones',(SELECT count(*) FROM merch_shipping_zone zone WHERE zone.store_id=store.id AND zone.active),'products',(SELECT count(*) FROM merch_product product WHERE product.store_id=store.id AND product.status<>'archived'),'productsWithImages',(SELECT count(*) FROM merch_product product WHERE product.store_id=store.id AND product.status<>'archived' AND EXISTS(SELECT 1 FROM merch_product_image image WHERE image.product_id=product.id AND image.deleted_at IS NULL)),'productsSubmitted',(SELECT count(*) FROM merch_product product WHERE product.store_id=store.id AND product.status IN ('pending_review','published','sold_out','paused')),'productsPublished',(SELECT count(*) FROM merch_product product WHERE product.store_id=store.id AND product.status IN ('published','sold_out')),'discountCodes',(SELECT count(*) FROM merch_discount_code code WHERE code.store_id=store.id),'payoutDetails',coalesce((SELECT payout.status FROM merch_store_payout_profile payout WHERE payout.store_id=store.id),'missing'))) FROM merch_store_member member JOIN merch_store store ON store.id=member.store_id WHERE member.party_id=? AND member.invitation_status='accepted' ORDER BY store.updated_at DESC"
  [PersistInt64 (currentPartyId user)]

submitStoreApplication :: AuthedUser -> Maybe Text -> MerchStoreApplicationRequest -> AppM Value
submitStoreApplication user rawIdempotency request@MerchStoreApplicationRequest{..} = do
  requireFeature "merch.seller_applications"
  idempotency <- requireIdempotencyKey rawIdempotency
  slug <- either (throwError . badRequest) pure (validateMerchSlug msaSlug)
  name <- requiredSafeText "displayName" 160 msaDisplayName
  note <- requiredSafeText "applicationNote" 2000 msaApplicationNote
  when (T.length note < 10) $ throwError (badRequest "applicationNote must contain at least 10 characters")
  forM_ msaDescription $ \description -> when (T.length description > 2000 || T.any isControl description) $
    throwError (badRequest "description must contain no more than 2000 safe characters")
  storeId <- liftIO nextRandom
  let fingerprint = hashText (jsonText request)
  existing <- findStoreApplication msaProfileId
  storeIdText <- case existing of
    [(Single existingId, Single existingKey, Single existingFingerprint)]
      | existingKey == idempotency && existingFingerprint == fingerprint -> pure existingId
      | otherwise -> throwError (conflict "This profile already has a different store application")
    [] -> do
      pool <- asks envPool
      inserted <- liftIO $ tryAny $ flip runSqlPool pool $ do
        rows <- (rawSql
          "INSERT INTO merch_store(id,directory_profile_id,seller_party_id,primary_owner_party_id,slug,display_name,description,application_note,application_idempotency_key,application_request_sha256) \
          \SELECT ?::uuid,profile.id,profile.subject_party_id,?,?,?,?,?,?,? \
          \FROM directory_profile profile \
          \JOIN directory_profile_manager manager ON manager.profile_id=profile.id AND manager.account_party_id=? AND manager.active AND manager.can_manage \
          \WHERE profile.id=?::uuid \
          \RETURNING id::text"
          [ PersistText (uuidText storeId), PersistInt64 (currentPartyId user), PersistText slug, PersistText name
          , optionalText msaDescription, PersistText note, PersistText idempotency, PersistText fingerprint
          , PersistInt64 (currentPartyId user), PersistText (uuidText msaProfileId)
          ] :: SqlPersistT IO [Single Text])
        forM_ rows $ \(Single createdId) -> openInvitedBrandStore user createdId
        pure rows
      case inserted of
        Right [Single value] -> pure value
        Right _ -> throwError (conflict "The selected profile is not eligible for a merch store")
        Left _ -> do
          raced <- findStoreApplication msaProfileId
          case raced of
            [(Single existingId, Single existingKey, Single existingFingerprint)]
              | existingKey == idempotency && existingFingerprint == fingerprint -> pure existingId
            _ -> throwError (conflict "The profile or store slug is already in use, or the profile is not eligible")
    _ -> throwError err500 { errBody = "Store application invariant violated" }
  loadManagedStore storeIdText

-- | MKT-BRAND-INVITE-001: a brand store requested by an account that holds a
-- redeemed, unrevoked merchant invitation opens approved and active in the
-- transaction that creates it, with the invitation's pilot commission. The
-- invitation is then bound to that store, so it opens exactly one. Stores of
-- other profile kinds, and accounts without an open grant, keep the staff
-- review queue. Products are reviewed by staff either way.
openInvitedBrandStore :: AuthedUser -> Text -> SqlPersistT IO ()
openInvitedBrandStore user storeId = do
  grants <- (rawSql
    "SELECT invitation.id::text,invitation.created_by_party_id,invitation.pilot_commission_bps,invitation.pilot_days \
    \FROM merch_merchant_invitation invitation \
    \JOIN merch_store store ON store.id=?::uuid AND store.primary_owner_party_id=invitation.redeemed_by_party_id \
    \JOIN directory_profile profile ON profile.id=store.directory_profile_id AND profile.profile_kind='brand' \
    \WHERE invitation.redeemed_by_party_id=? AND invitation.revoked_at IS NULL AND invitation.store_id IS NULL \
    \FOR UPDATE OF invitation"
    [PersistText storeId, PersistInt64 (currentPartyId user)]
    :: SqlPersistT IO [(Single Text, Single Int64, Single (Maybe Int), Single (Maybe Int))])
  forM_ (listToMaybe grants) $ \(Single invitationId, Single issuer, Single pilotBps, Single pilotDays) -> do
    rawExecute
      "UPDATE merch_store SET application_status='approved',operational_status='active',reviewer_notes=?,reviewed_by=?,reviewed_at=now(),activated_at=now(),updated_at=now(),version=version+1 WHERE id=?::uuid AND application_status='requested'"
      [ PersistText ("Opened by merchant invitation " <> invitationId), PersistInt64 issuer, PersistText storeId ]
    case (pilotBps, pilotDays) of
      (Just bps, Just days) -> rawExecute
        "INSERT INTO merch_commission_policy(store_id,commission_bps,reason,effective_from,effective_until,approved_by) VALUES(?::uuid,?,?,now(),now()+make_interval(days => ?),?)"
        [ PersistText storeId, PersistInt64 (fromIntegral bps)
        , PersistText ("Pilot commission from merchant invitation " <> invitationId)
        , PersistInt64 (fromIntegral days), PersistInt64 issuer ]
      _ -> pure ()
    rawExecute
      "UPDATE merch_merchant_invitation SET store_id=?::uuid,store_opened_at=now() WHERE id=?::uuid"
      [PersistText storeId, PersistText invitationId]
    rawExecute
      "INSERT INTO merch_audit_event(store_id,actor_party_id,actor_type,action,entity_type,entity_id,correlation_id,after_state) VALUES(?::uuid,?,'system','store.opened_by_invitation','store',?,gen_random_uuid()::text,?::jsonb)"
      [ PersistText storeId, PersistInt64 (currentPartyId user), PersistText storeId
      , PersistText (jsonText (object
          [ "invitationId" .= invitationId, "issuedBy" .= issuer
          , "pilotCommissionBps" .= pilotBps, "pilotDays" .= pilotDays ])) ]

merchantInvitationSql :: Text
merchantInvitationSql =
  "SELECT jsonb_build_object('id',invitation.id,'inviteeLabel',invitation.invitee_label,\
  \'pilotCommissionBps',invitation.pilot_commission_bps,'pilotDays',invitation.pilot_days,\
  \'createdAt',invitation.created_at,'expiresAt',invitation.expires_at,\
  \'redeemedAt',invitation.redeemed_at,'revokedAt',invitation.revoked_at,\
  \'storeId',invitation.store_id,'storeOpenedAt',invitation.store_opened_at,\
  \'status',CASE WHEN invitation.revoked_at IS NOT NULL THEN 'revoked' \
  \  WHEN invitation.store_id IS NOT NULL THEN 'store_opened' \
  \  WHEN invitation.redeemed_at IS NOT NULL THEN 'redeemed' \
  \  WHEN invitation.expires_at<=now() THEN 'expired' ELSE 'pending' END) \
  \FROM merch_merchant_invitation invitation"

-- | What the signed-in account may do with its invitation, without exposing
-- who issued it or to whom other links were sent.
getMerchantInvitationGrant :: AuthedUser -> AppM Value
getMerchantInvitationGrant user = do
  rows <- jsonRows
    (merchantInvitationSql <> " WHERE invitation.redeemed_by_party_id=? AND invitation.revoked_at IS NULL ORDER BY invitation.redeemed_at DESC LIMIT 1")
    [PersistInt64 (currentPartyId user)]
  pure (fromMaybe (object ["status" .= ("none" :: Text)]) (listToMaybe rows))

redeemMerchantInvitation :: AuthedUser -> MerchMerchantInvitationRedeemRequest -> AppM Value
redeemMerchantInvitation user MerchMerchantInvitationRedeemRequest{..} = do
  requireFeature "merch.seller_applications"
  let token = T.strip mmrToken
  -- Tokens are 64 hex characters; anything else cannot match a stored digest.
  unless (T.length token == 64 && T.all (`elem` ("0123456789abcdef" :: String)) token) $
    throwError invitationUnusable
  pool <- asks envPool
  outcome <- liftIO $ tryAny $ flip runSqlPool pool $ do
    redeemed <- (rawSql
      "UPDATE merch_merchant_invitation SET redeemed_by_party_id=?,redeemed_at=now() WHERE token_sha256=? AND redeemed_at IS NULL AND revoked_at IS NULL AND expires_at>now() RETURNING id::text"
      [PersistInt64 (currentPartyId user), PersistText (hashText token)]
      :: SqlPersistT IO [Single Text])
    case redeemed of
      [_] -> pure True
      _ -> do
        -- Replaying one's own link is a no-op, never a second grant.
        mine <- (rawSql
          "SELECT TRUE FROM merch_merchant_invitation WHERE token_sha256=? AND redeemed_by_party_id=? AND revoked_at IS NULL"
          [PersistText (hashText token), PersistInt64 (currentPartyId user)]
          :: SqlPersistT IO [Single Bool])
        pure (mine == [Single True])
  case outcome of
    Right True -> getMerchantInvitationGrant user
    Right False -> throwError invitationUnusable
    Left _ -> throwError (conflict "This account already holds a merchant invitation that has not opened its store yet")
  where
    invitationUnusable = err404 { errBody = "This invitation link is not valid, has expired, or was already used" }

listMerchantInvitations :: AuthedUser -> AppM [Value]
listMerchantInvitations user = do
  requireAdmin user
  jsonRows (merchantInvitationSql <> " ORDER BY invitation.created_at DESC,invitation.id LIMIT 200") []

createMerchantInvitation :: AuthedUser -> MerchMerchantInvitationCreateRequest -> AppM Value
createMerchantInvitation user MerchMerchantInvitationCreateRequest{..} = do
  requireAdmin user
  label <- requiredSafeText "inviteeLabel" 120 mmcInviteeLabel
  let expiresInDays = fromMaybe 30 mmcExpiresInDays
  when (expiresInDays < 1 || expiresInDays > 90) $
    throwError (badRequest "expiresInDays must be between 1 and 90")
  case (mmcPilotCommissionBps, mmcPilotDays) of
    (Nothing, Nothing) -> pure ()
    (Just bps, Just days)
      | bps >= 0 && bps <= 10000 && days >= 1 && days <= 366 -> pure ()
    _ -> throwError (badRequest "pilotCommissionBps (0 to 10000) and pilotDays (1 to 366) must be given together")
  invitationId <- liftIO nextRandom
  firstHalf <- liftIO nextRandom
  secondHalf <- liftIO nextRandom
  -- 244 random bits, shown once. Only the digest is stored.
  let token = T.filter (/= '-') (uuidText firstHalf <> uuidText secondHalf)
  runDB $ do
    rawExecute
      "INSERT INTO merch_merchant_invitation(id,token_sha256,invitee_label,pilot_commission_bps,pilot_days,created_by_party_id,expires_at) VALUES(?::uuid,?,?,?,?,?,now()+make_interval(days => ?))"
      [ PersistText (uuidText invitationId), PersistText (hashText token), PersistText label
      , optionalInt mmcPilotCommissionBps, optionalInt mmcPilotDays
      , PersistInt64 (currentPartyId user), PersistInt64 (fromIntegral expiresInDays) ]
    appendMerchAudit user "staff" Nothing "merchant_invitation.created" "merchant_invitation" (uuidText invitationId)
      (object ["inviteeLabel" .= label, "pilotCommissionBps" .= mmcPilotCommissionBps, "pilotDays" .= mmcPilotDays, "expiresInDays" .= expiresInDays])
  created <- jsonOne err500 (merchantInvitationSql <> " WHERE invitation.id=?::uuid") [PersistText (uuidText invitationId)]
  pure (object ["invitation" .= created, "token" .= token, "path" .= ("/mi-tienda?invitacion=" <> token)])

-- | Only an unredeemed link can be revoked. Once an account holds the grant,
-- staff act on the store (suspend or reject) instead.
revokeMerchantInvitation :: AuthedUser -> UUID -> AppM Value
revokeMerchantInvitation user invitationId = do
  requireAdmin user
  revoked <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_merchant_invitation SET revoked_at=now() WHERE id=?::uuid AND redeemed_at IS NULL AND revoked_at IS NULL RETURNING TRUE"
      [PersistText (uuidText invitationId)] :: SqlPersistT IO [Single Bool])
    unless (null rows) $
      appendMerchAudit user "staff" Nothing "merchant_invitation.revoked" "merchant_invitation" (uuidText invitationId) (object [])
    pure (not (null rows))
  unless revoked $ throwError (conflict "Only an invitation that has not been redeemed or revoked can be revoked")
  jsonOne err404 (merchantInvitationSql <> " WHERE invitation.id=?::uuid") [PersistText (uuidText invitationId)]

findStoreApplication :: UUID -> AppM [(Single Text, Single Text, Single Text)]
findStoreApplication profileId = runDB (rawSql
  "SELECT id::text,application_idempotency_key,application_request_sha256 FROM merch_store WHERE directory_profile_id=?::uuid"
  [PersistText (uuidText profileId)])

loadManagedStore :: Text -> AppM Value
loadManagedStore storeId = jsonOne err404
  "SELECT jsonb_build_object('id',store.id,'profileId',store.directory_profile_id,'sellerPartyId',store.seller_party_id,'primaryOwnerPartyId',store.primary_owner_party_id,'slug',store.slug,'displayName',store.display_name,'description',store.description,'coverImageUrl',store.cover_image_url,'logoImageUrl',store.logo_image_url,'countryCode',store.country_code,'currency',store.currency,'applicationStatus',store.application_status,'operationalStatus',store.operational_status,'applicationNote',store.application_note,'reviewerNotes',store.reviewer_notes,'requestedAt',store.requested_at,'reviewedAt',store.reviewed_at,'activatedAt',store.activated_at,'suspendedAt',store.suspended_at,'suspensionReason',store.suspension_reason,'version',store.version) FROM merch_store store WHERE store.id=?::uuid"
  [PersistText storeId]

updateStore :: AuthedUser -> UUID -> MerchStoreUpdateRequest -> AppM Value
updateStore user storeId MerchStoreUpdateRequest{..} = do
  requireStorePermission user storeId "settings"
  name <- requiredSafeText "displayName" 160 msuDisplayName
  forM_ (catMaybes [msuDescription]) $ \value ->
    when (T.length value > 2000 || T.any isControl value) $ throwError (badRequest "Store settings contain unsupported content")
  forM_ [msuCoverImageUrl, msuLogoImageUrl] $ \candidate ->
    forM_ candidate $ \value -> unless (("/assets/serve/merch/" <> uuidText storeId <> "/") `T.isPrefixOf` value) $
      throwError (badRequest "Store images must use a durable TDF merch asset reference")
  runDB $ do
    rawExecute
      "UPDATE merch_store SET display_name=?,description=?,cover_image_url=?,logo_image_url=?,updated_at=now(),version=version+1 WHERE id=?::uuid"
      [PersistText name,optionalText msuDescription,optionalText msuCoverImageUrl,optionalText msuLogoImageUrl,PersistText (uuidText storeId)]
    appendMerchAudit user "seller" (Just storeId) "store.settings_updated" "store" (uuidText storeId)
      (object ["displayName" .= name])
  loadManagedStore (uuidText storeId)

listMembers :: AuthedUser -> UUID -> AppM [Value]
listMembers user storeId = do
  requireStorePermission user storeId "settings"
  jsonRows
    "SELECT jsonb_build_object('id',member.id,'partyId',member.party_id,'displayName',party.display_name,'username',credential.username,'role',member.member_role,'status',member.invitation_status,'permissions',jsonb_build_object('catalog',member.can_catalog,'stock',member.can_stock,'orders',member.can_orders,'fulfillment',member.can_fulfillment,'finance',member.can_finance,'settings',member.can_settings),'expiresAt',member.expires_at,'version',member.version) FROM merch_store_member member JOIN party ON party.id=member.party_id LEFT JOIN LATERAL(SELECT username FROM user_credential WHERE party_id=party.id AND active ORDER BY id LIMIT 1) credential ON TRUE WHERE member.store_id=?::uuid ORDER BY member.member_role,party.display_name,member.id"
    [PersistText (uuidText storeId)]

permissionValues :: MerchMemberPermissions -> [PersistValue]
permissionValues MerchMemberPermissions{..} =
  map PersistBool [mmpCatalog,mmpStock,mmpOrders,mmpFulfillment,mmpFinance,mmpSettings]

inviteMember :: AuthedUser -> UUID -> Maybe Text -> MerchMemberInviteRequest -> AppM Value
inviteMember user storeId rawIdempotency MerchMemberInviteRequest{..} = do
  requireStorePermission user storeId "settings"
  idempotency <- requireIdempotencyKey rawIdempotency
  when (mmiPartyId == currentPartyId user) $ throwError (badRequest "Owner is already a store member")
  memberId <- liftIO nextRandom
  let permissions = permissionValues mmiPermissions
      fingerprint = hashText (jsonText (object ["partyId" .= mmiPartyId, "permissions" .= mmiPermissions]))
  inserted <- runDB $ do
    rows <- (rawSql
      "INSERT INTO merch_store_member(id,store_id,party_id,member_role,invitation_status,can_catalog,can_stock,can_orders,can_fulfillment,can_finance,can_settings,invited_by,invitation_idempotency_key,invitation_request_sha256,expires_at)\
    \ SELECT ?::uuid,?::uuid,party.id,'collaborator','pending',?,?,?,?,?,?,?,?,?,now()+interval '7 days' FROM party JOIN user_credential credential ON credential.party_id=party.id AND credential.active WHERE party.id=?\
    \ ON CONFLICT(store_id,party_id) DO UPDATE SET invitation_status='pending',can_catalog=EXCLUDED.can_catalog,can_stock=EXCLUDED.can_stock,can_orders=EXCLUDED.can_orders,can_fulfillment=EXCLUDED.can_fulfillment,can_finance=EXCLUDED.can_finance,can_settings=EXCLUDED.can_settings,invited_by=EXCLUDED.invited_by,invitation_idempotency_key=EXCLUDED.invitation_idempotency_key,invitation_request_sha256=EXCLUDED.invitation_request_sha256,expires_at=EXCLUDED.expires_at,revoked_at=NULL,revoke_reason=NULL,updated_at=now(),version=merch_store_member.version+1\
    \ WHERE (merch_store_member.invitation_idempotency_key=EXCLUDED.invitation_idempotency_key AND merch_store_member.invitation_request_sha256=EXCLUDED.invitation_request_sha256) OR merch_store_member.invitation_status IN ('declined','expired','revoked') RETURNING id::text"
      ([PersistText (uuidText memberId),PersistText (uuidText storeId)]<>permissions<>
       [PersistInt64 (currentPartyId user),PersistText idempotency,PersistText fingerprint,PersistInt64 mmiPartyId])
      :: SqlPersistT IO [Single Text])
    unless (null rows) $ appendMerchAudit user "seller" (Just storeId) "store.member_invited" "member" (T.pack (show mmiPartyId))
      (object ["partyId" .= mmiPartyId, "permissions" .= mmiPermissions])
    pure rows
  when (null inserted) $ throwError (conflict "This collaborator already has an active invitation; update or revoke it before sending another")
  jsonOne err404
    "SELECT jsonb_build_object('id',member.id,'partyId',member.party_id,'displayName',party.display_name,'status',member.invitation_status,'expiresAt',member.expires_at) FROM merch_store_member member JOIN party ON party.id=member.party_id WHERE member.store_id=?::uuid AND member.party_id=?"
    [PersistText (uuidText storeId),PersistInt64 mmiPartyId]

updateMember :: AuthedUser -> UUID -> UUID -> MerchMemberUpdateRequest -> AppM Value
updateMember user storeId memberId MerchMemberUpdateRequest{..} = do
  let status = T.toLower (T.strip mmuStatus)
  memberRows <- runDB (rawSql
    "SELECT party_id,member_role,invitation_status FROM merch_store_member WHERE id=?::uuid AND store_id=?::uuid"
    [PersistText (uuidText memberId),PersistText (uuidText storeId)]
    :: SqlPersistT IO [(Single Int64,Single Text,Single Text)])
  (memberParty,role,oldStatus) <- case memberRows of
    [row] -> pure row
    _ -> throwError err404
  let self = memberParty == Single (currentPartyId user)
  if self && oldStatus == Single "pending" && status `elem` ["accepted","declined"]
    then runDB $ rawExecute
      "UPDATE merch_store_member SET invitation_status=?,accepted_at=CASE WHEN ?='accepted' THEN now() ELSE accepted_at END,updated_at=now(),version=version+1 WHERE id=?::uuid"
      [PersistText status,PersistText status,PersistText (uuidText memberId)]
    else do
      requireStorePermission user storeId "settings"
      when (role == Single "owner") $ throwError (conflict "Primary owner cannot be revoked through collaborator controls")
      unless (status `elem` ["accepted","revoked"]) $ throwError (badRequest "Manager status must be accepted or revoked")
      let permissions = maybe (replicate 6 PersistNull) permissionValues mmuPermissions
      runDB $ rawExecute
        "UPDATE merch_store_member SET invitation_status=?,can_catalog=coalesce(?::boolean,can_catalog),can_stock=coalesce(?::boolean,can_stock),can_orders=coalesce(?::boolean,can_orders),can_fulfillment=coalesce(?::boolean,can_fulfillment),can_finance=coalesce(?::boolean,can_finance),can_settings=coalesce(?::boolean,can_settings),accepted_at=CASE WHEN ?='accepted' THEN coalesce(accepted_at,now()) ELSE accepted_at END,revoked_at=CASE WHEN ?='revoked' THEN now() ELSE NULL END,revoke_reason=CASE WHEN ?='revoked' THEN ? ELSE NULL END,updated_at=now(),version=version+1 WHERE id=?::uuid"
        ([PersistText status]<>permissions<>
         [PersistText status,PersistText status,PersistText status,optionalText mmuReason,PersistText (uuidText memberId)])
  runDB $ appendMerchAudit user "seller" (Just storeId) "store.member_updated" "member" (uuidText memberId)
    (object ["status" .= status])
  jsonOne err404 "SELECT jsonb_build_object('id',id,'partyId',party_id,'role',member_role,'status',invitation_status,'version',version) FROM merch_store_member WHERE id=?::uuid" [PersistText (uuidText memberId)]

createPolicy :: AuthedUser -> UUID -> MerchPolicyRequest -> AppM Value
createPolicy user storeId MerchPolicyRequest{..} = do
  requireStorePermission user storeId "settings"
  shipping <- requiredSafeText "shippingPolicy" 5000 mprShippingPolicy
  returns <- requiredSafeText "returnPolicy" 5000 mprReturnPolicy
  when (T.length shipping < 20 || T.length returns < 20) $ throwError (badRequest "Shipping and return policies must contain at least 20 characters")
  policyId <- liftIO nextRandom
  runDB $ do
    rawExecute "UPDATE merch_store_policy SET status='superseded' WHERE store_id=?::uuid AND status='active'" [PersistText (uuidText storeId)]
    rawExecute
      "INSERT INTO merch_store_policy(id,store_id,version,shipping_policy,return_policy,preorder_policy,support_email,status,effective_at,created_by) SELECT ?::uuid,?::uuid,coalesce(max(version),0)+1,?,?,?,?,'active',now(),? FROM merch_store_policy WHERE store_id=?::uuid"
      [PersistText (uuidText policyId),PersistText (uuidText storeId),PersistText shipping,PersistText returns,optionalText mprPreorderPolicy,optionalText mprSupportEmail,PersistInt64 (currentPartyId user),PersistText (uuidText storeId)]
  jsonOne err404 "SELECT jsonb_build_object('id',id,'storeId',store_id,'version',version,'shippingPolicy',shipping_policy,'returnPolicy',return_policy,'preorderPolicy',preorder_policy,'supportEmail',support_email,'status',status,'effectiveAt',effective_at) FROM merch_store_policy WHERE id=?::uuid" [PersistText (uuidText policyId)]

createShippingZone :: AuthedUser -> UUID -> MerchShippingZoneRequest -> AppM Value
createShippingZone user storeId MerchShippingZoneRequest{..} = do
  requireStorePermission user storeId "settings"
  name <- requiredSafeText "name" 120 mszName
  unless (T.toUpper mszCountryCode == "EC") $ throwError (badRequest "The pilot currently supports Ecuador shipping zones only")
  unless (mszDeliveryMethod `elem` ["coordinated_pickup","national_shipping"]) $ throwError (badRequest "Unsupported deliveryMethod")
  when (mszRateMinor < 0 || maybe False (<=0) mszFreeShippingMinMinor) $ throwError (badRequest "Shipping rates are invalid")
  zoneId <- liftIO nextRandom
  runDB $ rawExecute
    "INSERT INTO merch_shipping_zone(id,store_id,name,country_code,subdivision_codes,delivery_method,rate_minor,free_shipping_min_minor,estimated_min_days,estimated_max_days,active) VALUES(?::uuid,?::uuid,?,'EC',?::text[],?,?,?,?,?,?)"
    [PersistText (uuidText zoneId),PersistText (uuidText storeId),PersistText name,PersistArray (map PersistText mszSubdivisionCodes),PersistText mszDeliveryMethod,PersistInt64 mszRateMinor,optionalInt64 mszFreeShippingMinMinor,optionalInt mszEstimatedMinDays,optionalInt mszEstimatedMaxDays,PersistBool mszActive]
  jsonOne err404 "SELECT jsonb_build_object('id',id,'storeId',store_id,'name',name,'countryCode',country_code,'subdivisionCodes',subdivision_codes,'deliveryMethod',delivery_method,'rateMinor',rate_minor,'freeShippingMinMinor',free_shipping_min_minor,'estimatedMinDays',estimated_min_days,'estimatedMaxDays',estimated_max_days,'active',active) FROM merch_shipping_zone WHERE id=?::uuid" [PersistText (uuidText zoneId)]

listManagedProducts :: AuthedUser -> UUID -> AppM [Value]
listManagedProducts user storeId = do
  catalogAllowed <- hasStorePermission user storeId "catalog"
  stockAllowed <- hasStorePermission user storeId "stock"
  unless (catalogAllowed || stockAllowed) $ throwError err403
  jsonRows managedProductSql [PersistText (uuidText storeId)]

managedProductSql :: Text
managedProductSql =
  "SELECT jsonb_build_object('id',product.id,'storeId',product.store_id,'slug',product.slug,'name',product.name,'description',product.description,'category',product.category,'status',product.status,'visibility',product.visibility,'availabilityMode',product.availability_mode,'preorderReleaseAt',product.preorder_release_at,'publishAt',product.publish_at,'unpublishAt',product.unpublish_at,'buyerLimit',product.buyer_limit,'leadTimeDays',product.lead_time_days,'rejectionReason',product.rejection_reason,'version',product.version,'variants',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',variant.id,'sku',variant.sku,'name',variant.name,'optionValues',variant.option_values,'priceMinor',variant.price_minor,'compareAtPriceMinor',variant.compare_at_price_minor,'currency',variant.currency,'weightGrams',variant.weight_grams,'stockMode',variant.stock_mode,'stockOnHand',variant.stock_on_hand,'stockReserved',variant.stock_reserved,'stockSold',variant.stock_sold,'reorderThreshold',variant.reorder_threshold,'active',variant.active,'version',variant.version) ORDER BY variant.created_at,variant.id),'[]'::jsonb) FROM merch_product_variant variant WHERE variant.product_id=product.id),'images',(SELECT coalesce(jsonb_agg(jsonb_build_object('id',image.id,'url','/assets/serve/'||image.object_key,'variants',image.variants,'altText',image.alt_text,'sortOrder',image.sort_order,'scanStatus',image.scan_status,'moderationStatus',image.moderation_status) ORDER BY image.sort_order,image.id),'[]'::jsonb) FROM merch_product_image image WHERE image.product_id=product.id AND image.deleted_at IS NULL)) FROM merch_product product WHERE product.store_id=?::uuid ORDER BY product.updated_at DESC,product.id"

validateProductRequest :: MerchProductRequest -> AppM ()
validateProductRequest MerchProductRequest{..} = do
  _ <- either (throwError . badRequest) pure (validateMerchSlug mpuSlug)
  _ <- requiredSafeText "name" 180 mpuName
  _ <- requiredSafeText "description" 10000 mpuDescription
  unless (mpuCategory `Set.member` allowedProductCategories) $ throwError (badRequest "Unsupported product category")
  unless (mpuVisibility `elem` ["public","unlisted","hidden"]) $ throwError (badRequest "Unsupported visibility")
  unless (mpuAvailabilityMode `elem` ["in_stock","preorder","made_to_order"]) $ throwError (badRequest "Unsupported availabilityMode")
  when (mpuAvailabilityMode == "preorder" && mpuPreorderReleaseAt == Nothing) $ throwError (badRequest "preorderReleaseAt is required for preorder")
  when (maybe False (\days -> days < 1 || days > 180) mpuLeadTimeDays) $ throwError (badRequest "leadTimeDays must be between 1 and 180")
  when (null mpuVariants || length mpuVariants > 100) $ throwError (badRequest "A product requires 1 to 100 variants")
  when (length (nub (map (T.toLower . T.strip . mvrSku) mpuVariants)) /= length mpuVariants) $ throwError (badRequest "Variant SKUs must be unique")
  forM_ mpuVariants $ \MerchVariantRequest{..} -> do
    _ <- either (throwError . badRequest) pure (validateSku mvrSku)
    _ <- requiredSafeText "variant.name" 180 mvrName
    unless (validOptionValues mvrOptionValues) $
      throwError (badRequest "optionValues must be an object of up to 5 short text options, such as size and color")
    when (mvrPriceMinor <= 0 || mvrWeightGrams < 1 || mvrWeightGrams > 100000 || mvrStockOnHand < 0 || mvrReorderThreshold < 0) $
      throwError (badRequest "Variant price, weight, or stock is invalid")
    unless (mvrCurrency == "USD") $ throwError (badRequest "The pilot currently supports USD only")
    unless (mvrStockMode `elem` ["finite","made_to_order"]) $ throwError (badRequest "Unsupported stockMode")

-- | Variant options are what a buyer chooses between (size, colour). Keys and
-- values are short plain text so they can be shown as-is and snapshotted.
validOptionValues :: Value -> Bool
validOptionValues (Object options) =
  let pairs = AesonKeyMap.toList options
  in length pairs <= 5 && all validPair pairs
  where
    validPair (key, String value) = validPart 40 (AesonKey.toText key) && validPart 80 value
    validPair _ = False
    validPart limit text =
      let trimmed = T.strip text
      in not (T.null trimmed) && trimmed == text && T.length text <= limit && not (T.any isControl text)
validOptionValues _ = False

-- | A lead time only means something for made-to-order products.
storedLeadTimeDays :: MerchProductRequest -> PersistValue
storedLeadTimeDays MerchProductRequest{..}
  | mpuAvailabilityMode == "made_to_order" = optionalInt mpuLeadTimeDays
  | otherwise = PersistNull

createProduct :: AuthedUser -> UUID -> Maybe Text -> MerchProductRequest -> AppM Value
createProduct user storeId rawIdempotency request = do
  requireStorePermission user storeId "catalog"
  requireStorePermission user storeId "stock"
  idempotency <- requireIdempotencyKey rawIdempotency
  validateProductRequest request
  productId <- liftIO nextRandom
  let fingerprint = hashText (jsonText request)
  existing <- runDB (rawSql
    "SELECT id::text,create_request_sha256 FROM merch_product WHERE store_id=?::uuid AND create_idempotency_key=?"
    [PersistText (uuidText storeId),PersistText idempotency]
    :: SqlPersistT IO [(Single Text,Single Text)])
  resolvedId <- case existing of
    [(Single existingId,Single existingFingerprint)]
      | existingFingerprint == fingerprint -> pure existingId
      | otherwise -> throwError (conflict "Idempotency-Key conflicts with another product request")
    [] -> do
      insertProduct user storeId productId idempotency fingerprint request
      pure (uuidText productId)
    _ -> throwError (conflict "Product idempotency state is ambiguous")
  loadProduct resolvedId

insertProduct :: AuthedUser -> UUID -> UUID -> Text -> Text -> MerchProductRequest -> AppM ()
insertProduct user storeId productId idempotency fingerprint request@MerchProductRequest{..} = runDB $ do
  rawExecute
    "INSERT INTO merch_product(id,store_id,slug,name,description,category,visibility,availability_mode,preorder_release_at,publish_at,unpublish_at,buyer_limit,policy_id,lead_time_days,created_by,create_idempotency_key,create_request_sha256) VALUES(?::uuid,?::uuid,?,?,?,?,?,?,?::timestamptz,?::timestamptz,?::timestamptz,?,?::uuid,?,?,?,?)"
    [PersistText (uuidText productId),PersistText (uuidText storeId),PersistText mpuSlug,PersistText mpuName,PersistText mpuDescription,PersistText mpuCategory,PersistText mpuVisibility,PersistText mpuAvailabilityMode,optionalText mpuPreorderReleaseAt,optionalText mpuPublishAt,optionalText mpuUnpublishAt,optionalInt mpuBuyerLimit,optionalUuid mpuPolicyId,storedLeadTimeDays request,PersistInt64 (currentPartyId user),PersistText idempotency,PersistText fingerprint]
  insertOrUpdateVariants storeId productId mpuVariants
  appendMerchAudit user "seller" (Just storeId) "product.created" "product" (uuidText productId)
    (object ["status" .= ("draft" :: Text), "variantCount" .= length mpuVariants])

-- | New variants take the stock in the request. A variant that already exists
-- keeps its stock mode and stock on hand once any unit is reserved or sold:
-- from then on stock moves only through 'updateVariantStock', which checks the
-- quantity against those units and the variant version. Before that, while
-- nothing depends on the numbers, a product edit may still correct them.
-- Variants are listed by creation time, so each insert takes the clock time
-- (not the transaction time) and sizes stay in the order the seller wrote them.
insertOrUpdateVariants :: UUID -> UUID -> [MerchVariantRequest] -> SqlPersistT IO ()
insertOrUpdateVariants storeId productId variants = forM_ variants $ \MerchVariantRequest{..} -> do
  variantId <- maybe (liftIO nextRandom) pure mvrId
  rawExecute
    "INSERT INTO merch_product_variant(id,store_id,product_id,sku,name,option_values,price_minor,compare_at_price_minor,currency,weight_grams,customs_description,stock_mode,stock_on_hand,reorder_threshold,active,created_at) VALUES(?::uuid,?::uuid,?::uuid,?,?,?::jsonb,?,?,?,?,?,?,?, ?,?,clock_timestamp())\
    \ ON CONFLICT(id) DO UPDATE SET sku=EXCLUDED.sku,name=EXCLUDED.name,option_values=EXCLUDED.option_values,price_minor=EXCLUDED.price_minor,compare_at_price_minor=EXCLUDED.compare_at_price_minor,currency=EXCLUDED.currency,weight_grams=EXCLUDED.weight_grams,customs_description=EXCLUDED.customs_description,\
    \ stock_mode=CASE WHEN merch_product_variant.stock_reserved=0 AND merch_product_variant.stock_sold=0 THEN EXCLUDED.stock_mode ELSE merch_product_variant.stock_mode END,\
    \ stock_on_hand=CASE WHEN merch_product_variant.stock_reserved=0 AND merch_product_variant.stock_sold=0 THEN EXCLUDED.stock_on_hand ELSE merch_product_variant.stock_on_hand END,\
    \ reorder_threshold=EXCLUDED.reorder_threshold,active=EXCLUDED.active,updated_at=now(),version=merch_product_variant.version+1\
    \ WHERE merch_product_variant.store_id=EXCLUDED.store_id AND merch_product_variant.product_id=EXCLUDED.product_id"
    [ PersistText (uuidText variantId),PersistText (uuidText storeId),PersistText (uuidText productId)
    , PersistText mvrSku,PersistText mvrName,PersistText (jsonText mvrOptionValues),PersistInt64 mvrPriceMinor
    , optionalInt64 mvrCompareAtPriceMinor,PersistText mvrCurrency,PersistInt64 (fromIntegral mvrWeightGrams)
    , optionalText mvrCustomsDescription,PersistText mvrStockMode,PersistInt64 (fromIntegral mvrStockOnHand)
    , PersistInt64 (fromIntegral mvrReorderThreshold),PersistBool mvrActive
    ]

loadProduct :: Text -> AppM Value
loadProduct productId = jsonOne err404
  (T.replace "WHERE product.store_id=?::uuid" "WHERE product.id=?::uuid" managedProductSql)
  [PersistText productId]

-- | MKT-MERCH-EDIT-001. What buyers see is what TDF reviewed: a product on
-- sale cannot be edited. The seller pauses it, edits, and sends it to review
-- again; a paused product returns to sale only through that review. Stock is
-- not reviewed content and keeps its own operation.
updateProduct :: AuthedUser -> UUID -> UUID -> MerchProductRequest -> AppM Value
updateProduct user storeId productId request@MerchProductRequest{..} = do
  requireStorePermission user storeId "catalog"
  requireStorePermission user storeId "stock"
  validateProductRequest request
  outcome <- runDB $ do
    updated <- (rawSql
      "UPDATE merch_product SET slug=?,name=?,description=?,category=?,visibility=?,availability_mode=?,preorder_release_at=?::timestamptz,publish_at=?::timestamptz,unpublish_at=?::timestamptz,buyer_limit=?,policy_id=?::uuid,lead_time_days=?,status=CASE WHEN status='rejected' THEN 'draft' ELSE status END,rejection_reason=NULL,updated_at=now(),version=version+1 WHERE id=?::uuid AND store_id=?::uuid AND status IN ('draft','rejected','paused') RETURNING TRUE"
      [PersistText mpuSlug,PersistText mpuName,PersistText mpuDescription,PersistText mpuCategory,PersistText mpuVisibility,PersistText mpuAvailabilityMode,optionalText mpuPreorderReleaseAt,optionalText mpuPublishAt,optionalText mpuUnpublishAt,optionalInt mpuBuyerLimit,optionalUuid mpuPolicyId,storedLeadTimeDays request,PersistText (uuidText productId),PersistText (uuidText storeId)]
      :: SqlPersistT IO [Single Bool])
    case updated of
      [Single True] -> do
        insertOrUpdateVariants storeId productId mpuVariants
        appendMerchAudit user "seller" (Just storeId) "product.updated" "product" (uuidText productId)
          (object ["variantCount" .= length mpuVariants])
        pure (Right ())
      [] -> do
        current <- (rawSql "SELECT status FROM merch_product WHERE id=?::uuid AND store_id=?::uuid"
          [PersistText (uuidText productId),PersistText (uuidText storeId)]
          :: SqlPersistT IO [Single Text])
        pure (Left (case current of [Single status] -> Just status; _ -> Nothing))
      _ -> pure (Left (Just "ambiguous"))
  case outcome of
    Left Nothing -> throwError err404
    Left (Just status)
      | status `elem` ["published","sold_out"] ->
          throwError (conflict "A product on sale cannot be edited. Pause it, make the change and send it to review again")
    Left (Just _) -> throwError (conflict "Product cannot be edited in its current state")
    Right () -> pure ()
  loadProduct (uuidText productId)

updateProductStatus :: AuthedUser -> UUID -> UUID -> MerchStatusRequest -> AppM Value
updateProductStatus user storeId productId MerchStatusRequest{..} = do
  requireStorePermission user storeId "catalog"
  current <- runDB (rawSql "SELECT status FROM merch_product WHERE id=?::uuid AND store_id=?::uuid"
    [PersistText (uuidText productId),PersistText (uuidText storeId)] :: SqlPersistT IO [Single Text])
  old <- case current of [Single value] -> pure value; _ -> throwError err404
  let new = T.toLower (T.strip mstStatus)
      sellerAllowed = (old,new) `elem` [("draft","pending_review"),("rejected","draft"),("published","paused"),("sold_out","paused"),("paused","pending_review"),("draft","archived"),("paused","archived")]
  unless (sellerAllowed && validProductTransition old new) $ throwError (conflict "Seller product status transition is not allowed")
  when (new == "pending_review") $ do
    readiness <- runDB (rawSql
      "SELECT EXISTS(SELECT 1 FROM merch_product_variant variant WHERE variant.product_id=?::uuid AND variant.active) AND EXISTS(SELECT 1 FROM merch_product_image image WHERE image.product_id=?::uuid AND image.deleted_at IS NULL AND image.scan_status='clean') AND EXISTS(SELECT 1 FROM merch_store_policy policy JOIN merch_product product ON product.store_id=policy.store_id WHERE product.id=?::uuid AND policy.status='active')"
      (replicate 3 (PersistText (uuidText productId))) :: SqlPersistT IO [Single Bool])
    unless (readiness == [Single True]) $ throwError (conflict "Product needs an active variant, a validated image, and an active store policy before review")
  runDB $ rawExecute
    "UPDATE merch_product SET status=?,submitted_at=CASE WHEN ?='pending_review' THEN now() ELSE submitted_at END,archived_at=CASE WHEN ?='archived' THEN now() ELSE archived_at END,updated_at=now(),version=version+1 WHERE id=?::uuid AND store_id=?::uuid"
    [PersistText new,PersistText new,PersistText new,PersistText (uuidText productId),PersistText (uuidText storeId)]
  runDB $ appendMerchAudit user "seller" (Just storeId) "product.status_changed" "product" (uuidText productId)
    (object ["from" .= old, "to" .= new])
  loadProduct (uuidText productId)

uploadProductImage :: AuthedUser -> UUID -> UUID -> MerchImageUploadForm -> AppM Value
uploadProductImage user storeId productId MerchImageUploadForm{..} = do
  requireStorePermission user storeId "catalog"
  belongs <- runDB (rawSql "SELECT TRUE FROM merch_product WHERE id=?::uuid AND store_id=?::uuid AND status NOT IN ('pending_review','archived')"
    [PersistText (uuidText productId),PersistText (uuidText storeId)] :: SqlPersistT IO [Single Bool])
  unless (belongs == [Single True]) $ throwError err404
  size <- liftIO (getFileSize (fdPayload miuFile))
  when (size < 1 || size > 10*1024*1024) $ throwError (badRequest "Image must be between 1 byte and 10 MB")
  let mime = T.toLower (T.strip (fst (T.breakOn ";" (fdFileCType miuFile))))
      extension = T.toLower . T.pack . takeExtension . T.unpack $ fdFileName miuFile
      mimeMatches = (mime == "image/jpeg" && extension `elem` [".jpg",".jpeg"])
        || (mime == "image/png" && extension == ".png")
  unless mimeMatches $ throwError (badRequest "Image MIME type and extension must match JPEG or PNG")
  bytes <- liftIO (BS.readFile (fdPayload miuFile))
  decoded <- either (const (throwError (badRequest "Image bytes are invalid or unsupported"))) pure (decodeImage bytes)
  let rgb = convertRGB8 decoded
      width = imageWidth rgb
      height = imageHeight rgb
  when (width < 1 || height < 1 || width > 12000 || height > 12000 || width*height > 40000000) $
    throwError (badRequest "Image dimensions exceed the safe processing limit")
  imageId <- liftIO nextRandom
  root <- asks (assetsRootDir . envConfig)
  let directory = root </> "merch" </> T.unpack (uuidText storeId) </> T.unpack (uuidText productId)
      baseName = T.unpack (uuidText imageId)
      originalFile = baseName <> "-original.jpg"
      originalPath = directory </> originalFile
      objectKey fileName = "merch/"<>uuidText storeId<>"/"<>uuidText productId<>"/"<>T.pack fileName
      responsiveWidths = filter (< width) [480,960,1600]
  liftIO $ createDirectoryIfMissing True directory
  writeResult <- liftIO (tryAny (do
    saveJpgImage 88 originalPath (ImageRGB8 rgb)
    forM_ responsiveWidths $ \targetWidth -> do
      let targetHeight = max 1 (height * targetWidth `div` width)
      saveJpgImage 84 (directory </> baseName<>"-"<>show targetWidth<>".jpg")
        (ImageRGB8 (scaleImageNearest targetWidth targetHeight rgb))
    storedBytes <- BS.readFile originalPath
    storedSize <- getFileSize originalPath
    pure (storedBytes, storedSize)
    ))
  (storedBytes, storedSize) <-
    either (const (throwError err500 { errBody = "Image processing failed" })) pure writeResult
  let variants = object
        [ AesonKey.fromText (T.pack (show targetWidth)) .= object
            [ "objectKey" .= objectKey (baseName<>"-"<>show targetWidth<>".jpg")
            , "width" .= targetWidth
            , "height" .= max 1 (height * targetWidth `div` width)
            ]
        | targetWidth <- responsiveWidths
        ]
      checksum = T.pack (show (hash storedBytes :: Digest SHA256))
  pool <- asks envPool
  inserted <- liftIO $ tryAny $ runSqlPool (rawExecute
    "INSERT INTO merch_product_image(id,product_id,object_key,original_filename,mime_type,byte_size,width_px,height_px,checksum_sha256,variants,alt_text,sort_order,scan_status,moderation_status,created_by) VALUES(?::uuid,?::uuid,?,?,?,?,?,?,?,?::jsonb,?,?,'clean','pending',?)"
    [PersistText (uuidText imageId),PersistText (uuidText productId),PersistText (objectKey originalFile),PersistText (fdFileName miuFile),PersistText "image/jpeg",PersistInt64 (fromIntegral storedSize),PersistInt64 (fromIntegral width),PersistInt64 (fromIntegral height),PersistText checksum,PersistText (jsonText variants),PersistText miuAltText,PersistInt64 (fromIntegral miuSortOrder),PersistInt64 (currentPartyId user)]) pool
  case inserted of
    Left _ -> do
      liftIO $ forM_ (originalPath:[directory </> baseName<>"-"<>show w<>".jpg" | w <- responsiveWidths]) $ \path -> do
        _ <- try (removeFile path) :: IO (Either SomeException ())
        pure ()
      throwError (conflict "Image order is already used or image metadata could not be stored")
    Right () -> jsonOne err404
      "SELECT jsonb_build_object('id',id,'url','/assets/serve/'||object_key,'variants',variants,'altText',alt_text,'sortOrder',sort_order,'scanStatus',scan_status,'moderationStatus',moderation_status,'width',width_px,'height',height_px) FROM merch_product_image WHERE id=?::uuid"
      [PersistText (uuidText imageId)]

-- | MKT-MERCH-GALLERY-001. The seller sends every current photo of the product
-- in the order wanted; the first is the cover. A partial or foreign list is
-- refused, so two editors cannot silently drop each other's photos.
reorderProductImages :: AuthedUser -> UUID -> UUID -> MerchImageOrderRequest -> AppM Value
reorderProductImages user storeId productId MerchImageOrderRequest{..} = do
  requireStorePermission user storeId "catalog"
  when (length mioImageIds > 50 || length (nub mioImageIds) /= length mioImageIds) $
    throwError (badRequest "imageIds must list each photo once")
  outcome <- runDB $ do
    products <- (rawSql
      "SELECT TRUE FROM merch_product WHERE id=?::uuid AND store_id=?::uuid AND status NOT IN ('pending_review','archived') FOR UPDATE"
      [PersistText (uuidText productId), PersistText (uuidText storeId)] :: SqlPersistT IO [Single Bool])
    current <- (rawSql
      "SELECT id::text FROM merch_product_image WHERE product_id=?::uuid AND deleted_at IS NULL"
      [PersistText (uuidText productId)] :: SqlPersistT IO [Single Text])
    let requested = map uuidText mioImageIds
    if products /= [Single True] then pure (Left err404)
    else if sort requested /= sort [value | Single value <- current]
      then pure (Left (conflict "The photo list changed; reload and try again"))
      else do
        -- Two passes keep the unique (product, order) index satisfied throughout.
        forM_ (zip [0 :: Int64 ..] requested) $ \(position, imageId) -> rawExecute
          "UPDATE merch_product_image SET sort_order=?+100000 WHERE id=?::uuid AND product_id=?::uuid"
          [PersistInt64 position, PersistText imageId, PersistText (uuidText productId)]
        rawExecute "UPDATE merch_product_image SET sort_order=sort_order-100000 WHERE product_id=?::uuid AND deleted_at IS NULL AND sort_order>=100000"
          [PersistText (uuidText productId)]
        rawExecute "UPDATE merch_product SET updated_at=now(),version=version+1 WHERE id=?::uuid" [PersistText (uuidText productId)]
        appendMerchAudit user "seller" (Just storeId) "product.images_reordered" "product" (uuidText productId)
          (object ["imageIds" .= requested])
        pure (Right ())
  either throwError pure outcome
  loadProduct (uuidText productId)

-- | Removes a photo from the gallery. The stored file is kept (soft delete) so
-- past moderation decisions stay explainable. A product that is on sale must
-- keep at least one approved photo.
deleteProductImage :: AuthedUser -> UUID -> UUID -> UUID -> AppM Value
deleteProductImage user storeId productId imageId = do
  requireStorePermission user storeId "catalog"
  outcome <- runDB $ do
    products <- (rawSql
      "SELECT status FROM merch_product WHERE id=?::uuid AND store_id=?::uuid AND status NOT IN ('pending_review','archived') FOR UPDATE"
      [PersistText (uuidText productId), PersistText (uuidText storeId)] :: SqlPersistT IO [Single Text])
    case products of
      [Single status] -> do
        remaining <- (rawSql
          "SELECT count(*) FROM merch_product_image WHERE product_id=?::uuid AND id<>?::uuid AND deleted_at IS NULL AND scan_status='clean' AND moderation_status='allowed'"
          [PersistText (uuidText productId), PersistText (uuidText imageId)] :: SqlPersistT IO [Single Int64])
        if status `elem` ["published","sold_out"] && remaining == [Single 0]
          then pure (Left (conflict "A product on sale must keep at least one approved photo; pause it first or add another photo"))
          else do
            deleted <- (rawSql
              "UPDATE merch_product_image SET deleted_at=now() WHERE id=?::uuid AND product_id=?::uuid AND deleted_at IS NULL RETURNING TRUE"
              [PersistText (uuidText imageId), PersistText (uuidText productId)] :: SqlPersistT IO [Single Bool])
            if deleted /= [Single True] then pure (Left err404) else do
              rawExecute "UPDATE merch_product SET updated_at=now(),version=version+1 WHERE id=?::uuid" [PersistText (uuidText productId)]
              appendMerchAudit user "seller" (Just storeId) "product.image_deleted" "product_image" (uuidText imageId)
                (object ["productId" .= uuidText productId])
              pure (Right ())
      _ -> pure (Left err404)
  either throwError pure outcome
  loadProduct (uuidText productId)

discountCodeSql :: Text
discountCodeSql =
  "SELECT jsonb_build_object('id',code.id,'storeId',code.store_id,'code',code.code,'kind',code.discount_kind,\
  \'percentBps',code.percent_bps,'amountMinor',code.amount_minor,'currency',code.currency,\
  \'startsAt',code.starts_at,'endsAt',code.ends_at,'maxRedemptions',code.max_redemptions,\
  \'minSubtotalMinor',code.min_subtotal_minor,'active',code.active,'uses',merch_discount_code_uses(code.id),\
  \'createdAt',code.created_at,'version',code.version) FROM merch_discount_code code"

-- | Discount codes change what the store earns, so they need the settings
-- permission, like policies and delivery zones.
-- | MKT-MERCH-PAYOUT-001. The seller's view shows only the last four digits
-- of the account; the full number is for the staff who make the transfer.
payoutProfileSql :: Bool -> Text
payoutProfileSql full =
  "SELECT coalesce((SELECT jsonb_strip_nulls(jsonb_build_object('status',payout.status,'taxRegime',payout.tax_regime,'taxId',payout.tax_id,\
  \ 'legalName',payout.legal_name,'bankName',payout.bank_name,'accountType',payout.account_type,\
  \ 'accountNumber'," <> (if full then "payout.account_number" else "repeat('•',greatest(char_length(payout.account_number)-4,0)) || right(payout.account_number,4)") <> ",\
  \ 'accountHolderName',payout.account_holder_name,'accountHolderId',payout.account_holder_id,\
  \ 'sellerOfRecordAcceptedAt',payout.seller_of_record_accepted_at,'verifiedAt',payout.verified_at,'updatedAt',payout.updated_at,'version',payout.version))\
  \ FROM merch_store_payout_profile payout WHERE payout.store_id=?::uuid), jsonb_build_object('status','missing'))"

getSellerPayoutProfile :: AuthedUser -> UUID -> AppM Value
getSellerPayoutProfile user storeId = do
  requireStorePermission user storeId "finance"
  jsonOne err500 (payoutProfileSql False) [PersistText (uuidText storeId)]

putSellerPayoutProfile :: AuthedUser -> UUID -> MerchPayoutProfileRequest -> AppM Value
putSellerPayoutProfile user storeId MerchPayoutProfileRequest{..} = do
  requireStorePermission user storeId "finance"
  unless mppSellerOfRecordAccepted $
    throwError (badRequest "Accept that you sell and invoice these products yourself before saving your payout details")
  let digits = T.filter (not . isSpace)
      regime = T.toLower (T.strip mppTaxRegime)
      accountType = T.toLower (T.strip mppAccountType)
      taxId = digits mppTaxId
      account = digits mppAccountNumber
      holderId = digits mppAccountHolderId
      allDigits value = not (T.null value) && T.all (\c -> c >= '0' && c <= '9') value
  unless (regime `elem` ["ruc_general", "rimpe_emprendedor", "rimpe_negocio_popular"]) $
    throwError (badRequest "taxRegime must be ruc_general, rimpe_emprendedor or rimpe_negocio_popular")
  unless (allDigits taxId && T.length taxId == 13 && "001" `T.isSuffixOf` taxId) $
    throwError (badRequest "taxId must be a 13-digit RUC ending in 001")
  unless (accountType `elem` ["savings", "checking"]) $ throwError (badRequest "accountType must be savings or checking")
  unless (allDigits account && T.length account >= 6 && T.length account <= 20) $
    throwError (badRequest "accountNumber must have 6 to 20 digits")
  unless (allDigits holderId && T.length holderId `elem` [10, 13]) $
    throwError (badRequest "accountHolderId must be a 10-digit cédula or a 13-digit RUC")
  legalName <- requiredSafeText "legalName" 160 mppLegalName
  bankName <- requiredSafeText "bankName" 80 mppBankName
  holderName <- requiredSafeText "accountHolderName" 160 mppAccountHolderName
  when (T.length legalName < 3 || T.length holderName < 3 || T.length bankName < 2) $
    throwError (badRequest "legalName, bankName and accountHolderName are too short")
  runDB $ do
    rawExecute
      "INSERT INTO merch_store_payout_profile(store_id,tax_regime,tax_id,legal_name,bank_name,account_type,account_number,account_holder_name,account_holder_id,seller_of_record_accepted_at,updated_by)\
      \ VALUES(?::uuid,?,?,?,?,?,?,?,?,now(),?)\
      \ ON CONFLICT(store_id) DO UPDATE SET tax_regime=EXCLUDED.tax_regime,tax_id=EXCLUDED.tax_id,legal_name=EXCLUDED.legal_name,bank_name=EXCLUDED.bank_name,\
      \ account_type=EXCLUDED.account_type,account_number=EXCLUDED.account_number,account_holder_name=EXCLUDED.account_holder_name,\
      \ account_holder_id=EXCLUDED.account_holder_id,\
      \ status='submitted',verified_by=NULL,verified_at=NULL,updated_by=EXCLUDED.updated_by"
      [ PersistText (uuidText storeId), PersistText regime, PersistText taxId, PersistText legalName, PersistText bankName
      , PersistText accountType, PersistText account, PersistText holderName, PersistText holderId
      , PersistInt64 (currentPartyId user) ]
    -- The audit trail says that the details changed, never what they are.
    appendMerchAudit user "seller" (Just storeId) "payout_profile.submitted" "store" (uuidText storeId)
      (object ["taxRegime" .= regime, "accountType" .= accountType])
  jsonOne err500 (payoutProfileSql False) [PersistText (uuidText storeId)]

getAdminPayoutProfile :: AuthedUser -> UUID -> AppM Value
getAdminPayoutProfile user storeId = do
  requireAdmin user
  profile <- jsonOne err500 (payoutProfileSql True) [PersistText (uuidText storeId)]
  runDB $ appendMerchAudit user "staff" (Just storeId) "payout_profile.read" "store" (uuidText storeId) (object [])
  pure profile

-- | A second person confirms the details. The seller who wrote them cannot.
-- The verifier names the version they read: details saved after that read have
-- another version and stay unverified.
verifyPayoutProfile :: AuthedUser -> UUID -> MerchPayoutProfileVerifyRequest -> AppM Value
verifyPayoutProfile user storeId MerchPayoutProfileVerifyRequest{..} = do
  requireAdmin user
  verified <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_store_payout_profile SET status='verified',verified_by=?,verified_at=now() WHERE store_id=?::uuid AND status='submitted' AND updated_by<>? AND version=? RETURNING TRUE"
      [PersistInt64 (currentPartyId user), PersistText (uuidText storeId), PersistInt64 (currentPartyId user), PersistInt64 mpvExpectedVersion]
      :: SqlPersistT IO [Single Bool])
    when (rows == [Single True]) $
      appendMerchAudit user "staff" (Just storeId) "payout_profile.verified" "store" (uuidText storeId)
        (object ["reviewedVersion" .= mpvExpectedVersion])
    pure rows
  unless (verified == [Single True]) $
    throwError (conflict "Payout details are missing, already verified, were written by you, or changed since you read them")
  jsonOne err500 (payoutProfileSql True) [PersistText (uuidText storeId)]

listDiscountCodes :: AuthedUser -> UUID -> AppM [Value]
listDiscountCodes user storeId = do
  requireStorePermission user storeId "settings"
  jsonRows (discountCodeSql <> " WHERE code.store_id=?::uuid ORDER BY code.created_at DESC,code.id") [PersistText (uuidText storeId)]

createDiscountCode :: AuthedUser -> UUID -> MerchDiscountCodeRequest -> AppM Value
createDiscountCode user storeId MerchDiscountCodeRequest{..} = do
  requireStorePermission user storeId "settings"
  code <- either (throwError . badRequest) pure (normalizeDiscountCode mdcCode)
  let kind = T.toLower (T.strip mdcKind)
  case (kind, mdcPercentBps, mdcAmountMinor) of
    ("percent", Just bps, Nothing) | bps >= 1 && bps <= 10000 -> pure ()
    ("fixed", Nothing, Just amount) | amount > 0 && amount <= 100000000 -> pure ()
    _ -> throwError (badRequest "Give kind percent with percentBps (1 to 10000), or kind fixed with a positive amountMinor")
  when (maybe False (< 1) mdcMaxRedemptions) $ throwError (badRequest "maxRedemptions must be positive")
  when (maybe False (< 0) mdcMinSubtotalMinor) $ throwError (badRequest "minSubtotalMinor cannot be negative")
  when (maybe False id ((<=) <$> mdcEndsAt <*> mdcStartsAt)) $ throwError (badRequest "endsAt must be after startsAt")
  codeId <- liftIO nextRandom
  pool <- asks envPool
  inserted <- liftIO $ tryAny $ flip runSqlPool pool $ do
    rawExecute
      "INSERT INTO merch_discount_code(id,store_id,code,discount_kind,percent_bps,amount_minor,starts_at,ends_at,max_redemptions,min_subtotal_minor,created_by) VALUES(?::uuid,?::uuid,?,?,?,?,?,?,?,?,?)"
      [ PersistText (uuidText codeId), PersistText (uuidText storeId), PersistText code, PersistText kind
      , optionalInt mdcPercentBps, optionalInt64 mdcAmountMinor
      , maybe PersistNull PersistUTCTime mdcStartsAt, maybe PersistNull PersistUTCTime mdcEndsAt
      , optionalInt mdcMaxRedemptions, PersistInt64 (fromMaybe 0 mdcMinSubtotalMinor)
      , PersistInt64 (currentPartyId user) ]
    appendMerchAudit user "seller" (Just storeId) "discount_code.created" "discount_code" (uuidText codeId)
      (object ["code" .= code, "kind" .= kind, "percentBps" .= mdcPercentBps, "amountMinor" .= mdcAmountMinor])
  case inserted of
    Left _ -> throwError (conflict "This store already has a discount code with that text")
    Right () -> jsonOne err404 (discountCodeSql <> " WHERE code.id=?::uuid") [PersistText (uuidText codeId)]

-- | A code's terms never change; it can only be switched off and on again.
setDiscountCodeActive :: AuthedUser -> UUID -> UUID -> MerchDiscountCodeStateRequest -> AppM Value
setDiscountCodeActive user storeId codeId MerchDiscountCodeStateRequest{..} = do
  requireStorePermission user storeId "settings"
  updated <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_discount_code SET active=?,updated_at=now(),version=version+1 WHERE id=?::uuid AND store_id=?::uuid RETURNING TRUE"
      [PersistBool mdsActive, PersistText (uuidText codeId), PersistText (uuidText storeId)] :: SqlPersistT IO [Single Bool])
    unless (null rows) $
      appendMerchAudit user "seller" (Just storeId) "discount_code.state_changed" "discount_code" (uuidText codeId)
        (object ["active" .= mdsActive])
    pure (not (null rows))
  unless updated $ throwError err404
  jsonOne err404 (discountCodeSql <> " WHERE code.id=?::uuid") [PersistText (uuidText codeId)]

updateVariantStock :: AuthedUser -> UUID -> UUID -> MerchStockRequest -> AppM Value
updateVariantStock user storeId variantId MerchStockRequest{..} = do
  requireStorePermission user storeId "stock"
  when (msqStockOnHand < 0 || msqReorderThreshold < 0 || msqVersion < 1) $
    throwError (badRequest "Stock and reorderThreshold must be non-negative; version must be positive")
  updated <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_product_variant variant SET stock_on_hand=?,reorder_threshold=?,active=?,updated_at=now(),version=version+1\
      \ WHERE variant.store_id=?::uuid AND variant.id=?::uuid AND variant.version=?\
      \ AND (variant.stock_mode='made_to_order' OR ?>=variant.stock_reserved+variant.stock_sold)\
      \ AND EXISTS(SELECT 1 FROM merch_product product WHERE product.id=variant.product_id AND product.status<>'archived')\
      \ RETURNING variant.product_id::text,jsonb_build_object('id',variant.id,'sku',variant.sku,'name',variant.name,'stockMode',variant.stock_mode,'stockOnHand',variant.stock_on_hand,'stockReserved',variant.stock_reserved,'stockSold',variant.stock_sold,'reorderThreshold',variant.reorder_threshold,'active',variant.active,'version',variant.version)"
      [ PersistInt64 (fromIntegral msqStockOnHand), PersistInt64 (fromIntegral msqReorderThreshold)
      , PersistBool msqActive, PersistText (uuidText storeId), PersistText (uuidText variantId)
      , PersistInt64 msqVersion, PersistInt64 (fromIntegral msqStockOnHand)
      ] :: SqlPersistT IO [(Single Text,Single CMS.AesonValue)])
    case rows of
      [(Single productId,Single value)] -> do
        rawExecute
          "UPDATE merch_product product SET status='sold_out',updated_at=now(),version=version+1 WHERE product.id=?::uuid AND product.status='published' AND NOT EXISTS(SELECT 1 FROM merch_product_variant candidate WHERE candidate.product_id=product.id AND candidate.active AND (candidate.stock_mode='made_to_order' OR candidate.stock_on_hand-candidate.stock_reserved-candidate.stock_sold>0))"
          [PersistText productId]
        rawExecute
          "UPDATE merch_product product SET status='published',updated_at=now(),version=version+1 WHERE product.id=?::uuid AND product.status='sold_out' AND EXISTS(SELECT 1 FROM merch_product_variant candidate WHERE candidate.product_id=product.id AND candidate.active AND (candidate.stock_mode='made_to_order' OR candidate.stock_on_hand-candidate.stock_reserved-candidate.stock_sold>0))"
          [PersistText productId]
        appendMerchAudit user "seller" (Just storeId) "variant.stock_updated" "variant" (uuidText variantId)
          (object ["stockOnHand" .= msqStockOnHand, "reorderThreshold" .= msqReorderThreshold, "active" .= msqActive])
        pure (Just (CMS.unAesonValue value))
      _ -> pure Nothing
  maybe (throwError (conflict "Variant changed, is archived, or stock is below sold and reserved units")) pure updated

listSellerOrders :: AuthedUser -> UUID -> Maybe Text -> AppM [Value]
listSellerOrders user storeId rawStatus = do
  requireStorePermission user storeId "orders"
  financeAllowed <- hasStorePermission user storeId "finance"
  status <- validatedSellerOrderStatus rawStatus
  jsonRows
    "SELECT jsonb_strip_nulls(jsonb_build_object('id',order_record.id,'orderNumber',order_record.order_number,'customerName',order_record.customer_name,'customerEmail',order_record.customer_email,'customerPhone',order_record.customer_phone,'recipient',order_record.recipient_snapshot,'shippingMethod',order_record.shipping_method,'currency',order_record.currency,'productSubtotalMinor',order_record.product_subtotal_minor,'taxMinor',order_record.tax_minor,'shippingMinor',order_record.shipping_minor,'totalMinor',order_record.total_minor,'tdfCommissionMinor',CASE WHEN ?::boolean THEN order_record.tdf_commission_minor ELSE NULL END,'sellerNetMinor',CASE WHEN ?::boolean THEN order_record.seller_net_minor ELSE NULL END,'processorFeeMinor',CASE WHEN ?::boolean AND order_record.processor_fee_status<>'unknown' THEN order_record.processor_fee_minor ELSE NULL END,'processorFeeStatus',CASE WHEN ?::boolean THEN order_record.processor_fee_status ELSE NULL END,'commercialStatus',order_record.commercial_status,'paymentStatus',order_record.payment_status,'fulfillmentStatus',order_record.fulfillment_status,'refundStatus',order_record.refund_status,'disputeStatus',order_record.dispute_status,'settlementStatus',order_record.settlement_status,'createdAt',order_record.created_at,'lines',(SELECT jsonb_agg(jsonb_build_object('quantity',line.quantity,'product',line.product_snapshot,'variant',line.variant_snapshot) ORDER BY line.line_number) FROM merch_order_line line WHERE line.order_id=order_record.id))) FROM merch_order order_record WHERE order_record.store_id=?::uuid AND (?::text IS NULL OR order_record.fulfillment_status=?::text) ORDER BY order_record.created_at DESC,order_record.id"
    (replicate 4 (PersistBool financeAllowed) <> [PersistText (uuidText storeId),optionalText status,optionalText status])

validatedSellerOrderStatus :: Maybe Text -> AppM (Maybe Text)
validatedSellerOrderStatus Nothing = pure Nothing
validatedSellerOrderStatus (Just raw) = do
  let status = T.toLower (T.strip raw)
      supported = ["pending","preparing","ready_for_pickup","shipped","delivered","return_requested","returned","problem","cancelled"]
  unless (status `elem` supported) $ throwError (badRequest "Unsupported fulfillment status")
  pure (Just status)

issueStatuses :: [Text]
issueStatuses = ["open","seller_review","staff_review","awaiting_buyer","resolved","rejected","cancelled"]

validatedIssueStatus :: Maybe Text -> AppM (Maybe Text)
validatedIssueStatus Nothing = pure Nothing
validatedIssueStatus (Just raw) = do
  let status = T.toLower (T.strip raw)
  unless (status `elem` issueStatuses) $ throwError (badRequest "Unsupported issue status")
  pure (Just status)

issueOperationalSql :: Text
issueOperationalSql =
  "SELECT jsonb_strip_nulls(jsonb_build_object('id',issue.id,'storeId',order_record.store_id,'orderId',order_record.id,'orderNumber',order_record.order_number,'storeName',store.display_name,'customerName',order_record.customer_name,'customerEmail',order_record.customer_email,'issueType',issue.issue_type,'status',issue.status,'message',issue.public_message,'resolution',issue.resolution,'internalNotes',issue.internal_notes,'currency',order_record.currency,'totalMinor',order_record.total_minor,'refundedMinor',order_record.refunded_minor,'paymentStatus',order_record.payment_status,'refundStatus',order_record.refund_status,'disputeStatus',order_record.dispute_status,'settlementStatus',order_record.settlement_status,'createdAt',issue.created_at,'updatedAt',issue.updated_at,'closedAt',issue.closed_at)) FROM merch_order_issue issue JOIN merch_order order_record ON order_record.id=issue.order_id JOIN merch_store store ON store.id=order_record.store_id"

listSellerIssues :: AuthedUser -> UUID -> Maybe Text -> AppM [Value]
listSellerIssues user storeId rawStatus = do
  requireStorePermission user storeId "orders"
  status <- validatedIssueStatus rawStatus
  jsonRows
    (issueOperationalSql <> " WHERE order_record.store_id=?::uuid AND (?::text IS NULL OR issue.status=?::text) ORDER BY CASE WHEN issue.status IN ('open','seller_review','staff_review','awaiting_buyer') THEN 0 ELSE 1 END,issue.updated_at,issue.id")
    [PersistText (uuidText storeId),optionalText status,optionalText status]

updateSellerIssue :: AuthedUser -> UUID -> UUID -> MerchIssueTriageRequest -> AppM Value
updateSellerIssue user storeId issueId request = do
  requireStorePermission user storeId "orders"
  updateIssue user "seller" (Just storeId) issueId request

listAdminIssues :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminIssues user rawStatus = do
  requireAdmin user
  status <- validatedIssueStatus rawStatus
  jsonRows
    (issueOperationalSql <> " WHERE (?::text IS NULL OR issue.status=?::text) ORDER BY CASE WHEN issue.status IN ('open','seller_review','staff_review','awaiting_buyer') THEN 0 ELSE 1 END,issue.updated_at,issue.id")
    [optionalText status,optionalText status]

updateAdminIssue :: AuthedUser -> UUID -> MerchIssueTriageRequest -> AppM Value
updateAdminIssue user issueId request = do
  requireAdmin user
  updateIssue user "staff" Nothing issueId request

refundStatuses :: [Text]
refundStatuses = ["requested","approved","processing","succeeded","failed","cancelled"]

validatedRefundStatus :: Maybe Text -> AppM (Maybe Text)
validatedRefundStatus Nothing = pure Nothing
validatedRefundStatus (Just raw) = do
  let status = T.toLower (T.strip raw)
  unless (status `elem` refundStatuses) $ throwError (badRequest "Unsupported refund status")
  pure (Just status)

listAdminRefunds :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminRefunds user rawStatus = do
  requireAdmin user
  requireFeature "merch.refunds"
  status <- validatedRefundStatus rawStatus
  jsonRows
    (refundSelectSql <> " WHERE (?::text IS NULL OR refund.status=?::text) ORDER BY refund.created_at DESC,refund.id")
    [optionalText status,optionalText status]

createAdminRefund
  :: AuthedUser
  -> UUID
  -> Maybe Text
  -> MerchRefundRequest
  -> AppM Value
createAdminRefund user orderId rawIdempotency MerchRefundRequest{..} = do
  requireAdmin user
  requireFeature "merch.refunds"
  idempotency <- requireRefundIdempotencyKey rawIdempotency
  reason <- either (throwError . badRequest) pure (Refund.validateRefundReason mreReasonCode)
  note <- traverse (requiredSafeText "note" 2000) mreNote
  paymentRows <- runDB (rawSql
    "SELECT checkout.id::text,attempt.id::text,attempt.provider,attempt.environment,\
    \ attempt.merchant_account_ref,checkout.currency,checkout.paid_minor,checkout.refunded_minor,\
    \ coalesce((SELECT sum(other.amount_minor) FROM commerce_refund other\
    \   WHERE other.checkout_id=checkout.id AND other.status IN ('requested','approved','processing')\
    \   AND NOT (other.payment_attempt_id=attempt.id AND other.idempotency_key=?)),0)\
    \ FROM merch_order order_record\
    \ JOIN commerce_checkout_session checkout ON checkout.id=order_record.checkout_id\
    \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
    \ WHERE order_record.id=?::uuid AND checkout.domain_type='merch_order'\
    \   AND checkout.domain_order_id=order_record.id::text AND attempt.status='succeeded'\
    \ ORDER BY attempt.updated_at DESC,attempt.id"
    [PersistText idempotency,PersistText (uuidText orderId)]
    :: SqlPersistT IO
      [(Single Text,Single Text,Single Text,Single Text,Single Text,Single Text,
        Single Int64,Single Int64,Single Int64)])
  (checkoutId,attemptId,providerText,environmentText,merchantRef,currency,paidMinor,refundedMinor,reservedMinor) <-
    case paymentRows of
      [(Single checkout,Single attempt,Single provider,Single environment,Single merchant,
        Single storedCurrency,Single paid,Single refunded,Single reserved)] ->
          pure (checkout,attempt,provider,environment,merchant,storedCurrency,paid,refunded,reserved)
      [] -> throwError (conflict "Refund requires exactly one verified successful payment attempt")
      _ -> throwError (conflict "Refund payment binding is ambiguous and requires reconciliation")
  provider <- maybe (throwError (conflict "Refund provider is not supported by the canonical refund ledger")) pure
    (merchRefundProvider providerText)
  environment <- maybe (throwError (conflict "Refund environment is not supported")) pure
    (merchRefundEnvironment environmentText)
  let remainingMinor = paidMinor - refundedMinor - reservedMinor
      requestedMinor = fromMaybe remainingMinor mreAmountMinor
  when (requestedMinor <= 0 || requestedMinor > remainingMinor) $
    throwError (conflict "Refund amount exceeds the unreserved verified payment balance")
  lineRows <- runDB (rawSql
    "SELECT item.id::text,item.total_minor-coalesce(sum(allocation.amount_minor)\
    \ FILTER (WHERE prior.status IN ('requested','approved','processing','succeeded')\
    \ AND NOT (prior.payment_attempt_id=?::uuid AND prior.idempotency_key=?)),0) AS available_minor\
    \ FROM commerce_checkout_line_item item\
    \ LEFT JOIN commerce_refund_allocation allocation ON allocation.line_item_id=item.id\
    \ LEFT JOIN commerce_refund prior ON prior.id=allocation.refund_id\
    \ WHERE item.checkout_id=?::uuid GROUP BY item.id,item.line_number,item.total_minor\
    \ ORDER BY item.line_number,item.id"
    [PersistText attemptId,PersistText idempotency,PersistText checkoutId]
    :: SqlPersistT IO [(Single Text,Single Int64)])
  allocations <- either (throwError . conflict) pure $ allocateRefundAcrossLines requestedMinor
    [(lineId,available) | (Single lineId,Single available) <- lineRows]
  now <- liftIO getCurrentTime
  let requestFingerprint = hashText (jsonText (object
        [ "orderId" .= orderId, "issueId" .= mreIssueId, "amountMinor" .= requestedMinor
        , "reasonCode" .= reason, "note" .= note
        , "allocations" .= [object ["lineItemId" .= Refund.raLineItemId allocation,
            "amountMinor" .= Refund.raAmountMinor allocation] | allocation <- allocations]
        ]))
      creation = Refund.RefundCreation
        { Refund.rcCheckout = Checkout.CheckoutReference checkoutId
        , Refund.rcPaymentAttempt = Checkout.PaymentAttemptReference attemptId
        , Refund.rcProvider = provider
        , Refund.rcEnvironment = environment
        , Refund.rcMerchantRef = merchantRef
        , Refund.rcAmountMinor = requestedMinor
        , Refund.rcCurrency = currency
        , Refund.rcReasonCode = reason
        , Refund.rcIdempotencyKey = idempotency
        , Refund.rcRequestedBy = currentPartyId user
        , Refund.rcCreatedAt = now
        }
  result <- runFinancialDB $ do
    issueRows <- (rawSql
      "SELECT issue.issue_type,issue.status,reason.requires_note\
      \ FROM merch_order_issue issue\
      \ JOIN commerce_refund_reason_code reason ON reason.reason_code=? AND reason.active\
      \ WHERE issue.id=?::uuid AND issue.order_id=?::uuid\
      \   AND issue.issue_type IN ('cancellation','return','refund','damaged','missing','fraud')\
      \ FOR UPDATE OF issue"
      [PersistText reason,PersistText (uuidText mreIssueId),PersistText (uuidText orderId)]
      :: SqlPersistT IO [(Single Text,Single Text,Single Bool)])
    case issueRows of
      [(Single _,Single "staff_review",Single requiresNote)]
        | not requiresNote || maybe False ((>=10) . T.length . T.strip) note -> do
            refundResult <- Refund.requestAllocatedRefund creation allocations
            case refundResult of
              Left message -> pure (Left message)
              Right record -> do
                inserted <- (rawSql
                  "INSERT INTO merch_refund_case(refund_id,order_id,issue_id,request_note,request_sha256,created_by)\
                  \ VALUES(?::uuid,?::uuid,?::uuid,?,?,?) ON CONFLICT(refund_id) DO NOTHING\
                  \ RETURNING TRUE"
                  [ PersistText (Refund.refundReferenceId (Refund.rrReference record))
                  , PersistText (uuidText orderId),PersistText (uuidText mreIssueId),optionalText note
                  , PersistText requestFingerprint,PersistInt64 (currentPartyId user)
                  ] :: SqlPersistT IO [Single Bool])
                case inserted of
                  [Single True] -> do
                    appendMerchAudit user "staff" Nothing "refund.requested" "refund"
                      (Refund.refundReferenceId (Refund.rrReference record))
                      (object ["orderId" .= orderId,"issueId" .= mreIssueId,
                        "amountMinor" .= requestedMinor,"currency" .= currency])
                    pure (Right record)
                  [] -> do
                    replay <- (rawSql
                      "SELECT TRUE FROM merch_refund_case WHERE refund_id=?::uuid AND order_id=?::uuid\
                      \ AND issue_id=?::uuid AND request_sha256=?"
                      [ PersistText (Refund.refundReferenceId (Refund.rrReference record))
                      , PersistText (uuidText orderId),PersistText (uuidText mreIssueId)
                      , PersistText requestFingerprint
                      ] :: SqlPersistT IO [Single Bool])
                    pure $ if replay == [Single True]
                      then Right record
                      else Left "Refund Idempotency-Key conflicts with another support case request"
                  _ -> pure (Left "Refund case idempotency state is ambiguous")
      [(Single _,Single _,Single _)] -> pure (Left "Refund requires a financial support case in staff review")
      [] -> pure (Left "Refund reason or financial support case is not eligible")
      _ -> pure (Left "Refund support case binding is ambiguous")
  record <- either (throwError . conflict) pure result
  loadAdminRefund (Refund.refundReferenceId (Refund.rrReference record))

reviewAdminRefund :: AuthedUser -> UUID -> MerchRefundReviewRequest -> AppM Value
reviewAdminRefund user refundId MerchRefundReviewRequest{..} = do
  requireAdmin user
  requireFeature "merch.refunds"
  let decision = T.toLower (T.strip mrvDecision)
  unless (decision `elem` ["approve","cancel"]) $
    throwError (badRequest "Refund decision must be approve or cancel")
  reviewNote <- requiredSafeText "reviewNote" 2000 mrvReviewNote
  when (T.length reviewNote < 10) $
    throwError (badRequest "Refund review note must contain at least 10 characters")
  now <- liftIO getCurrentTime
  let reference = Refund.RefundReference (uuidText refundId)
  result <- runFinancialDB $ do
    linked <- (rawSql
      "SELECT case_record.order_id::text,order_record.store_id::text\
      \ FROM merch_refund_case case_record\
      \ JOIN merch_order order_record ON order_record.id=case_record.order_id\
      \ JOIN commerce_refund refund ON refund.id=case_record.refund_id\
      \ WHERE case_record.refund_id=?::uuid AND order_record.checkout_id=refund.checkout_id\
      \ FOR UPDATE OF case_record"
      [PersistText (uuidText refundId)] :: SqlPersistT IO [(Single Text,Single Text)])
    case linked of
      [(Single orderText,Single storeText)] -> do
        transition <- if decision == "approve"
          then Refund.approveRefundRequest reference (currentPartyId user) now
          else Refund.cancelRefundRequest reference (currentPartyId user) now
        case transition of
          Left message -> pure (Left message)
          Right (_,changed) -> do
            when changed $ appendMerchAudit user "staff" (UUID.fromText storeText)
              (if decision == "approve" then "refund.approved" else "refund.cancelled")
              "refund" (uuidText refundId)
              (object ["orderId" .= orderText,"reviewNote" .= reviewNote,
                "executed" .= False])
            pure (Right ())
      [] -> pure (Left "Merch refund was not found")
      _ -> pure (Left "Merch refund binding is ambiguous")
  either (throwError . conflict) pure result
  loadAdminRefund (uuidText refundId)

listAdminDisputes :: AuthedUser -> AppM [Value]
listAdminDisputes user = do
  requireAdmin user
  requireFeature "merch.disputes"
  jsonRows
    "SELECT jsonb_strip_nulls(jsonb_build_object('id',dispute.id,'orderId',order_record.id,\
    \ 'orderNumber',order_record.order_number,'storeId',store.id,'storeName',store.display_name,\
    \ 'providerDisputeId',dispute.provider_dispute_id,'kind',dispute.kind,'status',dispute.status,\
    \ 'amountMinor',dispute.amount_minor,'currency',dispute.currency,'reasonCode',dispute.reason_code,\
    \ 'openedAt',dispute.opened_at,'dueAt',dispute.due_at,'closedAt',dispute.closed_at,\
    \ 'readOnly',TRUE)) FROM commerce_dispute dispute\
    \ JOIN merch_order order_record ON order_record.checkout_id=dispute.checkout_id\
    \ JOIN merch_store store ON store.id=order_record.store_id\
    \ ORDER BY CASE WHEN dispute.closed_at IS NULL THEN 0 ELSE 1 END,dispute.due_at NULLS LAST,dispute.opened_at,dispute.id"
    []

loadAdminRefund :: Text -> AppM Value
loadAdminRefund refundId = jsonOne err404
  (refundSelectSql <> " WHERE refund.id=?::uuid") [PersistText refundId]

requireRefundIdempotencyKey :: Maybe Text -> AppM Text
requireRefundIdempotencyKey raw = do
  key <- requiredSafeText "Idempotency-Key" 128 (fromMaybe "" raw)
  when (T.length key < 16) $
    throwError (badRequest "Refund Idempotency-Key must contain 16 to 128 characters")
  pure key

merchRefundProvider :: Text -> Maybe Checkout.PaymentProvider
merchRefundProvider raw = case T.toLower (T.strip raw) of
  "datafast" -> Just Checkout.ProviderDatafast
  "paypal" -> Just Checkout.ProviderPayPal
  "stripe" -> Just Checkout.ProviderStripe
  "bank_transfer" -> Just Checkout.ProviderBankTransfer
  "cash" -> Just Checkout.ProviderCash
  "pos" -> Just Checkout.ProviderPos
  _ -> Nothing

merchRefundEnvironment :: Text -> Maybe Checkout.CheckoutEnvironment
merchRefundEnvironment raw = case T.toLower (T.strip raw) of
  "sandbox" -> Just Checkout.CheckoutSandbox
  "production" -> Just Checkout.CheckoutProduction
  _ -> Nothing

allocateRefundAcrossLines
  :: Int64
  -> [(Text,Int64)]
  -> Either Text [Refund.RefundAllocation]
allocateRefundAcrossLines requested rows
  | requested <= 0 = Left "Refund amount must be positive"
  | toInteger requested > sum (map (toInteger . max 0 . snd) rows) =
      Left "Refund amount exceeds the remaining immutable line balances"
  | otherwise = Right (go requested rows)
  where
    go 0 _ = []
    go _ [] = []
    go remaining ((lineId,available):rest)
      | available <= 0 = go remaining rest
      | otherwise =
          let amount = min remaining available
          in Refund.RefundAllocation lineId amount : go (remaining-amount) rest

updateIssue :: AuthedUser -> Text -> Maybe UUID -> UUID -> MerchIssueTriageRequest -> AppM Value
updateIssue user actorType expectedStore issueId MerchIssueTriageRequest{..} = do
  let target = T.toLower (T.strip mitStatus)
      isTerminal = target `elem` ["resolved","rejected","cancelled"]
  unless (target `elem` issueStatuses) $ throwError (badRequest "Unsupported issue status")
  publicResponse <- traverse (requiredSafeText "publicResponse" 5000) mitPublicResponse
  internalNotes <- traverse (requiredSafeText "internalNotes" 5000) mitInternalNotes
  when (isTerminal && maybe True ((<10) . T.length) publicResponse) $
    throwError (badRequest "A public response of at least 10 characters is required to close an issue")
  current <- runDB (rawSql
    "SELECT issue.issue_type,issue.status,order_record.store_id::text FROM merch_order_issue issue JOIN merch_order order_record ON order_record.id=issue.order_id WHERE issue.id=?::uuid AND (?::uuid IS NULL OR order_record.store_id=?::uuid)"
    [PersistText (uuidText issueId),optionalUuid expectedStore,optionalUuid expectedStore]
    :: SqlPersistT IO [(Single Text,Single Text,Single Text)])
  (issueType,fromStatus,storeId) <- case current of
    [(Single kind,Single status,Single rawStore)] -> case UUID.fromText rawStore of
      Just parsed -> pure (kind,status,parsed)
      Nothing -> throwError err500 { errBody = "Issue store invariant violated" }
    _ -> throwError err404
  let allowed = if actorType == "staff"
        then validStaffIssueTransition fromStatus target
        else validSellerIssueTransition issueType fromStatus target
  unless allowed $ throwError (conflict "Issue transition is not allowed for this role or issue type")
  updated <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_order_issue issue SET status=?,resolution=coalesce(?,resolution),internal_notes=coalesce(?,internal_notes),closed_at=CASE WHEN ? IN ('resolved','rejected','cancelled') THEN now() ELSE NULL END,updated_at=now() FROM merch_order order_record,merch_store store WHERE issue.id=?::uuid AND issue.status=? AND order_record.id=issue.order_id AND order_record.store_id=?::uuid AND store.id=order_record.store_id RETURNING jsonb_strip_nulls(jsonb_build_object('id',issue.id,'storeId',order_record.store_id,'orderId',order_record.id,'orderNumber',order_record.order_number,'storeName',store.display_name,'customerName',order_record.customer_name,'customerEmail',order_record.customer_email,'issueType',issue.issue_type,'status',issue.status,'message',issue.public_message,'resolution',issue.resolution,'internalNotes',issue.internal_notes,'currency',order_record.currency,'totalMinor',order_record.total_minor,'refundedMinor',order_record.refunded_minor,'paymentStatus',order_record.payment_status,'refundStatus',order_record.refund_status,'disputeStatus',order_record.dispute_status,'settlementStatus',order_record.settlement_status,'createdAt',issue.created_at,'updatedAt',issue.updated_at,'closedAt',issue.closed_at))"
      [PersistText target,optionalText publicResponse,optionalText internalNotes,PersistText target,PersistText (uuidText issueId),PersistText fromStatus,PersistText (uuidText storeId)]
      :: SqlPersistT IO [Single CMS.AesonValue])
    case rows of
      [Single value] -> do
        appendMerchAudit user actorType (Just storeId) "order_issue.status_changed" "order_issue" (uuidText issueId)
          (object ["from" .= fromStatus, "to" .= target, "issueType" .= issueType, "hasPublicResponse" .= (publicResponse /= Nothing), "hasInternalNotes" .= (internalNotes /= Nothing)])
        pure (Just (CMS.unAesonValue value))
      _ -> pure Nothing
  maybe (throwError (conflict "Issue changed concurrently; reload and retry")) pure updated

updateFulfillment :: AuthedUser -> UUID -> UUID -> MerchFulfillmentRequest -> AppM Value
updateFulfillment user storeId orderId MerchFulfillmentRequest{..} = do
  requireStorePermission user storeId "fulfillment"
  current <- runDB (rawSql
    "SELECT fulfillment_status,payment_status,shipping_method FROM merch_order WHERE id=?::uuid AND store_id=?::uuid FOR UPDATE"
    [PersistText (uuidText orderId),PersistText (uuidText storeId)]
    :: SqlPersistT IO [(Single Text,Single Text,Single Text)])
  (old,payment,shippingMethod) <- case current of [row] -> pure row; _ -> throwError err404
  let new = T.toLower (T.strip mfrStatus)
  unless (new `elem` ["preparing","ready_for_pickup","shipped","delivered","problem","return_requested","returned"]) $
    throwError (badRequest "Unsupported seller fulfillment status; cancellations and refunds require an issue and independent review")
  unless (validFulfillmentTransition (unSingle old) new) $ throwError (conflict "Fulfillment status transition is not allowed")
  when (new `elem` ["preparing","ready_for_pickup","shipped","delivered"] && unSingle payment /= "paid") $
    throwError (conflict "Paid status must be server-verified before fulfillment advances")
  when (new == "ready_for_pickup" && unSingle shippingMethod /= "coordinated_pickup") $
    throwError (conflict "Only pickup orders can be marked ready for pickup")
  when (new == "shipped" && (unSingle shippingMethod /= "national_shipping" || mfrCarrier == Nothing || mfrTrackingNumber == Nothing)) $
    throwError (badRequest "Carrier and tracking number are required before marking a shipped order")
  forM_ mfrCarrier $ \value -> do
    _ <- requiredSafeText "carrier" 120 value
    pure ()
  forM_ mfrTrackingNumber $ \value -> do
    _ <- requiredSafeText "trackingNumber" 200 value
    pure ()
  forM_ mfrTrackingUrl $ \value ->
    unless ("https://" `T.isPrefixOf` T.toLower value && T.length value <= 500 && not (T.any isControl value)) $
      throwError (badRequest "trackingUrl must be a safe HTTPS URL")
  runDB $ do
    rawExecute "UPDATE merch_order SET fulfillment_status=?,updated_at=now(),completed_at=CASE WHEN ?='delivered' THEN now() ELSE completed_at END WHERE id=?::uuid AND store_id=?::uuid"
      [PersistText new,PersistText new,PersistText (uuidText orderId),PersistText (uuidText storeId)]
    rawExecute "INSERT INTO merch_fulfillment_event(order_id,event_type,from_status,to_status,actor_party_id,public_note,private_note) VALUES(?::uuid,?,?,?, ?,?,?)"
      [PersistText (uuidText orderId),PersistText (fulfillmentEvent new),PersistText (unSingle old),PersistText new,PersistInt64 (currentPartyId user),optionalText mfrPublicNote,optionalText mfrPrivateNote]
    when (new == "shipped") $ rawExecute
      "INSERT INTO merch_shipment(order_id,carrier,tracking_number,tracking_url,status,shipped_at,created_by) VALUES(?::uuid,?,?,?,'shipped',now(),?)"
      [PersistText (uuidText orderId),optionalText mfrCarrier,optionalText mfrTrackingNumber,optionalText mfrTrackingUrl,PersistInt64 (currentPartyId user)]
    appendMerchAudit user "seller" (Just storeId) "order.fulfillment_changed" "order" (uuidText orderId)
      (object ["from" .= unSingle old, "to" .= new])
  jsonOne err404 "SELECT jsonb_build_object('id',id,'orderNumber',order_number,'paymentStatus',payment_status,'fulfillmentStatus',fulfillment_status,'updatedAt',updated_at) FROM merch_order WHERE id=?::uuid" [PersistText (uuidText orderId)]
  where
    unSingle (Single value) = value
    fulfillmentEvent status = case status of
      "preparing" -> "preparation_started"
      "ready_for_pickup" -> "pickup_ready"
      "shipped" -> "shipped"
      "delivered" -> "delivered"
      "problem" -> "problem_reported"
      "cancelled" -> "cancelled"
      "return_requested" -> "return_requested"
      "returned" -> "returned"
      _ -> "problem_reported"

listAdminStores :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminStores user rawStatus = do
  requireAdmin user
  jsonRows
    "SELECT jsonb_build_object('id',store.id,'profileId',store.directory_profile_id,'profileName',profile.public_name,'slug',store.slug,'displayName',store.display_name,'applicationStatus',store.application_status,'operationalStatus',store.operational_status,'applicationNote',store.application_note,'requestedAt',store.requested_at,'reviewedAt',store.reviewed_at,'reviewerNotes',store.reviewer_notes) FROM merch_store store JOIN directory_profile profile ON profile.id=store.directory_profile_id WHERE (?::text IS NULL OR store.application_status=?::text) ORDER BY store.requested_at,store.id"
    [optionalText rawStatus,optionalText rawStatus]

reviewStore :: AuthedUser -> UUID -> MerchStoreReviewRequest -> AppM Value
reviewStore user storeId MerchStoreReviewRequest{..} = do
  requireAdmin user
  let decision = T.toLower (T.strip msrDecision)
  unless (decision `elem` ["approve","reject","suspend","reactivate"]) $ throwError (badRequest "Unsupported store decision")
  notes <- requiredSafeText "reviewerNotes" 2000 msrReviewerNotes
  commissionReason <- traverse (requiredSafeText "commissionReason" 500) msrCommissionReason
  when (decision == "approve" && maybe False (\bps -> bps < 0 || bps > 10000) msrCommissionBps) $
    throwError (badRequest "commissionBps must be between 0 and 10000")
  when (decision /= "approve" && msrCommissionBps /= Nothing) $
    throwError (badRequest "A commission override may only be set while approving a store")
  when (msrCommissionBps /= Nothing && maybe True T.null commissionReason) $
    throwError (badRequest "commissionReason is required for a commission override")
  transitioned <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_store SET application_status=CASE WHEN ?='approve' THEN 'approved' WHEN ?='reject' THEN 'rejected' ELSE application_status END,operational_status=CASE WHEN ? IN ('approve','reactivate') THEN 'active' WHEN ?='suspend' THEN 'suspended' WHEN ?='reject' THEN 'inactive' ELSE operational_status END,reviewer_notes=?,reviewed_by=?,reviewed_at=CASE WHEN ? IN ('approve','reject') THEN now() ELSE reviewed_at END,activated_at=CASE WHEN ? IN ('approve','reactivate') THEN coalesce(activated_at,now()) ELSE activated_at END,suspended_at=CASE WHEN ?='suspend' THEN now() ELSE NULL END,suspension_reason=CASE WHEN ?='suspend' THEN ? ELSE NULL END,updated_at=now(),version=version+1 WHERE id=?::uuid AND ((? IN ('approve','reject') AND application_status='requested') OR (?='suspend' AND application_status='approved' AND operational_status='active') OR (?='reactivate' AND application_status='approved' AND operational_status='suspended')) RETURNING TRUE"
      [ PersistText decision,PersistText decision,PersistText decision,PersistText decision,PersistText decision
      , PersistText notes,PersistInt64 (currentPartyId user),PersistText decision,PersistText decision
      , PersistText decision,PersistText decision,PersistText notes,PersistText (uuidText storeId)
      , PersistText decision,PersistText decision,PersistText decision
      ] :: SqlPersistT IO [Single Bool])
    case rows of
      [Single True] -> do
        forM_ msrCommissionBps $ \bps -> do
          rawExecute "UPDATE merch_commission_policy SET effective_until=now() WHERE store_id=?::uuid AND effective_until IS NULL" [PersistText (uuidText storeId)]
          rawExecute "INSERT INTO merch_commission_policy(store_id,commission_bps,reason,approved_by) VALUES(?::uuid,?,?,?)"
            [PersistText (uuidText storeId),PersistInt64 (fromIntegral bps),PersistText (fromMaybe notes commissionReason),PersistInt64 (currentPartyId user)]
        appendMerchAudit user "staff" (Just storeId) "store.reviewed" "store" (uuidText storeId)
          (object ["decision" .= decision, "commissionBps" .= msrCommissionBps])
        pure True
      _ -> pure False
  unless transitioned $ throwError (conflict "Store review transition is not allowed")
  loadManagedStore (uuidText storeId)

listAdminProducts :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminProducts user rawStatus = do
  requireAdmin user
  jsonRows
    "SELECT jsonb_build_object('id',product.id,'storeId',product.store_id,'storeName',store.display_name,'slug',product.slug,'name',product.name,'category',product.category,'status',product.status,'submittedAt',product.submitted_at,'imagesReady',EXISTS(SELECT 1 FROM merch_product_image image WHERE image.product_id=product.id AND image.scan_status='clean' AND image.deleted_at IS NULL),'variantCount',(SELECT count(*) FROM merch_product_variant variant WHERE variant.product_id=product.id AND variant.active)) FROM merch_product product JOIN merch_store store ON store.id=product.store_id WHERE (?::text IS NULL OR product.status=?::text) ORDER BY product.submitted_at NULLS LAST,product.id"
    [optionalText rawStatus,optionalText rawStatus]

reviewProduct :: AuthedUser -> UUID -> MerchStatusRequest -> AppM Value
reviewProduct user productId MerchStatusRequest{..} = do
  requireAdmin user
  let decision = T.toLower (T.strip mstStatus)
  unless (decision `elem` ["published","rejected"] && validProductTransition "pending_review" decision) $
    throwError (badRequest "Product review decision is not supported")
  when (decision == "rejected" && maybe True ((<5) . T.length . T.strip) mstReason) $
    throwError (badRequest "A rejection reason of at least 5 characters is required")
  normalizedReason <- traverse (requiredSafeText "reason" 2000) mstReason
  transitioned <- runDB $ do
    rows <- (rawSql
      "UPDATE merch_product SET status=?,reviewed_by=?,reviewed_at=now(),published_at=CASE WHEN ?='published' THEN coalesce(published_at,now()) ELSE published_at END,rejection_reason=CASE WHEN ?='rejected' THEN ? ELSE NULL END,updated_at=now(),version=version+1 WHERE id=?::uuid AND status='pending_review' RETURNING TRUE"
      [PersistText decision,PersistInt64 (currentPartyId user),PersistText decision,PersistText decision,optionalText normalizedReason,PersistText (uuidText productId)]
      :: SqlPersistT IO [Single Bool])
    case rows of
      [Single True] -> do
        when (decision == "published") $ rawExecute
          "UPDATE merch_product_image SET moderation_status='allowed' WHERE product_id=?::uuid AND scan_status='clean' AND moderation_status='pending'"
          [PersistText (uuidText productId)]
        appendMerchAudit user "staff" Nothing "product.reviewed" "product" (uuidText productId)
          (object ["from" .= ("pending_review" :: Text), "to" .= decision, "reason" .= normalizedReason])
        pure True
      _ -> pure False
  unless transitioned $ throwError (conflict "Product review transition is not allowed")
  loadProduct (uuidText productId)

createSettlement :: AuthedUser -> MerchSettlementRequest -> AppM Value
createSettlement user MerchSettlementRequest{..} = do
  requireAdmin user
  when (null mseOrderIds || length mseOrderIds > 1000) $ throwError (badRequest "Settlement requires 1 to 1000 orders")
  periodStart <- maybe (throwError (badRequest "periodStart must be an ISO date")) pure
    (iso8601ParseM (T.unpack msePeriodStart) :: Maybe Day)
  periodEnd <- maybe (throwError (badRequest "periodEnd must be an ISO date")) pure
    (iso8601ParseM (T.unpack msePeriodEnd) :: Maybe Day)
  when (periodEnd <= periodStart) $ throwError (badRequest "periodEnd must be after periodStart")
  reviewNotes <- traverse (requiredSafeText "reviewNotes" 2000) mseReviewNotes
  settlementId <- liftIO nextRandom
  -- MKT-MERCH-FEE-001: an order whose processor cost is unknown is named and refused.
  -- A fully refunded order that still nets to something (the processor cost
  -- nobody gave back) is selected too, so a later settlement carries it. While
  -- its cost is unknown it stays in the staff queue, where the cost is recorded.
  refuseUnknownProcessorFees mseOrderIds
  created <- runDB (rawSql
    "WITH selected AS (SELECT order_record.* FROM merch_order order_record WHERE order_record.id=ANY(?::uuid[]) AND order_record.processor_fee_status<>'unknown' AND order_record.store_id=?::uuid AND order_record.created_at>=?::timestamptz AND order_record.created_at<?::timestamptz AND (order_record.payment_status IN ('paid','partially_refunded') OR (order_record.payment_status='refunded' AND (order_record.processor_fee_status='unknown' OR order_record.seller_net_minor-order_record.refunded_minor+order_record.adjusted_minor<>0))) AND order_record.fulfillment_status IN ('delivered','returned') AND order_record.settlement_status IN ('not_ready','ready') AND order_record.refund_status NOT IN ('requested','approved','processing') AND order_record.dispute_status IN ('none','won') AND NOT EXISTS(SELECT 1 FROM merch_order_issue issue WHERE issue.order_id=order_record.id AND issue.issue_type IN ('cancellation','return','refund','dispute','fraud') AND issue.status IN ('open','seller_review','staff_review','awaiting_buyer')) FOR UPDATE),\
    \ totals AS (SELECT count(*) count,sum(product_subtotal_minor) gross,sum(discount_minor) discounts,sum(tax_minor) taxes,sum(shipping_minor) shipping,sum(processor_fee_minor) processor_fees,sum(tdf_commission_minor) commission,sum(refunded_minor) refunds,sum(adjusted_minor) adjustments,sum(seller_net_minor-refunded_minor+adjusted_minor) seller_net FROM selected),\
    \ inserted AS (INSERT INTO merch_settlement(id,store_id,period_start,period_end,currency,gross_product_minor,discounts_minor,taxes_minor,shipping_minor,processor_fees_minor,tdf_commission_minor,refunds_minor,adjustments_minor,seller_net_minor,status,review_notes,prepared_by) SELECT ?::uuid,?::uuid,?::timestamptz,?::timestamptz,'USD',gross,discounts,taxes,shipping,processor_fees,commission,refunds,adjustments,seller_net,'under_review',?,? FROM totals WHERE count=? RETURNING id),\
    \ linked AS (INSERT INTO merch_settlement_order(settlement_id,order_id,seller_net_minor,refund_minor,adjustment_minor) SELECT inserted.id,selected.id,selected.seller_net_minor,selected.refunded_minor,selected.adjusted_minor FROM inserted CROSS JOIN selected RETURNING order_id)\
    \ , marked AS (UPDATE merch_order SET settlement_status='under_review',updated_at=now() WHERE id IN (SELECT order_id FROM linked) RETURNING id)\
    \ SELECT jsonb_build_object('id',inserted.id,'orderCount',(SELECT count(*) FROM marked)) FROM inserted"
    [ PersistArray (map toPersistValue mseOrderIds),PersistText (uuidText mseStoreId),PersistUTCTime (readDateUtc periodStart),PersistUTCTime (readDateUtc periodEnd),PersistText (uuidText settlementId)
    , PersistText (uuidText mseStoreId),PersistText msePeriodStart,PersistText msePeriodEnd,optionalText reviewNotes
    , PersistInt64 (currentPartyId user),PersistInt64 (fromIntegral (length mseOrderIds))
    ] :: SqlPersistT IO [Single CMS.AesonValue])
  case created of
    [Single _] -> do
      runDB $ appendMerchAudit user "staff" (Just mseStoreId) "settlement.created" "settlement" (uuidText settlementId)
        (object ["orderCount" .= length mseOrderIds, "periodStart" .= msePeriodStart, "periodEnd" .= msePeriodEnd])
      loadSettlement settlementId
    _ -> throwError (conflict "Settlement orders are outside the period, ineligible, already linked, or belong to another seller")
  where
    readDateUtc day = UTCTime day 0

updateSettlementStatus :: AuthedUser -> UUID -> MerchStatusRequest -> AppM Value
updateSettlementStatus user settlementId MerchStatusRequest{..} = do
  requireAdmin user
  let status = T.toLower (T.strip mstStatus)
  unless (status `elem` ["approved","held"]) $ throwError (badRequest "Settlement can only be approved or held here; paid requires a separate evidence workflow")
  reason <- traverse (requiredSafeText "reason" 2000) mstReason
  when (status == "held" && maybe True ((<3) . T.length) reason) $
    throwError (badRequest "A hold reason of at least 3 characters is required")
  -- MKT-MERCH-PAYOUT-001: money is approved only towards details a second
  -- person has confirmed. The check and the approval share one transaction,
  -- and the check keeps the details locked until it commits, so details
  -- replaced meanwhile cannot slip under an approval.
  when (status == "approved") $ refuseSettlementWithOpenRefund settlementId
  outcome <- runDB $ do
    ready <- if status /= "approved" then pure True else (== [Single True]) <$> (rawSql
      "SELECT TRUE FROM merch_settlement settlement JOIN merch_store_payout_profile payout ON payout.store_id=settlement.store_id WHERE settlement.id=?::uuid AND payout.status='verified' FOR SHARE OF payout"
      [PersistText (uuidText settlementId)] :: SqlPersistT IO [Single Bool])
    if not ready then pure Nothing else Just <$> do
      rows <- (rawSql
        "UPDATE merch_settlement SET status=?,approved_by=CASE WHEN ?='approved' THEN ? ELSE approved_by END,approved_at=CASE WHEN ?='approved' THEN now() ELSE approved_at END,review_notes=coalesce(?,review_notes),updated_at=now() WHERE id=?::uuid AND status IN ('under_review','held') AND status<>? AND prepared_by<>? RETURNING store_id::text"
        [PersistText status,PersistText status,PersistInt64 (currentPartyId user),PersistText status,optionalText reason,PersistText (uuidText settlementId),PersistText status,PersistInt64 (currentPartyId user)]
        :: SqlPersistT IO [Single Text])
      case rows of
        [Single value] -> do
          rawExecute
            "UPDATE merch_order order_record SET settlement_status=?,updated_at=now() FROM merch_settlement_order linked WHERE linked.settlement_id=?::uuid AND order_record.id=linked.order_id AND order_record.settlement_status IN ('under_review','held')"
            [PersistText status,PersistText (uuidText settlementId)]
          appendMerchAudit user "staff" (UUID.fromText value) "settlement.status_changed" "settlement" (uuidText settlementId)
            (object ["status" .= status, "reason" .= reason])
          pure rows
        _ -> pure rows
  updated <- maybe
    (throwError (conflict "This store has no verified payout details. Verify them before approving a settlement"))
    pure outcome
  _ <- case updated of
    [Single value] -> maybe (throwError err500) pure (UUID.fromText value)
    _ -> throwError (conflict "Settlement must be under review or held, change state, and be reviewed by someone other than its preparer")
  loadSettlement settlementId

settlementStatuses :: [Text]
settlementStatuses = ["draft","under_review","approved","paid","held","reversed"]

validatedSettlementStatus :: Maybe Text -> AppM (Maybe Text)
validatedSettlementStatus Nothing = pure Nothing
validatedSettlementStatus (Just raw) = do
  let status = T.toLower (T.strip raw)
  unless (status `elem` settlementStatuses) $ throwError (badRequest "Unsupported settlement status")
  pure (Just status)

listAdminSettlements :: AuthedUser -> Maybe Text -> AppM [Value]
listAdminSettlements user rawStatus = do
  requireAdmin user
  status <- validatedSettlementStatus rawStatus
  jsonRows
    (settlementSelectSql <> " WHERE (?::text IS NULL OR settlement.status=?::text) ORDER BY settlement.created_at DESC,settlement.id")
    [optionalText status,optionalText status]

listSettlementEligibleOrders :: AuthedUser -> UUID -> AppM [Value]
listSettlementEligibleOrders user storeId = do
  requireAdmin user
  jsonRows
    "SELECT jsonb_build_object('id',order_record.id,'orderNumber',order_record.order_number,'currency',order_record.currency,'productSubtotalMinor',order_record.product_subtotal_minor,'discountMinor',order_record.discount_minor,'taxMinor',order_record.tax_minor,'shippingMinor',order_record.shipping_minor,'processorFeeMinor',order_record.processor_fee_minor,'processorFeeStatus',order_record.processor_fee_status,'tdfCommissionMinor',order_record.tdf_commission_minor,'sellerNetMinor',order_record.seller_net_minor,'refundsMinor',order_record.refunded_minor,'adjustmentsMinor',order_record.adjusted_minor,'paymentStatus',order_record.payment_status,'fulfillmentStatus',order_record.fulfillment_status,'settlementStatus',order_record.settlement_status,'createdAt',order_record.created_at) FROM merch_order order_record WHERE order_record.store_id=?::uuid AND (order_record.payment_status IN ('paid','partially_refunded') OR (order_record.payment_status='refunded' AND (order_record.processor_fee_status='unknown' OR order_record.seller_net_minor-order_record.refunded_minor+order_record.adjusted_minor<>0))) AND order_record.fulfillment_status IN ('delivered','returned') AND order_record.settlement_status IN ('not_ready','ready') AND order_record.refund_status NOT IN ('requested','approved','processing') AND order_record.dispute_status IN ('none','won') AND NOT EXISTS(SELECT 1 FROM merch_order_issue issue WHERE issue.order_id=order_record.id AND issue.issue_type IN ('cancellation','return','refund','dispute','fraud') AND issue.status IN ('open','seller_review','staff_review','awaiting_buyer')) AND NOT EXISTS(SELECT 1 FROM merch_settlement_order linked WHERE linked.order_id=order_record.id) ORDER BY order_record.created_at,order_record.id"
    [PersistText (uuidText storeId)]

recordSettlementPayment :: AuthedUser -> UUID -> Maybe Text -> MerchSettlementPaymentForm -> AppM Value
recordSettlementPayment user settlementId rawIdempotency MerchSettlementPaymentForm{..} = do
  requireAdmin user
  idempotency <- requireIdempotencyKey rawIdempotency
  paidAt <- maybe (throwError (badRequest "paidAt must be an ISO-8601 timestamp with timezone")) pure
    (iso8601ParseM (T.unpack mspfPaidAt) :: Maybe UTCTime)
  now <- liftIO getCurrentTime
  when (paidAt > addUTCTime 300 now) $ throwError (badRequest "paidAt cannot be in the future")
  externalReference <- requiredSafeText "externalReference" 160 mspfExternalReference
  when (T.length externalReference < 3) $ throwError (badRequest "externalReference must contain at least 3 characters")
  notes <- traverse (requiredSafeText "notes" 2000) mspfNotes
  sourceSize <- liftIO (getFileSize (fdPayload mspfFile))
  when (sourceSize < 1 || sourceSize > 10*1024*1024) $ throwError (badRequest "Settlement evidence must be between 1 byte and 10 MB")
  let mime = T.toLower (T.strip (fdFileCType mspfFile))
      extension = T.toLower . T.pack . takeExtension . T.unpack $ fdFileName mspfFile
      mimeMatches = (mime == "image/jpeg" && extension `elem` [".jpg",".jpeg"])
        || (mime == "image/png" && extension == ".png")
  unless mimeMatches $ throwError (badRequest "Settlement evidence MIME type and extension must match JPEG or PNG")
  sourceBytes <- liftIO (BS.readFile (fdPayload mspfFile))
  decoded <- either (const (throwError (badRequest "Settlement evidence image is invalid or unsupported"))) pure (decodeImage sourceBytes)
  let rgb = convertRGB8 decoded
      width = imageWidth rgb
      height = imageHeight rgb
  when (width < 1 || height < 1 || width > 12000 || height > 12000 || width*height > 40000000) $
    throwError (badRequest "Settlement evidence dimensions exceed the safe processing limit")
  let sourceChecksum = T.pack (show (hash sourceBytes :: Digest SHA256))
      requestFingerprint = hashText (jsonText (object
        [ "settlementId" .= settlementId, "paidAt" .= paidAt
        , "externalReference" .= externalReference, "notes" .= notes
        , "sourceChecksum" .= sourceChecksum
        ]))
  existing <- runDB (rawSql
    "SELECT request_sha256 FROM merch_settlement_payment_evidence WHERE settlement_id=?::uuid AND idempotency_key=?"
    [PersistText (uuidText settlementId),PersistText idempotency] :: SqlPersistT IO [Single Text])
  case existing of
    [Single storedFingerprint]
      | storedFingerprint == requestFingerprint -> loadSettlement settlementId
      | otherwise -> throwError (conflict "Idempotency-Key conflicts with different settlement evidence")
    [] -> persistEvidence idempotency paidAt externalReference notes requestFingerprint rgb
    _ -> throwError (conflict "Settlement evidence idempotency state is ambiguous")
  where
    persistEvidence idempotency paidAt externalReference notes requestFingerprint rgb = do
      eligible <- runDB (rawSql
        "SELECT TRUE FROM merch_settlement WHERE id=?::uuid AND status='approved' AND prepared_by<>? AND approved_at IS NOT NULL AND ?::timestamptz>=approved_at"
        [PersistText (uuidText settlementId),PersistInt64 (currentPartyId user),PersistUTCTime paidAt]
        :: SqlPersistT IO [Single Bool])
      unless (eligible == [Single True]) $
        throwError (conflict "Settlement must be approved and payment confirmed by someone other than its preparer")
      refuseSettlementWithOpenRefund settlementId
      evidenceId <- liftIO nextRandom
      configuredRoot <- liftIO (lookupEnv "MERCH_SETTLEMENT_EVIDENCE_DIR")
      environment <- liftIO featureEnvironment
      when (environment == "production" && configuredRoot == Nothing) $
        throwError err503 { errBody = "MERCH_SETTLEMENT_EVIDENCE_DIR must point to durable private storage in production" }
      let evidenceRoot = fromMaybe "uploads/merch-settlements" configuredRoot
          directory = evidenceRoot </> T.unpack (uuidText settlementId)
          fileName = T.unpack (uuidText evidenceId) <> ".jpg"
          destination = directory </> fileName
          objectKey = "merch-settlements/" <> uuidText settlementId <> "/" <> T.pack fileName
      when (null evidenceRoot) $ throwError err503 { errBody = "Private settlement evidence storage is not configured" }
      publicAssetsRoot <- asks (assetsRootDir . envConfig)
      rootResult <- liftIO (tryAny (createDirectoryIfMissing True evidenceRoot))
      either (const (throwError err500 { errBody = "Settlement evidence storage is unavailable" })) pure rootResult
      evidenceAbsolute <- liftIO (normalise <$> makeAbsolute evidenceRoot)
      assetsAbsolute <- liftIO (normalise <$> makeAbsolute publicAssetsRoot)
      evidenceCanonical <- liftIO (normalise <$> canonicalizePath evidenceAbsolute)
      assetsCanonical <- liftIO (normalise <$> canonicalizePath assetsAbsolute)
      let evidencePrefix = addTrailingPathSeparator evidenceCanonical
          assetsPrefix = addTrailingPathSeparator assetsCanonical
      when (evidenceCanonical == assetsCanonical || assetsPrefix `isPrefixOf` evidencePrefix) $
        throwError err503 { errBody = "Settlement evidence storage must be outside the public assets directory" }
      let privateDirectoryPermissions = setOwnerSearchable True . setOwnerWritable True . setOwnerReadable True $ emptyPermissions
          privateFilePermissions = setOwnerWritable True . setOwnerReadable True $ emptyPermissions
      writeResult <- liftIO $ tryAny $ do
        setPermissions evidenceRoot privateDirectoryPermissions
        createDirectoryIfMissing True directory
        setPermissions directory privateDirectoryPermissions
        saveJpgImage 90 destination (ImageRGB8 rgb)
        setPermissions destination privateFilePermissions
      either (const (throwError err500 { errBody = "Settlement evidence processing failed" })) pure writeResult
      storedBytes <- liftIO (BS.readFile destination)
      let storedSize = BS.length storedBytes
          storedChecksum = T.pack (show (hash storedBytes :: Digest SHA256))
      pool <- asks envPool
      stored <- liftIO $ tryAny $ runSqlPool (do
        rawExecute
          "INSERT INTO merch_settlement_payment_evidence(id,settlement_id,evidence_object_key,mime_type,byte_size,checksum_sha256,external_reference,payment_recorded_at,notes,idempotency_key,request_sha256,submitted_by) VALUES(?::uuid,?::uuid,?,'image/jpeg',?,?,?,?,?,?,?,?)"
          [ PersistText (uuidText evidenceId),PersistText (uuidText settlementId),PersistText objectKey
          , PersistInt64 (fromIntegral storedSize),PersistText storedChecksum,PersistText externalReference
          , PersistUTCTime paidAt,optionalText notes,PersistText idempotency,PersistText requestFingerprint
          , PersistInt64 (currentPartyId user)
          ]
        storeRows <- (rawSql "SELECT store_id::text FROM merch_settlement WHERE id=?::uuid AND status='paid'"
          [PersistText (uuidText settlementId)] :: SqlPersistT IO [Single Text])
        case storeRows of
          [Single storeText] -> appendMerchAudit user "staff" (UUID.fromText storeText) "settlement.payment_recorded" "settlement" (uuidText settlementId)
            (object ["status" .= ("paid" :: Text),"evidenceChecksum" .= storedChecksum,"evidenceBytes" .= storedSize])
          _ -> fail "Settlement evidence did not produce a paid settlement"
        ) pool
      case stored of
        Right () -> loadSettlement settlementId
        Left _ -> do
          liftIO $ do
            _ <- try (removeFile destination) :: IO (Either SomeException ())
            pure ()
          retry <- runDB (rawSql
            "SELECT request_sha256 FROM merch_settlement_payment_evidence WHERE settlement_id=?::uuid AND idempotency_key=?"
            [PersistText (uuidText settlementId),PersistText idempotency] :: SqlPersistT IO [Single Text])
          if retry == [Single requestFingerprint]
            then loadSettlement settlementId
            else throwError (conflict "Settlement changed, evidence reference was reused, or payment evidence could not be recorded")

loadSettlement :: UUID -> AppM Value
loadSettlement settlementId = jsonOne err404
  (settlementSelectSql <> " WHERE settlement.id=?::uuid")
  [PersistText (uuidText settlementId)]

settlementSelectSql :: Text
settlementSelectSql =
  "SELECT jsonb_strip_nulls(jsonb_build_object('id',settlement.id,'storeId',settlement.store_id,'storeName',store.display_name,'periodStart',settlement.period_start,'periodEnd',settlement.period_end,'currency',settlement.currency,'grossProductMinor',settlement.gross_product_minor,'discountsMinor',settlement.discounts_minor,'taxesMinor',settlement.taxes_minor,'shippingMinor',settlement.shipping_minor,'processorFeesMinor',settlement.processor_fees_minor,'tdfCommissionMinor',settlement.tdf_commission_minor,'refundsMinor',settlement.refunds_minor,'adjustmentsMinor',settlement.adjustments_minor,'sellerNetMinor',settlement.seller_net_minor,'status',settlement.status,'preparedBy',settlement.prepared_by,'preparedByName',prepared.display_name,'approvedBy',settlement.approved_by,'approvedByName',approved.display_name,'paidBy',settlement.paid_by,'paidByName',paid.display_name,'approvedAt',settlement.approved_at,'paidAt',settlement.paid_at,'evidenceObjectKey',settlement.evidence_object_key,'evidenceMimeType',evidence.mime_type,'evidenceByteSize',evidence.byte_size,'evidenceChecksumSha256',evidence.checksum_sha256,'externalReference',evidence.external_reference,'orderCount',(SELECT count(*) FROM merch_settlement_order linked WHERE linked.settlement_id=settlement.id))) FROM merch_settlement settlement JOIN merch_store store ON store.id=settlement.store_id JOIN party prepared ON prepared.id=settlement.prepared_by LEFT JOIN party approved ON approved.id=settlement.approved_by LEFT JOIN party paid ON paid.id=settlement.paid_by LEFT JOIN merch_settlement_payment_evidence evidence ON evidence.settlement_id=settlement.id"
