{-# LANGUAGE OverloadedStrings #-}

module TDF.Server.MerchRuntimeSpec (spec) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Concurrent.MVar (isEmptyMVar, newEmptyMVar, putMVar, takeMVar)
import           Control.Monad (unless)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (runReaderT)
import           Codec.Picture (PixelRGB8(..), encodePng, generateImage)
import           Crypto.Hash (Digest, SHA256, hash)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import           Data.Foldable (toList)
import           Data.Int (Int64)
import           Data.Scientific (toBoundedInteger)
import           Data.Set (empty)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (getCurrentTime)
import           Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, rawExecute, rawSql, runSqlPool, toSqlKey)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HTTPTypes
import qualified Network.Wai.Handler.Warp as Warp
import           Servant (ServerError(..), (:<|>)(..))
import           Servant.Server (runHandler)
import           System.Environment (lookupEnv, setEnv)
import           System.FilePath ((</>))
import           System.Directory (createDirectoryIfMissing, doesFileExist)
import           System.IO.Temp (withSystemTempDirectory)
import           Test.Hspec (Spec, describe, it, runIO)

import           TDF.API.Merch (MerchCancellationRequest(..), MerchIssueTriageRequest(..))
import           TDF.Auth (AuthedUser(..), modulesForRoles)
import           TDF.Config (loadConfig)
import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.MerchReservationWorker (merchReservationWorkerTick)
import qualified TDF.Commerce.PaymentRuntimeStore as PaymentRuntime
import qualified TDF.Commerce.PaypalWebhook as PaypalWebhook
import           TDF.DB (Env(..), makePool)
import           TDF.Models (RoleEnum(..))
import           TDF.Server (mkApp)
import           TDF.Server.Merch (merchProtectedServer, merchPublicServer)
import qualified TDF.Server.MerchProviderPayments as MerchProviderPayments
import           TDF.Server.MerchRefundRuntimeChecks (runRefundAndFeeChecks)

assert :: Bool -> String -> IO ()
assert condition message = unless condition (fail message)

requiredUuid :: Text -> UUID.UUID
requiredUuid value = maybe (error "Invalid synthetic UUID") id (UUID.fromText value)

spec :: Spec
spec = do
  databaseUrl <- runIO (lookupEnv "TDF_MERCH_RUNTIME_DATABASE_URL")
  case databaseUrl of
    Nothing -> pure ()
    Just value -> describe "artist-merch-runtime PostgreSQL handlers and HTTP API" $
      it "enforces buyer, seller, administrator, idempotency, payment, and tenant boundaries" $ do
        runChecks value
        runHttpChecks value

type HttpResponse = (Int, Aeson.Value, BL.ByteString)

httpJson
  :: HTTP.Manager
  -> Int
  -> BS8.ByteString
  -> String
  -> [HTTPTypes.Header]
  -> Maybe Aeson.Value
  -> IO HttpResponse
httpJson manager port requestMethod path headers body = do
  base <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> path)
  let request = base
        { HTTP.method = requestMethod
        , HTTP.requestHeaders =
            [("Accept","application/json"),("Content-Type","application/json")] <> headers
        , HTTP.requestBody = HTTP.RequestBodyLBS (maybe "" Aeson.encode body)
        , HTTP.checkResponse = \_ _ -> pure ()
        }
  response <- HTTP.httpLbs request manager
  let raw = HTTP.responseBody response
      decoded = either (const Aeson.Null) id (Aeson.eitherDecode raw)
  pure (HTTPTypes.statusCode (HTTP.responseStatus response), decoded, raw)

httpMultipart
  :: HTTP.Manager
  -> Int
  -> String
  -> [HTTPTypes.Header]
  -> [(BS8.ByteString, BS8.ByteString)]
  -> BS8.ByteString
  -> BS8.ByteString
  -> BL.ByteString
  -> IO HttpResponse
httpMultipart manager port path headers fields fileName contentType fileBytes = do
  base <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> path)
  let boundary = "----tdf-merch-settlement-runtime"
      line value = BL.fromStrict value <> "\r\n"
      fieldPart (name,value) =
        line ("--" <> boundary)
          <> line ("Content-Disposition: form-data; name=\"" <> name <> "\"")
          <> "\r\n" <> line value
      filePart =
        line ("--" <> boundary)
          <> line ("Content-Disposition: form-data; name=\"file\"; filename=\"" <> fileName <> "\"")
          <> line ("Content-Type: " <> contentType)
          <> "\r\n" <> fileBytes <> "\r\n"
      body = mconcat (map fieldPart fields) <> filePart <> line ("--" <> boundary <> "--")
      request = base
        { HTTP.method = "POST"
        , HTTP.requestHeaders =
            [("Accept","application/json"),("Content-Type","multipart/form-data; boundary=" <> boundary)] <> headers
        , HTTP.requestBody = HTTP.RequestBodyLBS body
        , HTTP.checkResponse = \_ _ -> pure ()
        }
  response <- HTTP.httpLbs request manager
  let raw = HTTP.responseBody response
      decoded = either (const Aeson.Null) id (Aeson.eitherDecode raw)
  pure (HTTPTypes.statusCode (HTTP.responseStatus response), decoded, raw)

expectStatus :: Int -> String -> HttpResponse -> IO Aeson.Value
expectStatus expected label (actual, value, raw) = do
  assert (actual == expected)
    (label <> " returned HTTP " <> show actual <> " instead of " <> show expected
      <> "; response=" <> show raw)
  pure value

field :: Text -> Aeson.Value -> Maybe Aeson.Value
field key (Aeson.Object value) = KeyMap.lookup (AesonKey.fromText key) value
field _ _ = Nothing

textField :: Text -> Aeson.Value -> Maybe Text
textField key value = case field key value of
  Just (Aeson.String result) -> Just result
  _ -> Nothing

integerField :: Text -> Aeson.Value -> Maybe Int64
integerField key value = case field key value of
  Just (Aeson.Number result) -> toBoundedInteger result
  _ -> Nothing

arrayField :: Text -> Aeson.Value -> [Aeson.Value]
arrayField key value = case field key value of
  Just (Aeson.Array result) -> toList result
  _ -> []

auth :: BS8.ByteString -> [HTTPTypes.Header]
auth token = [("Authorization", "Bearer " <> token)]

runHttpChecks :: String -> IO ()
runHttpChecks databaseUrl =
  withSystemTempDirectory "tdf-merch-settlement-evidence" (runHttpChecksWithEvidenceRoot databaseUrl)

runHttpChecksWithEvidenceRoot :: String -> FilePath -> IO ()
runHttpChecksWithEvidenceRoot databaseUrl evidenceRoot = do
  let publicAssetsRoot = evidenceRoot </> "public-assets"
      settlementEvidenceRoot = evidenceRoot </> "private-settlement-evidence"
  createDirectoryIfMissing True publicAssetsRoot
  createDirectoryIfMissing True settlementEvidenceRoot
  -- loadConfig supplies the real session-cookie/auth parser used by mkApp.
  -- The database and feature flags remain isolated to the disposable runtime.
  setEnv "DATABASE_URL" databaseUrl
  setEnv "APP_ENV" "sandbox"
  setEnv "HQ_ASSETS_DIR" publicAssetsRoot
  setEnv "MERCH_SETTLEMENT_EVIDENCE_DIR" settlementEvidenceRoot
  cfg <- loadConfig
  pool <- makePool (BS8.pack databaseUrl)
  let runtimeEnv = Env { envPool = pool, envConfig = cfg }
      app = mkApp runtimeEnv
      storeId = "92000000-0000-4000-8000-000000000001"
      variantId = "96000000-0000-4000-8000-000000000001" :: Text
      shippingZoneId = "93000000-0000-4000-8000-000000000002" :: Text
      applicantProfileId = "91000000-0000-4000-8000-000000000003" :: Text
      settlementOrderId = "98000000-0000-4000-8000-000000000005" :: Text
      settlementRefundIssueId = "94000000-0000-4000-8000-000000000003" :: Text
      ownerHeaders = auth "runtime-owner-token"
      collaboratorHeaders = auth "runtime-collaborator-token"
      outsiderHeaders = auth "runtime-other-seller-token"
      adminHeaders = auth "runtime-admin-token"
      independentAdminHeaders = auth "runtime-independent-admin-token"
      applicantHeaders = auth "runtime-applicant-token"
  Warp.testWithApplication (pure app) $ \port -> do
    manager <- HTTP.newManager HTTP.defaultManagerSettings

    capabilities <- httpJson manager port "GET" "/merch/capabilities" [] Nothing
      >>= expectStatus 200 "Merch capabilities"
    assert (field "environment" capabilities == Just (Aeson.String "sandbox"))
      "HTTP capabilities did not remain in sandbox"
    assert ((field "checkout" =<< field "features" capabilities) == Just (Aeson.Bool True))
      "Synthetic manual checkout was not available inside the isolated runtime"
    assert ((field "datafast" =<< field "paymentMethods" capabilities) == Just (Aeson.Bool False))
      "Datafast became available without credentials"
    assert ((field "paypal" =<< field "paymentMethods" capabilities) == Just (Aeson.Bool False))
      "PayPal became available without credentials"
    assert ((field "bankTransfer" =<< field "paymentMethods" capabilities) == Just (Aeson.Bool True))
      "Synthetic manual checkout capability was not gated as expected"

    _ <- httpJson manager port "GET" "/merch/seller/stores" [] Nothing
      >>= expectStatus 401 "Unauthenticated seller request"
    _ <- httpJson manager port "GET" "/merch/seller/stores" (auth "invalid-runtime-token") Nothing
      >>= expectStatus 401 "Invalid seller token"
    _ <- httpJson manager port "GET" "/merch/storefronts/runtime-band" [] Nothing
      >>= expectStatus 200 "Public storefront"
    productResponse <- httpJson manager port "GET" "/merch/storefronts/runtime-band/products/runtime-shirt" [] Nothing
      >>= expectStatus 200 "Public product"
    assert (textField "name" productResponse == Just "Runtime Shirt")
      "Public product response was not serialized through the HTTP API"

    ownerStores <- httpJson manager port "GET" "/merch/seller/stores" ownerHeaders Nothing
      >>= expectStatus 200 "Owner stores"
    assert (not (null (case ownerStores of Aeson.Array rows -> toList rows; _ -> [])))
      "Authenticated primary owner did not receive a managed store"

    let productId = "95000000-0000-4000-8000-000000000001" :: Text
        productImagePath = "/merch/seller/stores/" <> storeId
          <> "/products/" <> T.unpack productId <> "/images"
        productImageBytes = encodePng (generateImage (\_ _ -> PixelRGB8 18 52 86) 8 6)
    uploadedImage <- httpMultipart manager port productImagePath ownerHeaders
      [("altText","Synthetic blue product image"),("sortOrder","0")]
      "synthetic-product.png" "image/png" productImageBytes
      >>= expectStatus 201 "Product image upload"
    uploadedImageId <- maybe (fail "Product image response omitted id") pure
      (textField "id" uploadedImage)
    imageMetadata <- runSqlPool (rawSql
      "SELECT object_key,byte_size,checksum_sha256 FROM merch_product_image WHERE id=?::uuid"
      [PersistText uploadedImageId]
      :: SqlPersistT IO [(Single Text,Single Int64,Single Text)]) pool
    case imageMetadata of
      [(Single objectKey,Single byteSize,Single checksum)] -> do
        storedBytes <- BS.readFile (publicAssetsRoot </> T.unpack objectKey)
        let storedChecksum = T.pack (show (hash storedBytes :: Digest SHA256))
        assert (byteSize == fromIntegral (BS.length storedBytes) && checksum == storedChecksum)
          "Product image metadata did not describe the persisted re-encoded JPEG"
      _ -> fail "Product image persistence metadata was missing or ambiguous"

    let productUpdateBody = Aeson.object
          [ "slug" Aeson..= ("runtime-shirt" :: Text)
          , "name" Aeson..= ("Forbidden concurrent edit" :: Text)
          , "description" Aeson..= ("This edit must not cross the review lock." :: Text)
          , "category" Aeson..= ("apparel" :: Text)
          , "visibility" Aeson..= ("public" :: Text)
          , "availabilityMode" Aeson..= ("in_stock" :: Text)
          , "preorderReleaseAt" Aeson..= Aeson.Null
          , "publishAt" Aeson..= Aeson.Null
          , "unpublishAt" Aeson..= Aeson.Null
          , "buyerLimit" Aeson..= Aeson.Null
          , "policyId" Aeson..= ("93000000-0000-4000-8000-000000000001" :: Text)
          , "variants" Aeson..= [Aeson.object
              [ "id" Aeson..= variantId
              , "sku" Aeson..= ("RUNTIME-TEE-M" :: Text)
              , "name" Aeson..= ("M" :: Text)
              , "optionValues" Aeson..= Aeson.object ["size" Aeson..= ("M" :: Text)]
              , "priceMinor" Aeson..= (5000 :: Int)
              , "compareAtPriceMinor" Aeson..= Aeson.Null
              , "currency" Aeson..= ("USD" :: Text)
              , "weightGrams" Aeson..= (250 :: Int)
              , "customsDescription" Aeson..= Aeson.Null
              , "stockMode" Aeson..= ("finite" :: Text)
              , "stockOnHand" Aeson..= (5 :: Int)
              , "reorderThreshold" Aeson..= (0 :: Int)
              , "active" Aeson..= True
              ]
            ]
          ]
        productUpdatePath = "/merch/seller/stores/" <> storeId
          <> "/products/" <> T.unpack productId
    runSqlPool (rawExecute
      "UPDATE merch_product SET status='pending_review' WHERE id=?::uuid"
      [PersistText productId]) pool
    _ <- httpJson manager port "PUT" productUpdatePath ownerHeaders (Just productUpdateBody)
      >>= expectStatus 409 "Review-locked product update"
    lockedProduct <- runSqlPool (rawSql
      "SELECT name,status FROM merch_product WHERE id=?::uuid"
      [PersistText productId] :: SqlPersistT IO [(Single Text,Single Text)]) pool
    assert (lockedProduct == [(Single "Runtime Shirt",Single "pending_review")])
      "A review-locked product or its status was overwritten"
    runSqlPool (rawExecute
      "UPDATE merch_product SET status='published' WHERE id=?::uuid"
      [PersistText productId]) pool

    _ <- httpJson manager port "GET" ("/merch/seller/stores/" <> storeId <> "/orders") outsiderHeaders Nothing
      >>= expectStatus 403 "Cross-seller order request"
    collaboratorOrders <- httpJson manager port "GET" ("/merch/seller/stores/" <> storeId <> "/orders") collaboratorHeaders Nothing
      >>= expectStatus 200 "Collaborator order queue"
    _ <- httpJson manager port "GET" ("/merch/seller/stores/" <> storeId <> "/orders?status=not-a-real-state") collaboratorHeaders Nothing
      >>= expectStatus 400 "Invalid seller order filter"
    let leaksFinance (Aeson.Object row) =
          any (\name -> KeyMap.member (AesonKey.fromText name) row)
            ["sellerNetMinor", "tdfCommissionMinor", "processorFeeMinor", "processorFeeStatus"]
        leaksFinance _ = True
    assert (not (any leaksFinance (case collaboratorOrders of Aeson.Array rows -> toList rows; _ -> [Aeson.Null])))
      "Orders-only collaborator received finance-only fields over HTTP"

    let applicationBody = Aeson.object
          [ "profileId" Aeson..= applicantProfileId
          , "slug" Aeson..= ("runtime-applicant-band-store" :: Text)
          , "displayName" Aeson..= ("Runtime Applicant Band" :: Text)
          , "description" Aeson..= ("Synthetic pilot applicant used only by the isolated HTTP test." :: Text)
          , "applicationNote" Aeson..= ("We want to validate the pilot workflow with synthetic catalog data." :: Text)
          ]
        applicationRequestHeaders = ("Idempotency-Key","runtime-http-application-001") : applicantHeaders
    application <- httpJson manager port "POST" "/merch/seller/applications" applicationRequestHeaders (Just applicationBody)
      >>= expectStatus 201 "Seller application"
    applicationRetry <- httpJson manager port "POST" "/merch/seller/applications" applicationRequestHeaders (Just applicationBody)
      >>= expectStatus 201 "Seller application retry"
    let applicationId = textField "id" application
    assert (applicationId /= Nothing && applicationId == textField "id" applicationRetry)
      "Seller application retry did not return the same store"
    let reviewPath = "/merch/admin/stores/" <> maybe "missing" T.unpack applicationId <> "/review"
        reviewBody = Aeson.object
          [ "decision" Aeson..= ("approve" :: Text)
          , "reviewerNotes" Aeson..= ("Approved only for the synthetic isolated pilot runtime." :: Text)
          , "commissionBps" Aeson..= (0 :: Int)
          , "commissionReason" Aeson..= ("Synthetic pilot override; no commercial activity." :: Text)
          ]
    approved <- httpJson manager port "POST" reviewPath adminHeaders (Just reviewBody)
      >>= expectStatus 200 "Administrator store approval"
    assert (textField "applicationStatus" approved == Just "approved"
      && textField "operationalStatus" approved == Just "active")
      "Administrator approval did not activate the synthetic applicant store"

    cart <- httpJson manager port "POST" "/merch/carts" []
      (Just (Aeson.object ["storeSlug" Aeson..= ("runtime-band" :: Text)]))
      >>= expectStatus 201 "Guest cart creation"
    cartId <- maybe (fail "Cart HTTP response omitted id") pure (textField "id" cart)
    cartToken <- maybe (fail "Cart HTTP response omitted lookupToken") pure (textField "lookupToken" cart)
    let cartHeaders = [("X-Cart-Lookup-Token",BS8.pack (T.unpack cartToken))]
        cartPath suffix = "/merch/carts/" <> T.unpack cartId <> suffix
    updatedCart <- httpJson manager port "PUT" (cartPath "/items") cartHeaders
      (Just (Aeson.object ["variantId" Aeson..= variantId,"quantity" Aeson..= (1 :: Int)]))
      >>= expectStatus 200 "Guest cart item"
    assert (length (arrayField "items" updatedCart) == 1)
      "Guest cart did not retain its selected variant"

    let checkoutBody = Aeson.object
          [ "recipient" Aeson..= Aeson.object
              [ "name" Aeson..= ("Synthetic HTTP Buyer" :: Text)
              , "email" Aeson..= ("synthetic.http.buyer@example.test" :: Text)
              , "phone" Aeson..= Aeson.Null
              , "countryCode" Aeson..= ("EC" :: Text)
              , "subdivision" Aeson..= ("Pichincha" :: Text)
              , "city" Aeson..= ("Quito" :: Text)
              , "addressLine1" Aeson..= ("Synthetic address 100" :: Text)
              , "addressLine2" Aeson..= Aeson.Null
              , "postalCode" Aeson..= Aeson.Null
              , "deliveryNote" Aeson..= ("Synthetic data; do not dispatch." :: Text)
              ]
          , "shippingZoneId" Aeson..= shippingZoneId
          , "createAccount" Aeson..= False
          , "locale" Aeson..= ("es" :: Text)
          ]
        checkoutHeaders = ("Idempotency-Key","runtime-http-checkout-001") : cartHeaders

    -- Invalid server-loaded prices must reject before shipping decisions or
    -- order/stock effects; retry the same cart normally after correction.
    runSqlPool (do
      rawExecute "UPDATE merch_product_variant SET price_minor=? WHERE id=?::uuid"
        [PersistInt64 (maxBound :: Int64), PersistText variantId]
      rawExecute "UPDATE merch_cart_item SET quantity=2 WHERE cart_id=?::uuid"
        [PersistText cartId]) pool
    let moneySnapshot = runSqlPool (rawSql
          "SELECT jsonb_build_object('orders',(SELECT count(*) FROM merch_order),\
          \ 'checkouts',(SELECT count(*) FROM commerce_checkout_session),\
          \ 'reservations',(SELECT jsonb_agg(to_jsonb(r) ORDER BY r.id) FROM merch_inventory_reservation r),\
          \ 'stock',(SELECT jsonb_agg(jsonb_build_object('id',v.id,'onHand',v.stock_on_hand,\
          \ 'reserved',v.stock_reserved,'sold',v.stock_sold) ORDER BY v.id) FROM merch_product_variant v),\
          \ 'cart',(SELECT to_jsonb(c) FROM merch_cart c WHERE id=?::uuid))::text"
          [PersistText cartId] :: SqlPersistT IO [Single Text]) pool
    beforeInvalidMoney <- moneySnapshot
    _ <- httpJson manager port "POST" (cartPath "/checkout") checkoutHeaders (Just checkoutBody)
      >>= expectStatus 409 "Overflowing merchandise product snapshot"
    afterInvalidMoney <- moneySnapshot
    assert (afterInvalidMoney == beforeInvalidMoney) "Rejected merchandise amount committed order, stock or cart effects"
    runSqlPool (do
      rawExecute "UPDATE merch_product_variant SET price_minor=5000 WHERE id=?::uuid" [PersistText variantId]
      rawExecute "UPDATE merch_cart_item SET quantity=1 WHERE cart_id=?::uuid" [PersistText cartId]) pool

    -- Exercise the actual storage CHECK at a valid maximal commission, without
    -- payment, fulfillment or provider activity. Roll back this synthetic row.
    runSqlPool (do
      rawExecute "SAVEPOINT merch_money_boundary" []
      rawExecute
        "INSERT INTO merch_order SELECT (jsonb_populate_record(NULL::merch_order,\
        \ (SELECT to_jsonb(o) FROM merch_order o WHERE id='98000000-0000-4000-8000-000000000004')\
        \ || jsonb_build_object('id',gen_random_uuid(),'order_number','TDF-MERCH-MAXMONEY01',\
        \ 'checkout_id',NULL,'cart_id',NULL,'lookup_token_hash','synthetic-max-money',\
        \ 'create_idempotency_key','synthetic-max-money','product_subtotal_minor',9223372036854775807::bigint,\
        \ 'discount_minor',0,'tax_minor',0,'shipping_minor',0,'processor_fee_minor',0,\
        \ 'tdf_commission_bps',10000,'tdf_commission_minor',9223372036854775807::bigint,\
        \ 'seller_net_minor',0,'total_minor',9223372036854775807::bigint))).*"
        []
      rawExecute "ROLLBACK TO SAVEPOINT merch_money_boundary" []) pool

    wrongZoneCart <- httpJson manager port "POST" "/merch/carts" []
      (Just (Aeson.object ["storeSlug" Aeson..= ("runtime-band" :: Text)]))
      >>= expectStatus 201 "Wrong-subdivision cart creation"
    wrongZoneCartId <- maybe (fail "Wrong-subdivision cart omitted id") pure
      (textField "id" wrongZoneCart)
    wrongZoneCartToken <- maybe (fail "Wrong-subdivision cart omitted lookup token") pure
      (textField "lookupToken" wrongZoneCart)
    let wrongZoneCartHeaders =
          [("X-Cart-Lookup-Token",BS8.pack (T.unpack wrongZoneCartToken))]
        wrongZoneCartPath suffix = "/merch/carts/" <> T.unpack wrongZoneCartId <> suffix
        wrongZoneCheckoutBody = Aeson.object
          [ "recipient" Aeson..= Aeson.object
              [ "name" Aeson..= ("Synthetic Wrong Province" :: Text)
              , "email" Aeson..= ("wrong.province@example.test" :: Text)
              , "phone" Aeson..= Aeson.Null
              , "countryCode" Aeson..= ("EC" :: Text)
              , "subdivision" Aeson..= ("Guayas" :: Text)
              , "city" Aeson..= ("Guayaquil" :: Text)
              , "addressLine1" Aeson..= ("Synthetic address 200" :: Text)
              , "addressLine2" Aeson..= Aeson.Null
              , "postalCode" Aeson..= Aeson.Null
              , "deliveryNote" Aeson..= Aeson.Null
              ]
          , "shippingZoneId" Aeson..= shippingZoneId
          , "createAccount" Aeson..= False
          , "locale" Aeson..= ("es" :: Text)
          ]
    _ <- httpJson manager port "PUT" (wrongZoneCartPath "/items") wrongZoneCartHeaders
      (Just (Aeson.object ["variantId" Aeson..= variantId,"quantity" Aeson..= (1 :: Int)]))
      >>= expectStatus 200 "Wrong-subdivision cart item"
    _ <- httpJson manager port "POST" (wrongZoneCartPath "/checkout")
      (("Idempotency-Key","runtime-http-wrong-zone-001") : wrongZoneCartHeaders)
      (Just wrongZoneCheckoutBody)
      >>= expectStatus 409 "Shipping zone outside recipient subdivision"

    order <- httpJson manager port "POST" (cartPath "/checkout") checkoutHeaders (Just checkoutBody)
      >>= expectStatus 200 "Guest checkout"
    orderRetry <- httpJson manager port "POST" (cartPath "/checkout") checkoutHeaders (Just checkoutBody)
      >>= expectStatus 200 "Guest checkout retry"
    orderId <- maybe (fail "Checkout HTTP response omitted order id") pure (textField "id" order)
    orderToken <- maybe (fail "Checkout HTTP response omitted order lookupToken") pure (textField "lookupToken" order)
    assert (textField "id" orderRetry == Just orderId)
      "Checkout retry created or returned a different order"
    assert (textField "paymentStatus" order == Just "pending"
      && textField "fulfillmentStatus" order == Just "pending")
      "Checkout conflated pending payment with fulfillment"
    assert (field "productSubtotalMinor" order == Just (Aeson.Number 5000)
      && field "shippingMinor" order == Just (Aeson.Number 500)
      && field "totalMinor" order == Just (Aeson.Number 5500))
      "Server-calculated HTTP checkout totals were incorrect"

    let conflictingCheckout = case checkoutBody of
          Aeson.Object value -> Aeson.Object (KeyMap.insert (AesonKey.fromText "locale") (Aeson.String "en") value)
          value -> value
    _ <- httpJson manager port "POST" (cartPath "/checkout") checkoutHeaders (Just conflictingCheckout)
      >>= expectStatus 409 "Conflicting checkout retry"
    let orderHeaders = [("X-Order-Lookup-Token",BS8.pack (T.unpack orderToken))]
        orderPath suffix = "/merch/orders/" <> T.unpack orderId <> suffix
    _ <- httpJson manager port "GET" (orderPath "") [("X-Order-Lookup-Token","wrong-runtime-token")] Nothing
      >>= expectStatus 404 "Wrong private order capability"
    browserReturn <- httpJson manager port "GET" (orderPath "?payment=success&status=paid") orderHeaders Nothing
      >>= expectStatus 200 "Forged browser return"
    assert (textField "paymentStatus" browserReturn == Just "pending")
      "A forged browser return changed the payment status"
    let leaksGuestRecipient (Aeson.Object row) = any (`KeyMap.member` row)
          (map AesonKey.fromText ["recipient","customerName","customerEmail","customerPhone"])
        leaksGuestRecipient _ = True
    assert (not (leaksGuestRecipient order) && not (leaksGuestRecipient browserReturn)
      && not ("synthetic.http.buyer@example.test" `BS.isInfixOf` BL.toStrict (Aeson.encode browserReturn))
      && not ("Synthetic address 100" `BS.isInfixOf` BL.toStrict (Aeson.encode browserReturn)))
      "Guest order capability exposed recipient or direct contact data"

    expiringCart <- httpJson manager port "POST" "/merch/carts" []
      (Just (Aeson.object ["storeSlug" Aeson..= ("runtime-band" :: Text)]))
      >>= expectStatus 201 "Expiring cart creation"
    expiringCartId <- maybe (fail "Expiring cart omitted id") pure (textField "id" expiringCart)
    expiringCartToken <- maybe (fail "Expiring cart omitted lookup token") pure
      (textField "lookupToken" expiringCart)
    let expiringHeaders =
          [("X-Cart-Lookup-Token",BS8.pack (T.unpack expiringCartToken))]
        expiringPath suffix = "/merch/carts/" <> T.unpack expiringCartId <> suffix
    _ <- httpJson manager port "PUT" (expiringPath "/items") expiringHeaders
      (Just (Aeson.object ["variantId" Aeson..= variantId,"quantity" Aeson..= (1 :: Int)]))
      >>= expectStatus 200 "Expiring cart item"
    expiringOrder <- httpJson manager port "POST" (expiringPath "/checkout")
      (("Idempotency-Key","runtime-http-expiring-checkout-001") : expiringHeaders)
      (Just checkoutBody)
      >>= expectStatus 200 "Expiring guest checkout"
    expiringOrderId <- maybe (fail "Expiring checkout omitted order id") pure
      (textField "id" expiringOrder)
    runSqlPool (rawExecute
      "UPDATE commerce_checkout_session SET expires_at=now()-interval '1 second' WHERE domain_type='merch_order' AND domain_order_id=?"
      [PersistText expiringOrderId]) pool
    expiredCount <- merchReservationWorkerTick runtimeEnv
    repeatedExpiredCount <- merchReservationWorkerTick runtimeEnv
    assert (expiredCount == 1 && repeatedExpiredCount == 0)
      "Reservation worker did not expire the checkout exactly once"
    expiredState <- runSqlPool (rawSql
      "SELECT checkout.status,order_record.payment_status,reservation.status,variant.stock_reserved FROM commerce_checkout_session checkout JOIN merch_order order_record ON order_record.checkout_id=checkout.id JOIN merch_inventory_reservation reservation ON reservation.checkout_id=checkout.id JOIN merch_product_variant variant ON variant.id=reservation.variant_id WHERE order_record.id=?::uuid"
      [PersistText expiringOrderId]
      :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Int)]) pool
    assert (expiredState == [(Single "expired",Single "failed",Single "expired",Single 1)])
      "Reservation worker did not atomically align checkout, payment, hold, and stock state"

    -- MKT-MERCH-PAYPAL-001, MKT-MERCH-DATAFAST-001: what a store order does
    -- with a payment the provider confirmed. No provider is contacted: the
    -- attempts and bindings a real journey records are created directly, and
    -- the settlement is the one the journeys run.
    runSqlPool (do
      rawExecute
        "UPDATE commerce_provider_account SET status='ready',contract_status='approved',credential_status='validated',\
        \ merchant_account_ref='runtime-' || provider || '-merchant',enabled=TRUE,verified_at=now(),verified_by=1,\
        \ disabled_reason=NULL,updated_at=now() WHERE provider IN ('paypal','datafast') AND environment='sandbox'" []
      rawExecute
        "UPDATE commerce_provider_capability capability SET verification_status='sandbox_verified',verified_at=now(),updated_at=now()\
        \ FROM commerce_provider_account account WHERE capability.provider_account_id=account.id\
        \ AND account.provider IN ('paypal','datafast') AND account.environment='sandbox'" []) pool
    let placeSettlementOrder key = do
          cart <- httpJson manager port "POST" "/merch/carts" []
            (Just (Aeson.object ["storeSlug" Aeson..= ("runtime-band" :: Text)]))
            >>= expectStatus 201 "Settlement cart creation"
          providerPaidCartId <- maybe (fail "Settlement cart omitted id") pure (textField "id" cart)
          providerPaidCartToken <- maybe (fail "Settlement cart omitted lookup token") pure (textField "lookupToken" cart)
          let headers = [("X-Cart-Lookup-Token",BS8.pack (T.unpack providerPaidCartToken))]
              path suffix = "/merch/carts/" <> T.unpack providerPaidCartId <> suffix
          _ <- httpJson manager port "PUT" (path "/items") headers
            (Just (Aeson.object ["variantId" Aeson..= variantId,"quantity" Aeson..= (1 :: Int)]))
            >>= expectStatus 200 "Settlement cart item"
          placed <- httpJson manager port "POST" (path "/checkout") (("Idempotency-Key",key) : headers) (Just checkoutBody)
            >>= expectStatus 200 "Settlement checkout"
          placedId <- maybe (fail "Settlement checkout omitted order id") pure (textField "id" placed)
          rows <- runSqlPool (rawSql
            "SELECT id::text,total_minor,currency FROM commerce_checkout_session WHERE domain_type='merch_order' AND domain_order_id=?"
            [PersistText placedId] :: SqlPersistT IO [(Single Text,Single Int64,Single Text)]) pool
          case rows of
            [(Single providerPaidCheckout,Single total,Single currency)] -> pure MerchProviderPayments.OrderPayment
              { MerchProviderPayments.opOrderId = requiredUuid placedId
              , MerchProviderPayments.opCheckout = Checkout.CheckoutReference providerPaidCheckout
              , MerchProviderPayments.opEnvironment = Checkout.CheckoutSandbox
              , MerchProviderPayments.opCheckoutStatus = "awaiting_payment"
              , MerchProviderPayments.opAmountMinor = total
              , MerchProviderPayments.opCurrency = currency
              , MerchProviderPayments.opBuyerName = "Synthetic HTTP Buyer"
              , MerchProviderPayments.opBuyerEmail = "synthetic.http.buyer@example.test"
              , MerchProviderPayments.opBuyerPhone = Nothing
              }
            _ -> fail "Settlement order has no canonical checkout"
        providerPaidOrderId = UUID.toText . MerchProviderPayments.opOrderId
        merchantOf provider = "runtime-" <> Checkout.paymentProviderText provider <> "-merchant"
        beginSettlementAttempt paid provider operation step =
          trySettlementAttempt PaymentRuntime.beginPaymentAttemptGuarded paid provider operation step
            >>= either (fail . ("Settlement attempt was refused: " <>) . T.unpack) pure
        trySettlementAttempt begin paid provider operation step = do
          now <- getCurrentTime
          runSqlPool (begin (pure Nothing) Checkout.PaymentAttemptCreation
            { Checkout.pacCheckout = MerchProviderPayments.opCheckout paid
            , Checkout.pacProvider = provider
            , Checkout.pacEnvironment = Checkout.CheckoutSandbox
            , Checkout.pacOperation = operation
            , Checkout.pacAmountMinor = MerchProviderPayments.opAmountMinor paid
            , Checkout.pacCurrency = MerchProviderPayments.opCurrency paid
            , Checkout.pacMerchantRef = merchantOf provider
            , Checkout.pacIdempotencyKey = "runtime-settlement:" <> providerPaidOrderId paid <> ":" <> step
            , Checkout.pacCreatedAt = now
            , Checkout.pacCorrelationId = "runtime-settlement:" <> step
            }) pool
        bindCustomerResource paid attempt provider resourceType resourceId resourcePath = do
          now <- getCurrentTime
          runSqlPool (Checkout.bindProviderResource Checkout.ProviderBindingCreation
            { Checkout.pbcAttempt = attempt
            , Checkout.pbcCheckout = MerchProviderPayments.opCheckout paid
            , Checkout.pbcProvider = provider
            , Checkout.pbcEnvironment = Checkout.CheckoutSandbox
            , Checkout.pbcMerchantRef = merchantOf provider
            , Checkout.pbcResourceType = resourceType
            , Checkout.pbcProviderResource = resourceId
            , Checkout.pbcResourcePath = Just resourcePath
            , Checkout.pbcOrderReference = providerPaidOrderId paid
            , Checkout.pbcAmountMinor = MerchProviderPayments.opAmountMinor paid
            , Checkout.pbcCurrency = MerchProviderPayments.opCurrency paid
            , Checkout.pbcStage = Checkout.AttemptRequiresCustomerAction
            , Checkout.pbcOccurredAt = now
            , Checkout.pbcCorrelationId = "runtime-settlement:bind"
            }) pool >>= either (fail . ("Settlement binding was refused: " <>) . T.unpack) pure
        settleWith paid attempt provider bound verified step = do
          now <- getCurrentTime
          runSqlPool (MerchProviderPayments.settleVerifiedPayment paid attempt provider (merchantOf provider) bound verified step now) pool
        providerPaidState paid = runSqlPool (rawSql
          "SELECT checkout.status,placed.payment_status,placed.commercial_status,\
          \ (SELECT count(*) FROM merch_inventory_reservation r WHERE r.checkout_id=checkout.id AND r.status='active'),\
          \ (SELECT count(*) FROM merch_inventory_reservation r WHERE r.checkout_id=checkout.id AND r.status='consumed'),\
          \ (SELECT count(*) FROM merch_fulfillment_event e WHERE e.order_id=placed.id AND e.event_type='payment_confirmed'),\
          \ (SELECT count(*) FROM commerce_reconciliation_exception x WHERE x.internal_reference=placed.id::text\
          \   AND x.exception_type='payment_after_merch_hold_expiry')\
          \ FROM merch_order placed JOIN commerce_checkout_session checkout ON checkout.id=placed.checkout_id WHERE placed.id=?::uuid"
          [PersistText (providerPaidOrderId paid)]
          :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Int64,Single Int64,Single Int64,Single Int64)]) pool
        paidState = [(Single "paid",Single "paid",Single "confirmed",Single 0,Single 1,Single 1,Single 0)]
        paypalCapture paypalOrder captureId = ("capture",captureId,Just ("/v2/checkout/orders/" <> paypalOrder <> "/capture"))

    paypalPaid <- placeSettlementOrder "runtime-settlement-paypal-001"
    paypalCreate <- beginSettlementAttempt paypalPaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource paypalPaid paypalCreate Checkout.ProviderPayPal "order" "RUNTIME-PAYPAL-ORDER-1" "/v2/checkout/orders/RUNTIME-PAYPAL-ORDER-1"
    paypalCaptureAttempt <- beginSettlementAttempt paypalPaid Checkout.ProviderPayPal Checkout.OperationCapture "capture"
    let firstCapture = paypalCapture "RUNTIME-PAYPAL-ORDER-1" "RUNTIME-PAYPAL-CAPTURE-1"
    paypalSettled <- settleWith paypalPaid paypalCaptureAttempt Checkout.ProviderPayPal firstCapture firstCapture "capture"
    paypalSettledState <- providerPaidState paypalPaid
    assert (paypalSettled == MerchProviderPayments.Settled && paypalSettledState == paidState)
      ("A verified PayPal capture did not pay the store order and consume its stock exactly once: "
        <> show (paypalSettled, paypalSettledState))
    paypalReplayed <- settleWith paypalPaid paypalCaptureAttempt Checkout.ProviderPayPal firstCapture firstCapture "capture"
    paypalReplayedState <- providerPaidState paypalPaid
    assert (paypalReplayed == MerchProviderPayments.Settled && paypalReplayedState == paidState)
      "Confirming the same PayPal capture again changed a paid store order"

    datafastPaid <- placeSettlementOrder "runtime-settlement-datafast-001"
    datafastCreate <- beginSettlementAttempt datafastPaid Checkout.ProviderDatafast Checkout.OperationCreate "create"
    let datafastPath = "/v1/checkouts/RUNTIME.DATAFAST.CHECKOUT/payment"
    bindCustomerResource datafastPaid datafastCreate Checkout.ProviderDatafast "checkout" "RUNTIME.DATAFAST.CHECKOUT" datafastPath
    datafastSettled <- settleWith datafastPaid datafastCreate Checkout.ProviderDatafast
      ("payment","RUNTIME-DATAFAST-PAYMENT-1",Just datafastPath) ("checkout","RUNTIME.DATAFAST.CHECKOUT",Just datafastPath) "status"
    datafastSettledState <- providerPaidState datafastPaid
    assert (datafastSettled == MerchProviderPayments.Settled && datafastSettledState == paidState)
      ("A verified Datafast payment did not pay the store order and consume its stock exactly once: "
        <> show (datafastSettled, datafastSettledState))

    -- A payment confirmed after the order released its items is never a paid
    -- order: the money is one open reconciliation case.
    latePaid <- placeSettlementOrder "runtime-settlement-late-001"
    lateCreate <- beginSettlementAttempt latePaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource latePaid lateCreate Checkout.ProviderPayPal "order" "RUNTIME-PAYPAL-ORDER-2" "/v2/checkout/orders/RUNTIME-PAYPAL-ORDER-2"
    lateCaptureAttempt <- beginSettlementAttempt latePaid Checkout.ProviderPayPal Checkout.OperationCapture "capture"
    runSqlPool (rawExecute
      "UPDATE commerce_checkout_session SET expires_at=now()-interval '31 minutes' WHERE id=?::uuid"
      [PersistText (Checkout.checkoutReferenceId (MerchProviderPayments.opCheckout latePaid))]) pool
    lateExpired <- merchReservationWorkerTick runtimeEnv
    let lateCapture = paypalCapture "RUNTIME-PAYPAL-ORDER-2" "RUNTIME-PAYPAL-CAPTURE-2"
        lateState = [(Single "expired",Single "failed",Single "created",Single 0,Single 0,Single 0,Single 1)]
    lateSettled <- settleWith latePaid lateCaptureAttempt Checkout.ProviderPayPal lateCapture lateCapture "capture"
    lateSettledState <- providerPaidState latePaid
    assert (lateExpired == 1 && lateSettled == MerchProviderPayments.HoldEnded && lateSettledState == lateState)
      ("A PayPal capture confirmed after the hold ended was not left unpaid for reconciliation: "
        <> show (lateExpired, lateSettled, lateSettledState))
    lateReplayed <- settleWith latePaid lateCaptureAttempt Checkout.ProviderPayPal lateCapture lateCapture "capture"
    lateReplayedState <- providerPaidState latePaid
    -- One open case per payment is the work of the open-fingerprint index of
    -- the production schema, which this isolated runtime does not carry; here
    -- only the order and its stock are compared.
    let withoutCases rows = [(a,b,c,d,e,f) | (a,b,c,d,e,f,_) <- rows]
    assert (lateReplayed == MerchProviderPayments.HoldEnded && withoutCases lateReplayedState == withoutCases lateState)
      "Confirming a late PayPal capture again changed the unpaid order"
    -- PayPal's signed notice of a completed capture pays a store order whose
    -- buyer never came back to confirm it, once, with the fee PayPal states.
    -- After the order released its items the same notice pays nothing.
    let paypalMerchant = merchantOf Checkout.ProviderPayPal
        minorText minor = T.pack (show (minor `div` 100)) <> "." <> T.justifyRight 2 '0' (T.pack (show (minor `mod` 100)))
        captureNotice paid eventId paypalOrder captureId occurredAt = PaypalWebhook.PaypalWebhookEnvelope
          { PaypalWebhook.pweEventId = eventId
          , PaypalWebhook.pweEventType = "PAYMENT.CAPTURE.COMPLETED"
          , PaypalWebhook.pweCreatedAt = occurredAt
          , PaypalWebhook.pweResource = Aeson.object
              [ "id" Aeson..= (captureId :: Text)
              , "status" Aeson..= ("COMPLETED" :: Text)
              , "amount" Aeson..= Aeson.object
                  [ "value" Aeson..= minorText (MerchProviderPayments.opAmountMinor paid)
                  , "currency_code" Aeson..= MerchProviderPayments.opCurrency paid ]
              , "payee" Aeson..= Aeson.object ["merchant_id" Aeson..= paypalMerchant]
              , "supplementary_data" Aeson..= Aeson.object
                  ["related_ids" Aeson..= Aeson.object ["order_id" Aeson..= (paypalOrder :: Text)]]
              , "seller_receivable_breakdown" Aeson..= Aeson.object
                  [ "paypal_fee" Aeson..= Aeson.object
                      [ "value" Aeson..= ("0.01" :: Text)
                      , "currency_code" Aeson..= MerchProviderPayments.opCurrency paid ] ]
              ]
          }
        notifyCapture paid eventId paypalOrder captureId = do
          now <- getCurrentTime
          PaypalWebhook.processPaypalWebhookEventIO runtimeEnv Checkout.CheckoutSandbox paypalMerchant
            (captureNotice paid eventId paypalOrder captureId now) now
        noticeProcessed outcome = case outcome of
          PaypalWebhook.PaypalEventProcessed (Just _) (Just _) Nothing -> True
          _ -> False
        reportedFees paid = runSqlPool (rawSql
          "SELECT amount_minor FROM merch_order_processor_fee WHERE order_id=?::uuid AND source='provider_reported'\
          \ AND provider='paypal' ORDER BY seq"
          [PersistText (providerPaidOrderId paid)] :: SqlPersistT IO [Single Int64]) pool
    -- These two orders get their own units, so the stock the checks below
    -- count on is what it was: two added, one sold here, one taken back.
    let noticeStock units = runSqlPool (rawExecute
          "UPDATE merch_product_variant SET stock_on_hand=stock_on_hand+? WHERE id=?::uuid"
          [PersistInt64 units,PersistText variantId]) pool
    noticeStock 2
    noticePaid <- placeSettlementOrder "runtime-settlement-notice-001"
    noticeCreate <- beginSettlementAttempt noticePaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource noticePaid noticeCreate Checkout.ProviderPayPal "order" "RUNTIME-NOTICE-ORDER-1" "/v2/checkout/orders/RUNTIME-NOTICE-ORDER-1"
    noticeOutcome <- notifyCapture noticePaid "WH-RUNTIME-NOTICE-1" "RUNTIME-NOTICE-ORDER-1" "RUNTIME-NOTICE-CAPTURE-1"
    noticeState <- providerPaidState noticePaid
    noticeFees <- reportedFees noticePaid
    assert (noticeProcessed noticeOutcome && noticeState == paidState && noticeFees == [Single 1])
      ("PayPal's notice of a completed capture did not pay the store order once with its fee: "
        <> show (noticeOutcome, noticeState, noticeFees))
    noticeReplayed <- notifyCapture noticePaid "WH-RUNTIME-NOTICE-2" "RUNTIME-NOTICE-ORDER-1" "RUNTIME-NOTICE-CAPTURE-1"
    noticeReplayedState <- providerPaidState noticePaid
    noticeReplayedFees <- reportedFees noticePaid
    assert (noticeProcessed noticeReplayed && noticeReplayedState == paidState && noticeReplayedFees == [Single 1])
      "A repeated PayPal notice changed a paid store order or its recorded fee"
    lateNoticePaid <- placeSettlementOrder "runtime-settlement-notice-late-001"
    lateNoticeCreate <- beginSettlementAttempt lateNoticePaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource lateNoticePaid lateNoticeCreate Checkout.ProviderPayPal "order" "RUNTIME-NOTICE-ORDER-2" "/v2/checkout/orders/RUNTIME-NOTICE-ORDER-2"
    runSqlPool (rawExecute
      "UPDATE commerce_checkout_session SET expires_at=now()-interval '31 minutes' WHERE id=?::uuid"
      [PersistText (Checkout.checkoutReferenceId (MerchProviderPayments.opCheckout lateNoticePaid))]) pool
    lateNoticeExpired <- merchReservationWorkerTick runtimeEnv
    lateNoticeOutcome <- notifyCapture lateNoticePaid "WH-RUNTIME-NOTICE-3" "RUNTIME-NOTICE-ORDER-2" "RUNTIME-NOTICE-CAPTURE-2"
    lateNoticeState <- providerPaidState lateNoticePaid
    lateNoticeFees <- reportedFees lateNoticePaid
    assert (lateNoticeExpired == 1 && noticeProcessed lateNoticeOutcome && lateNoticeState == lateState && null lateNoticeFees)
      ("PayPal's notice after the hold ended was not left unpaid for reconciliation: "
        <> show (lateNoticeExpired, lateNoticeOutcome, lateNoticeState, lateNoticeFees))
    noticeStock (-1)
    -- A provider that could not create the payment leaves nothing to pay
    -- with. Its attempt is released without touching the order, so the buyer
    -- can pay another way; an attempt that holds a provider payment is kept.
    let openState = [(Single "awaiting_payment",Single "pending",Single "created",Single 1,Single 0,Single 0,Single 0)]
        releaseAttempt paid attempt provider = do
          now <- getCurrentTime
          runSqlPool (MerchProviderPayments.releaseUnusedAttempt paid attempt provider "create" now) pool
        restock units = runSqlPool (rawExecute
          "UPDATE merch_product_variant SET stock_on_hand=stock_on_hand+? WHERE id=?::uuid"
          [PersistInt64 units,PersistText variantId]) pool
    -- Three more orders are placed below: two are paid and one expires.
    restock 3
    unusedPaid <- placeSettlementOrder "runtime-settlement-unused-001"
    unusedCreate <- beginSettlementAttempt unusedPaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    blockedSwitch <- trySettlementAttempt PaymentRuntime.beginPaymentAttemptGuarded unusedPaid
      Checkout.ProviderDatafast Checkout.OperationCreate "create"
    assert (blockedSwitch == Left "Checkout already has a different active payment intent")
      ("The unused PayPal attempt was expected to hold the checkout's payment intent: " <> show blockedSwitch)
    unusedFirstStep <- runSqlPool (MerchProviderPayments.creationStep unusedPaid Checkout.ProviderPayPal) pool
    unusedReleased <- releaseAttempt unusedPaid unusedCreate Checkout.ProviderPayPal
    unusedReleasedAgain <- releaseAttempt unusedPaid unusedCreate Checkout.ProviderPayPal
    unusedState <- providerPaidState unusedPaid
    unusedNextStep <- runSqlPool (MerchProviderPayments.creationStep unusedPaid Checkout.ProviderPayPal) pool
    assert (unusedReleased && not unusedReleasedAgain && unusedState == openState
        && unusedFirstStep == "create" && unusedNextStep == "create-1")
      ("Releasing a PayPal attempt that created nothing changed the order or did not release it once: "
        <> show (unusedReleased, unusedReleasedAgain, unusedState, unusedFirstStep, unusedNextStep))
    switchedCreate <- beginSettlementAttempt unusedPaid Checkout.ProviderDatafast Checkout.OperationCreate "create"
    let switchedPath = "/v1/checkouts/RUNTIME.DATAFAST.SWITCHED/payment"
    bindCustomerResource unusedPaid switchedCreate Checkout.ProviderDatafast "checkout" "RUNTIME.DATAFAST.SWITCHED" switchedPath
    keptBound <- releaseAttempt unusedPaid switchedCreate Checkout.ProviderDatafast
    switchedSettled <- settleWith unusedPaid switchedCreate Checkout.ProviderDatafast
      ("payment","RUNTIME-DATAFAST-PAYMENT-2",Just switchedPath) ("checkout","RUNTIME.DATAFAST.SWITCHED",Just switchedPath) "status"
    switchedState <- providerPaidState unusedPaid
    assert (not keptBound && switchedSettled == MerchProviderPayments.Settled && switchedState == paidState)
      ("An order whose PayPal creation failed could not be paid with Datafast afterwards: "
        <> show (keptBound, switchedSettled, switchedState))

    -- The buyer opened PayPal inside the payment window and approved after it.
    -- The capture joins the payment already bound to the checkout; a request
    -- that would start a new payment still meets the window.
    let endWindow paid = runSqlPool (rawExecute
          "UPDATE commerce_checkout_session SET expires_at=now()-interval '5 minutes' WHERE id=?::uuid"
          [PersistText (Checkout.checkoutReferenceId (MerchProviderPayments.opCheckout paid))]) pool
    approvedLate <- placeSettlementOrder "runtime-settlement-approved-late-001"
    approvedLateCreate <- beginSettlementAttempt approvedLate Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource approvedLate approvedLateCreate Checkout.ProviderPayPal "order" "RUNTIME-PAYPAL-ORDER-3" "/v2/checkout/orders/RUNTIME-PAYPAL-ORDER-3"
    endWindow approvedLate
    usualCapture <- trySettlementAttempt PaymentRuntime.beginPaymentAttemptGuarded approvedLate
      Checkout.ProviderPayPal Checkout.OperationCapture "capture"
    assert (usualCapture == Left "Canonical checkout has expired")
      ("The usual admission was expected to refuse a capture after the payment window: " <> show usualCapture)
    continuedCapture <- trySettlementAttempt PaymentRuntime.beginCaptureContinuationGuarded approvedLate
      Checkout.ProviderPayPal Checkout.OperationCapture "capture"
      >>= either (fail . ("A capture of an approved PayPal payment was refused after the window: " <>) . T.unpack) pure
    let approvedLateCapture = paypalCapture "RUNTIME-PAYPAL-ORDER-3" "RUNTIME-PAYPAL-CAPTURE-3"
    approvedLateSettled <- settleWith approvedLate continuedCapture Checkout.ProviderPayPal approvedLateCapture approvedLateCapture "capture"
    approvedLateState <- providerPaidState approvedLate
    assert (approvedLateSettled == MerchProviderPayments.Settled && approvedLateState == paidState)
      ("A PayPal payment approved shortly after the window, with its stock still held, did not pay the order: "
        <> show (approvedLateSettled, approvedLateState))
    neverOpened <- placeSettlementOrder "runtime-settlement-never-opened-001"
    endWindow neverOpened
    newCapture <- trySettlementAttempt PaymentRuntime.beginCaptureContinuationGuarded neverOpened
      Checkout.ProviderPayPal Checkout.OperationCapture "capture"
    newCreate <- trySettlementAttempt PaymentRuntime.beginCaptureContinuationGuarded neverOpened
      Checkout.ProviderPayPal Checkout.OperationCreate "create"
    assert (newCapture == Left "Canonical checkout has expired" && newCreate == Left "Canonical checkout has expired")
      ("A payment that was never opened was admitted after the payment window: " <> show (newCapture, newCreate))
    -- Leave the stock and the expiry queue as the checks below expect them.
    neverOpenedExpired <- merchReservationWorkerTick runtimeEnv
    assert (neverOpenedExpired == 1) ("The order that was never paid did not expire once: " <> show neverOpenedExpired)
    restock (-1)

    -- MKT-MERCH-FEE-001, MKT-MERCH-REFUND-EXEC-001: the processor's cost of
    -- the orders paid above, and the execution of their approved refunds, with
    -- PayPal answered by canned bytes. One more order waits for its capture.
    restock 1
    feePaid <- placeSettlementOrder "runtime-processor-fee-paypal-001"
    feeCreate <- beginSettlementAttempt feePaid Checkout.ProviderPayPal Checkout.OperationCreate "create"
    bindCustomerResource feePaid feeCreate Checkout.ProviderPayPal "order" "RUNTIME-PAYPAL-ORDER-FEE" "/v2/checkout/orders/RUNTIME-PAYPAL-ORDER-FEE"
    runRefundAndFeeChecks pool cfg port (providerPaidOrderId paypalPaid) (providerPaidOrderId datafastPaid)
      (providerPaidOrderId feePaid) "RUNTIME-PAYPAL-ORDER-FEE"

    runSqlPool (rawExecute
      "UPDATE commerce_provider_account SET enabled=FALSE,status='disabled',disabled_reason='Synthetic settlement checks finished',updated_at=now()\
      \ WHERE provider IN ('paypal','datafast') AND environment='sandbox'" []) pool

    issue <- httpJson manager port "POST" (orderPath "/issues")
      (("Idempotency-Key","runtime-http-issue-001") : orderHeaders)
      (Just (Aeson.object
        [ "issueType" Aeson..= ("shipping" :: Text)
        , "message" Aeson..= ("Synthetic buyer asks for a harmless shipping clarification." :: Text)
        ]))
      >>= expectStatus 201 "Buyer issue creation"
    issueId <- maybe (fail "Issue HTTP response omitted id") pure (textField "id" issue)
    let issueTriagePath = "/merch/seller/stores/" <> storeId <> "/issues/" <> T.unpack issueId
    resolved <- httpJson manager port "PATCH" issueTriagePath collaboratorHeaders
      (Just (Aeson.object
        [ "status" Aeson..= ("resolved" :: Text)
        , "publicResponse" Aeson..= ("Synthetic shipping question resolved without exposing private notes." :: Text)
        , "internalNotes" Aeson..= Aeson.Null
        ]))
      >>= expectStatus 200 "Seller issue triage"
    assert (textField "status" resolved == Just "resolved")
      "Orders collaborator did not resolve the operational issue over HTTP"
    _ <- httpJson manager port "GET" "/merch/admin/issues" adminHeaders Nothing
      >>= expectStatus 200 "Administrator issue queue"

    _ <- httpJson manager port "GET" ("/merch/admin/stores/" <> storeId <> "/settlement-orders") outsiderHeaders Nothing
      >>= expectStatus 403 "Non-admin settlement order queue"
    eligibleSettlementOrders <- httpJson manager port "GET" ("/merch/admin/stores/" <> storeId <> "/settlement-orders") adminHeaders Nothing
      >>= expectStatus 200 "Settlement eligible order queue"
    let eligibleRows = case eligibleSettlementOrders of Aeson.Array rows -> toList rows; _ -> []
        isSettlementOrder value = textField "id" value == Just settlementOrderId
        leaksBuyerData (Aeson.Object row) = any (`KeyMap.member` row) (map AesonKey.fromText ["customerName","customerEmail","customerPhone","recipient"])
        leaksBuyerData _ = True
    assert (any isSettlementOrder eligibleRows) "Delivered paid order was not eligible for settlement"
    assert (not (any leaksBuyerData eligibleRows)) "Settlement preparation queue exposed buyer personal data"

    let settlementBody = Aeson.object
          [ "storeId" Aeson..= (T.pack storeId)
          , "periodStart" Aeson..= ("2026-01-01" :: Text)
          , "periodEnd" Aeson..= ("2100-01-01" :: Text)
          , "orderIds" Aeson..= [settlementOrderId]
          , "reviewNotes" Aeson..= ("Synthetic preparation; no funds are moved by this request." :: Text)
          ]
        outsidePeriodBody = Aeson.object
          [ "storeId" Aeson..= (T.pack storeId)
          , "periodStart" Aeson..= ("2025-01-01" :: Text)
          , "periodEnd" Aeson..= ("2025-02-01" :: Text)
          , "orderIds" Aeson..= [settlementOrderId]
          ]
    -- MKT-MERCH-FEE-001: the order was paid without a recorded processor cost,
    -- so it cannot enter a settlement until staff record it.
    assert (any (\value -> isSettlementOrder value && textField "processorFeeStatus" value == Just "unknown") eligibleRows)
      "An order without a recorded processor cost was not shown as unknown"
    blockedSettlement <- httpJson manager port "POST" "/merch/admin/settlements" adminHeaders (Just settlementBody)
    case blockedSettlement of
      (409, _, raw) -> assert ("TDF-MERCH-RUNTIME05" `BS.isInfixOf` BL.toStrict raw)
        "The settlement refusal did not name the order whose processor cost is unknown"
      (code, _, _) -> fail ("A settlement was prepared with an unknown processor cost: HTTP " <> show code)
    let processorFeePath = "/merch/admin/orders/" <> T.unpack settlementOrderId <> "/processor-fee"
        processorFeeBody = Aeson.object
          [ "amountMinor" Aeson..= (0 :: Int)
          , "evidenceReference" Aeson..= ("SYNTHETIC-STATEMENT-005" :: Text)
          , "note" Aeson..= ("Synthetic statement shows no charge for this payment." :: Text)
          ]
    _ <- httpJson manager port "POST" processorFeePath outsiderHeaders (Just processorFeeBody)
      >>= expectStatus 403 "Non-admin processor cost"
    recordedFee <- httpJson manager port "POST" processorFeePath adminHeaders (Just processorFeeBody)
      >>= expectStatus 200 "Processor cost recorded by staff"
    assert (textField "processorFeeStatus" recordedFee == Just "staff_recorded"
      && integerField "processorFeeMinor" recordedFee == Just 0 && integerField "sellerNetMinor" recordedFee == Just 5000)
      "A recorded zero processor cost changed what the seller is owed or kept the order unknown"
    _ <- httpJson manager port "POST" "/merch/admin/settlements" adminHeaders (Just outsidePeriodBody)
      >>= expectStatus 409 "Settlement order outside accounting period"
    settlement <- httpJson manager port "POST" "/merch/admin/settlements" adminHeaders (Just settlementBody)
      >>= expectStatus 201 "Settlement preparation"
    settlementId <- maybe (fail "Settlement response omitted id") pure (textField "id" settlement)
    assert (textField "status" settlement == Just "under_review")
      "Settlement preparation implied approval or payment"
    _ <- httpJson manager port "GET" "/merch/admin/settlements?status=under_review" independentAdminHeaders Nothing
      >>= expectStatus 200 "Settlement review queue"
    let settlementStatusPath = "/merch/admin/settlements/" <> T.unpack settlementId <> "/status"
        approvalBody = Aeson.object
          [ "status" Aeson..= ("approved" :: Text)
          , "reason" Aeson..= ("Independently checked against the synthetic reconciliation data." :: Text)
          ]
        holdBody = Aeson.object
          [ "status" Aeson..= ("held" :: Text)
          , "reason" Aeson..= ("Synthetic discrepancy requires independent review." :: Text)
          ]
    _ <- httpJson manager port "PATCH" settlementStatusPath adminHeaders (Just approvalBody)
      >>= expectStatus 409 "Settlement self-approval"
    heldSettlement <- httpJson manager port "PATCH" settlementStatusPath independentAdminHeaders (Just holdBody)
      >>= expectStatus 200 "Independent settlement hold"
    assert (textField "status" heldSettlement == Just "held")
      "Independent review did not place the settlement on hold"
    -- MKT-MERCH-PAYOUT-001: no approval towards details nobody has confirmed.
    let payoutPath = "/merch/seller/stores/" <> storeId <> "/payout-profile"
        adminPayoutPath = "/merch/admin/stores/" <> storeId <> "/payout-profile"
        payoutBody = Aeson.object
          [ "taxRegime" Aeson..= ("rimpe_emprendedor" :: Text)
          , "taxId" Aeson..= ("1790000000001" :: Text)
          , "legalName" Aeson..= ("Synthetic Runtime Seller" :: Text)
          , "bankName" Aeson..= ("Banco Sintético" :: Text)
          , "accountType" Aeson..= ("savings" :: Text)
          , "accountNumber" Aeson..= ("2200123456" :: Text)
          , "accountHolderName" Aeson..= ("Synthetic Runtime Seller" :: Text)
          , "accountHolderId" Aeson..= ("1790000000" :: Text)
          , "sellerOfRecordAccepted" Aeson..= True
          ]
    _ <- httpJson manager port "PATCH" settlementStatusPath independentAdminHeaders (Just approvalBody)
      >>= expectStatus 409 "Settlement approval without payout details"
    _ <- httpJson manager port "PUT" payoutPath outsiderHeaders (Just payoutBody)
      >>= expectStatus 403 "Outsider payout details"
    submittedPayout <- httpJson manager port "PUT" payoutPath ownerHeaders (Just payoutBody)
      >>= expectStatus 200 "Owner payout details"
    assert (textField "status" submittedPayout == Just "submitted")
      "New payout details were not left for verification"
    assert (textField "accountNumber" submittedPayout /= Just "2200123456")
      "The seller view returned the whole account number"
    _ <- httpJson manager port "PATCH" settlementStatusPath independentAdminHeaders (Just approvalBody)
      >>= expectStatus 409 "Settlement approval with unverified payout details"
    _ <- httpJson manager port "GET" adminPayoutPath ownerHeaders Nothing
      >>= expectStatus 403 "Seller read of the staff payout view"
    -- Verification names the version that was read, so details replaced after
    -- the read stay unverified.
    let verifyBody version = Just (Aeson.object ["expectedVersion" Aeson..= (version :: Int64)])
        readPayoutVersion label = do
          reviewed <- httpJson manager port "GET" adminPayoutPath adminHeaders Nothing
            >>= expectStatus 200 label
          maybe (fail (label <> " omitted the version")) pure (integerField "version" reviewed)
    reviewedVersion <- readPayoutVersion "Staff read of the payout details"
    _ <- httpJson manager port "POST" (adminPayoutPath <> "/verify") adminHeaders Nothing
      >>= expectStatus 400 "Payout details verification without the reviewed version"
    _ <- httpJson manager port "PUT" payoutPath ownerHeaders (Just payoutBody)
      >>= expectStatus 200 "Owner payout details replaced after the staff read"
    _ <- httpJson manager port "POST" (adminPayoutPath <> "/verify") adminHeaders (verifyBody reviewedVersion)
      >>= expectStatus 409 "Payout details verification of a version that was replaced"
    currentVersion <- readPayoutVersion "Staff read of the replaced payout details"
    verifiedPayout <- httpJson manager port "POST" (adminPayoutPath <> "/verify") adminHeaders (verifyBody currentVersion)
      >>= expectStatus 200 "Payout details verification"
    assert (textField "status" verifiedPayout == Just "verified")
      "Verification did not mark the payout details"
    -- Approval checks the details in its own transaction and waits for a
    -- replacement that is being saved: here the replacement holds the row,
    -- the approval must not answer before it commits, and must then refuse.
    approvalDuringReplacement <- newEmptyMVar
    answeredEarly <- runSqlPool (do
      rawExecute
        "UPDATE merch_store_payout_profile SET account_number='2200999999' WHERE store_id=?::uuid"
        [PersistText (T.pack storeId)]
      liftIO $ do
        _ <- forkIO (httpJson manager port "PATCH" settlementStatusPath independentAdminHeaders (Just approvalBody)
          >>= putMVar approvalDuringReplacement)
        threadDelay 1500000
        not <$> isEmptyMVar approvalDuringReplacement) pool
    assert (not answeredEarly) "Settlement approval did not wait for payout details that were being replaced"
    _ <- takeMVar approvalDuringReplacement
      >>= expectStatus 409 "Settlement approval over payout details replaced meanwhile"
    replacedVersion <- readPayoutVersion "Staff read of the payout details replaced during approval"
    _ <- httpJson manager port "POST" (adminPayoutPath <> "/verify") adminHeaders (verifyBody replacedVersion)
      >>= expectStatus 200 "Payout details verification after the replacement"
    approvedSettlement <- httpJson manager port "PATCH" settlementStatusPath independentAdminHeaders (Just approvalBody)
      >>= expectStatus 200 "Independent approval after settlement hold"
    assert (textField "status" approvedSettlement == Just "approved")
      "Independent review did not approve the settlement"

    paidAt <- BS8.pack . iso8601Show <$> getCurrentTime
    let evidenceBytes = encodePng (generateImage (\_ _ -> PixelRGB8 32 64 96) 4 4)
        evidenceHeaders = ("Idempotency-Key","runtime-settlement-payment-001") : independentAdminHeaders
        evidenceFields reference =
          [ ("paidAt",paidAt)
          , ("externalReference",reference)
          , ("notes","Synthetic receipt; no real bank transfer or provider was used.")
          ]
        evidencePath = "/merch/admin/settlements/" <> T.unpack settlementId <> "/payment-evidence"
    paidSettlement <- httpMultipart manager port evidencePath evidenceHeaders
      (evidenceFields "SYNTHETIC-BANK-REFERENCE-001") "synthetic-receipt.png" "image/png" evidenceBytes
      >>= expectStatus 200 "Settlement payment evidence"
    paidSettlementRetry <- httpMultipart manager port evidencePath evidenceHeaders
      (evidenceFields "SYNTHETIC-BANK-REFERENCE-001") "synthetic-receipt.png" "image/png" evidenceBytes
      >>= expectStatus 200 "Settlement payment evidence retry"
    assert (textField "status" paidSettlement == Just "paid" && textField "status" paidSettlementRetry == Just "paid")
      "Private payment evidence did not idempotently record the paid settlement"
    _ <- httpMultipart manager port evidencePath evidenceHeaders
      (evidenceFields "DIFFERENT-REFERENCE") "synthetic-receipt.png" "image/png" evidenceBytes
      >>= expectStatus 409 "Conflicting settlement payment evidence retry"
    evidenceObjectKey <- maybe (fail "Paid settlement omitted evidence object key") pure (textField "evidenceObjectKey" paidSettlement)
    evidenceFileName <- maybe (fail "Settlement evidence object key was outside its private namespace") pure
      (T.stripPrefix ("merch-settlements/" <> settlementId <> "/") evidenceObjectKey)
    evidenceExists <- doesFileExist
      (settlementEvidenceRoot </> T.unpack settlementId </> T.unpack evidenceFileName)
    assert evidenceExists "Re-encoded private settlement evidence was not persisted"

    persistedSettlement <- runSqlPool (rawSql
      "SELECT settlement.status,order_record.settlement_status,(SELECT count(*) FROM merch_settlement_payment_evidence evidence WHERE evidence.settlement_id=settlement.id),(SELECT count(*) FROM merch_audit_event audit WHERE audit.entity_type='settlement' AND audit.entity_id=settlement.id::text AND audit.action='settlement.payment_recorded') FROM merch_settlement settlement JOIN merch_settlement_order linked ON linked.settlement_id=settlement.id JOIN merch_order order_record ON order_record.id=linked.order_id WHERE settlement.id=?::uuid"
      [PersistText settlementId]
      :: SqlPersistT IO [(Single Text,Single Text,Single Int64,Single Int64)]) pool
    assert (persistedSettlement == [(Single "paid",Single "paid",Single 1,Single 1)])
      "Settlement evidence did not preserve one paid ledger state and one audit event"

    runSqlPool (rawExecute
      "INSERT INTO merch_order_issue(id,order_id,opened_by_type,issue_type,status,public_message,idempotency_key,request_sha256) VALUES(?::uuid,?::uuid,'buyer','refund','staff_review','Synthetic paid-order refund case used to verify canonical finance boundaries.','runtime-issue-refund-002',encode(digest('runtime-issue-refund-request-002','sha256'),'hex'))"
      [PersistText settlementRefundIssueId,PersistText settlementOrderId]) pool
    _ <- httpJson manager port "GET" "/merch/admin/refunds" outsiderHeaders Nothing
      >>= expectStatus 403 "Non-admin refund queue"
    let refundBody note = Aeson.object
          [ "issueId" Aeson..= settlementRefundIssueId
          , "amountMinor" Aeson..= Aeson.Null
          , "reasonCode" Aeson..= ("customer_request" :: Text)
          , "note" Aeson..= note
          ]
        refundHeaders = ("Idempotency-Key","runtime-merch-refund-0001") : adminHeaders
        refundPath = "/merch/admin/orders/" <> T.unpack settlementOrderId <> "/refunds"
    refund <- httpJson manager port "POST" refundPath refundHeaders
      (Just (refundBody ("Synthetic full refund preparation; no provider call." :: Text)))
      >>= expectStatus 201 "Canonical merch refund request"
    refundRetry <- httpJson manager port "POST" refundPath refundHeaders
      (Just (refundBody ("Synthetic full refund preparation; no provider call." :: Text)))
      >>= expectStatus 201 "Canonical merch refund request retry"
    refundId <- maybe (fail "Refund response omitted id") pure (textField "id" refund)
    assert (textField "id" refundRetry == Just refundId
      && textField "status" refund == Just "requested"
      && field "executionAvailable" refund == Just (Aeson.Bool False))
      "Refund request was not idempotent or implied provider execution"
    _ <- httpJson manager port "POST" refundPath refundHeaders
      (Just (refundBody ("Conflicting note for the same immutable request." :: Text)))
      >>= expectStatus 409 "Conflicting merch refund retry"
    requestedRefunds <- httpJson manager port "GET" "/merch/admin/refunds?status=requested" adminHeaders Nothing
      >>= expectStatus 200 "Merch refund review queue"
    assert (any ((== Just refundId) . textField "id") (case requestedRefunds of Aeson.Array rows -> toList rows; _ -> []))
      "Requested refund was missing from the strict-admin queue"
    let refundStatusPath = "/merch/admin/refunds/" <> T.unpack refundId <> "/status"
        approveRefundBody = Aeson.object
          [ "decision" Aeson..= ("approve" :: Text)
          , "reviewNote" Aeson..= ("Independent synthetic approval; execution remains disabled." :: Text)
          ]
    _ <- httpJson manager port "PATCH" refundStatusPath adminHeaders (Just approveRefundBody)
      >>= expectStatus 409 "Refund self-approval"
    approvedRefund <- httpJson manager port "PATCH" refundStatusPath independentAdminHeaders (Just approveRefundBody)
      >>= expectStatus 200 "Independent refund approval"
    -- Approval only makes the refund executable: nothing was sent to PayPal.
    assert (textField "status" approvedRefund == Just "approved"
      && field "executionAvailable" approvedRefund == Just (Aeson.Bool True)
      && field "executionState" approvedRefund == Nothing
      && textField "providerRefundId" approvedRefund == Nothing)
      "Refund approval executed or implied an unverified provider refund"
    persistedRefund <- runSqlPool (rawSql
      "SELECT refund.status,order_record.refund_status,checkout.status,checkout.refunded_minor,count(allocation.id),sum(allocation.amount_minor),(SELECT count(*) FROM merch_audit_event audit WHERE audit.entity_type='refund' AND audit.entity_id=refund.id::text) FROM commerce_refund refund JOIN merch_refund_case case_record ON case_record.refund_id=refund.id JOIN merch_order order_record ON order_record.id=case_record.order_id JOIN commerce_checkout_session checkout ON checkout.id=refund.checkout_id JOIN commerce_refund_allocation allocation ON allocation.refund_id=refund.id WHERE refund.id=?::uuid GROUP BY refund.status,order_record.refund_status,checkout.status,checkout.refunded_minor,refund.id"
      [PersistText refundId]
      :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Int64,Single Int64,Single Int64,Single Int64)]) pool
    assert (persistedRefund == [(Single "approved",Single "approved",Single "paid",Single 0,Single 2,Single 5500,Single 2)])
      "Refund did not preserve two-line allocation, dual control, audit, and unpaid provider state"

    runSqlPool (rawExecute
      "INSERT INTO commerce_dispute(id,checkout_id,payment_attempt_id,provider_dispute_id,kind,status,amount_minor,currency,reason_code,opened_at,due_at) VALUES('9d000000-0000-4000-8000-000000000005','9a000000-0000-4000-8000-000000000005','9c000000-0000-4000-8000-000000000005','SYNTHETIC-PROVIDER-DISPUTE-005','inquiry','needs_response',5500,'USD','synthetic_inquiry',now(),now()+interval '7 days')"
      []) pool
    _ <- httpJson manager port "GET" "/merch/admin/disputes" outsiderHeaders Nothing
      >>= expectStatus 403 "Non-admin dispute queue"
    disputes <- httpJson manager port "GET" "/merch/admin/disputes" adminHeaders Nothing
      >>= expectStatus 200 "Read-only canonical dispute queue"
    let disputeRows = case disputes of Aeson.Array rows -> toList rows; _ -> []
    assert (any ((== Just "SYNTHETIC-PROVIDER-DISPUTE-005") . textField "providerDisputeId") disputeRows
      && any ((== Just ("inquiry" :: Text)) . textField "kind") disputeRows)
      "Provider-originated dispute was not exposed read-only to strict administrators"
    disputeState <- runSqlPool (rawSql
      "SELECT dispute_status,payment_status,settlement_status FROM merch_order WHERE id=?::uuid"
      [PersistText settlementOrderId] :: SqlPersistT IO [(Single Text,Single Text,Single Text)]) pool
    assert (disputeState == [(Single "inquiry",Single "paid",Single "paid")])
      "Dispute monitoring conflated dispute, payment, or settlement state"

    let cancelRefundBody = Aeson.object
          [ "decision" Aeson..= ("cancel" :: Text)
          , "reviewNote" Aeson..= ("Synthetic cancellation before any provider execution." :: Text)
          ]
    cancelledRefund <- httpJson manager port "PATCH" refundStatusPath adminHeaders (Just cancelRefundBody)
      >>= expectStatus 200 "Approved refund cancellation before execution"
    assert (textField "status" cancelledRefund == Just "cancelled")
      "Refund cancellation was not retained independently"

    let cancellationBody = Aeson.object
          ["reason" Aeson..= ("Synthetic buyer cancels before any payment attempt." :: Text)]
        cancellationHeaders = ("Idempotency-Key","runtime-http-cancel-001") : orderHeaders
    cancelled <- httpJson manager port "POST" (orderPath "/cancel") cancellationHeaders (Just cancellationBody)
      >>= expectStatus 200 "Guest cancellation"
    cancellationRetry <- httpJson manager port "POST" (orderPath "/cancel") cancellationHeaders (Just cancellationBody)
      >>= expectStatus 200 "Guest cancellation retry"
    assert (textField "commercialStatus" cancelled == Just "cancelled"
      && textField "paymentStatus" cancellationRetry == Just "cancelled"
      && textField "fulfillmentStatus" cancellationRetry == Just "cancelled")
      "HTTP cancellation did not preserve independent terminal states"

    persisted <- runSqlPool (rawSql
      "SELECT order_record.payment_status,order_record.fulfillment_status,checkout.status,reservation.status,variant.stock_reserved,(SELECT count(*) FROM merch_order duplicate WHERE duplicate.store_id=order_record.store_id AND duplicate.create_idempotency_key='runtime-http-checkout-001'),(SELECT count(*) FROM commerce_payment_attempt attempt WHERE attempt.checkout_id=checkout.id) FROM merch_order order_record JOIN commerce_checkout_session checkout ON checkout.id=order_record.checkout_id JOIN merch_inventory_reservation reservation ON reservation.order_id=order_record.id JOIN merch_product_variant variant ON variant.id=reservation.variant_id WHERE order_record.id=?::uuid"
      [PersistText orderId]
      :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Text,Single Int,Single Int64,Single Int64)]) pool
    case persisted of
      [(Single payment,Single fulfillment,Single checkoutStatus,Single reservationStatus,Single reserved,Single duplicateCount,Single paymentAttemptCount)] -> do
        assert (payment == "cancelled" && fulfillment == "cancelled" && checkoutStatus == "cancelled")
          "Persisted HTTP order states were not independently cancelled"
        assert (reservationStatus == "released" && reserved == 0)
          "HTTP cancellation did not release its stock reservation exactly once"
        assert (duplicateCount == 1) "HTTP checkout idempotency created a duplicate order"
        assert (paymentAttemptCount == 0) "Synthetic HTTP checkout unexpectedly created a payment attempt"
      _ -> fail "HTTP checkout persistence evidence was missing or ambiguous"
    pilotCommission <- runSqlPool (rawSql
      "SELECT commission_bps FROM merch_commission_policy WHERE store_id=?::uuid AND effective_until IS NULL"
      [PersistText (maybe "" id applicationId)] :: SqlPersistT IO [Single Int]) pool
    assert (pilotCommission == [Single 0])
      "Administrator pilot approval did not persist the audited 0% commission override"

runChecks :: String -> IO ()
runChecks databaseUrl = do
  pool <- makePool (BS8.pack databaseUrl)
  let env = Env { envPool = pool, envConfig = error "Merch runtime test does not read AppConfig" }
      storeId = requiredUuid "92000000-0000-4000-8000-000000000001"
      orderId = requiredUuid "98000000-0000-4000-8000-000000000004"
      shippingIssueId = requiredUuid "94000000-0000-4000-8000-000000000001"
      refundIssueId = requiredUuid "94000000-0000-4000-8000-000000000002"
      owner = AuthedUser (toSqlKey 900002) [] empty Nothing Nothing
      collaborator = AuthedUser (toSqlKey 900003) [] empty Nothing Nothing
      otherSeller = AuthedUser (toSqlKey 900004) [] empty Nothing Nothing
      strictAdmin = AuthedUser (toSqlKey 900005) [Admin] (modulesForRoles [Admin]) Nothing Nothing
      _capabilities
        :<|> _storefronts
        :<|> _storefront
        :<|> _product
        :<|> _createCart
        :<|> _getCart
        :<|> _putCartItem
        :<|> _deleteCartItem
        :<|> _checkout
        :<|> getOrder
        :<|> _createIssue
        :<|> cancelOrder
        :<|> _previewDiscount
        :<|> _selectBankTransfer
        :<|> _submitBankTransferEvidence
        :<|> _createPaypalOrder
        :<|> _capturePaypalOrder
        :<|> _createDatafastCheckout
        :<|> _confirmDatafastPayment = merchPublicServer
      cancellation = MerchCancellationRequest "Synthetic buyer no longer wants this unpaid order"

  hidden <- runHandler (runReaderT (getOrder orderId (Just "wrong-private-token")) env)
  case hidden of
    Left err -> assert (errHTTPCode err == 404) "Wrong order capability did not produce a non-enumerating 404"
    Right _ -> fail "Wrong order capability exposed a private order"

  cancelled <- runHandler (runReaderT (cancelOrder orderId (Just "runtime-order-token") (Just "runtime-cancel-key-001") cancellation) env)
  case cancelled of
    Left err -> fail ("Valid unpaid cancellation failed with HTTP " <> show (errHTTPCode err))
    Right _ -> pure ()

  retried <- runHandler (runReaderT (cancelOrder orderId (Just "runtime-order-token") (Just "runtime-cancel-key-001") cancellation) env)
  case retried of
    Left err -> fail ("Idempotent cancellation retry failed with HTTP " <> show (errHTTPCode err))
    Right _ -> pure ()

  conflict <- runHandler (runReaderT (cancelOrder orderId (Just "runtime-order-token") (Just "runtime-cancel-key-001") (MerchCancellationRequest "A different cancellation reason for the same key")) env)
  case conflict of
    Left err -> assert (errHTTPCode err == 409) "Conflicting cancellation retry did not return 409"
    Right _ -> fail "Conflicting cancellation retry was accepted"

  let runOrders user =
        let _a :<|> _b :<|> _c :<|> _d :<|> _e :<|> _f :<|> _g :<|> _h
              :<|> _i :<|> _j :<|> _k :<|> _l :<|> _m :<|> _n :<|> _o
              :<|> _p :<|> scopedOrders :<|> _rest = merchProtectedServer user
        in runHandler (runReaderT (scopedOrders storeId Nothing) env)
  ownerResult <- runOrders owner
  collaboratorResult <- runOrders collaborator
  outsiderResult <- runOrders otherSeller
  ownerRows <- either (fail . show) pure ownerResult
  collaboratorRows <- either (fail . show) pure collaboratorResult
  assert (not (null ownerRows) && not (null collaboratorRows)) "Authorized seller order handlers returned no scoped rows"
  case outsiderResult of
    Left err -> assert (errHTTPCode err == 403) "Cross-seller order access did not return 403"
    Right _ -> fail "A seller read another seller's orders"
  let collaboratorLeaksFinance (Aeson.Object value) =
        any (\name -> KeyMap.member (AesonKey.fromText name) value)
          ["sellerNetMinor", "tdfCommissionMinor", "processorFeeMinor", "processorFeeStatus"]
      collaboratorLeaksFinance _ = True
  assert (not (any collaboratorLeaksFinance collaboratorRows)) "Orders permission leaked finance-only totals"

  let runIssueHandlers user =
        let _a :<|> _b :<|> _c :<|> _d :<|> _e :<|> _f :<|> _g :<|> _h
              :<|> _i :<|> _j :<|> _k :<|> _l :<|> _m :<|> _n :<|> _o
              :<|> _p :<|> _orders :<|> scopedIssues :<|> updateScopedIssue :<|> _rest = merchProtectedServer user
        in (scopedIssues, updateScopedIssue)
      (collaboratorIssues, collaboratorUpdateIssue) = runIssueHandlers collaborator
      (outsiderIssues, _) = runIssueHandlers otherSeller
  issueRows <- runHandler (runReaderT (collaboratorIssues storeId Nothing) env) >>= either (fail . show) pure
  assert (length issueRows == 3) "Orders collaborator could not read the store-scoped issue queue"
  outsiderIssueResult <- runHandler (runReaderT (outsiderIssues storeId Nothing) env)
  case outsiderIssueResult of
    Left err -> assert (errHTTPCode err == 403) "Cross-seller issue access did not return 403"
    Right _ -> fail "A seller read another seller's support cases"
  resolvedIssue <- runHandler (runReaderT (collaboratorUpdateIssue storeId shippingIssueId (MerchIssueTriageRequest "resolved" (Just "The synthetic shipping question was resolved safely.") Nothing)) env)
  either (fail . show) (const (pure ())) resolvedIssue
  forbiddenFinancialClose <- runHandler (runReaderT (collaboratorUpdateIssue storeId refundIssueId (MerchIssueTriageRequest "resolved" (Just "This seller must not decide the financial outcome.") Nothing)) env)
  case forbiddenFinancialClose of
    Left err -> assert (errHTTPCode err == 409) "Seller financial closure did not return 409"
    Right _ -> fail "A seller resolved a refund case without staff review"
  escalatedIssue <- runHandler (runReaderT (collaboratorUpdateIssue storeId refundIssueId (MerchIssueTriageRequest "staff_review" Nothing (Just "Synthetic escalation without payment mutation"))) env)
  either (fail . show) (const (pure ())) escalatedIssue
  sellerTakeback <- runHandler (runReaderT (collaboratorUpdateIssue storeId refundIssueId (MerchIssueTriageRequest "seller_review" Nothing Nothing)) env)
  case sellerTakeback of
    Left err -> assert (errHTTPCode err == 409) "Seller took a case back after staff escalation"
    Right _ -> fail "A seller took control of a staff-review case"
  let runAdminIssueHandlers user =
        let _a :<|> _b :<|> _c :<|> _d :<|> _e :<|> _f :<|> _g :<|> _h
              :<|> _i :<|> _j :<|> _k :<|> _l :<|> _m :<|> _n :<|> _o :<|> _p
              :<|> _q :<|> _r :<|> _s :<|> _t :<|> _u :<|> _v :<|> _w :<|> _x
              :<|> scopedAdminIssues :<|> scopedAdminUpdateIssue :<|> _rest = merchProtectedServer user
        in (scopedAdminIssues, scopedAdminUpdateIssue)
      (adminIssues, adminUpdateIssue) = runAdminIssueHandlers strictAdmin
  adminIssueRows <- runHandler (runReaderT (adminIssues Nothing) env) >>= either (fail . show) pure
  assert (length adminIssueRows == 3) "Strict administrator could not read the cross-store issue queue"
  adminResolution <- runHandler (runReaderT (adminUpdateIssue refundIssueId (MerchIssueTriageRequest "resolved" (Just "Refund review completed using the independent synthetic workflow.") (Just "No provider or real funds were used"))) env)
  either (fail . show) (const (pure ())) adminResolution

  issueStates <- runSqlPool (rawSql
    "SELECT id::text,status FROM merch_order_issue WHERE id=ANY(?::uuid[]) ORDER BY id"
    [PersistArray [PersistText (UUID.toText shippingIssueId),PersistText (UUID.toText refundIssueId)]]
    :: SqlPersistT IO [(Single Text,Single Text)]) pool
  assert (map (\(Single _issueId,Single status) -> status) issueStates == ["resolved","resolved"]) "Seller/staff issue transitions were not persisted independently"

  states <- runSqlPool (rawSql
    "SELECT order_record.commercial_status,order_record.payment_status,order_record.fulfillment_status,checkout.status,reservation.status,variant.stock_reserved,(SELECT count(*) FROM merch_order_issue issue WHERE issue.order_id=order_record.id),(SELECT count(*) FROM merch_audit_event audit WHERE audit.entity_type='order' AND audit.entity_id=order_record.id::text AND audit.action='order.cancelled_before_payment'),(SELECT count(*) FROM merch_audit_event audit WHERE audit.entity_type='order_issue' AND audit.action='order_issue.status_changed') FROM merch_order order_record JOIN commerce_checkout_session checkout ON checkout.id=order_record.checkout_id JOIN merch_inventory_reservation reservation ON reservation.order_id=order_record.id JOIN merch_product_variant variant ON variant.id=reservation.variant_id WHERE order_record.id=?::uuid"
    [PersistText (UUID.toText orderId)]
    :: SqlPersistT IO [(Single Text,Single Text,Single Text,Single Text,Single Text,Single Int,Single Int64,Single Int64,Single Int64)]) pool
  case states of
    [(Single commercial,Single payment,Single fulfillment,Single checkoutStatus,Single reservationStatus,Single reserved,Single issueCount,Single cancellationAuditCount,Single issueAuditCount)] -> do
      assert (commercial == "cancelled") "Commercial status was not cancelled"
      assert (payment == "cancelled") "Checkout trigger did not keep payment status separate and cancelled"
      assert (fulfillment == "cancelled") "Fulfillment status was not independently cancelled"
      assert (checkoutStatus == "cancelled") "Canonical checkout was not cancelled"
      assert (reservationStatus == "released" && reserved == 0) "Reserved stock was not released exactly once"
      assert (issueCount == 3 && cancellationAuditCount == 1) "Cancellation retry duplicated issue or audit evidence"
      assert (issueAuditCount == 3) "Issue triage did not record exactly one audit row per accepted transition"
    _ -> fail "Cancellation runtime state was missing or ambiguous"
