{-# LANGUAGE OverloadedStrings #-}

module TDF.Commerce.DatafastBuyerSpec (spec) where

import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString.Char8 as BS
import Data.Either (isLeft)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types.URI (parseQuery)
import Test.Hspec

import TDF.Commerce.DatafastBuyer
import TDF.Commerce.DatafastConfig
  ( DatafastTaxProjection(..), datafastUntaxedTaxParameters, encodeDatafastForm
  , parseDatafastTaxProjection )

details :: DatafastBuyerDetails
details = DatafastBuyerDetails
  { dbdDocumentType = "cedula", dbdDocument = "1712345678", dbdMiddleName = Nothing
  , dbdStreet = "Av. Amazonas N34-120 & Av. Colón", dbdPostcode = Nothing
  , dbdCountry = Nothing }

params :: DatafastBuyerDetails -> Either T.Text [(BS.ByteString, BS.ByteString)]
params d = datafastBuyerParameters "Buyer@Example.com " <$> validateDatafastBuyer d

spec :: Spec
spec = describe "Dataweb phase-two buyer fields" $ do
  describe "document" $ do
    it "keeps a 10-digit cédula and restores a dropped leading zero" $ do
      datafastDocumentId "cedula" "1712345678" `shouldBe` Right "1712345678"
      datafastDocumentId "cedula" "912345678" `shouldBe` Right "0912345678"
      datafastDocumentId "cedula" "091-234 5678" `shouldBe` Right "0912345678"
    it "truncates a 13-digit RUC to its first ten digits" $
      datafastDocumentId "RUC" "1793215092001" `shouldBe` Right "1793215092"
    it "refuses short, long, non-numeric and unknown documents" $ do
      mapM_ (\(kind, doc) -> datafastDocumentId kind doc `shouldSatisfy` isLeft)
        [ ("cedula", ""), ("cedula", "12345678"), ("cedula", "17123456789")
        , ("cedula", "17123A5678"), ("ruc", "1793215092"), ("ruc", "17932150920011")
        , ("pasaporte", "AB123456"), ("", "1712345678") ]

  describe "validation" $ do
    it "never invents defaults for missing buyer details" $
      requireDatafastBuyer (DatafastCheckoutRequest Nothing) `shouldSatisfy` isLeft
    it "refuses an empty or over-long street and a control character" $ do
      mapM_ (\street -> validateDatafastBuyer details { dbdStreet = street } `shouldSatisfy` isLeft)
        ["", "   ", T.replicate 101 "a", "Calle\n1"]
    it "bounds the optional middle name, postcode and country" $ do
      validateDatafastBuyer details { dbdMiddleName = Just "A" } `shouldSatisfy` isLeft
      validateDatafastBuyer details { dbdMiddleName = Just (T.replicate 51 "a") } `shouldSatisfy` isLeft
      validateDatafastBuyer details { dbdPostcode = Just "17 01 02 03 04" } `shouldSatisfy` isLeft
      validateDatafastBuyer details { dbdCountry = Just "ECU" } `shouldSatisfy` isLeft
      validateDatafastBuyer details { dbdMiddleName = Just " " } `shouldSatisfy` (not . isLeft)

  describe "parameters" $ do
    it "projects the documented customer, billing and shipping fields" $ do
      let Right fields = params details { dbdPostcode = Just "170102", dbdMiddleName = Just "Andrés" }
      lookup "customer.identificationDocType" fields `shouldBe` Just "IDCARD"
      lookup "customer.identificationDocId" fields `shouldBe` Just "1712345678"
      lookup "customer.middleName" fields `shouldBe` Just (TE.encodeUtf8 "Andrés")
      lookup "billing.country" fields `shouldBe` Just "EC"
      lookup "billing.postcode" fields `shouldBe` Just "170102"
      lookup "shipping.street1" fields `shouldBe` lookup "billing.street1" fields
    it "omits optional fields that were not supplied" $ do
      let Right fields = params details
      lookup "customer.middleName" fields `shouldBe` Nothing
      lookup "billing.postcode" fields `shouldBe` Nothing
    it "uses a stable pseudonymous customer id instead of the email" $ do
      let Right fields = params details
          Just customerId = lookup "customer.merchantCustomerId" fields
      BS.length customerId `shouldBe` 16
      BS.isInfixOf "example" customerId `shouldBe` False
      datafastMerchantCustomerId " buyer@example.com" `shouldBe` datafastMerchantCustomerId "BUYER@example.com"
      datafastMerchantCustomerId "a@example.com" `shouldNotBe` datafastMerchantCustomerId "b@example.com"
    it "survives form encoding without adding parameters" $ do
      let Right fields = params details
          decoded = parseQuery (encodeDatafastForm fields)
      length decoded `shouldBe` length fields
      lookup "billing.street1" decoded `shouldBe`
        Just (Just (TE.encodeUtf8 "Av. Amazonas N34-120 & Av. Colón"))

  describe "JSON" $ do
    it "accepts an empty body so a saved checkout can be reopened" $
      eitherDecode "{}" `shouldBe` Right (DatafastCheckoutRequest Nothing)
    it "round-trips buyer details and rejects unknown or null fields" $ do
      eitherDecode (encode (DatafastCheckoutRequest (Just details)))
        `shouldBe` Right (DatafastCheckoutRequest (Just details))
      (eitherDecode "{\"buyer\":null}" :: Either String DatafastCheckoutRequest) `shouldSatisfy` isLeft
      (eitherDecode "{\"other\":1}" :: Either String DatafastCheckoutRequest) `shouldSatisfy` isLeft
      (eitherDecode "{\"buyer\":{\"documentType\":\"cedula\",\"document\":\"1712345678\",\"street\":\"x\",\"extra\":1}}"
        :: Either String DatafastCheckoutRequest) `shouldSatisfy` isLeft
      (eitherDecode "{\"buyer\":{\"documentType\":\"cedula\",\"document\":\"1712345678\",\"street\":\"x\"}}"
        :: Either String DatafastCheckoutRequest) `shouldSatisfy` either (const False) (isJust . dcrBuyer)

  describe "tax breakdown" $ do
    it "is omitted unless the owner declares untaxed sales as base 0" $ do
      parseDatafastTaxProjection Nothing `shouldBe` Right DatafastTaxOmitted
      parseDatafastTaxProjection (Just " ") `shouldBe` Right DatafastTaxOmitted
      parseDatafastTaxProjection (Just "untaxed_base0") `shouldBe` Right DatafastTaxUntaxedBase0
      parseDatafastTaxProjection (Just "base0") `shouldSatisfy` isLeft
    it "puts the whole untaxed amount in base 0 with zero taxable base and IVA" $ do
      datafastUntaxedTaxParameters 315 `shouldBe` Right
        [ ("customParameters[SHOPPER_VAL_BASE0]", "3.15")
        , ("customParameters[SHOPPER_VAL_BASEIMP]", "0.00")
        , ("customParameters[SHOPPER_VAL_IVA]", "0.00") ]
      datafastUntaxedTaxParameters 5 `shouldBe` Right
        [ ("customParameters[SHOPPER_VAL_BASE0]", "0.05")
        , ("customParameters[SHOPPER_VAL_BASEIMP]", "0.00")
        , ("customParameters[SHOPPER_VAL_IVA]", "0.00") ]
      datafastUntaxedTaxParameters 0 `shouldSatisfy` isLeft
