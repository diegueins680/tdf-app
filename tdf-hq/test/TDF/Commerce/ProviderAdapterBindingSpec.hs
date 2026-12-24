{-# LANGUAGE OverloadedStrings #-}

-- | PAY-ADAPTER-BINDING-001: a hosted-provider adapter admits a payment result
-- only when the provider's reference, amount and currency equal the stored
-- expectation, and money conversion is exact.
module TDF.Commerce.ProviderAdapterBindingSpec (spec) where

import           Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import           Data.Either (isLeft, isRight)
import           Data.Int (Int64)
import           Data.Scientific (scientific)
import qualified Data.Text as T
import           Data.Time (UTCTime)
import           Test.Hspec
import           Test.QuickCheck

import           TDF.Commerce.CheckoutStore (CheckoutEnvironment (..))
import           TDF.Commerce.ProviderAdapter
import           TDF.Commerce.ProviderAdapter.PayPhone
import           TDF.Commerce.ProviderAdapter.PlaceToPay
import           TDF.Commerce.ProviderCapabilities (ProviderOutcomeCertainty (..), hostedSessionCanRetry)

newtype Ref = Ref T.Text deriving (Show)

instance Arbitrary Ref where
  arbitrary = Ref . T.pack <$> (chooseInt (1, 12) >>= \n -> vectorOf n (elements (['a'..'z'] ++ ['0'..'9'])))

newtype Currency = Currency T.Text deriving (Show)

instance Arbitrary Currency where
  arbitrary = Currency <$> elements ["USD", "usd", "Usd", "EUR", "COP"]

positiveMinor :: Gen Int64
positiveMinor = frequency [(8, fromIntegral <$> chooseInt (1, 5000000)), (1, choose (1, maxBound `div` 1000))]

-- | A binding the provider reports, and whether it equals the expectation.
data Reported = Reported
  { repReference :: T.Text
  , repAmount    :: Int64
  , repCurrency  :: T.Text
  , repMatches   :: Bool
  } deriving (Show)

genReported :: ExpectedPayment -> Gen Reported
genReported expected = do
  Ref otherRef <- arbitrary
  otherAmount <- positiveMinor
  Currency otherCurrency <- arbitrary
  caseLabel <- chooseInt (0 :: Int, 4)
  let sameCurrencyDifferentCase = T.toLower (epCurrency expected)
      reported = case caseLabel of
        0 -> (epReference expected, epAmountMinor expected, epCurrency expected)
        1 -> (epReference expected, epAmountMinor expected, sameCurrencyDifferentCase)
        2 -> (otherRef, epAmountMinor expected, epCurrency expected)
        3 -> (epReference expected, otherAmount, epCurrency expected)
        _ -> (epReference expected, epAmountMinor expected, otherCurrency)
      (r, a, c) = reported
  pure (Reported r a c
    (r == epReference expected && a == epAmountMinor expected
      && normalizedCurrency c == normalizedCurrency (epCurrency expected)))

genExpected :: Gen ExpectedPayment
genExpected = do
  Ref r <- arbitrary
  a <- positiveMinor
  Currency c <- arbitrary
  pure (ExpectedPayment r a c)

placeToPay :: ProviderAdapter
placeToPay = either (error . show) id $ placeToPayAdapter PlaceToPayConfig
  { ptpEnvironment = CheckoutSandbox
  , ptpLogin = "login"
  , ptpSecretKey = "secret-key-value"
  , ptpPaymentMethods = []
  }

payPhone :: ProviderAdapter
payPhone = either (error . show) id $ payPhoneAdapter PayPhoneConfig
  { payPhoneToken = "token-value"
  , payPhoneStoreId = "store-1"
  , payPhoneCodingPassword = Nothing
  }

amountJson :: T.Text -> Int64 -> Value
amountJson currency minor = object ["currency" .= currency, "total" .= scientific (fromIntegral minor) (-2)]

adjustKey :: (Value -> Value) -> Key.Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustKey change key fields = case KeyMap.lookup key fields of
  Just value -> KeyMap.insert key (change value) fields
  Nothing -> fields

placeToPayQuery :: T.Text -> Reported -> [T.Text] -> Value
placeToPayQuery status reported transactionStatuses = object
  [ "requestId" .= (4711 :: Int64)
  , "status" .= object ["status" .= status]
  , "request" .= object ["payment" .= object
      [ "reference" .= repReference reported
      , "amount" .= amountJson (repCurrency reported) (repAmount reported) ]]
  , "payment" .= map transaction transactionStatuses
  ]
  where
    transaction s = object
      [ "status" .= object ["status" .= s]
      , "refunded" .= False
      , "internalReference" .= (99 :: Int64)
      , "reference" .= repReference reported
      , "amount" .= object
          [ "from" .= amountJson (repCurrency reported) (repAmount reported)
          , "to" .= amountJson (repCurrency reported) (repAmount reported) ]
      ]

payPhoneQuery :: Reported -> Int -> Value
payPhoneQuery reported code = object
  [ "clientTransactionId" .= repReference reported
  , "transactionId" .= (7 :: Int64)
  , "amount" .= repAmount reported
  , "currency" .= repCurrency reported
  , "statusCode" .= code
  ]

locatorFor :: T.Text -> ExpectedPayment -> PaymentLocator
locatorFor externalId expected = PaymentLocator externalId expected

spec :: Spec
spec = describe "Provider adapter binding admission (PAY-ADAPTER-BINDING-001)" $ do
  describe "PlaceToPay query" $ do
    it "admits an approved session exactly when reference, amount and currency match" $
      property $ forAll genExpected $ \expected -> forAll (genReported expected) $ \reported ->
        let result = adapterParseResponse placeToPay AdapterQuery (locatorFor "4711" expected)
              (placeToPayQuery "APPROVED" reported ["APPROVED"])
        in if repMatches reported
             then case result of
               Right r -> adapterResultState r === AdapterSucceeded
                 .&&. adapterResultCertainty r === ProviderSucceeded
                 .&&. adapterResultAmountMinor r === Just (epAmountMinor expected)
               Left err -> counterexample (show err) False
             else property (isLeft result)
    it "never reports success without exactly one approved complete transaction" $
      property $ forAll genExpected $ \expected ->
        forAll (listOf (elements ["APPROVED", "REJECTED", "PENDING"])) $ \statuses ->
          let reported = Reported (epReference expected) (epAmountMinor expected) (epCurrency expected) True
              result = adapterParseResponse placeToPay AdapterQuery (locatorFor "4711" expected)
                (placeToPayQuery "APPROVED" reported statuses)
              approved = length (filter (== "APPROVED") statuses)
          in if approved == 1 && all (`elem` ["APPROVED", "REJECTED"]) statuses
               then property (isRight result)
               else property (isLeft result)
    it "rejects a session whose request id differs from the stored one" $
      property $ forAll genExpected $ \expected ->
        let reported = Reported (epReference expected) (epAmountMinor expected) (epCurrency expected) True
        in isLeft (adapterParseResponse placeToPay AdapterQuery (locatorFor "4712" expected)
             (placeToPayQuery "APPROVED" reported ["APPROVED"]))
    it "classifies rejected sessions as confirmed no-charge only when every transaction is rejected" $
      property $ forAll genExpected $ \expected ->
        let reported = Reported (epReference expected) (epAmountMinor expected) (epCurrency expected) True
            rejected = adapterParseResponse placeToPay AdapterQuery (locatorFor "4711" expected)
              (placeToPayQuery "REJECTED" reported ["REJECTED", "REJECTED"])
            mixed = adapterParseResponse placeToPay AdapterQuery (locatorFor "4711" expected)
              (placeToPayQuery "REJECTED" reported ["REJECTED", "PENDING"])
        in (fmap adapterResultCertainty rejected === Right ProviderConfirmedNoCharge)
             .&&. (fmap adapterResultCertainty mixed === Right ProviderAmbiguous)

  describe "PlaceToPay authorization code" $ do
    let reported = Reported "TDF-ref" 1150 "USD" True
        session statuses = placeToPayQuery "APPROVED" reported statuses
        withCode code value = case value of
          Object fields -> Object (adjustKey (codes code) "payment" fields)
          other -> other
        codes code value = case value of
          Array payments -> Array (fmap (setCode code) payments)
          other -> other
        setCode code value = case value of
          Object payment -> Object (KeyMap.insert "authorization" (String code) payment)
          other -> other
    it "reads the code of the one approved transaction, and nothing else" $ do
      placeToPayApprovedAuthorization (withCode " 000123 " (session ["APPROVED"]))
        `shouldBe` Just "000123"
      placeToPayApprovedAuthorization (withCode "000123" (session ["REJECTED", "APPROVED"]))
        `shouldBe` Just "000123"
      placeToPayApprovedAuthorization (session ["APPROVED"]) `shouldBe` Nothing
      placeToPayApprovedAuthorization (withCode "" (session ["APPROVED"])) `shouldBe` Nothing
      placeToPayApprovedAuthorization (withCode "000123" (session ["REJECTED"])) `shouldBe` Nothing
      placeToPayApprovedAuthorization (withCode "000123" (session ["APPROVED", "APPROVED"]))
        `shouldBe` Nothing
      placeToPayApprovedAuthorization (withCode (T.replicate 65 "9") (session ["APPROVED"]))
        `shouldBe` Nothing
      placeToPayApprovedAuthorization (toJSON ("not a session" :: T.Text)) `shouldBe` Nothing

  describe "PlaceToPay reversal" $ do
    let expected = ExpectedPayment "TDF-ref" 1150 "USD"
        reported = Reported "TDF-ref" 1150 "USD" True
        refundedFlag flag value = case value of
          Object session -> Object (adjustKey (mapPayments flag) "payment" session)
          other -> other
        mapPayments flag value = case value of
          Array payments -> Array (fmap (setRefunded flag) payments)
          other -> other
        setRefunded flag value = case value of
          Object payment -> Object (KeyMap.insert "refunded" (Bool flag) payment)
          other -> other
        settled value = do
          query <- adapterBuildSettledStatusQuery placeToPay context (locatorFor "4711" expected)
          parseStatusResponse query value
        context = AdapterContext (read "2026-12-24 16:00:00 UTC" :: UTCTime) (BS.replicate 32 7)
    it "reads the approved transaction of a paid session and names it for a reverse" $ do
      let result = settled (placeToPayQuery "APPROVED" reported ["APPROVED"])
      fmap adapterResultState result `shouldBe` Right AdapterSucceeded
      fmap adapterResultExternalId result `shouldBe` Right "99"
      fmap adapterResultAmountMinor result `shouldBe` Right (Just 1150)
    it "reads a refunded transaction as reversed, and nothing else" $ do
      fmap adapterResultState (settled (refundedFlag True (placeToPayQuery "APPROVED" reported ["APPROVED"])))
        `shouldBe` Right AdapterReversed
      settled (placeToPayQuery "APPROVED" reported ["APPROVED", "APPROVED"]) `shouldSatisfy` isLeft
      settled (placeToPayQuery "APPROVED" reported ["REJECTED"]) `shouldSatisfy` isLeft
      settled (placeToPayQuery "PENDING" reported ["APPROVED"]) `shouldSatisfy` isLeft
      settled (placeToPayQuery "APPROVED" (Reported "TDF-ref" 1151 "USD" False) ["APPROVED"])
        `shouldSatisfy` isLeft
    it "sends one whole-charge reverse for the transaction reference" $ do
      let mutation amount = PaymentMutation (locatorFor "99" expected) amount (acNow context)
          request = adapterBuildSameDayReverse placeToPay context (mutation 1150)
      fmap arUrl request `shouldBe` Right "https://checkout-test.placetopay.ec/api/reverse"
      fmap arOperation request `shouldBe` Right AdapterSameDayReverse
      let internalReference body = case body of
            Just (Object fields) -> KeyMap.lookup "internalReference" fields
            _ -> Nothing
      fmap (internalReference . arBody) request `shouldBe` Right (Just (Number 99))
      fmap arUrl (adapterBuildSameDayReverse placeToPay context (mutation 500)) `shouldSatisfy` isLeft
      fmap arUrl (adapterBuildSameDayReverse placeToPay context
        (PaymentMutation (locatorFor "not-a-number" expected) 1150 (acNow context))) `shouldSatisfy` isLeft
    it "confirms a reverse only on an approved answer" $ do
      let parse = adapterParseResponse placeToPay AdapterSameDayReverse (locatorFor "99" expected)
          answer status = object ["status" .= object ["status" .= (status :: T.Text)]]
          withPayment status = object
            [ "status" .= object ["status" .= ("APPROVED" :: T.Text)]
            , "payment" .= object ["status" .= object ["status" .= (status :: T.Text)]] ]
      fmap adapterResultState (parse (answer "APPROVED")) `shouldBe` Right AdapterReversed
      fmap adapterResultState (parse (withPayment "APPROVED")) `shouldBe` Right AdapterReversed
      parse (answer "REJECTED") `shouldSatisfy` isLeft
      parse (answer "FAILED") `shouldSatisfy` isLeft
      parse (withPayment "REJECTED") `shouldSatisfy` isLeft
      parse (object []) `shouldSatisfy` isLeft

  describe "hosted session fallback" $ do
    it "keeps every outstanding operation locked until a terminal, safe outcome" $ do
      let nonterminal = ["prepared", "in_flight", "processing", "requires_customer_action", "ambiguous", "succeeded"]
      [state | state <- nonterminal, hostedSessionCanRetry state ProviderNotContacted] `shouldBe` []
      hostedSessionCanRetry "confirmed_no_charge" ProviderConfirmedNoCharge `shouldBe` True
      hostedSessionCanRetry "failed" ProviderRejectedBeforeCreation `shouldBe` True
      hostedSessionCanRetry "failed" ProviderAmbiguous `shouldBe` False
      hostedSessionCanRetry "confirmed_no_charge" ProviderSucceeded `shouldBe` False

  describe "PayPhone create" $ do
    it "binds Button and wallet replies to the kind of attempt that requested them" $ do
      let create reference = adapterParseResponse payPhone AdapterCreate
            (PaymentLocator "pending" (ExpectedPayment reference 200 "USD"))
          button = create "TDFC-example"
          wallet = create "TDF-example"
          sale = object ["transactionId" .= (7 :: Int64)]
          prepared = object ["paymentId" .= ("prepare-id" :: T.Text),
            "payWithCard" .= ("https://pay.payphonetodoesposible.com/checkout" :: T.Text)]
      fmap adapterResultState (button prepared) `shouldBe` Right AdapterRequiresCustomerAction
      fmap adapterResultState (wallet sale) `shouldBe` Right AdapterPending
      button sale `shouldSatisfy` isLeft
      wallet prepared `shouldSatisfy` isLeft

  describe "PayPhone query" $ do
    it "admits a sale exactly when reference, amount and currency match" $
      property $ forAll genExpected $ \expected -> forAll (genReported expected) $ \reported ->
        forAll (chooseInt (0, 5)) $ \code ->
          let result = adapterParseResponse payPhone AdapterQuery (locatorFor "7" expected)
                (payPhoneQuery reported code)
          in if repMatches reported
               then case result of
                 Right r -> (adapterResultState r, adapterResultCertainty r) ===
                   (case code of
                      1 -> (AdapterPending, ProviderAmbiguous)
                      2 -> (AdapterCancelled, ProviderConfirmedNoCharge)
                      3 -> (AdapterSucceeded, ProviderSucceeded)
                      _ -> (AdapterUnknown, ProviderAmbiguous))
                 Left err -> counterexample (show err) False
               else property (isLeft result)
    it "never authenticates a callback" $
      property $ forAll genExpected $ \expected ->
        let callback = object ["TransactionId" .= (7 :: Int64), "ClientTransactionId" .= epReference expected, "StatusCode" .= (3 :: Int)]
        in case adapterAssessNotification payPhone callback of
             Right assessment -> not (notificationAuthenticated assessment) && notificationRequiresQuery assessment
             Left _ -> True

  describe "money conversion" $ do
    it "round-trips every minor amount through the provider decimal" $
      property $ forAll (choose (0, maxBound `div` 100)) $ \minor ->
        decimalToMinor (minorToDecimal minor) === Just minor
    it "rejects sub-cent precision" $ do
      decimalToMinor (scientific 10005 (-3)) `shouldBe` Nothing
      decimalToMinor (scientific 1 (-3)) `shouldBe` Nothing
    it "accepts a USD breakdown exactly when the components sum to a positive total" $
      property $ \(NonNegative a) (NonNegative b) (NonNegative c) (NonNegative d) (NonNegative e) extra ->
        let components = map fromIntegral [a, b, c, d, e :: Int] :: [Int64]
            total = sum components + fromIntegral (extra :: Int)
            money = MoneyBreakdown "USD" total (components !! 0) (components !! 1) (components !! 2) (components !! 3) (components !! 4)
        in isRight (validateUsdMoney money) === (extra == 0 && total > 0)
    it "rejects non-USD currencies and negative components" $ do
      validateUsdMoney (MoneyBreakdown "EUR" 100 100 0 0 0 0) `shouldSatisfy` isLeft
      validateUsdMoney (MoneyBreakdown "USD" 100 150 0 0 0 (-50)) `shouldSatisfy` isLeft
      validateUsdMoney (MoneyBreakdown "usd" 100 100 0 0 0 0) `shouldSatisfy` isRight
      toJSON (minorToDecimal 12345) `shouldBe` toJSON (scientific 12345 (-2))
