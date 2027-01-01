{-# LANGUAGE OverloadedStrings #-}

-- | MKT-MERCH-FEE-001, MKT-MERCH-REFUND-EXEC-001: the decisions behind
-- recording a processor cost and executing an approved refund, apart from the
-- reads that feed them.
module TDF.Commerce.MerchRefundExecutionSpec (spec) where

import           Data.Aeson (Value, object, (.=))
import           Data.Either (isLeft)
import           Data.Int (Int64)
import           Data.Maybe (isNothing)
import           Data.Text (Text)
import           Test.Hspec

import           TDF.Commerce.MerchProcessorFee
import           TDF.Commerce.MerchRefundExecution

-- | Person 1 requested, person 2 approved, nothing started, PayPal payment.
approved :: RefundFacts
approved = RefundFacts
  { rfStatus = "approved"
  , rfRequestedBy = 1
  , rfApprovedBy = Just 2
  , rfRail = RailPayPal
  , rfExecution = Nothing
  , rfProviderRefundId = Nothing
  }

processing :: ExecutionState -> Maybe Text -> RefundFacts
processing state named = approved
  { rfStatus = "processing", rfExecution = Just state, rfProviderRefundId = named }

refundRecord :: Text -> Text -> Value
refundRecord value currency = object
  [ "id" .= ("REFUND-1" :: Text)
  , "seller_payable_breakdown" .= object
      [ "paypal_fee" .= object ["value" .= value, "currency_code" .= currency] ]
  ]

states :: [ExecutionState]
states = [minBound .. maxBound]

events :: [ExecutionEvent]
events = [minBound .. maxBound]

spec :: Spec
spec = describe "Store order processor cost and refund execution" $ do
  describe "provider amounts" $ do
    it "reads a decimal amount as integer minor units" $ do
      parseProviderMoney "1.07" `shouldBe` Just 107
      parseProviderMoney "0.5" `shouldBe` Just 50
      parseProviderMoney "12" `shouldBe` Just 1200
      parseProviderMoney "0.00" `shouldBe` Just 0
      parseProviderMoney "92233720368547758.07" `shouldBe` Just (maxBound :: Int64)

    it "refuses anything that is not a plain amount of cents" $
      mapM_ (\raw -> parseProviderMoney raw `shouldSatisfy` isNothing)
        ["", ".", "1.", ".5", "1.005", "-1.00", "+1.00", "1e2", " 1.00", "1,00", "1.0.0", "abc"
        , "92233720368547758.08", "99999999999999999999999.00"]

    it "takes a reported cost only in the order's currency and within the payment" $ do
      providerReportedFee "USD" 2550 (Just ("1.07", "usd")) `shouldBe` Just 107
      providerReportedFee "USD" 2550 (Just ("0.00", "USD")) `shouldBe` Just 0
      providerReportedFee "USD" 2550 (Just ("25.50", "USD")) `shouldBe` Just 2550
      providerReportedFee "USD" 2550 (Just ("25.51", "USD")) `shouldBe` Nothing
      providerReportedFee "USD" 2550 (Just ("1.07", "EUR")) `shouldBe` Nothing
      providerReportedFee "USD" 2550 (Just ("about 1", "USD")) `shouldBe` Nothing
      providerReportedFee "USD" 2550 Nothing `shouldBe` Nothing

    it "records what PayPal says it gave back of its fee, and nothing when it does not say" $ do
      paypalRefundFeeReturned "USD" 1000 (refundRecord "0.34" "USD") `shouldBe` Just 34
      paypalRefundFeeReturned "USD" 1000 (refundRecord "0.00" "USD") `shouldBe` Just 0
      paypalRefundFeeReturned "USD" 1000 (refundRecord "0.34" "EUR") `shouldBe` Nothing
      paypalRefundFeeReturned "USD" 1000 (refundRecord "10.01" "USD") `shouldBe` Nothing
      paypalRefundFeeReturned "USD" 1000 (object ["id" .= ("REFUND-1" :: Text)]) `shouldBe` Nothing

  describe "what the seller is owed" $ do
    it "subtracts the processor cost from the order's amount after commission" $ do
      sellerNetAfterFee 2295 107 `shouldBe` Right 2188
      sellerNetAfterFee 2295 0 `shouldBe` Right 2295
      sellerNetAfterFee 2295 2295 `shouldBe` Right 0

    it "refuses a negative cost or one above what the seller is owed" $ do
      sellerNetAfterFee 2295 (-1) `shouldSatisfy` isLeft
      sellerNetAfterFee 2295 2296 `shouldSatisfy` isLeft
      sellerNetAfterFee (-1) 0 `shouldSatisfy` isLeft

    it "nets an order in a settlement as owed, less refunds, plus commission given back" $ do
      settlementOrderNet 2188 0 0 `shouldBe` 2188
      settlementOrderNet 2188 1000 100 `shouldBe` 1288
      settlementOrderNet 2188 2550 255 `shouldBe` (-107)
      settlementOrderNet maxBound 0 maxBound `shouldBe` 2 * toInteger (maxBound :: Int64)

  describe "execution state" $ do
    it "round-trips its stored name" $
      mapM_ (\state -> parseExecutionState (executionStateText state) `shouldBe` Just state) states

    it "only moves forward" $ do
      advanceExecution Executing ProviderNamedRefund `shouldBe` Just AwaitingReadback
      advanceExecution Executing NoUsableAnswer `shouldBe` Just OutcomeUnknown
      advanceExecution Executing VerifiedComplete `shouldBe` Just Succeeded
      advanceExecution OutcomeUnknown ProviderNamedRefund `shouldBe` Just AwaitingReadback
      advanceExecution OutcomeUnknown VerifiedComplete `shouldBe` Just Succeeded
      advanceExecution AwaitingReadback VerifiedComplete `shouldBe` Just Succeeded
      length [() | state <- states, event <- events, Just _ <- [advanceExecution state event]] `shouldBe` 6

    it "never leaves a completed execution, and never returns to executing" $ do
      mapM_ (\event -> advanceExecution Succeeded event `shouldBe` Nothing) events
      [() | state <- states, event <- events, advanceExecution state event == Just Executing] `shouldBe` []

    it "never forgets that the provider named a refund" $
      advanceExecution AwaitingReadback NoUsableAnswer `shouldBe` Nothing

  describe "executing a refund" $ do
    it "asks PayPal once: only from approved, with nothing started" $
      decideExecution 2 approved `shouldBe` Right AskProvider

    it "lets any person but the requester execute, after a different person approved" $ do
      decideExecution 3 approved `shouldBe` Right AskProvider
      decideExecution 1 approved `shouldSatisfy` isLeft
      decideExecution 2 approved { rfApprovedBy = Just 1 } `shouldSatisfy` isLeft
      decideExecution 2 approved { rfApprovedBy = Nothing } `shouldSatisfy` isLeft
      decideExecution 0 approved `shouldSatisfy` isLeft

    it "never executes a refund nobody approved, or a cancelled one" $
      mapM_ (\status -> decideExecution 2 approved { rfStatus = status } `shouldSatisfy` isLeft)
        ["requested", "cancelled", "failed"]

    it "sends nothing again once the permit was taken, whatever happened next" $ do
      -- The server stopped after taking the permit: nobody knows if PayPal was asked.
      decideExecution 2 (processing Executing Nothing) `shouldBe` Right WaitForStaff
      decideExecution 2 (processing OutcomeUnknown Nothing) `shouldBe` Right WaitForStaff
      -- The ledger holds the permit even if the execution row is missing.
      decideExecution 2 approved { rfStatus = "processing" } `shouldBe` Right WaitForStaff
      decideExecution 2 (processing AwaitingReadback (Just "REFUND-1")) `shouldBe` Right ReadProviderRecord
      decideExecution 2 (processing OutcomeUnknown (Just "REFUND-1")) `shouldBe` Right ReadProviderRecord

    it "answers a repeated request for a completed refund without doing anything" $
      decideExecution 1 approved { rfStatus = "succeeded", rfExecution = Just Succeeded } `shouldBe` Right NothingLeft

    it "asks PayPal from no state but approved" $
      [ status | status <- ["requested", "approved", "processing", "succeeded", "failed", "cancelled"]
      , execution <- Nothing : map Just states
      , named <- [Nothing, Just "REFUND-1"]
      , decideExecution 2 approved { rfStatus = status, rfExecution = execution, rfProviderRefundId = named }
          == Right AskProvider
      ] `shouldBe` ["approved", "approved"]

    it "does not send a refund for a payment that is refunded outside TDF" $
      decideExecution 2 approved { rfRail = RailManual } `shouldSatisfy` isLeft

  describe "the receipt of a refund made outside TDF" $ do
    let manual = approved { rfRail = RailManual }
    it "is recorded by someone other than the requester, after a different person approved" $ do
      decideManualReceipt 2 manual `shouldBe` Right ()
      decideManualReceipt 3 manual `shouldBe` Right ()
      decideManualReceipt 1 manual `shouldSatisfy` isLeft
      decideManualReceipt 2 manual { rfApprovedBy = Just 1 } `shouldSatisfy` isLeft
      decideManualReceipt 2 manual { rfStatus = "requested", rfApprovedBy = Nothing } `shouldSatisfy` isLeft

    it "can be recorded again after an attempt that did not complete" $ do
      decideManualReceipt 2 manual { rfStatus = "processing", rfExecution = Just Executing } `shouldBe` Right ()
      decideManualReceipt 2 manual { rfStatus = "processing", rfExecution = Just OutcomeUnknown } `shouldBe` Right ()

    it "is refused once the refund is complete, and for a PayPal payment" $ do
      decideManualReceipt 2 manual { rfStatus = "succeeded", rfExecution = Just Succeeded } `shouldSatisfy` isLeft
      decideManualReceipt 2 approved `shouldSatisfy` isLeft

  describe "a refund identifier found in PayPal's panel" $ do
    it "is taken only for a PayPal refund whose outcome is unknown" $ do
      decideProviderReference 2 (processing OutcomeUnknown Nothing) `shouldBe` Right ()
      decideProviderReference 2 (processing Executing Nothing) `shouldBe` Right ()
      decideProviderReference 2 approved `shouldSatisfy` isLeft
      decideProviderReference 2 (processing OutcomeUnknown Nothing) { rfRail = RailManual } `shouldSatisfy` isLeft

    it "never replaces the identifier PayPal already gave, and not from the requester" $ do
      decideProviderReference 2 (processing OutcomeUnknown (Just "REFUND-1")) `shouldSatisfy` isLeft
      decideProviderReference 2 (processing AwaitingReadback (Just "REFUND-1")) `shouldSatisfy` isLeft
      decideProviderReference 1 (processing OutcomeUnknown Nothing) `shouldSatisfy` isLeft

  describe "refund rail" $
    it "is PayPal only for a PayPal payment" $ do
      refundRailForProvider "paypal" `shouldBe` RailPayPal
      refundRailForProvider " PayPal " `shouldBe` RailPayPal
      map refundRailForProvider ["datafast", "bank_transfer", "payphone", "placetopay", ""]
        `shouldBe` replicate 5 RailManual
