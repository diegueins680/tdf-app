{-# LANGUAGE OverloadedStrings #-}

-- | MKT-MERCH-PAYPAL-001, MKT-MERCH-DATAFAST-001: which rail a store order
-- admits, apart from the reads that feed the decision.
module TDF.Commerce.MerchRailSpec (spec) where

import           Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import           Test.Hspec

import           TDF.Commerce.ProviderExecutionStore
import           TDF.Server.MerchProviderPayments (merchPaypalOrderIdProblem)

-- | An order that waits for its payment, in a store whose pilot is open, with
-- every switch on and nothing started.
open :: MerchRailFacts
open = MerchRailFacts
  { mrfCheckoutStatus = "awaiting_payment"
  , mrfCommercialStatus = "created"
  , mrfPaymentStatus = "pending"
  , mrfSwitchesOn = 3
  , mrfStockHeld = True
  , mrfTransferChosen = False
  , mrfOtherRailInFlight = False
  , mrfWithinHold = True
  , mrfPilotOpen = True
  , mrfCaptureWindowOpen = True
  }

rails :: [MerchRail]
rails =
  [ MerchRailHosted, MerchRailBankTransfer, MerchRailDatafast
  , MerchRailPayPal, MerchRailPayPalCapture ]

refusedWith :: T.Text -> Maybe T.Text -> Expectation
refusedWith wanted actual = actual `shouldSatisfy` maybe False (wanted `T.isInfixOf`)

spec :: Spec
spec = describe "Store order rails (MKT-MERCH-PAYPAL-001, MKT-MERCH-DATAFAST-001)" $ do
  it "admits every rail for an order that waits for its payment" $
    mapM_ (\rail -> merchRailDecision rail open `shouldSatisfy` isNothing) rails

  it "names the switch that is off, and reads one switch per rail" $ do
    let closed = open { mrfSwitchesOn = 2 }
    refusedWith "PayPal for store orders is not enabled" (merchRailDecision MerchRailPayPal closed)
    refusedWith "PayPal for store orders is not enabled" (merchRailDecision MerchRailPayPalCapture closed)
    refusedWith "Datafast for store orders is not enabled" (merchRailDecision MerchRailDatafast closed)
    refusedWith "Bank transfer for store orders is not enabled" (merchRailDecision MerchRailBankTransfer closed)
    refusedWith "Online payment for store orders is not enabled" (merchRailDecision MerchRailHosted closed)
    map merchRailSwitch rails `shouldBe`
      [ "merch.checkout.hosted", "merch.checkout.manual", "merch.checkout.datafast"
      , "merch.checkout.paypal", "merch.checkout.paypal" ]

  it "refuses every rail outside the store's payout pilot" $
    mapM_ (\rail -> refusedWith "not open for this store" (merchRailDecision rail open { mrfPilotOpen = False })) rails

  it "refuses every rail for an order that failed, was paid, or lost its stock" $ do
    mapM_ (\rail -> refusedWith "Start a new order" (merchRailDecision rail open { mrfCheckoutStatus = "failed" })) rails
    mapM_ (\rail -> refusedWith "Start a new order" (merchRailDecision rail open { mrfPaymentStatus = "failed" })) rails
    mapM_ (\rail -> refusedWith "cannot accept a payment" (merchRailDecision rail open { mrfCheckoutStatus = "paid" })) rails
    mapM_ (\rail -> refusedWith "cannot accept a payment" (merchRailDecision rail open { mrfCommercialStatus = "cancelled" })) rails
    mapM_ (\rail -> refusedWith "no longer reserved" (merchRailDecision rail open { mrfStockHeld = False })) rails

  it "keeps an order that chose a bank transfer on that transfer" $ do
    let chosen = open { mrfTransferChosen = True }
    merchRailDecision MerchRailBankTransfer chosen `shouldSatisfy` isNothing
    mapM_ (\rail -> refusedWith "bank transfer" (merchRailDecision rail chosen))
      (filter (/= MerchRailBankTransfer) rails)

  it "admits one rail at a time" $
    mapM_ (\rail -> refusedWith "Another payment for this order is in progress"
        (merchRailDecision rail open { mrfOtherRailInFlight = True })) rails

  it "starts no PayPal, Datafast or transfer payment after the hold ended" $ do
    let late = open { mrfWithinHold = False }
    mapM_ (\rail -> refusedWith "expired" (merchRailDecision rail late))
      [MerchRailBankTransfer, MerchRailDatafast, MerchRailPayPal]

  it "lets an approved PayPal payment be captured shortly after the hold, and no later" $ do
    let late = open { mrfWithinHold = False }
    merchRailDecision MerchRailPayPalCapture late `shouldSatisfy` isNothing
    refusedWith "expired before PayPal was confirmed"
      (merchRailDecision MerchRailPayPalCapture late { mrfCaptureWindowOpen = False })

  it "accepts only PayPal order ids that can be one" $ do
    mapM_ (\orderId -> merchPaypalOrderIdProblem orderId `shouldSatisfy` isNothing)
      ["5O190127TN364715T", "  5O190127TN364715T  ", "SYNTHETIC-ORDER_1"]
    mapM_ (\orderId -> merchPaypalOrderIdProblem orderId `shouldSatisfy` isJust)
      ["", "x", "../v2/other", "5O190127 TN364715T", "5O190127TN364715T?x=1", T.replicate 81 "A", "ÓRDEN-123"]
