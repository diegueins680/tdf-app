{-# LANGUAGE OverloadedStrings #-}

-- | PAY-TIP-001: pure admission and fee rules for public artist tips.
module TDF.Commerce.ArtistTipSpec (spec) where

import           Data.Either (isLeft, isRight)
import qualified Data.Text as T
import Test.Hspec
import Test.QuickCheck

import TDF.API.Types (maxArtistTipAmountCents)
import TDF.Commerce.ArtistTip
import TDF.Directory.Policy (AgreementPaymentSplit (..), ProcessingFeePayer (..))

spec :: Spec
spec = describe "TDF.Commerce.ArtistTip (PAY-TIP-001)" $ do
  describe "artistDirectoryVisibilityFromCounts" $ do
    it "treats an artist without directory identity as listed (legacy fallback)" $
      artistPubliclyListed (artistDirectoryVisibilityFromCounts 0 0) `shouldBe` True
    it "lets a private, draft, moderated or merged identity hide the legacy profile" $
      artistPubliclyListed (artistDirectoryVisibilityFromCounts 2 0) `shouldBe` False
    it "lists an artist that has a public identity" $
      artistPubliclyListed (artistDirectoryVisibilityFromCounts 2 1) `shouldBe` True
    it "fails closed on impossible evidence" $ do
      artistPubliclyListed (artistDirectoryVisibilityFromCounts 1 2) `shouldBe` False
      artistPubliclyListed (artistDirectoryVisibilityFromCounts 1 (-1)) `shouldBe` False
    it "is listed exactly when there is no identity or a public one exists" $
      property $ \(NonNegative totalIds) (NonNegative publicIds) ->
        artistPubliclyListed (artistDirectoryVisibilityFromCounts totalIds publicIds)
          === (totalIds == 0 || (publicIds > 0 && publicIds <= totalIds))

  describe "admitArtistTip" $ do
    it "rejects a party without an artist profile" $
      admitArtistTip Nothing NoDirectoryIdentity `shouldBe` Left TipArtistNotFound
    it "rejects an artist the directory does not list, before payout checks" $
      admitArtistTip (Just (Just "acct_1")) (DirectoryIdentity 0)
        `shouldBe` Left TipArtistNotListed
    it "rejects a listed artist without a payout account" $ do
      admitArtistTip (Just Nothing) NoDirectoryIdentity `shouldBe` Left TipPayoutNotReady
      admitArtistTip (Just (Just "  ")) (DirectoryIdentity 1) `shouldBe` Left TipPayoutNotReady
    it "routes an admitted tip to the addressed artist's own account" $
      admitArtistTip (Just (Just " acct_9 ")) (DirectoryIdentity 1) `shouldBe` Right "acct_9"
    it "never admits a hidden artist and never invents a destination" $
      property $ \(NonNegative totalIds) (NonNegative publicIds) mAccount ->
        let visibility = artistDirectoryVisibilityFromCounts totalIds publicIds
            stored = fmap T.pack mAccount
        in case admitArtistTip (Just stored) visibility of
             Right account ->
               artistPubliclyListed visibility
                 .&&. Just account === fmap T.strip stored
                 .&&. not (T.null account)
             Left TipArtistNotListed -> property (not (artistPubliclyListed visibility))
             Left TipPayoutNotReady ->
               property (artistPubliclyListed visibility
                 && maybe True (T.null . T.strip) stored)
             Left TipArtistNotFound -> counterexample "profile was present" False

  describe "payoutTransfersReady" $ do
    it "admits only an active transfers capability" $ do
      payoutTransfersReady (Just "active") `shouldBe` True
      payoutTransfersReady (Just " Active ") `shouldBe` True
    it "refuses unfinished, restricted or missing capabilities" $
      mapM_ (\status -> payoutTransfersReady status `shouldBe` False)
        [ Nothing, Just "pending", Just "restricted", Just "rejected"
        , Just "unsupported", Just "" ]

  describe "artistTipPlatformFeeCents" $ do
    it "keeps 10% rounded down" $ do
      artistTipPlatformFeeCents 1000 `shouldBe` 100
      artistTipPlatformFeeCents 999 `shouldBe` 99
      artistTipPlatformFeeCents 9 `shouldBe` 0
    it "is exact floor division and strictly below the amount for every valid amount" $
      property $ forAll (chooseInt (1, maxArtistTipAmountCents)) $ \amount ->
        let fee = artistTipPlatformFeeCents amount
        in fee >= 0
             .&&. fee < amount
             .&&. fee * 10000 <= amount * artistTipPlatformFeeBps
             .&&. amount * artistTipPlatformFeeBps < (fee + 1) * 10000
    it "does not overflow at the validated maximum" $
      artistTipPlatformFeeCents maxArtistTipAmountCents `shouldBe` 9999999

  describe "request idempotency (PAY-TIP-001)" $ do
    it "accepts only 1..128 ASCII letters, digits, hyphens and underscores as keys" $ do
      validateTipIdempotencyKey "order-2026_11-01" `shouldSatisfy` isRight
      validateTipIdempotencyKey "" `shouldSatisfy` isLeft
      validateTipIdempotencyKey (T.replicate 129 "a") `shouldSatisfy` isLeft
      validateTipIdempotencyKey "key with space" `shouldSatisfy` isLeft
      validateTipIdempotencyKey "clave-\241" `shouldSatisfy` isLeft
      validateTipIdempotencyKey "a/b" `shouldSatisfy` isLeft
    it "fingerprints differ whenever any request field differs" $
      property $ \(Positive a) (Positive b) (NonNegative n) (NonNegative m) ->
        let f = tipRequestFingerprint a n "usd" (Just "n") Nothing Nothing
        in conjoin
             [ (a /= b) ==> f /= tipRequestFingerprint b n "usd" (Just "n") Nothing Nothing
             , (n /= m) ==> f /= tipRequestFingerprint a m "usd" (Just "n") Nothing Nothing
             , property (f /= tipRequestFingerprint a n "eur" (Just "n") Nothing Nothing)
             , property (f /= tipRequestFingerprint a n "usd" Nothing Nothing Nothing)
             , property (f /= tipRequestFingerprint a n "usd" (Just "n") (Just "") Nothing)
             , f === tipRequestFingerprint a n " USD " (Just "n") Nothing Nothing
             ]
    it "distinguishes an absent optional field from an empty one and from a shifted boundary" $ do
      tipRequestFingerprint 1 100 "usd" Nothing Nothing Nothing
        `shouldNotBe` tipRequestFingerprint 1 100 "usd" (Just "") Nothing Nothing
      tipRequestFingerprint 1 100 "usd" (Just "ab") (Just "c") Nothing
        `shouldNotBe` tipRequestFingerprint 1 100 "usd" (Just "a") (Just "bc") Nothing
    it "replays only a bound PaymentIntent, holds an unbound attempt in progress and never reuses a failed one" $ do
      let fp = tipRequestFingerprint 1 100 "usd" Nothing Nothing Nothing
          other = tipRequestFingerprint 1 200 "usd" Nothing Nothing Nothing
      decideTipReplay fp Nothing `shouldBe` TipCreateNew
      decideTipReplay fp (Just (fp, Just "pi_1", "pending")) `shouldBe` TipReplayIntent "pi_1"
      decideTipReplay fp (Just (fp, Just "pi_1", "paid")) `shouldBe` TipReplayIntent "pi_1"
      decideTipReplay fp (Just (other, Just "pi_1", "pending")) `shouldSatisfy` isConflict
      decideTipReplay fp (Just (fp, Just "pi_1", "failed")) `shouldSatisfy` isConflict
      decideTipReplay fp (Just (fp, Nothing, "pending")) `shouldBe` TipReplayInProgress
      decideTipReplay fp (Just (fp, Just "", "pending")) `shouldBe` TipReplayInProgress
      decideTipReplay fp (Just (fp, Nothing, "failed")) `shouldSatisfy` isConflict
    it "never creates a new charge when a row for the key exists" $
      property $ \(Positive n) mIntent status ->
        let fp = tipRequestFingerprint 1 n "usd" Nothing Nothing Nothing
            stored = (fp, fmap T.pack mIntent, T.pack status)
        in decideTipReplay fp (Just stored) =/= TipCreateNew
  describe "artistTipPayPhoneSplit (ADR 0137)" $ do
    it "keeps 10 % for TDF, the PayPhone fee from the artist part, and the rest for the artist" $
      artistTipPayPhoneSplit FeePaidByProvider 575 0 "USD" 1000 `shouldBe`
        Right AgreementPaymentSplit
          { splitPlatformFeeMinor = 100, splitProcessingFeeMinor = 58, splitProviderAmountMinor = 842 }
    it "takes the processor fee out of the TDF share when the platform bears it" $
      artistTipPayPhoneSplit FeePaidByPlatform 575 0 "usd" 1000 `shouldBe`
        Right AgreementPaymentSplit
          { splitPlatformFeeMinor = 42, splitProcessingFeeMinor = 58, splitProviderAmountMinor = 900 }
    it "leaves the artist something at the minimum amount" $
      fmap splitProviderAmountMinor (artistTipPayPhoneSplit FeePaidByProvider 575 0 "USD" 100) `shouldBe` Right 84
    it "rejects amounts outside USD 1 to USD 500 and other currencies" $ do
      artistTipPayPhoneSplit FeePaidByProvider 575 0 "USD" 99 `shouldBe` Left TipAmountOutOfRange
      artistTipPayPhoneSplit FeePaidByProvider 575 0 "USD" 50001 `shouldBe` Left TipAmountOutOfRange
      artistTipPayPhoneSplit FeePaidByProvider 575 0 "EUR" 1000 `shouldBe` Left TipCurrencyNotSupported
    it "rejects a tip the fees would swallow and an invalid fee rule" $ do
      artistTipPayPhoneSplit FeePaidByProvider 575 90 "USD" 100 `shouldBe` Left TipNothingForArtist
      artistTipPayPhoneSplit FeePaidByProvider 10001 0 "USD" 1000 `shouldBe` Left TipFeeRuleInvalid
    it "always adds up to the amount and pays the artist something" $
      property $ \(Positive raw) (NonNegative bps) (NonNegative fixed) platformPays ->
        let amount = 100 + (raw `mod` 49901)
            payer = if platformPays then FeePaidByPlatform else FeePaidByProvider
        in case artistTipPayPhoneSplit payer (bps `mod` 10001) (fixed `mod` 200) "USD" amount of
             Right parts ->
               splitPlatformFeeMinor parts + splitProcessingFeeMinor parts + splitProviderAmountMinor parts === amount
                 .&&. splitProviderAmountMinor parts > 0
                 .&&. splitPlatformFeeMinor parts <= amount `div` 10
             Left problem -> problem === TipNothingForArtist
  describe "allowedTipChargeTransition (ADR 0137)" $ do
    it "matches artist_tip_charge_transition_allowed" $ do
      mapM_ (\(from, to) -> allowedTipChargeTransition from to `shouldBe` True)
        [("pending","paid"),("pending","failed"),("pending","expired"),("expired","paid"),("paid","paid")]
      mapM_ (\(from, to) -> allowedTipChargeTransition from to `shouldBe` False)
        [("paid","pending"),("paid","expired"),("failed","paid"),("expired","pending"),("failed","pending")]
  describe "artistTipLookupToken (ADR 0137)" $ do
    it "is stable for a key, differs per artist and key, and is hashed like the executor" $ do
      artistTipLookupToken 7 "key-1" `shouldBe` artistTipLookupToken 7 "key-1"
      artistTipLookupToken 7 "key-1" `shouldNotBe` artistTipLookupToken 8 "key-1"
      artistTipLookupToken 7 "key-1" `shouldNotBe` artistTipLookupToken 7 "key-2"
      T.length (artistTipLookupToken 7 "key-1") `shouldBe` 64
      artistTipLookupTokenHash "abc" `shouldBe`
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    it "reads an unpaid tip past its expiry as expired" $ do
      artistTipEffectiveStatus True "pending" `shouldBe` "expired"
      artistTipEffectiveStatus True "paid" `shouldBe` "paid"
      artistTipEffectiveStatus False "pending" `shouldBe` "pending"
  where
    isConflict (TipReplayConflict _) = True
    isConflict _ = False

