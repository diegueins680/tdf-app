module TDF.Http.OutboundTlsSpec (spec) where

import           Test.Hspec

import           TDF.Http.OutboundTls (requiresTls12Only)

spec :: Spec
spec = describe "requiresTls12Only" $ do
  it "limits Meta Graph hosts and their subdomains to TLS 1.2" $ do
    requiresTls12Only "graph.facebook.com" `shouldBe` True
    requiresTls12Only "graph.instagram.com" `shouldBe` True
    requiresTls12Only "facebook.com" `shouldBe` True
    requiresTls12Only "GRAPH.Facebook.COM." `shouldBe` True

  it "keeps the library defaults for every other host" $ do
    requiresTls12Only "api.stripe.com" `shouldBe` False
    requiresTls12Only "pay.payphonetodoesposible.com" `shouldBe` False
    requiresTls12Only "oauth2.googleapis.com" `shouldBe` False
    requiresTls12Only "notfacebook.com" `shouldBe` False
    requiresTls12Only "graph.facebook.com.example.net" `shouldBe` False
    requiresTls12Only "" `shouldBe` False
