{-# LANGUAGE OverloadedStrings #-}

module TDF.Auth.AccountNameSpec (spec) where

import Test.Hspec
import TDF.Auth.AccountName (initialAccountName, isAccountPlaceholderName)

spec :: Spec
spec = describe "initial account public names" $ do
  it "uses a neutral name when the provider supplies no name" $
    initialAccountName Nothing `shouldBe` "Cuenta TDF"
  it "uses a neutral name for an empty provider name" $
    initialAccountName (Just "") `shouldBe` "Cuenta TDF"
  it "uses a neutral name for a whitespace-only provider name" $
    initialAccountName (Just "  \t ") `shouldBe` "Cuenta TDF"
  it "preserves an explicitly supplied name while trimming whitespace" $
    initialAccountName (Just "  Música Independiente  ") `shouldBe` "Música Independiente"
  it "recognises the placeholder so a chosen name can replace it" $ do
    isAccountPlaceholderName "Cuenta TDF" `shouldBe` True
    isAccountPlaceholderName "  Cuenta TDF " `shouldBe` True
  it "never treats a chosen name as the placeholder" $ do
    isAccountPlaceholderName "Cuenta TDF Sessions" `shouldBe` False
    isAccountPlaceholderName "María José" `shouldBe` False
