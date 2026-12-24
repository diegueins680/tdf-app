{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Wire types for the Datafast phase-two buyer details. Validation and the
-- Dataweb projection live in "TDF.Commerce.DatafastBuyer".
module TDF.DTO.DatafastBuyer
  ( DatafastBuyerDetails(..)
  , DatafastCheckoutRequest(..)
  ) where

import Data.Aeson
  ( FromJSON(..), ToJSON(..), Options(..), defaultOptions
  , genericParseJSON, genericToJSON, withObject )
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKM
import Data.Aeson.Types (Parser, Value(Null))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- | Wire form. @documentType@ is "cedula" or "ruc"; Dataweb only documents
-- the IDCARD identification type, so passports are not offered.
data DatafastBuyerDetails = DatafastBuyerDetails
  { dbdDocumentType :: Text
  , dbdDocument     :: Text
  , dbdMiddleName   :: Maybe Text
  , dbdStreet       :: Text
  , dbdPostcode     :: Maybe Text
  , dbdCountry      :: Maybe Text
  } deriving (Eq, Show, Generic)

buyerOptions :: Options
buyerOptions = defaultOptions
  { fieldLabelModifier = lowerFirst . drop 3
  , rejectUnknownFields = True
  , omitNothingFields = True
  }
  where
    lowerFirst (c:rest) = toEnum (fromEnum c + if c >= 'A' && c <= 'Z' then 32 else 0) : rest
    lowerFirst [] = []

instance FromJSON DatafastBuyerDetails where
  parseJSON value = do
    rejectNulls ["middleName", "postcode", "country"] value
    genericParseJSON buyerOptions value
instance ToJSON DatafastBuyerDetails where
  toJSON = genericToJSON buyerOptions

-- | Body of every Datafast checkout start. @{}@ stays valid so a client can
-- reopen a saved checkout without resending buyer details.
newtype DatafastCheckoutRequest = DatafastCheckoutRequest
  { dcrBuyer :: Maybe DatafastBuyerDetails
  } deriving (Eq, Show, Generic)

instance FromJSON DatafastCheckoutRequest where
  parseJSON value = do
    rejectNulls ["buyer"] value
    genericParseJSON buyerOptions { fieldLabelModifier = const "buyer" } value
instance ToJSON DatafastCheckoutRequest where
  toJSON = genericToJSON buyerOptions { fieldLabelModifier = const "buyer" }

rejectNulls :: [Text] -> Value -> Parser ()
rejectNulls names = withObject "DatafastBuyer" $ \o ->
  mapM_ (\name -> case AKM.lookup (AKey.fromText name) o of
    Just Null -> fail (T.unpack name <> " must be omitted instead of null")
    _ -> pure ()) names

