{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Buyer fields Dataweb's phase-two (3-D Secure) checkout requires.
-- Datafast's guide marks these fields mandatory and forbids placeholder
-- values such as SN, NA or 0999999999, so nothing here is ever invented:
-- a fresh checkout without valid buyer details is refused before a provider
-- attempt exists. Reusing a saved checkout never needs them.
module TDF.Commerce.DatafastBuyer
  ( DatafastBuyerDetails(..)
  , DatafastCheckoutRequest(..)
  , ValidDatafastBuyer
  , DatafastFreshCheckout(..)
  , validateDatafastBuyer
  , requireDatafastBuyer
  , datafastBuyerParameters
  , datafastMerchantCustomerId
  , datafastDocumentId
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Options(..), defaultOptions
  , genericParseJSON, genericToJSON, withObject )
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKM
import Data.Aeson.Types (Parser, Value(Null))
import Data.ByteString (ByteString)
import Data.Char (isAsciiUpper, isControl, isDigit, isAlphaNum, isAscii)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import TDF.Commerce.DatafastClientIP (DatafastClientIP)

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

-- | Buyer details that passed validation; only 'validateDatafastBuyer' builds one.
data ValidDatafastBuyer = ValidDatafastBuyer
  { vdbDocumentId :: Text
  , vdbMiddleName :: Maybe Text
  , vdbStreet     :: Text
  , vdbPostcode   :: Maybe Text
  , vdbCountry    :: Text
  } deriving (Eq, Show)

-- | Everything a fresh Dataweb checkout needs beyond the persisted order.
data DatafastFreshCheckout = DatafastFreshCheckout
  { dfcClientIP :: DatafastClientIP
  , dfcBuyer    :: ValidDatafastBuyer
  } deriving (Eq, Show)

-- | Spanish, buyer-facing messages; they never echo the submitted values.
validateDatafastBuyer :: DatafastBuyerDetails -> Either Text ValidDatafastBuyer
validateDatafastBuyer details = do
  documentId <- datafastDocumentId (dbdDocumentType details) (dbdDocument details)
  middle <- optionalField "El segundo nombre debe tener entre 2 y 50 caracteres."
    2 50 (dbdMiddleName details)
  street <- requiredText "La dirección debe tener entre 1 y 100 caracteres."
    1 100 (dbdStreet details)
  postcode <- case clean <$> dbdPostcode details of
    Nothing -> Right Nothing
    Just "" -> Right Nothing
    Just code
      | T.length code <= 10 && T.all (\c -> isAscii c && (isAlphaNum c || c == '-')) code -> Right (Just code)
      | otherwise -> Left "El código postal debe tener hasta 10 letras o números."
  country <- case T.toUpper . clean <$> dbdCountry details of
    Nothing -> Right "EC"
    Just "" -> Right "EC"
    Just code
      | T.length code == 2 && T.all isAsciiUpper code -> Right code
      | otherwise -> Left "El país debe ser un código ISO de dos letras."
  pure ValidDatafastBuyer
    { vdbDocumentId = documentId, vdbMiddleName = middle, vdbStreet = street
    , vdbPostcode = postcode, vdbCountry = country }
  where
    clean = T.unwords . T.words
    safe value = not (T.any isControl value)
    requiredText message low high raw =
      let value = clean raw
      in if T.length value >= low && T.length value <= high && safe raw
           then Right value else Left message
    optionalField message low high raw = case clean <$> raw of
      Nothing -> Right Nothing
      Just "" -> Right Nothing
      Just _ -> Just <$> requiredText message low high (maybe "" id raw)

-- | The 10-digit Dataweb document: a cédula (leading zeros restored when a
-- buyer dropped them) or the first ten digits of a 13-digit RUC.
datafastDocumentId :: Text -> Text -> Either Text Text
datafastDocumentId rawType rawDocument =
  let digits = T.filter (\c -> c /= ' ' && c /= '-') (T.strip rawDocument)
      allDigits = not (T.null digits) && T.all isDigit digits
  in case T.toLower (T.strip rawType) of
       "cedula" | allDigits && T.length digits >= 9 && T.length digits <= 10 ->
         Right (T.justifyRight 10 '0' digits)
       "cedula" -> Left "La cédula debe tener 10 dígitos."
       "ruc" | allDigits && T.length digits == 13 -> Right (T.take 10 digits)
       "ruc" -> Left "El RUC debe tener 13 dígitos."
       _ -> Left "El tipo de documento debe ser cédula o RUC."

-- | Refuse a fresh checkout without buyer details, before any provider attempt.
requireDatafastBuyer :: DatafastCheckoutRequest -> Either Text ValidDatafastBuyer
requireDatafastBuyer request = case dcrBuyer request of
  Nothing -> Left "Para pagar con tarjeta por Datafast ingresa tu documento de identidad y tu dirección."
  Just details -> validateDatafastBuyer details

-- | Stable pseudonymous customer reference: no raw email reaches Dataweb.
datafastMerchantCustomerId :: Text -> Text
datafastMerchantCustomerId email =
  T.take 16 . T.pack . show $
    (hash (TE.encodeUtf8 (T.toLower (T.strip email))) :: Digest SHA256)

-- | Phase-two Dataweb customer, billing and shipping fields.
datafastBuyerParameters :: Text -> ValidDatafastBuyer -> [(ByteString, ByteString)]
datafastBuyerParameters email buyer =
  map (fmap TE.encodeUtf8) $
    [ ("customer.identificationDocType", "IDCARD")
    , ("customer.identificationDocId", vdbDocumentId buyer)
    , ("customer.merchantCustomerId", datafastMerchantCustomerId email)
    ]
    <> maybe [] (\m -> [("customer.middleName", m)]) (vdbMiddleName buyer)
    <> [ ("billing.street1", vdbStreet buyer)
       , ("billing.country", vdbCountry buyer)
       ]
    <> maybe [] (\p -> [("billing.postcode", p)]) (vdbPostcode buyer)
    <> [ ("shipping.street1", vdbStreet buyer)
       , ("shipping.country", vdbCountry buyer)
       ]
