{-# LANGUAGE OverloadedStrings #-}

-- | Validation of the @picture@ claim of a Google ID token (AUTH-PROVIDER-PICTURE-001).
module TDF.Auth.GooglePicture
  ( sanitizeGoogleProfilePicture
  , maxGoogleProfilePictureChars
  ) where

import Data.Char (isAscii, isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | Google's @picture@ claim, kept only as an https address on Google's own
-- image host (a subdomain of googleusercontent.com) without credentials, port or unsafe
-- characters; anything else is dropped rather than shown as someone's photo.
sanitizeGoogleProfilePicture :: Maybe Text -> Maybe Text
sanitizeGoogleProfilePicture rawPicture = do
  url <- T.strip <$> rawPicture
  rest <- T.stripPrefix "https://" url
  let host = T.toLower (T.takeWhile (\ch -> ch /= '/' && ch /= '?' && ch /= '#') rest)
  if T.length url <= maxGoogleProfilePictureChars
      && not (T.any (\ch -> not (isAscii ch) || isSpace ch || isControl ch || ch == '"' || ch == '<' || ch == '>' || ch == '\\') url)
      && not (T.any (\ch -> ch == '@' || ch == ':') host)
      && ".googleusercontent.com" `T.isSuffixOf` host
    then Just url
    else Nothing

maxGoogleProfilePictureChars :: Int
maxGoogleProfilePictureChars = 2048
