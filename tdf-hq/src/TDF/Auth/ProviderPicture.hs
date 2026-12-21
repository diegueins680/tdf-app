{-# LANGUAGE OverloadedStrings #-}

-- | Fills a blank fan profile picture with the connected provider's picture
-- (AUTH-PROVIDER-PICTURE-001).
module TDF.Auth.ProviderPicture
  ( adoptProviderPictureIfMissing
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.Persist (PersistValue(..), toPersistValue)
import Database.Persist.Sql (SqlPersistT, rawExecute)

import TDF.Models (PartyId)

-- | A connected account whose TDF profile has no picture shows the provider's
-- picture. A picture the person chose is never replaced, and an account with
-- no fan profile yet is left alone (the profile is created by its own flow).
adoptProviderPictureIfMissing :: PartyId -> Maybe Text -> SqlPersistT IO ()
adoptProviderPictureIfMissing _ Nothing = pure ()
adoptProviderPictureIfMissing pid (Just picture) = do
  now <- liftIO getCurrentTime
  rawExecute
    "UPDATE fan_profile SET avatar_url = ?, updated_at = ? \
    \ WHERE fan_party_id = ? AND COALESCE(btrim(avatar_url), '') = ''"
    [PersistText picture, toPersistValue now, toPersistValue pid]
