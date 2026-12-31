{-# LANGUAGE OverloadedStrings #-}

-- | The fan profile an account starts with: every new account gets one
-- (COMMUNITY-PEOPLE-SEARCH-001), and a blank picture is filled with the
-- connected provider's picture (AUTH-PROVIDER-PICTURE-001).
module TDF.Auth.ProviderPicture
  ( adoptProviderPictureIfMissing
  , ensureFanProfileIfMissing
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Database.Persist (PersistValue(..), getBy, insert_, toPersistValue)
import Database.Persist.Sql (SqlPersistT, rawExecute)

import TDF.Models (FanProfile(..), PartyId, Unique(UniqueFanProfile))

-- | Every account has a fan profile from the moment it is created, whichever
-- flow creates it (sign-up, provider sign-in, an administrator). An existing
-- profile is never touched, so the call is safe to repeat.
ensureFanProfileIfMissing :: PartyId -> Text -> UTCTime -> SqlPersistT IO ()
ensureFanProfileIfMissing pid label nowVal = do
  mProfile <- getBy (UniqueFanProfile pid)
  case mProfile of
    Just _ -> pure ()
    Nothing -> insert_ FanProfile
      { fanProfileFanPartyId = pid
      , fanProfileDisplayName = Just label
      , fanProfileAvatarUrl = Nothing
      , fanProfileFavoriteGenres = Nothing
      , fanProfileBio = Nothing
      , fanProfileCity = Nothing
      , fanProfileCreatedAt = nowVal
      , fanProfileUpdatedAt = Nothing
      }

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
