{-# LANGUAGE OverloadedStrings #-}

-- | The photo gallery of an artist profile (ART-PROFILE-PHOTOS-001).
--
-- A photo is a raster image the artist uploaded for the public profile. One
-- artist never holds the same bytes twice: the row is unique on the artist and
-- the SHA-256 of the stored content, so a repeated upload answers the first row.
module TDF.Profiles.ArtistPhotos
  ( maxArtistProfilePhotos
  , maxArtistProfilePhotoBytes
  , artistProfilePhotoExtension
  , artistPhotoSha256
  , artistProfilePhotoRelativePath
  , validateArtistProfilePhotoUpload
  , artistProfilePhotoToDTO
  , listArtistProfilePhotos
  , artistProfilePhotoAdmission
  , insertArtistProfilePhoto
  , deleteOwnArtistProfilePhoto
  ) where

import           Control.Monad.IO.Class (MonadIO)
import           Crypto.Hash            (Digest, SHA256, hash)
import qualified Data.ByteString        as BS
import           Data.Int               (Int64)
import           Data.Text              (Text)
import qualified Data.Text              as T
import           Data.Time              (UTCTime)
import           Database.Persist
import           Database.Persist.Sql   (SqlPersistT, fromSqlKey, toSqlKey)

import           TDF.DTO                (ArtistProfilePhotoDTO (..))
import           TDF.Models

-- | An artist profile holds at most this many photos.
maxArtistProfilePhotos :: Int
maxArtistProfilePhotos = 60

maxArtistProfilePhotoBytes :: Integer
maxArtistProfilePhotoBytes = 10 * 1024 * 1024

-- | The stored extension of an accepted media type. Only JPEG, PNG and WebP
-- are gallery photos; every other type is refused.
artistProfilePhotoExtension :: Text -> Maybe Text
artistProfilePhotoExtension mimeType =
  case T.toLower (T.strip (fst (T.breakOn ";" mimeType))) of
    "image/jpeg" -> Just ".jpg"
    "image/png"  -> Just ".png"
    "image/webp" -> Just ".webp"
    _            -> Nothing

artistPhotoSha256 :: BS.ByteString -> Text
artistPhotoSha256 bytes = T.pack (show (hash bytes :: Digest SHA256))

-- | Where a photo lives under the public assets root. The name comes from the
-- server (a UUID and the extension of the verified type), never from the client.
artistProfilePhotoRelativePath :: PartyId -> Text -> Text -> Text
artistProfilePhotoRelativePath artistId fileStem extension =
  T.intercalate "/" ["artists", T.pack (show (fromSqlKey artistId)), "photos", fileStem <> extension]

-- | Media type, size and file signature of an upload. Answers the stored
-- extension, or the reason the upload is refused.
validateArtistProfilePhotoUpload :: Text -> Integer -> Bool -> Either Text Text
validateArtistProfilePhotoUpload mimeType byteSize signatureMatches =
  case artistProfilePhotoExtension mimeType of
    Nothing -> Left "Profile photos must be JPEG, PNG or WebP images"
    Just extension
      | byteSize <= 0 -> Left "Profile photo must not be empty"
      | byteSize > maxArtistProfilePhotoBytes -> Left "Profile photo must be 10 MB or smaller"
      | not signatureMatches -> Left "File content does not match its declared image type"
      | otherwise -> Right extension

artistProfilePhotoToDTO :: Entity ArtistProfilePhoto -> ArtistProfilePhotoDTO
artistProfilePhotoToDTO (Entity photoId photo) = ArtistProfilePhotoDTO
  { appPhotoId = fromSqlKey photoId
  , appArtistId = fromSqlKey (artistProfilePhotoArtistPartyId photo)
  , appPublicUrl = artistProfilePhotoPublicUrl photo
  , appCreatedAt = artistProfilePhotoCreatedAt photo
  }

-- | Newest first; the id breaks ties between photos stored in the same instant.
listArtistProfilePhotos :: MonadIO m => PartyId -> SqlPersistT m [ArtistProfilePhotoDTO]
listArtistProfilePhotos artistId =
  map artistProfilePhotoToDTO <$> selectList
    [ArtistProfilePhotoArtistPartyId ==. artistId]
    [Desc ArtistProfilePhotoCreatedAt, Desc ArtistProfilePhotoId]

-- | Whether the artist may store content with this hash. @Left@ is the photo
-- that already holds the same bytes (the upload is a replay); @Right False@
-- means the gallery is full; @Right True@ admits a new photo.
artistProfilePhotoAdmission
  :: MonadIO m => PartyId -> Text -> SqlPersistT m (Either ArtistProfilePhotoDTO Bool)
artistProfilePhotoAdmission artistId contentHash = do
  existing <- getBy (UniqueArtistProfilePhoto artistId contentHash)
  case existing of
    Just entity -> pure (Left (artistProfilePhotoToDTO entity))
    Nothing -> do
      held <- count [ArtistProfilePhotoArtistPartyId ==. artistId]
      pure (Right (held < maxArtistProfilePhotos))

insertArtistProfilePhoto
  :: MonadIO m
  => PartyId -> Text -> Text -> Text -> Text -> Int64 -> UTCTime
  -> SqlPersistT m ArtistProfilePhotoDTO
insertArtistProfilePhoto artistId publicUrl storagePath contentHash mimeType byteSize now = do
  let photo = ArtistProfilePhoto artistId publicUrl storagePath contentHash mimeType byteSize now
  photoId <- insert photo
  pure (artistProfilePhotoToDTO (Entity photoId photo))

-- | Deletes the photo when it belongs to the artist and answers its storage
-- path. A photo of another artist answers exactly like an absent one.
deleteOwnArtistProfilePhoto :: MonadIO m => PartyId -> Int64 -> SqlPersistT m (Maybe Text)
deleteOwnArtistProfilePhoto artistId rawPhotoId = do
  let photoId = toSqlKey rawPhotoId :: ArtistProfilePhotoId
  found <- get photoId
  case found of
    Just photo | artistProfilePhotoArtistPartyId photo == artistId -> do
      delete photoId
      pure (Just (artistProfilePhotoStoragePath photo))
    _ -> pure Nothing
