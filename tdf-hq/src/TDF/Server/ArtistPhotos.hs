{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Handlers of the artist profile photo gallery (ART-PROFILE-PHOTOS-001) and
-- of the hero photo route of ART-SELF-SERVICE-001.
--
-- The caller's authority is decided by the action the composition root passes
-- in ('TDF.Server.requireArtistAccess'); this module never widens it.
module TDF.Server.ArtistPhotos
  ( artistPhotoSecureServer
  , publicArtistPhotos
  , updateOwnHeroPhoto
  ) where

import           Control.Exception          (SomeException, try)
import           Control.Monad              (void, when)
import           Control.Monad.IO.Class     (liftIO)
import           Control.Monad.Reader       (ReaderT, ask)
import qualified Data.ByteString            as BS
import qualified Data.ByteString.Lazy       as BL
import           Data.Int                   (Int64)
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import qualified Data.Text.Encoding         as TE
import           Data.Time                  (getCurrentTime)
import qualified Data.UUID                  as UUID
import qualified Data.UUID.V4               as UUIDV4
import           Database.Persist           (toPersistValue)
import           Database.Persist.Sql       (Single (..), SqlPersistT, fromSqlKey, rawSql,
                                             runSqlPool, toSqlKey)
import           Servant
import           Servant.Multipart          (FileData (..))
import           System.Directory           (copyFile, createDirectoryIfMissing, getFileSize,
                                             removeFile)
import           System.FilePath            (takeDirectory, (</>))

import           TDF.API.ArtistPhotos       (ArtistPhotoSecureAPI, ArtistPhotoUploadForm (..))
import           TDF.Auth                   (AuthedUser (..), withCurrentAuthSession)
import           TDF.Config                 (assetsRootDir, resolveConfiguredAssetsBase)
import           TDF.DB                     (Env (..))
import           TDF.DTO
import           TDF.Models                 (PartyId)
import           TDF.Profiles.Artist        (ensureArtistProfileEntity)
import           TDF.Profiles.ArtistPhotos
import           TDF.Server.SocialEventsHandlers (validMomentMediaSignature)

type AppM = ReaderT Env Handler

refuse :: ServerError -> Text -> AppM a
refuse status message = throwError status { errBody = BL.fromStrict (TE.encodeUtf8 message) }

artistPhotoSecureServer :: AppM () -> AuthedUser -> ServerT ArtistPhotoSecureAPI AppM
artistPhotoSecureServer requireAccess user =
       listOwnPhotos
  :<|> uploadOwnPhoto
  :<|> deleteOwnPhoto
  where
    artistId = auPartyId user

    -- Like GET /artists/me/profile, reading the gallery creates the profile row.
    listOwnPhotos :: AppM [ArtistProfilePhotoDTO]
    listOwnPhotos = do
      requireAccess
      Env{..} <- ask
      liftIO $ flip runSqlPool envPool $ do
        void (ensureArtistProfileEntity artistId)
        listArtistProfilePhotos artistId

    uploadOwnPhoto :: ArtistPhotoUploadForm -> AppM ArtistProfilePhotoDTO
    uploadOwnPhoto (ArtistPhotoUploadForm file) = do
      requireAccess
      Env{..} <- ask
      let mimeType = T.toLower (T.strip (fst (T.breakOn ";" (fdFileCType file))))
      byteSize <- liftIO (getFileSize (fdPayload file))
      -- The size is refused before the content is read into memory.
      when (byteSize > maxArtistProfilePhotoBytes) $
        refuse err400 "Profile photo must be 10 MB or smaller"
      bytes <- liftIO (BS.readFile (fdPayload file))
      extension <- either (refuse err400) pure $
        validateArtistProfilePhotoUpload mimeType byteSize
          (validMomentMediaSignature mimeType (BS.take 32 bytes))
      fileStem <- UUID.toText <$> liftIO UUIDV4.nextRandom
      now <- liftIO getCurrentTime
      let contentHash = artistPhotoSha256 bytes
          relPath = artistProfilePhotoRelativePath artistId fileStem extension
          targetPath = assetsRootDir envConfig </> T.unpack relPath
          publicUrl = T.dropWhileEnd (== '/') (resolveConfiguredAssetsBase envConfig) <> "/" <> relPath
      outcome <- liftIO $ flip runSqlPool envPool $ withCurrentAuthSession user $ do
        -- The party row serializes this artist's uploads, so the replay check,
        -- the limit and the insert see one consistent gallery.
        lockArtistParty artistId
        void (ensureArtistProfileEntity artistId)
        admission <- artistProfilePhotoAdmission artistId contentHash
        case admission of
          Left existing -> pure (Right existing)
          Right False -> pure (Left ())
          Right True -> do
            liftIO $ createDirectoryIfMissing True (takeDirectory targetPath)
            liftIO $ copyFile (fdPayload file) targetPath
            Right <$> insertArtistProfilePhoto artistId publicUrl relPath contentHash mimeType
              (fromIntegral byteSize) now
      case outcome of
        Nothing -> throwError err401
        Just (Left ()) -> refuse err409 $
          "The profile gallery already holds " <> T.pack (show maxArtistProfilePhotos)
            <> " photos; delete one before adding another"
        Just (Right dto) -> pure dto

    deleteOwnPhoto :: Int64 -> AppM NoContent
    deleteOwnPhoto photoId = do
      requireAccess
      Env{..} <- ask
      removed <- liftIO $ flip runSqlPool envPool $ withCurrentAuthSession user $
        deleteOwnArtistProfilePhoto artistId photoId
      case removed of
        Nothing -> throwError err401
        Just Nothing -> refuse err404 "Photo not found"
        Just (Just relPath) -> do
          -- Best effort: the row is gone either way, so the photo is no longer listed.
          _ <- liftIO (try (removeFile (assetsRootDir envConfig </> T.unpack relPath))
                 :: IO (Either SomeException ()))
          pure NoContent

lockArtistParty :: PartyId -> SqlPersistT IO ()
lockArtistParty artistId = do
  _ <- rawSql "SELECT id FROM party WHERE id = ? FOR UPDATE" [toPersistValue artistId]
         :: SqlPersistT IO [Single Int64]
  pure ()

-- | GET /fans/artists/:artistId/photos. The visibility gate comes from the
-- composition root, so a hidden artist answers like an absent one.
publicArtistPhotos :: (PartyId -> AppM ()) -> Int64 -> AppM [ArtistProfilePhotoDTO]
publicArtistPhotos requireListed rawArtistId = do
  when (rawArtistId <= 0) $ refuse err400 "artistId must be a positive integer"
  let artistId = toSqlKey rawArtistId
  requireListed artistId
  Env{..} <- ask
  liftIO $ runSqlPool (listArtistProfilePhotos artistId) envPool

-- | POST /artists/me/photo: re-submit the caller's current profile with a new
-- hero image URL. Reading and writing stay the handlers the caller passes in.
updateOwnHeroPhoto
  :: AppM ArtistProfileDTO
  -> (ArtistProfileUpsert -> AppM ArtistProfileDTO)
  -> AuthedUser
  -> ArtistProfilePhotoUpdate
  -> AppM ArtistProfileDTO
updateOwnHeroPhoto readProfile writeProfile user ArtistProfilePhotoUpdate{..} = do
  let heroImageUrl = T.strip aphuHeroImageUrl
  when (T.null heroImageUrl) $ refuse err400 "heroImageUrl is required"
  current <- readProfile
  writeProfile ArtistProfileUpsert
    { apuArtistId = fromSqlKey (auPartyId user)
    , apuDisplayName = Just (apDisplayName current)
    , apuSlug = apSlug current
    , apuBio = apBio current
    , apuCity = apCity current
    , apuHeroImageUrl = Just heroImageUrl
    , apuSpotifyArtistId = apSpotifyArtistId current
    , apuSpotifyUrl = apSpotifyUrl current
    , apuYoutubeChannelId = apYoutubeChannelId current
    , apuYoutubeUrl = apYoutubeUrl current
    , apuWebsiteUrl = apWebsiteUrl current
    , apuFeaturedVideoUrl = apFeaturedVideoUrl current
    , apuGenreIds = apGenreIds current
    , apuHighlights = apHighlights current
    }
