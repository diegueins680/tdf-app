{-# LANGUAGE OverloadedStrings #-}
-- | PROFILE-PHOTO-001: store a fan's profile photo as a public asset and make
-- it the profile's avatar. Photos used to be embedded in the profile row as
-- data URLs of up to 10 MB, which every list that shows the person carried.
module TDF.Server.FanAvatar
  ( uploadFanAvatar
  , fanAvatarExtension
  , validateFanAvatarSize
  , maxFanAvatarBytes
  , ownedAvatarPath
  , savedProfileAvatar
  , reconcileSavedAvatar
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Database.Persist.Sql (PersistValue (..), Single (..), SqlPersistT, fromSqlKey, rawSql, runSqlPool)
import Servant
import Servant.Multipart (FileData (..))
import System.Directory (copyFile, createDirectoryIfMissing, getFileSize, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import TDF.API.FanAvatar (FanAvatarUploadForm (..))
import TDF.Auth (AuthedUser (..))
import TDF.Config (AppConfig (..), resolveConfiguredAssetsBase)
import TDF.ContentStorage (managedImageExtension)
import TDF.DB (Env (..))
import TDF.DTO (FanProfileDTO)
import TDF.Models (PartyId)

type AppM = ReaderT Env Handler

-- | Cropped photos are about 512 pixels square. The ceiling leaves room for a
-- phone that cannot shrink the picture first, and nothing more.
maxFanAvatarBytes :: Integer
maxFanAvatarBytes = 5 * 1024 * 1024

validateFanAvatarSize :: Integer -> Either ServerError ()
validateFanAvatarSize size
  | size <= 0 = Left err400 {errBody = "The photo is empty"}
  | size > maxFanAvatarBytes = Left err413 {errBody = "The photo must be 5 MB or smaller"}
  | otherwise = Right ()

-- | JPEG, PNG or WebP, decided by the file's first bytes and its declared
-- type together. GIF is excluded so a profile photo never animates.
fanAvatarExtension :: Text -> BS.ByteString -> Maybe Text
fanAvatarExtension rawMime header
  | mime `elem` ["image/jpeg", "image/png", "image/webp"] = managedImageExtension mime header
  | otherwise = Nothing
  where
    mime = T.toLower (T.strip (fst (T.breakOn ";" rawMime)))

-- | The stored path of a photo this endpoint saved for the given person, or
-- Nothing for any other URL (an external link, an embedded image, another
-- person's photo), which is never deleted here.
ownedAvatarPath :: Text -> Int64 -> Text -> Maybe Text
ownedAvatarPath assetsBase owner url = do
  rest <- T.stripPrefix (T.dropWhileEnd (== '/') assetsBase <> "/") url
  let prefix = "avatars/" <> T.pack (show owner) <> "/"
  name <- T.stripPrefix prefix rest
  unless (validName name) Nothing
  pure (prefix <> name)
  where
    validName name =
      let (stem, extension) = T.breakOn "." name
       in extension `elem` [".jpg", ".png", ".webp"] && UUID.fromText stem /= Nothing

-- | The avatar an ordinary profile save may store. A photo this endpoint
-- stored becomes the avatar only through an upload, so a save that names one
-- which is not the current avatar comes from a stale copy of the profile
-- (another tab or device): that file was already replaced and deleted, and
-- the current avatar is kept. Any other value is the person's own choice.
savedProfileAvatar :: Text -> Int64 -> Maybe Text -> Maybe Text -> Maybe Text
savedProfileAvatar assetsBase owner current requested =
  case requested >>= ownedAvatarPath assetsBase owner of
    Just _ | requested /= current -> current
    _ -> requested

-- | 'savedProfileAvatar' against the stored avatar, which stays locked until
-- the save's transaction ends so an upload cannot replace it in between.
reconcileSavedAvatar :: AppConfig -> PartyId -> Maybe Text -> SqlPersistT IO (Maybe Text)
reconcileSavedAvatar cfg party requested = do
  let owner = fromSqlKey party
  stored <- rawSql
    "SELECT avatar_url FROM fan_profile WHERE fan_party_id = ? FOR UPDATE"
    [PersistInt64 owner]
  pure (savedProfileAvatar (resolveConfiguredAssetsBase cfg) owner (listToMaybe [url | Single (Just url) <- stored]) requested)

uploadFanAvatar
  :: (AuthedUser -> AppM ())
  -> (PartyId -> SqlPersistT IO FanProfileDTO)
  -> AuthedUser
  -> FanAvatarUploadForm
  -> AppM FanProfileDTO
uploadFanAvatar requireFanAccess loadProfile user (FanAvatarUploadForm file) = do
  requireFanAccess user
  Env pool cfg <- ask
  size <- liftIO (getFileSize (fdPayload file))
  either throwError pure (validateFanAvatarSize size)
  header <- liftIO (withBinaryFile (fdPayload file) ReadMode (`BS.hGet` 16))
  extension <- maybe
    (throwError err415 {errBody = "Upload a JPEG, PNG or WebP photo"})
    pure
    (fanAvatarExtension (fdFileCType file) header)
  identifier <- liftIO nextRandom
  let owner = fromSqlKey (auPartyId user)
      relative = "avatars/" <> T.pack (show owner) <> "/" <> UUID.toText identifier <> extension
      assetsBase = resolveConfiguredAssetsBase cfg
      publicUrl = T.dropWhileEnd (== '/') assetsBase <> "/" <> relative
      directory = assetsRootDir cfg </> "avatars" </> show owner
      target = assetsRootDir cfg </> T.unpack relative
      staged = directory </> ("." <> UUID.toString identifier <> ".pending")
  -- Publish the file under its final name only once it is complete.
  liftIO $ do
    createDirectoryIfMissing True directory
    copyFile (fdPayload file) staged
    renameFile staged target
  saved <- liftIO $ try $ flip runSqlPool pool $ do
    -- Creates the profile when the person has none yet.
    void (loadProfile (auPartyId user))
    previous <- rawSql
      "WITH previous AS (SELECT avatar_url FROM fan_profile WHERE fan_party_id = ? FOR UPDATE) \
      \UPDATE fan_profile SET avatar_url = ?, updated_at = now() FROM previous \
      \WHERE fan_profile.fan_party_id = ? RETURNING previous.avatar_url"
      [PersistInt64 owner, PersistText publicUrl, PersistInt64 owner]
    profile <- loadProfile (auPartyId user)
    pure (previous, profile)
  case saved :: Either SomeException ([Single (Maybe Text)], FanProfileDTO) of
    Left _ -> do
      liftIO (discard target)
      throwError err500 {errBody = "We could not save the photo"}
    Right (previous, profile) -> do
      -- The replaced photo is no longer referenced by this profile.
      forM_ [path | Single (Just url) <- previous, Just path <- [ownedAvatarPath assetsBase owner url]] $ \path ->
        unless (path == relative) $ liftIO (discard (assetsRootDir cfg </> T.unpack path))
      pure profile
  where
    discard path = void (try (removeFile path) :: IO (Either SomeException ()))
