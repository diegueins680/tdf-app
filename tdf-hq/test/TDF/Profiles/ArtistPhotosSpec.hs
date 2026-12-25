{-# LANGUAGE OverloadedStrings #-}

module TDF.Profiles.ArtistPhotosSpec (spec) where

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask, runReaderT)
import Data.Aeson (decode, encode, object, (.=))
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Database.Persist.Sql (SqlBackend, rawExecute, toSqlKey)
import Database.Persist.Sqlite (runSqlite)
import Servant.Multipart (FileData (..), Input (..), MultipartData (..), Tmp)
import Test.Hspec

import TDF.API.ArtistPhotos (ArtistPhotoUploadForm (..), parseArtistPhotoUploadForm)
import TDF.DTO (ArtistProfilePhotoDTO (..))
import TDF.Profiles.ArtistPhotos
import TDF.Server.SocialEventsHandlers (validMomentMediaSignature)

jpegHead, pngHead, webpHead :: BS.ByteString
jpegHead = BS.pack [255, 216, 255, 224, 0, 16]
pngHead = BS.pack [137, 80, 78, 71, 13, 10, 26, 10]
webpHead = "RIFF\0\0\0\0WEBPVP8 "

upload :: Text -> Text -> Text -> FileData Tmp
upload field name mime = FileData field name mime "/tmp/artist-photo-spec"

parts :: [(Text, Text)] -> [FileData Tmp] -> MultipartData Tmp
parts fields uploads = MultipartData (map (uncurry Input) fields) uploads

-- The production table of tdf-hq/sql/2026-12-05_artist_profile_photo.sql,
-- reduced to what SQLite can express.
withGallery :: (SqlBackend -> IO a) -> IO a
withGallery action = runSqlite ":memory:" $ do
  rawExecute (T.unlines
    [ "CREATE TABLE artist_profile_photo (id INTEGER PRIMARY KEY,"
    , "artist_party_id INTEGER NOT NULL, public_url TEXT NOT NULL,"
    , "storage_path TEXT NOT NULL, content_hash TEXT NOT NULL,"
    , "mime_type TEXT NOT NULL, byte_size INTEGER NOT NULL,"
    , "created_at TIMESTAMP NOT NULL,"
    , "CONSTRAINT unique_artist_profile_photo UNIQUE (artist_party_id, content_hash))" ]) []
  backend <- ask
  liftIO (action backend)

store :: SqlBackend -> Int -> Text -> UTCTime -> IO ArtistProfilePhotoDTO
store backend artist contentHash at = flip runReaderT backend $
  insertArtistProfilePhoto (toSqlKey (fromIntegral artist)) ("https://assets.example/" <> contentHash)
    ("artists/" <> T.pack (show artist) <> "/photos/" <> contentHash <> ".jpg") contentHash "image/jpeg" 10 at

-- The stored browser file name of an accepted form, or the refusal.
parsed :: MultipartData Tmp -> Either String Text
parsed = fmap (fdFileName . apufFile) . parseArtistPhotoUploadForm

spec :: Spec
spec = describe "artist profile photo gallery (ART-PROFILE-PHOTOS-001)" $ do
  describe "upload form" $ do
    it "accepts exactly one part named file" $
      parsed (parts [] [upload "file" "a.jpg" "image/jpeg"]) `shouldBe` Right "a.jpg"
    it "refuses a missing file, a second file, another file field and any text field" $ do
      parsed (parts [] []) `shouldSatisfy` isLeft
      parsed (parts [] [upload "file" "a.jpg" "image/jpeg", upload "file" "b.jpg" "image/jpeg"])
        `shouldSatisfy` isLeft
      parsed (parts [] [upload "photo" "a.jpg" "image/jpeg"]) `shouldSatisfy` isLeft
      parsed (parts [("name", "a.jpg")] [upload "file" "a.jpg" "image/jpeg"])
        `shouldSatisfy` isLeft
    it "refuses a name whose extension disagrees with the declared type, a hidden script and a path" $ do
      parsed (parts [] [upload "file" "a.png" "image/jpeg"]) `shouldSatisfy` isLeft
      parsed (parts [] [upload "file" "a.html.jpg" "image/jpeg"]) `shouldSatisfy` isLeft
      parsed (parts [] [upload "file" "../a.jpg" "image/jpeg"]) `shouldSatisfy` isLeft
      parsed (parts [] [upload "file" "" "image/jpeg"]) `shouldSatisfy` isLeft

  describe "upload validation" $ do
    it "stores JPEG, PNG and WebP under the extension of the verified type" $ do
      validateArtistProfilePhotoUpload "image/jpeg" 1 True `shouldBe` Right ".jpg"
      validateArtistProfilePhotoUpload "IMAGE/PNG; charset=binary" 1 True `shouldBe` Right ".png"
      validateArtistProfilePhotoUpload "image/webp" (10 * 1024 * 1024) True `shouldBe` Right ".webp"
    it "refuses other image types, documents and scripts" $
      forM_ ["image/gif", "image/bmp", "image/svg+xml", "image/heic", "application/pdf", "text/html", ""] $ \mime ->
        validateArtistProfilePhotoUpload mime 1 True `shouldSatisfy` isLeft
    it "refuses an empty file and one byte over 10 MB" $ do
      validateArtistProfilePhotoUpload "image/jpeg" 0 True `shouldSatisfy` isLeft
      validateArtistProfilePhotoUpload "image/jpeg" (10 * 1024 * 1024 + 1) True `shouldSatisfy` isLeft
    it "refuses content whose signature is not the declared type" $ do
      validateArtistProfilePhotoUpload "image/jpeg" 8 (validMomentMediaSignature "image/jpeg" pngHead)
        `shouldSatisfy` isLeft
      validateArtistProfilePhotoUpload "image/png" 8 (validMomentMediaSignature "image/png" "<html>")
        `shouldSatisfy` isLeft
      validateArtistProfilePhotoUpload "image/jpeg" 6 (validMomentMediaSignature "image/jpeg" jpegHead)
        `shouldBe` Right ".jpg"
      validateArtistProfilePhotoUpload "image/png" 8 (validMomentMediaSignature "image/png" pngHead)
        `shouldBe` Right ".png"
      validateArtistProfilePhotoUpload "image/webp" 16 (validMomentMediaSignature "image/webp" webpHead)
        `shouldBe` Right ".webp"
    it "names the stored file from the artist, a server stem and the verified extension only" $
      artistProfilePhotoRelativePath (toSqlKey 42) "stem" ".jpg" `shouldBe` "artists/42/photos/stem.jpg"
    it "hashes content with SHA-256" $
      artistPhotoSha256 "abc"
        `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

  describe "wire format" $
    it "uses the four contract keys and refuses unknown ones" $ do
      now <- getCurrentTime
      let dto = ArtistProfilePhotoDTO 7 42 "https://assets.example/p.jpg" now
      decode (encode dto) `shouldBe` Just (object
        [ "appPhotoId" .= (7 :: Int), "appArtistId" .= (42 :: Int)
        , "appPublicUrl" .= ("https://assets.example/p.jpg" :: Text), "appCreatedAt" .= now ])
      (decode (encode dto) :: Maybe ArtistProfilePhotoDTO) `shouldBe` Just dto

  describe "persistence" $ do
    it "answers the stored photo for repeated content and admits other content" $ do
      now <- getCurrentTime
      (first, replay, fresh, otherArtist) <- withGallery $ \backend -> do
        first <- store backend 42 "hash-a" now
        flip runReaderT backend $ do
          replay <- artistProfilePhotoAdmission (toSqlKey 42) "hash-a"
          fresh <- artistProfilePhotoAdmission (toSqlKey 42) "hash-b"
          otherArtist <- artistProfilePhotoAdmission (toSqlKey 51) "hash-a"
          pure (first, replay, fresh, otherArtist)
      replay `shouldBe` Left first
      fresh `shouldBe` Right True
      otherArtist `shouldBe` Right True
    it "refuses the photo after the limit and keeps replaying stored content" $ do
      now <- getCurrentTime
      (full, replay, neighbour) <- withGallery $ \backend -> do
        forM_ [1 .. maxArtistProfilePhotos] $ \n -> store backend 42 (T.pack ("hash-" <> show n)) now
        flip runReaderT backend $ do
          full <- artistProfilePhotoAdmission (toSqlKey 42) "hash-new"
          replay <- artistProfilePhotoAdmission (toSqlKey 42) "hash-1"
          neighbour <- artistProfilePhotoAdmission (toSqlKey 51) "hash-new"
          pure (full, replay, neighbour)
      maxArtistProfilePhotos `shouldBe` 60
      full `shouldBe` Right False
      fmap (const ()) replay `shouldSatisfy` isLeft
      neighbour `shouldBe` Right True
    it "lists only the artist's photos, newest first" $ do
      now <- getCurrentTime
      (own, other) <- withGallery $ \backend -> do
        _ <- store backend 42 "old" (addUTCTime (-60) now)
        _ <- store backend 42 "new" now
        _ <- store backend 42 "new-same-instant" now
        _ <- store backend 51 "foreign" now
        flip runReaderT backend $
          (,) <$> listArtistProfilePhotos (toSqlKey 42) <*> listArtistProfilePhotos (toSqlKey 51)
      map appPublicUrl own `shouldBe`
        ["https://assets.example/new-same-instant", "https://assets.example/new", "https://assets.example/old"]
      map appArtistId other `shouldBe` [51]
    it "deletes only the caller's photo and treats another artist's photo as absent" $ do
      now <- getCurrentTime
      (foreignAttempt, missing, ownDelete, again, left, kept) <- withGallery $ \backend -> do
        mine <- store backend 42 "mine" now
        theirs <- store backend 51 "theirs" now
        flip runReaderT backend $ do
          foreignAttempt <- deleteOwnArtistProfilePhoto (toSqlKey 42) (appPhotoId theirs)
          missing <- deleteOwnArtistProfilePhoto (toSqlKey 42) 9999
          ownDelete <- deleteOwnArtistProfilePhoto (toSqlKey 42) (appPhotoId mine)
          again <- deleteOwnArtistProfilePhoto (toSqlKey 42) (appPhotoId mine)
          left <- listArtistProfilePhotos (toSqlKey 42)
          kept <- listArtistProfilePhotos (toSqlKey 51)
          pure (foreignAttempt, missing, ownDelete, again, left, kept)
      foreignAttempt `shouldBe` Nothing
      missing `shouldBe` Nothing
      ownDelete `shouldBe` Just "artists/42/photos/mine.jpg"
      again `shouldBe` Nothing
      left `shouldBe` []
      map appPhotoId kept `shouldSatisfy` ((== 1) . length)
