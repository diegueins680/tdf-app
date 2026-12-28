{-# LANGUAGE OverloadedStrings #-}

module TDF.Fans.FanAvatarSpec (spec) where

import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import Servant (errHTTPCode)
import Servant.Multipart (FileData (..), Input (..), MultipartData (..), Tmp)
import Test.Hspec

import TDF.API.FanAvatar (FanAvatarUploadForm (..), parseFanAvatarUploadForm)
import TDF.Server.FanAvatar

jpeg, png, webp, gif :: BS.ByteString
jpeg = BS.pack [255, 216, 255, 224, 0, 16]
png = BS.pack [137, 80, 78, 71, 13, 10, 26, 10]
webp = "RIFF\0\0\0\0WEBPVP8 "
gif = "GIF89a"

file :: Text -> FileData Tmp
file field = FileData field "photo.jpg" "image/jpeg" "/tmp/none"

spec :: Spec
spec = describe "PROFILE-PHOTO-001 profile photo upload" $ do
  it "accepts JPEG, PNG and WebP only when the bytes match the declared type" $ do
    fanAvatarExtension "image/jpeg" jpeg `shouldBe` Just ".jpg"
    fanAvatarExtension "Image/PNG; charset=binary" png `shouldBe` Just ".png"
    fanAvatarExtension "image/webp" webp `shouldBe` Just ".webp"
    fanAvatarExtension "image/png" jpeg `shouldBe` Nothing
    fanAvatarExtension "image/jpeg" "<svg xmlns" `shouldBe` Nothing

  it "never accepts an animated or vector format" $ do
    fanAvatarExtension "image/gif" gif `shouldBe` Nothing
    fanAvatarExtension "image/svg+xml" "<svg" `shouldBe` Nothing

  it "bounds the size of a photo" $ do
    validateFanAvatarSize 0 `shouldSatisfy` isLeft
    validateFanAvatarSize 1 `shouldSatisfy` isRight
    validateFanAvatarSize maxFanAvatarBytes `shouldSatisfy` isRight
    fmap errHTTPCode (either Just (const Nothing) (validateFanAvatarSize (maxFanAvatarBytes + 1))) `shouldBe` Just 413

  it "deletes only photos this endpoint stored for the same person" $ do
    let assets = "https://api.tdfrecords.net/assets/serve/"
        own = "https://api.tdfrecords.net/assets/serve/avatars/7/0f8fad5b-d9cb-469f-a165-70867728950e.jpg"
    ownedAvatarPath assets 7 own `shouldBe` Just "avatars/7/0f8fad5b-d9cb-469f-a165-70867728950e.jpg"
    ownedAvatarPath assets 8 own `shouldBe` Nothing
    ownedAvatarPath assets 7 "https://api.tdfrecords.net/assets/serve/avatars/7/../8/0f8fad5b-d9cb-469f-a165-70867728950e.jpg" `shouldBe` Nothing
    ownedAvatarPath assets 7 "https://api.tdfrecords.net/assets/serve/avatars/7/other.jpg" `shouldBe` Nothing
    ownedAvatarPath assets 7 "https://example.com/avatars/7/0f8fad5b-d9cb-469f-a165-70867728950e.jpg" `shouldBe` Nothing
    ownedAvatarPath assets 7 "data:image/png;base64,AAAA" `shouldBe` Nothing

  it "keeps the current photo when a profile save names a photo that was already replaced" $ do
    let assets = "https://api.tdfrecords.net/assets/serve/"
        replaced = Just "https://api.tdfrecords.net/assets/serve/avatars/7/0f8fad5b-d9cb-469f-a165-70867728950e.jpg"
        current = Just "https://api.tdfrecords.net/assets/serve/avatars/7/7c9e6679-7425-40de-944b-e07fc1f90ae7.jpg"
        external = Just "https://example.com/photo.jpg"
    -- A stale copy of the profile, in another tab, still names the old file.
    savedProfileAvatar assets 7 current replaced `shouldBe` current
    savedProfileAvatar assets 7 external replaced `shouldBe` external
    savedProfileAvatar assets 7 Nothing replaced `shouldBe` Nothing
    -- Saving other fields with the current photo changes nothing.
    savedProfileAvatar assets 7 current current `shouldBe` current
    -- Removing the photo or linking another picture is the person's choice.
    savedProfileAvatar assets 7 current Nothing `shouldBe` Nothing
    savedProfileAvatar assets 7 current external `shouldBe` external
    -- Another person's stored photo is an ordinary link here, as before.
    savedProfileAvatar assets 8 current replaced `shouldBe` replaced

  it "takes exactly one file in the file field and no other fields" $ do
    let accepted parts = either (const Nothing) (Just . fdInputName . fauFile) (parseFanAvatarUploadForm parts)
    accepted (MultipartData [] [file "file"]) `shouldBe` Just "file"
    accepted (MultipartData [] []) `shouldBe` Nothing
    accepted (MultipartData [] [file "photo"]) `shouldBe` Nothing
    accepted (MultipartData [] [file "file", file "file"]) `shouldBe` Nothing
    accepted (MultipartData [Input "name" "x"] [file "file"]) `shouldBe` Nothing
