{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
-- | PROFILE-PHOTO-001: the signed-in fan's profile photo upload.
module TDF.API.FanAvatar
  ( FanAvatarAPI
  , FanAvatarUploadForm (..)
  , parseFanAvatarUploadForm
  ) where

import qualified Data.Text as T
import Servant
import Servant.Multipart (FileData (..), FromMultipart (..), Input (..), MultipartData (..), MultipartForm, Tmp)
import TDF.DTO (FanProfileDTO)

-- | The browser and the app crop and shrink the photo before sending it.
type FanAvatarAPI = "avatar" :> MultipartForm Tmp FanAvatarUploadForm :> Post '[JSON] FanProfileDTO

newtype FanAvatarUploadForm = FanAvatarUploadForm {fauFile :: FileData Tmp}

instance FromMultipart Tmp FanAvatarUploadForm where
  fromMultipart = parseFanAvatarUploadForm

-- | Exactly one file, in the @file@ field, and nothing else.
parseFanAvatarUploadForm :: MultipartData Tmp -> Either String FanAvatarUploadForm
parseFanAvatarUploadForm multipart = case (inputs multipart, files multipart) of
  (Input name _ : _, _) -> Left ("Unexpected field: " <> T.unpack name)
  ([], [file]) | fdInputName file == "file" -> Right (FanAvatarUploadForm file)
  _ -> Left "Send exactly one image in the file field"
