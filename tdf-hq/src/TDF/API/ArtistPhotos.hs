{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | HTTP contract of the artist profile photo gallery (ART-PROFILE-PHOTOS-001).
module TDF.API.ArtistPhotos
  ( ArtistPhotoUploadForm (..)
  , ArtistPhotoSecureAPI
  , ArtistPhotoPublicAPI
  , parseArtistPhotoUploadForm
  ) where

import           Data.Int                 (Int64)
import qualified Data.Text                as T
import           Servant
import           Servant.Multipart        (FileData (..), FromMultipart (..), Input (..),
                                           MultipartData (..), MultipartForm, Tmp)

import           TDF.API.SocialEventsAPI  (EventImageUploadForm (..), validateEventImageUploadForm)
import           TDF.DTO                  (ArtistProfilePhotoDTO)

-- | Exactly one multipart part named @file@. No other field or file is read.
newtype ArtistPhotoUploadForm = ArtistPhotoUploadForm { apufFile :: FileData Tmp }

instance FromMultipart Tmp ArtistPhotoUploadForm where
  fromMultipart = parseArtistPhotoUploadForm

-- | The file name and declared type pass the same checks as an event image
-- upload; the handler then narrows the type and verifies size and signature.
parseArtistPhotoUploadForm :: MultipartData Tmp -> Either String ArtistPhotoUploadForm
parseArtistPhotoUploadForm multipart =
  case (inputs multipart, files multipart) of
    (Input fieldName _ : _, _) -> Left ("Unexpected field: " <> T.unpack fieldName)
    (_, []) -> Left "Missing file field: file"
    (_, [file])
      | fdInputName file /= "file" -> Left ("Unexpected file field: " <> T.unpack (fdInputName file))
      | otherwise ->
          either (Left . T.unpack) (Right . ArtistPhotoUploadForm . eiuFile)
            (validateEventImageUploadForm (EventImageUploadForm file Nothing))
    (_, _) -> Left "Exactly one file part named file is accepted"

type ArtistPhotoSecureAPI =
       Get '[JSON] [ArtistProfilePhotoDTO]
  :<|> MultipartForm Tmp ArtistPhotoUploadForm :> Post '[JSON] ArtistProfilePhotoDTO
  :<|> Capture "photoId" Int64 :> DeleteNoContent

type ArtistPhotoPublicAPI = Get '[JSON] [ArtistProfilePhotoDTO]
