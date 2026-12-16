{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}
module TDF.API.SocialProfiles (ProfileListAPI, ProfileGetAPI, SocialProfilesAPI, PhotoWallAPI, PhotoPostInput(..)) where

import Data.Aeson (FromJSON, Value)
import Data.Text (Text)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Data.Int (Int64)
import Servant
import TDF.DTO (SocialPartyProfileDTO)

-- Exact existing wire contracts; shared with the focused HTTP harness.
type ProfileListAPI = "profiles" :> QueryParams "partyId" Int64
  :> Get '[JSON] [SocialPartyProfileDTO]
type ProfileGetAPI = "profiles" :> Capture "partyId" Int64
  :> Get '[JSON] SocialPartyProfileDTO
type SocialProfilesAPI = ProfileListAPI :<|> ProfileGetAPI

data PhotoPostInput = PhotoPostInput { requestId :: UUID, caption :: Text, fileIds :: [UUID] }
  deriving Generic
instance FromJSON PhotoPostInput

type PhotoWallAPI = "profiles" :> Capture "partyId" Int64 :> "photos" :>
  (QueryParam "before" Int64 :> Get '[JSON] [Value]
   :<|> ReqBody '[JSON] PhotoPostInput :> Post '[JSON] Int64
   :<|> Capture "postId" Int64 :> DeleteNoContent)
