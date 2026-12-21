{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- Wire contract of the event watch. Its principal is not an interactive session.
module TDF.API.EventWatch
  ( EventWatchAPI, NoStore, EventWatchPrincipal(..)
  , TokenRequest(..), TokenResponse(..), ImportRequest(..), ImportResponse(..)
  ) where

import Data.Aeson (FromJSON(..), ToJSON, defaultOptions, genericParseJSON, rejectUnknownFields)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Servant
import Servant.Server.Experimental.Auth (AuthServerData)

import TDF.DTO.EventResearchDTO
  ( EventResearchCandidateWriteDTO
  , EventResearchCandidateDTO
  , EventResearchMaterializationDTO
  )

type NoStore a = Headers '[Header "Cache-Control" T.Text, Header "Pragma" T.Text] a
type EventWatchAPI = "integrations" :> "event-watch" :>
  ( "token" :> ReqBody '[JSON] TokenRequest :> Post '[JSON] (NoStore TokenResponse)
    :<|> AuthProtect "event-watch" :>
      ( "candidates" :> Get '[JSON] (NoStore [EventResearchCandidateDTO])
        :<|> "import" :> ReqBody '[JSON] ImportRequest
          :> Put '[JSON] (NoStore ImportResponse)
      )
  )

data TokenRequest = TokenRequest
  { grant_type :: T.Text, client_id :: T.Text, client_secret :: T.Text }
  deriving (Generic)
instance FromJSON TokenRequest where
  parseJSON = genericParseJSON defaultOptions{rejectUnknownFields=True}

data TokenResponse = TokenResponse
  { access_token :: T.Text, token_type :: T.Text, expires_in :: Int, scope :: T.Text }
  deriving (Generic)
instance ToJSON TokenResponse

data ImportRequest = ImportRequest
  { runKey :: T.Text
  , candidate :: EventResearchCandidateWriteDTO
  , materialize :: Bool
  , publish :: Bool
  } deriving (Generic)
instance FromJSON ImportRequest where
  parseJSON = genericParseJSON defaultOptions{rejectUnknownFields=True}

data ImportResponse = ImportResponse
  { candidateRecord :: EventResearchCandidateDTO
  , eventLink :: Maybe EventResearchMaterializationDTO
  } deriving (Generic)
instance ToJSON ImportResponse

-- Hash only; neither the raw token nor the client secret enters a principal/log.
newtype EventWatchPrincipal = EventWatchPrincipal T.Text
type instance AuthServerData (AuthProtect "event-watch") = EventWatchPrincipal
