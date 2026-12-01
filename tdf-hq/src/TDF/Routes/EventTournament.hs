{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | EVT-TOURNAMENT-001: routes and transfer types of an event's pairs
-- tournament. The public types carry pair labels only; phones and emails
-- exist solely in the organizer types.
module TDF.Routes.EventTournament
  ( PublicEventTournamentAPI
  , EventTournamentAdminAPI
  , TournamentPairLabelDTO (..)
  , TournamentMatchDTO (..)
  , TournamentPodiumDTO (..)
  , PublicTournamentDTO (..)
  , PublicTournamentEnvelopeDTO (..)
  , TournamentSignupRequest (..)
  , TournamentSignupResponse (..)
  , AdminTournamentPairDTO (..)
  , AdminTournamentDTO (..)
  , AdminTournamentEnvelopeDTO (..)
  , TournamentConfigRequest (..)
  , TournamentManualPairRequest (..)
  , TournamentPairActionRequest (..)
  , TournamentDrawRequest (..)
  , TournamentMatchUpdateRequest (..)
  ) where

import Data.Aeson
  ( FromJSON (..), Options, ToJSON (..), defaultOptions, fieldLabelModifier
  , genericParseJSON, genericToJSON )
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Servant

import TDF.API.Types (camelDrop, prefixedStrictObjectOptions)

outgoing :: Int -> Options
outgoing prefixLength = defaultOptions { fieldLabelModifier = camelDrop prefixLength }

data TournamentPairLabelDTO = TournamentPairLabelDTO
  { tplPairId :: Int64
  , tplLabel :: Text
  } deriving (Eq, Show, Generic)

instance ToJSON TournamentPairLabelDTO where
  toJSON = genericToJSON (outgoing 3)

data TournamentMatchDTO = TournamentMatchDTO
  { tmMatchId :: Int64
  , tmRound :: Int
  , tmPosition :: Int
  , tmThirdPlace :: Bool
  , tmBye :: Bool
  , tmTableNumber :: Maybe Int
  , tmPairA :: Maybe TournamentPairLabelDTO
  , tmPairB :: Maybe TournamentPairLabelDTO
  , tmChicasA :: Maybe Int
  , tmChicasB :: Maybe Int
  , tmPointsA :: Maybe Int
  , tmPointsB :: Maybe Int
  , tmWinnerPairId :: Maybe Int64
  , tmPlayedAt :: Maybe UTCTime
  } deriving (Eq, Show, Generic)

instance ToJSON TournamentMatchDTO where
  toJSON = genericToJSON (outgoing 2)

data TournamentPodiumDTO = TournamentPodiumDTO
  { tpdChampion :: Maybe TournamentPairLabelDTO
  , tpdRunnerUp :: Maybe TournamentPairLabelDTO
  , tpdThird :: Maybe TournamentPairLabelDTO
  , tpdFourth :: Maybe TournamentPairLabelDTO
  , tpdSemifinalists :: [TournamentPairLabelDTO]
  } deriving (Eq, Show, Generic)

instance ToJSON TournamentPodiumDTO where
  toJSON = genericToJSON (outgoing 3)

data PublicTournamentDTO = PublicTournamentDTO
  { ptEventId :: Int64
  , ptTitle :: Text
  , ptStatus :: Text
  , ptRegistrationOpen :: Bool
  , ptClosedReason :: Maybe Text
  , ptRegistrationDeadline :: Maybe UTCTime
  , ptFeeMinor :: Int64
  , ptCurrency :: Text
  , ptMaxPairs :: Maybe Int
  , ptPairsRegistered :: Int
  , ptPlacesLeft :: Maybe Int
  , ptChicasToWin :: Int
  , ptRulesText :: Maybe Text
  , ptPrizeText :: Maybe Text
  , ptThirdPlace :: Bool
  , ptRounds :: Int
  , ptMatches :: [TournamentMatchDTO]
  , ptPodium :: Maybe TournamentPodiumDTO
  } deriving (Eq, Show, Generic)

instance ToJSON PublicTournamentDTO where
  toJSON = genericToJSON (outgoing 2)

-- | @tournament@ is null when the event has no tournament open to the public.
newtype PublicTournamentEnvelopeDTO = PublicTournamentEnvelopeDTO
  { pteTournament :: Maybe PublicTournamentDTO
  } deriving (Eq, Show, Generic)

instance ToJSON PublicTournamentEnvelopeDTO where
  toJSON = genericToJSON (outgoing 3)

data TournamentSignupRequest = TournamentSignupRequest
  { tsrPairName :: Maybe Text
  , tsrPlayer1Name :: Text
  , tsrPlayer2Name :: Text
  , tsrContactPhone :: Text
  , tsrContactEmail :: Maybe Text
  , tsrTermsAccepted :: Bool
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentSignupRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

data TournamentSignupResponse = TournamentSignupResponse
  { tsoCode :: Text
  , tsoLabel :: Text
  , tsoTitle :: Text
  , tsoPaymentStatus :: Text
  , tsoFeeMinor :: Int64
  , tsoCurrency :: Text
  } deriving (Eq, Show, Generic)

instance ToJSON TournamentSignupResponse where
  toJSON = genericToJSON (outgoing 3)

data AdminTournamentPairDTO = AdminTournamentPairDTO
  { atpPairId :: Int64
  , atpCode :: Text
  , atpLabel :: Text
  , atpPairName :: Maybe Text
  , atpPlayer1Name :: Text
  , atpPlayer2Name :: Text
  , atpContactPhone :: Text
  , atpContactEmail :: Maybe Text
  , atpPaymentStatus :: Text
  , atpPaidAt :: Maybe UTCTime
  , atpStatus :: Text
  , atpSource :: Text
  , atpSeedPosition :: Maybe Int
  , atpCreatedAt :: UTCTime
  } deriving (Eq, Show, Generic)

instance ToJSON AdminTournamentPairDTO where
  toJSON = genericToJSON (outgoing 3)

data AdminTournamentDTO = AdminTournamentDTO
  { atEventId :: Int64
  , atEnabled :: Bool
  , atTitle :: Text
  , atRegistrationDeadline :: Maybe UTCTime
  , atFeeMinor :: Int64
  , atCurrency :: Text
  , atMaxPairs :: Maybe Int
  , atChicasToWin :: Int
  , atRulesText :: Maybe Text
  , atPrizeText :: Maybe Text
  , atStatus :: Text
  , atThirdPlace :: Bool
  , atDrawSeed :: Maybe Text
  -- ^ Decimal text: a 64-bit seed does not survive a JSON number.
  , atDrawnAt :: Maybe UTCTime
  , atRounds :: Int
  , atPairs :: [AdminTournamentPairDTO]
  , atMatches :: [TournamentMatchDTO]
  , atPodium :: Maybe TournamentPodiumDTO
  } deriving (Eq, Show, Generic)

instance ToJSON AdminTournamentDTO where
  toJSON = genericToJSON (outgoing 2)

-- | @tournament@ is null until the organizer saves a configuration.
newtype AdminTournamentEnvelopeDTO = AdminTournamentEnvelopeDTO
  { ateTournament :: Maybe AdminTournamentDTO
  } deriving (Eq, Show, Generic)

instance ToJSON AdminTournamentEnvelopeDTO where
  toJSON = genericToJSON (outgoing 3)

-- | The whole configuration; an omitted optional field is cleared.
data TournamentConfigRequest = TournamentConfigRequest
  { tcEnabled :: Bool
  , tcTitle :: Text
  , tcRegistrationDeadline :: Maybe UTCTime
  , tcFeeMinor :: Int64
  , tcCurrency :: Text
  , tcMaxPairs :: Maybe Int
  , tcChicasToWin :: Int
  , tcRulesText :: Maybe Text
  , tcPrizeText :: Maybe Text
  , tcThirdPlace :: Bool
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentConfigRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 2)

data TournamentManualPairRequest = TournamentManualPairRequest
  { tmpPairName :: Maybe Text
  , tmpPlayer1Name :: Text
  , tmpPlayer2Name :: Text
  , tmpContactPhone :: Text
  , tmpContactEmail :: Maybe Text
  , tmpPaid :: Bool
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentManualPairRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

-- | @action@ is @mark_paid@, @mark_unpaid@, @withdraw@ or @restore@.
newtype TournamentPairActionRequest = TournamentPairActionRequest
  { tpaAction :: Text
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentPairActionRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

data TournamentDrawRequest = TournamentDrawRequest
  { tdrIncludePending :: Bool
  , tdrThirdPlace :: Bool
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentDrawRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

-- | @action@ is @result@ (chicas required, points optional), @clear_result@
-- or @table@ (an omitted table number removes the assignment).
data TournamentMatchUpdateRequest = TournamentMatchUpdateRequest
  { tmuAction :: Text
  , tmuChicasA :: Maybe Int
  , tmuChicasB :: Maybe Int
  , tmuPointsA :: Maybe Int
  , tmuPointsB :: Maybe Int
  , tmuTableNumber :: Maybe Int
  } deriving (Eq, Show, Generic)

instance FromJSON TournamentMatchUpdateRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

type PublicEventTournamentAPI =
       "public" :> "events" :> Capture "eventId" Int64 :> "tournament"
         :> Get '[JSON] PublicTournamentEnvelopeDTO
  :<|> "public" :> "events" :> Capture "eventId" Int64 :> "tournament" :> "registrations"
         :> ReqBody '[JSON] TournamentSignupRequest
         :> PostCreated '[JSON] TournamentSignupResponse

type EventTournamentAdminAPI =
  "social-events" :> "events" :> Capture "eventId" Int64 :> "tournament" :>
    (    Get '[JSON] AdminTournamentEnvelopeDTO
    :<|> ReqBody '[JSON] TournamentConfigRequest :> Put '[JSON] AdminTournamentDTO
    :<|> "pairs" :> ReqBody '[JSON] TournamentManualPairRequest
           :> PostCreated '[JSON] AdminTournamentDTO
    :<|> "pairs" :> Capture "pairId" Int64 :> ReqBody '[JSON] TournamentPairActionRequest
           :> Patch '[JSON] AdminTournamentDTO
    :<|> "draw" :> ReqBody '[JSON] TournamentDrawRequest :> Post '[JSON] AdminTournamentDTO
    :<|> "draw" :> Delete '[JSON] AdminTournamentDTO
    :<|> "matches" :> Capture "matchId" Int64 :> ReqBody '[JSON] TournamentMatchUpdateRequest
           :> Patch '[JSON] AdminTournamentDTO
    )
