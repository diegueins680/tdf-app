{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | EVT-INCENTIVE-001: routes and transfer types of an event's incentive
-- vouchers. The public type carries the offer only; a voucher code is sent
-- solely to the account that earned it.
module TDF.Routes.EventIncentive
  ( EventIncentiveAPI
  , PublicEventIncentiveAPI
  , MemberEventIncentiveAPI
  , IncentiveCampaignDTO (..)
  , IncentiveCampaignEnvelopeDTO (..)
  , IncentiveVoucherDTO (..)
  , IncentiveActionDTO (..)
  , MyIncentiveDTO (..)
  , IncentiveCodeRequest (..)
  , IncentiveRedemptionDTO (..)
  , IncentiveActionCountDTO (..)
  , IncentiveSummaryDTO (..)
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

-- | The offer as anyone may read it.
data IncentiveCampaignDTO = IncentiveCampaignDTO
  { icIncentiveText :: Text
  , icStartsAt :: UTCTime
  , icValidFrom :: UTCTime
  , icValidUntil :: UTCTime
  , icAccountAction :: Bool
  , icFollowAction :: Bool
  , icMomentAction :: Bool
  , icFollowPartyId :: Maybe Int64
  , icFollowName :: Maybe Text
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveCampaignDTO where
  toJSON = genericToJSON (outgoing 2)

newtype IncentiveCampaignEnvelopeDTO = IncentiveCampaignEnvelopeDTO
  { iceCampaign :: Maybe IncentiveCampaignDTO
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveCampaignEnvelopeDTO where
  toJSON = genericToJSON (outgoing 3)

data IncentiveVoucherDTO = IncentiveVoucherDTO
  { ivCode :: Text
  , ivIssuedAt :: UTCTime
  , ivRedeemedAt :: Maybe UTCTime
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveVoucherDTO where
  toJSON = genericToJSON (outgoing 2)

-- | One action of the campaign for the signed-in account. @iaAvailable@ is
-- false when this account can never earn it (an account older than the
-- campaign and the account action).
data IncentiveActionDTO = IncentiveActionDTO
  { iaAction :: Text
  , iaAvailable :: Bool
  , iaCompleted :: Bool
  , iaVoucher :: Maybe IncentiveVoucherDTO
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveActionDTO where
  toJSON = genericToJSON (outgoing 2)

data MyIncentiveDTO = MyIncentiveDTO
  { miVerified :: Bool
  , miHasEmail :: Bool
  , miOpen :: Bool
  , miActions :: [IncentiveActionDTO]
  } deriving (Eq, Show, Generic)

instance ToJSON MyIncentiveDTO where
  toJSON = genericToJSON (outgoing 2)

newtype IncentiveCodeRequest = IncentiveCodeRequest
  { icrCode :: Text
  } deriving (Eq, Show, Generic)

instance FromJSON IncentiveCodeRequest where
  parseJSON = genericParseJSON (prefixedStrictObjectOptions 3)

data IncentiveRedemptionDTO = IncentiveRedemptionDTO
  { irAction :: Text
  , irIncentiveText :: Text
  , irHolderName :: Text
  , irRedeemedAt :: UTCTime
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveRedemptionDTO where
  toJSON = genericToJSON (outgoing 2)

data IncentiveActionCountDTO = IncentiveActionCountDTO
  { iacAction :: Text
  , iacIssued :: Int
  , iacRedeemed :: Int
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveActionCountDTO where
  toJSON = genericToJSON (outgoing 3)

newtype IncentiveSummaryDTO = IncentiveSummaryDTO
  { isActions :: [IncentiveActionCountDTO]
  } deriving (Eq, Show, Generic)

instance ToJSON IncentiveSummaryDTO where
  toJSON = genericToJSON (outgoing 2)

type PublicEventIncentiveAPI =
  "public" :> "events" :> Capture "eventId" Int64 :> "incentive"
    :> Get '[JSON] IncentiveCampaignEnvelopeDTO

type MemberEventIncentiveAPI =
  "social-events" :> "events" :> Capture "eventId" Int64 :> "incentive" :>
    (    "claim" :> Post '[JSON] MyIncentiveDTO
    :<|> "email-code" :> PostNoContent
    :<|> "email-code" :> "confirm" :> ReqBody '[JSON] IncentiveCodeRequest
           :> Post '[JSON] MyIncentiveDTO
    :<|> "redeem" :> ReqBody '[JSON] IncentiveCodeRequest
           :> Post '[JSON] IncentiveRedemptionDTO
    :<|> "summary" :> Get '[JSON] IncentiveSummaryDTO
    )

type EventIncentiveAPI =
       PublicEventIncentiveAPI
  :<|> AuthProtect "bearer-token" :> MemberEventIncentiveAPI
