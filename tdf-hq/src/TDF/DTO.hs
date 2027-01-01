{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module TDF.DTO where

import           GHC.Generics (Generic)
import           Control.Applicative ((<|>))
import           Data.Aeson
  ( Options
  , ToJSON(..)
  , FromJSON(..)
  , Value(Null)
  , defaultOptions
  , genericParseJSON
  , genericToJSON
  , rejectUnknownFields
  , withObject
  , (.:)
  )
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import           Data.Aeson.Types (fieldLabelModifier, omitNothingFields)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Int (Int64)
import           Data.Time (UTCTime, Day)
import           Data.UUID (UUID)
import           Data.Char (toLower)
import           Data.Maybe (isJust)

import           Database.Persist (Entity(..))
import           Database.Persist.Sql (fromSqlKey)

import           TDF.Models
import qualified TDF.Models as M
import           TDF.API.Types (BandDTO, rejectNullOptionalFields)

strictDecodeOptions :: Options
strictDecodeOptions = defaultOptions { rejectUnknownFields = True }

-- Parties
data PartyDTO = PartyDTO
  { partyId          :: Int64
  , legalName        :: Maybe Text
  , displayName      :: Text
  , isOrg            :: Bool
  , taxId            :: Maybe Text
  , primaryEmail     :: Maybe Text
  , primaryPhone     :: Maybe Text
  , whatsapp         :: Maybe Text
  , instagram        :: Maybe Text
  , emergencyContact :: Maybe Text
  , notes            :: Maybe Text
  , band             :: Maybe BandDTO
  , hasUserAccount   :: Bool
  } deriving (Show, Generic)

instance ToJSON PartyDTO
instance FromJSON PartyDTO

-- | A deliberately small, context-neutral projection for relationship pickers.
-- Contact details remain on PartyDTO, which must never be used for discovery.
data PartySelectorOptionDTO = PartySelectorOptionDTO
  { partyId       :: Int64
  , partyType     :: Text
  , displayName   :: Text
  , username      :: Maybe Text
  , avatarUrl     :: Maybe Text
  , secondaryLabel :: Maybe Text
  , accountStatus :: Text
  } deriving (Show, Generic)

instance ToJSON PartySelectorOptionDTO
instance FromJSON PartySelectorOptionDTO

data PartySelectorPageDTO = PartySelectorPageDTO
  { items      :: [PartySelectorOptionDTO]
  , nextCursor :: Maybe Int64
  } deriving (Show, Generic)

instance ToJSON PartySelectorPageDTO
instance FromJSON PartySelectorPageDTO

data SocialPartyProfileDTO = SocialPartyProfileDTO
  { sppPartyId     :: Int64
  , sppDisplayName :: Text
  , sppAvatarUrl   :: Maybe Text
  , sppBio         :: Maybe Text
  , sppCity        :: Maybe Text
  } deriving (Show, Generic)

instance ToJSON SocialPartyProfileDTO
instance FromJSON SocialPartyProfileDTO
 
data ArtistProfileDTO = ArtistProfileDTO
  { apArtistId        :: Int64
  , apDisplayName     :: Text
  , apSlug            :: Maybe Text
  , apBio             :: Maybe Text
  , apCity            :: Maybe Text
  , apHeroImageUrl    :: Maybe Text
  , apSpotifyArtistId :: Maybe Text
  , apSpotifyUrl      :: Maybe Text
  , apYoutubeChannelId :: Maybe Text
  , apYoutubeUrl      :: Maybe Text
  , apWebsiteUrl      :: Maybe Text
  , apFeaturedVideoUrl :: Maybe Text
  -- Presentation-only labels resolved from canonical genre rows. Historical
  -- text is returned only while an existing profile remains unmapped.
  , apGenres          :: Maybe Text
  , apGenreIds        :: [UUID]
  , apHighlights      :: Maybe Text
  , apOfficialName    :: Maybe Text
  , apCountry         :: Maybe Text
  , apInstagramUrl    :: Maybe Text
  , apSocialLinks     :: Maybe Text
  , apDiscography     :: Maybe Text
  , apAchievements    :: Maybe Text
  , apHeroOriginalUrl :: Maybe Text
  , apHeroSquareUrl   :: Maybe Text
  , apHeroLandscapeUrl :: Maybe Text
  , apHeroResponsiveUrls :: Maybe Text
  , apHeroFocalPoint  :: Maybe Text
  , apLastVerifiedAt  :: Maybe UTCTime
  , apConfidence      :: Maybe Double
  , apReviewStatus    :: Maybe Text
  , apFollowerCount   :: Int
  , apHasUserAccount  :: Bool
  } deriving (Show, Generic)
instance ToJSON ArtistProfileDTO

data ArtistProfileUpsert = ArtistProfileUpsert
  { apuArtistId        :: Int64
  , apuDisplayName     :: Maybe Text
  , apuSlug            :: Maybe Text
  , apuBio             :: Maybe Text
  , apuCity            :: Maybe Text
  , apuHeroImageUrl    :: Maybe Text
  , apuSpotifyArtistId :: Maybe Text
  , apuSpotifyUrl      :: Maybe Text
  , apuYoutubeChannelId :: Maybe Text
  , apuYoutubeUrl      :: Maybe Text
  , apuWebsiteUrl      :: Maybe Text
  , apuFeaturedVideoUrl :: Maybe Text
  , apuGenreIds        :: [UUID]
  , apuHighlights      :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON ArtistProfileUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data ArtistProfilePhotoUpdate = ArtistProfilePhotoUpdate
  { aphuHeroImageUrl :: Text
  } deriving (Show, Generic)
instance FromJSON ArtistProfilePhotoUpdate where
  parseJSON = withObject "ArtistProfilePhotoUpdate" $ \obj -> do
    case filter (/= AesonKey.fromText "apuHeroImageUrl") (AesonKeyMap.keys obj) of
      [] -> ArtistProfilePhotoUpdate <$> obj .: "apuHeroImageUrl"
      _  -> fail "ArtistProfilePhotoUpdate contains unexpected keys"

-- | One photo of an artist's profile gallery (ART-PROFILE-PHOTOS-001).
data ArtistProfilePhotoDTO = ArtistProfilePhotoDTO
  { appPhotoId   :: Int64
  , appArtistId  :: Int64
  , appPublicUrl :: Text
  , appCreatedAt :: UTCTime
  } deriving (Show, Eq, Generic)
instance ToJSON ArtistProfilePhotoDTO
instance FromJSON ArtistProfilePhotoDTO where
  parseJSON = genericParseJSON strictDecodeOptions

data ArtistReleaseDTO = ArtistReleaseDTO
  { arArtistId     :: Int64
  , arReleaseId    :: Int64
  , arTitle        :: Text
  , arReleaseDate  :: Maybe Day
  , arDescription  :: Maybe Text
  , arCoverImageUrl :: Maybe Text
  , arSpotifyUrl   :: Maybe Text
  , arYoutubeUrl   :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON ArtistReleaseDTO

data ArtistReleaseUpsert = ArtistReleaseUpsert
  { aruArtistId    :: Int64
  , aruTitle       :: Text
  , aruReleaseDate :: Maybe Day
  , aruDescription :: Maybe Text
  , aruCoverImageUrl :: Maybe Text
  , aruSpotifyUrl  :: Maybe Text
  , aruYoutubeUrl  :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON ArtistReleaseUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data ArtistPromoSlotDTO = ArtistPromoSlotDTO
  { apsPromotionId     :: Int64
  , apsArtistId        :: Int64
  , apsDay             :: Day
  , apsStartTime       :: Text
  , apsMedium          :: Text
  , apsProgram         :: Text
  , apsInterviewerHost :: Text
  , apsBandMembers     :: Text
  , apsStatus          :: Maybe Text
  , apsNotes           :: Maybe Text
  , apsCreatedAt       :: UTCTime
  , apsUpdatedAt       :: UTCTime
  } deriving (Show, Generic)
instance ToJSON ArtistPromoSlotDTO

data ArtistPromoSlotUpsert = ArtistPromoSlotUpsert
  { apsuDay             :: Day
  , apsuStartTime       :: Text
  , apsuMedium          :: Text
  , apsuProgram         :: Text
  , apsuInterviewerHost :: Text
  , apsuBandMembers     :: Text
  , apsuStatus          :: Maybe Text
  , apsuNotes           :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON ArtistPromoSlotUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data ArtistPromoDayReportDTO = ArtistPromoDayReportDTO
  { apdArtistId   :: Int64
  , apdArtistName :: Text
  , apdDay        :: Day
  , apdTimezone   :: Text
  , apdDayHeader  :: Text
  , apdEntries    :: [ArtistPromoSlotDTO]
  } deriving (Show, Generic)
instance ToJSON ArtistPromoDayReportDTO

data FanProfileDTO = FanProfileDTO
  { fpArtistId        :: Int64
  , fpDisplayName     :: Maybe Text
  , fpAvatarUrl       :: Maybe Text
  , fpFavoriteGenres  :: Maybe Text
  , fpFavoriteGenreIds :: [UUID]
  , fpBio             :: Maybe Text
  , fpCity            :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON FanProfileDTO

data FanProfileUpdate = FanProfileUpdate
  { fpuDisplayName      :: Maybe Text
  , fpuAvatarUrl        :: Maybe Text
  , fpuFavoriteGenreIds :: [UUID]
  , fpuBio              :: Maybe Text
  , fpuCity             :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON FanProfileUpdate where
  parseJSON = genericParseJSON strictDecodeOptions

data FanFollowDTO = FanFollowDTO
  { ffArtistId      :: Int64
  , ffArtistName    :: Text
  , ffHeroImageUrl  :: Maybe Text
  , ffSpotifyUrl    :: Maybe Text
  , ffYoutubeUrl    :: Maybe Text
  , ffStartedAt     :: Day
  } deriving (Show, Generic)
instance ToJSON FanFollowDTO

-- | One recommended artist for the signed-in fan
-- (COMMUNITY-FAN-RECOMMENDATION-001). @arecReason@ is @similar_fans@ or
-- @popular@; @arecSeedArtistIds@ are the followed artists behind a
-- @similar_fans@ entry, strongest first.
data ArtistRecommendationDTO = ArtistRecommendationDTO
  { arecArtistId      :: Int64
  , arecReason        :: Text
  , arecScore         :: Double
  , arecSeedArtistIds :: [Int64]
  } deriving (Show, Generic)
instance ToJSON ArtistRecommendationDTO

data ArtistFanDTO = ArtistFanDTO
  { afFanId       :: Int64
  , afDisplayName :: Text
  , afAvatarUrl   :: Maybe Text
  , afFollowedAt  :: UTCTime
  } deriving (Show, Generic)
instance ToJSON ArtistFanDTO

data ArtistFansResponse = ArtistFansResponse
  { afrItems    :: [ArtistFanDTO]
  , afrPage     :: Int
  , afrPageSize :: Int
  , afrTotal    :: Int
  } deriving (Show, Generic)
instance ToJSON ArtistFansResponse where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 3 }

-- Social follows between any parties (used for vCard/NFC exchanges)
data PartyFollowDTO = PartyFollowDTO
  { pfFollowerId   :: Int64
  , pfFollowingId  :: Int64
  , pfFollowerName :: Maybe Text
  , pfFollowingName :: Maybe Text
  , pfViaNfc       :: Bool
  , pfStartedAt    :: Day
  } deriving (Show, Generic)
instance ToJSON PartyFollowDTO

-- | @sfReason@ is absent for the mutual-count answer, whose JSON is unchanged,
-- and @"network"@ for an entry ranked by COMMUNITY-FRIEND-SUGGESTION-001, whose
-- @sfMutualCount@ is 0 and carries no meaning.
data SuggestedFriendDTO = SuggestedFriendDTO
  { sfPartyId       :: Int64
  , sfMutualCount   :: Int
  , sfReason        :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON SuggestedFriendDTO where
  toJSON = genericToJSON defaultOptions { omitNothingFields = True }

data ChatThreadDTO = ChatThreadDTO
  { ctThreadId         :: Int64
  , ctOtherPartyId     :: Int64
  , ctOtherDisplayName :: Text
  , ctLastMessage      :: Maybe Text
  , ctLastMessageAt    :: Maybe UTCTime
  , ctUpdatedAt        :: UTCTime
  } deriving (Show, Generic)
instance ToJSON ChatThreadDTO
instance FromJSON ChatThreadDTO

data ChatMessageDTO = ChatMessageDTO
  { cmId            :: Int64
  , cmThreadId      :: Int64
  , cmSenderPartyId :: Int64
  , cmBody          :: Text
  , cmCreatedAt     :: UTCTime
  } deriving (Show, Generic)
instance ToJSON ChatMessageDTO
instance FromJSON ChatMessageDTO

data ChatSendMessageRequest = ChatSendMessageRequest
  { csmBody :: Text
  } deriving (Show, Generic)
instance FromJSON ChatSendMessageRequest where
  parseJSON = genericParseJSON strictDecodeOptions

data CampaignDTO = CampaignDTO
  { campId        :: Int64
  , campName      :: Text
  , campObjective :: Maybe Text
  , campPlatform  :: Maybe Text
  , campStatus    :: Text
  , campBudgetCents :: Maybe Int
  , campStartDate :: Maybe Day
  , campEndDate   :: Maybe Day
  } deriving (Show, Generic)
instance ToJSON CampaignDTO

data CampaignUpsert = CampaignUpsert
  { cuId          :: Maybe Int64
  , cuName        :: Text
  , cuObjective   :: Maybe Text
  , cuPlatform    :: Maybe Text
  , cuStatus      :: Maybe Text
  , cuBudgetCents :: Maybe Int
  , cuStartDate   :: Maybe Day
  , cuEndDate     :: Maybe Day
  } deriving (Show, Generic)
instance FromJSON CampaignUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data CampaignAutomationStepDTO = CampaignAutomationStepDTO
  { casPosition             :: Int
  , casDelayDays            :: Int
  , casChannel              :: Text
  , casProviderTemplateName :: Text
  , casLanguageCode         :: Text
  , casBody                 :: Text
  , casCtaPath              :: Text
  } deriving (Show, Generic)
instance ToJSON CampaignAutomationStepDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignAutomationTemplateDTO = CampaignAutomationTemplateDTO
  { catKey         :: Text
  , catName        :: Text
  , catObjective   :: Text
  , catAudience    :: Text
  , catOffer       :: Text
  , catLandingPath :: Text
  , catSteps       :: [CampaignAutomationStepDTO]
  } deriving (Show, Generic)
instance ToJSON CampaignAutomationTemplateDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignAutomationDTO = CampaignAutomationDTO
  { caaId              :: Int64
  , caaCampaignId      :: Int64
  , caaTemplateKey     :: Text
  , caaName            :: Text
  , caaObjective       :: Maybe Text
  , caaStatus          :: Text
  , caaStartAt         :: UTCTime
  , caaDailyLimit      :: Int
  , caaLastRunAt       :: Maybe UTCTime
  , caaEnrollmentCount :: Int
  , caaScheduledCount  :: Int
  , caaSentCount       :: Int
  , caaConvertedCount  :: Int
  , caaStoppedCount    :: Int
  , caaFailedCount     :: Int
  , caaSteps           :: [CampaignAutomationStepDTO]
  } deriving (Show, Generic)
instance ToJSON CampaignAutomationDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignAutomationInstall = CampaignAutomationInstall
  { caiTemplateKey :: Text
  , caiStartAt     :: Maybe UTCTime
  , caiDailyLimit  :: Maybe Int
  } deriving (Show, Generic)
instance FromJSON CampaignAutomationInstall where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

data CampaignAutomationEnroll = CampaignAutomationEnroll
  { caePartyIds :: [Int64]
  } deriving (Show, Generic)
instance FromJSON CampaignAutomationEnroll where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

data CampaignEnrollmentRejectedDTO = CampaignEnrollmentRejectedDTO
  { cerPartyId :: Int64
  , cerReason  :: Text
  } deriving (Show, Generic)
instance ToJSON CampaignEnrollmentRejectedDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignAutomationEnrollResultDTO = CampaignAutomationEnrollResultDTO
  { carAcceptedPartyIds :: [Int64]
  , carRejected         :: [CampaignEnrollmentRejectedDTO]
  } deriving (Show, Generic)
instance ToJSON CampaignAutomationEnrollResultDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignAutomationStatusUpdate = CampaignAutomationStatusUpdate
  { cauStatus            :: Text
  , cauTemplatesApproved :: Maybe Bool
  } deriving (Show, Generic)
instance FromJSON CampaignAutomationStatusUpdate where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

data CampaignEnrollmentStatusUpdate = CampaignEnrollmentStatusUpdate
  { cesStatus :: Text
  , cesReason :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON CampaignEnrollmentStatusUpdate where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

data CampaignEnrollmentDTO = CampaignEnrollmentDTO
  { cedId               :: Int64
  , cedPartyId          :: Int64
  , cedPartyName        :: Text
  , cedPhoneE164        :: Maybe Text
  , cedConsentActive    :: Bool
  , cedStatus           :: Text
  , cedNextStepPosition :: Int
  , cedNextRunAt        :: UTCTime
  , cedLastSentAt       :: Maybe UTCTime
  , cedStopReason       :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON CampaignEnrollmentDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data CampaignPreviewDTO = CampaignPreviewDTO
  { cpdPartyId          :: Int64
  , cpdPartyName        :: Text
  , cpdStepPosition     :: Int
  , cpdProviderTemplateName :: Text
  , cpdLanguageCode     :: Text
  , cpdRenderedBody     :: Text
  , cpdCtaUrl           :: Text
  } deriving (Show, Generic)
instance ToJSON CampaignPreviewDTO where
  toJSON =
    genericToJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      }

data AdCreativeDTO = AdCreativeDTO
  { adId        :: Int64
  , adCampaignId :: Maybe Int64
  , adExternalId :: Maybe Text
  , adName      :: Text
  , adChannel   :: Maybe Text
  , adAudience  :: Maybe Text
  , adLandingUrl :: Maybe Text
  , adCta       :: Maybe Text
  , adStatus    :: Text
  , adNotes     :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON AdCreativeDTO

data AdCreativeUpsert = AdCreativeUpsert
  { acuId         :: Maybe Int64
  , acuCampaignId :: Maybe Int64
  , acuExternalId :: Maybe Text
  , acuName       :: Text
  , acuChannel    :: Maybe Text
  , acuAudience   :: Maybe Text
  , acuLandingUrl :: Maybe Text
  , acuCta        :: Maybe Text
  , acuStatus     :: Maybe Text
  , acuNotes      :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON AdCreativeUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data AdConversationExampleDTO = AdConversationExampleDTO
  { aceId              :: Int64
  , aceAdId            :: Int64
  , aceUserMessage     :: Text
  , aceAssistantMessage :: Text
  , aceTags            :: Maybe [Text]
  } deriving (Show, Generic)
instance ToJSON AdConversationExampleDTO

data AdConversationExampleCreate = AdConversationExampleCreate
  { aecUserMessage     :: Text
  , aecAssistantMessage :: Text
  , aecTags            :: Maybe [Text]
  } deriving (Show, Generic)
instance FromJSON AdConversationExampleCreate where
  parseJSON = genericParseJSON strictDecodeOptions

data AdsAssistRequest = AdsAssistRequest
  { aarAdId       :: Maybe Int64
  , aarCampaignId :: Maybe Int64
  , aarMessage    :: Text
  , aarChannel    :: Maybe Text
  , aarPartyId    :: Maybe Int64
  } deriving (Show, Generic)
instance FromJSON AdsAssistRequest where
  parseJSON value = do
    rejectNullOptionalFields
      "AdsAssistRequest"
      ["aarAdId", "aarCampaignId", "aarChannel", "aarPartyId"]
      value
    genericParseJSON strictDecodeOptions value

data AdsAssistResponse = AdsAssistResponse
  { aasReply         :: Text
  , aasUsedExamples  :: [AdConversationExampleDTO]
  , aasKnowledgeUsed :: [Text]
  } deriving (Show, Generic)
instance ToJSON AdsAssistResponse

data RadioPresenceDTO = RadioPresenceDTO
  { rpPartyId     :: Int64
  , rpStreamUrl   :: Text
  , rpStationName :: Maybe Text
  , rpStationId   :: Maybe Text
  , rpUpdatedAt   :: UTCTime
  } deriving (Show, Generic)
instance ToJSON RadioPresenceDTO

data RadioPresenceUpsert = RadioPresenceUpsert
  { rpuStreamUrl   :: Text
  , rpuStationName :: Maybe Text
  , rpuStationId   :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON RadioPresenceUpsert where
  parseJSON = genericParseJSON strictDecodeOptions

data VCardExchangeRequest = VCardExchangeRequest
  { vcerPartyId :: Int64
  } deriving (Show, Generic)
instance FromJSON VCardExchangeRequest where
  parseJSON = genericParseJSON strictDecodeOptions

-- Course registrations (admin)
data CourseRegistrationDTO = CourseRegistrationDTO
  { crId          :: Int64
  , crCourseSlug  :: Text
  , crPartyId     :: Maybe Int64
  , crFullName    :: Maybe Text
  , crEmail       :: Maybe Text
  , crPhoneE164   :: Maybe Text
  , crSource      :: Text
  , crStatus      :: Text
  , crReceiptCount :: Int
  , crFollowUpCount :: Int
  , crAdminNotes  :: Maybe Text
  , crHowHeard    :: Maybe Text
  , crUtmSource   :: Maybe Text
  , crUtmMedium   :: Maybe Text
  , crUtmCampaign :: Maybe Text
  , crUtmContent  :: Maybe Text
  , crCreatedAt   :: UTCTime
  , crUpdatedAt   :: UTCTime
  } deriving (Show, Generic)
instance ToJSON CourseRegistrationDTO

data CourseRegistrationReceiptDTO = CourseRegistrationReceiptDTO
  { crrId             :: Int64
  , crrRegistrationId :: Int64
  , crrPartyId        :: Maybe Int64
  , crrFileUrl        :: Text
  , crrFileName       :: Maybe Text
  , crrMimeType       :: Maybe Text
  , crrNotes          :: Maybe Text
  , crrUploadedBy     :: Maybe Int64
  , crrCreatedAt      :: UTCTime
  , crrUpdatedAt      :: UTCTime
  } deriving (Show, Generic)
instance ToJSON CourseRegistrationReceiptDTO

data CourseRegistrationFollowUpDTO = CourseRegistrationFollowUpDTO
  { crfId             :: Int64
  , crfRegistrationId :: Int64
  , crfPartyId        :: Maybe Int64
  , crfEntryType      :: Text
  , crfSubject        :: Maybe Text
  , crfNotes          :: Text
  , crfAttachmentUrl  :: Maybe Text
  , crfAttachmentName :: Maybe Text
  , crfNextFollowUpAt :: Maybe UTCTime
  , crfCreatedBy      :: Maybe Int64
  , crfCreatedAt      :: UTCTime
  , crfUpdatedAt      :: UTCTime
  } deriving (Show, Generic)
instance ToJSON CourseRegistrationFollowUpDTO

data CourseRegistrationDossierDTO = CourseRegistrationDossierDTO
  { crdRegistration :: CourseRegistrationDTO
  , crdReceipts     :: [CourseRegistrationReceiptDTO]
  , crdFollowUps    :: [CourseRegistrationFollowUpDTO]
  , crdCanMarkPaid  :: Bool
  } deriving (Show, Generic)
instance ToJSON CourseRegistrationDossierDTO

data CourseEmailEventDTO = CourseEmailEventDTO
  { ceId             :: Int64
  , ceCourseSlug     :: Text
  , ceRegistrationId :: Maybe Int64
  , ceRecipientEmail :: Text
  , ceRecipientName  :: Maybe Text
  , ceEventType      :: Text
  , ceStatus         :: Text
  , ceMessage        :: Maybe Text
  , ceCreatedAt      :: UTCTime
  } deriving (Show, Generic)
instance ToJSON CourseEmailEventDTO

data CourseCohortOptionDTO = CourseCohortOptionDTO
  { ccSlug  :: Text
  , ccTitle :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON CourseCohortOptionDTO

-- Logs
data LogEntryDTO = LogEntryDTO
  { logTimestamp :: UTCTime
  , logLevel     :: Text
  , logMessage   :: Text
  } deriving (Show, Generic)
instance ToJSON LogEntryDTO

data UserActivityDTO = UserActivityDTO
  { uaId             :: Int64
  , uaCreatedAt      :: UTCTime
  , uaActorPartyId   :: Maybe Int64
  , uaActorName      :: Text
  , uaActorUsernames :: [Text]
  , uaActorRoles     :: [Text]
  , uaEntity         :: Text
  , uaEntityId       :: Text
  , uaAction         :: Text
  , uaMetadata       :: Maybe Value
  } deriving (Show, Generic)

instance ToJSON UserActivityDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 2 }

data PartyCreate = PartyCreate
  { cLegalName        :: Maybe Text
  , cDisplayName      :: Text
  , cIsOrg            :: Bool
  , cTaxId            :: Maybe Text
  , cPrimaryEmail     :: Maybe Text
  , cPrimaryPhone     :: Maybe Text
  , cWhatsapp         :: Maybe Text
  , cInstagram        :: Maybe Text
  , cEmergencyContact :: Maybe Text
  , cNotes            :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON PartyCreate where
  parseJSON = genericParseJSON strictDecodeOptions

data PartyUpdate = PartyUpdate
  { uLegalName        :: Maybe Text
  , uDisplayName      :: Maybe Text
  , uIsOrg            :: Maybe Bool
  , uTaxId            :: Maybe Text
  , uPrimaryEmail     :: Maybe Text
  , uPrimaryPhone     :: Maybe Text
  , uWhatsapp         :: Maybe Text
  , uInstagram        :: Maybe Text
  , uEmergencyContact :: Maybe Text
  , uNotes            :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON PartyUpdate where
  parseJSON value = do
    update <- genericParseJSON strictDecodeOptions value
    if partyUpdateHasAnyField update
      then pure update
      else fail "PartyUpdate must include at least one field"

partyUpdateFieldNames :: [Text]
partyUpdateFieldNames =
  [ "uLegalName"
  , "uDisplayName"
  , "uIsOrg"
  , "uTaxId"
  , "uPrimaryEmail"
  , "uPrimaryPhone"
  , "uWhatsapp"
  , "uInstagram"
  , "uEmergencyContact"
  , "uNotes"
  ]

partyUpdateHasAnyField :: PartyUpdate -> Bool
partyUpdateHasAnyField PartyUpdate{..} =
  or
    [ isJust uLegalName
    , isJust uDisplayName
    , isJust uIsOrg
    , isJust uTaxId
    , isJust uPrimaryEmail
    , isJust uPrimaryPhone
    , isJust uWhatsapp
    , isJust uInstagram
    , isJust uEmergencyContact
    , isJust uNotes
    ]

toPartyDTO :: Bool -> Entity Party -> PartyDTO
toPartyDTO = toPartyDTOWithBand Nothing

toPartyDTOWithBand :: Maybe BandDTO -> Bool -> Entity Party -> PartyDTO
toPartyDTOWithBand mBand hasAccount (Entity pid p) = PartyDTO
  { partyId          = fromSqlKey pid
  , legalName        = partyLegalName p
  , displayName      = M.partyDisplayName p
  , isOrg            = partyIsOrg p
  , taxId            = partyTaxId p
  , primaryEmail     = partyPrimaryEmail p
  , primaryPhone     = partyPrimaryPhone p
  , whatsapp         = partyWhatsapp p
  , instagram        = partyInstagram p
  , emergencyContact = partyEmergencyContact p
  , notes            = partyNotes p
  , band             = mBand
  , hasUserAccount   = hasAccount
  }

-- Helper
tshow :: Show a => a -> Text
tshow = T.pack . show

-- Bookings
data BookingResourceDTO = BookingResourceDTO
  { brRoomId   :: Text
  , brRoomName :: Text
  , brRole     :: Text
  } deriving (Show, Generic)
instance ToJSON BookingResourceDTO

data BookingDTO = BookingDTO
  { bookingId   :: Int64
  , title       :: Text
  , startsAt    :: UTCTime
  , endsAt      :: UTCTime
  , status      :: Text
  , notes       :: Maybe Text
  , partyId     :: Maybe Int64
  , engineerPartyId :: Maybe Int64
  , engineerName :: Maybe Text
  , serviceOfferingId :: Maybe UUID
  , serviceType :: Maybe Text
  , serviceOrderId    :: Maybe Int64
  , serviceOrderTitle :: Maybe Text
  , customerName      :: Maybe Text
  , partyDisplayName  :: Maybe Text
  , resources   :: [BookingResourceDTO]
  , courseSlug        :: Maybe Text
  , coursePrice       :: Maybe Double
  , courseCurrency    :: Maybe Text
  , courseCapacity    :: Maybe Int
  , courseRemaining   :: Maybe Int
  , courseLocation    :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON BookingDTO

-- Packages
data PackageProductDTO = PackageProductDTO
  { ppId         :: Int64
  , ppName       :: Text
  , ppService    :: Text
  , ppUnitsKind  :: Text
  , ppUnitsQty   :: Int
  , ppPriceCents :: Int
  } deriving (Show, Generic)
instance ToJSON PackageProductDTO

data PackagePurchaseReq = PackagePurchaseReq
  { buyerId   :: Int64
  , productId :: Int64
  } deriving (Show, Generic)
instance FromJSON PackagePurchaseReq where
  parseJSON = genericParseJSON strictDecodeOptions

-- Invoices
data InvoiceLineDTO = InvoiceLineDTO
  { lineId             :: Int64
  , description        :: Text
  , quantity           :: Int
  , unitCents          :: Int
  , taxBps             :: Int
  , totalCents         :: Int
  , serviceOrderId     :: Maybe Int64
  , packagePurchaseId  :: Maybe Int64
  } deriving (Show, Generic)
instance ToJSON InvoiceLineDTO

data InvoiceDTO = InvoiceDTO
  { invId        :: Int64
  , number       :: Maybe Text
  , statusI      :: Text
  , subtotalC    :: Int
  , taxC         :: Int
  , totalC       :: Int
  , currency     :: Text
  , customerId   :: Maybe Int64
  , sriDocumentId :: Maybe Text
  , notes        :: Maybe Text
  , receiptId    :: Maybe Int64
  , lineItems    :: [InvoiceLineDTO]
  } deriving (Show, Generic)
instance ToJSON InvoiceDTO

data CreateInvoiceLineReq = CreateInvoiceLineReq
  { cilDescription       :: Text
  , cilQuantity          :: Int
  , cilUnitCents         :: Int
  , cilTaxBps            :: Maybe Int
  , cilServiceOrderId    :: Maybe Int64
  , cilPackagePurchaseId :: Maybe Int64
  } deriving (Show, Generic)
instance FromJSON CreateInvoiceLineReq where
  parseJSON = genericParseJSON strictDecodeOptions

data CreateInvoiceReq = CreateInvoiceReq
  { ciCustomerId      :: Int64
  , ciCurrency        :: Maybe Text
  , ciNumber          :: Maybe Text
  , ciNotes           :: Maybe Text
  , ciLineItems       :: [CreateInvoiceLineReq]
  , ciGenerateReceipt :: Maybe Bool
  } deriving (Show, Generic)
instance FromJSON CreateInvoiceReq where
  parseJSON = genericParseJSON strictDecodeOptions

data GenerateSessionInvoiceLineReq = GenerateSessionInvoiceLineReq
  { gsilDescription       :: Text
  , gsilQuantity          :: Int
  , gsilUnitCents         :: Int
  , gsilTaxBps            :: Maybe Int
  , gsilServiceOrderId    :: Maybe Int64
  , gsilPackagePurchaseId :: Maybe Int64
  , gsilSriCode           :: Maybe Text
  , gsilSriAuxiliaryCode  :: Maybe Text
  , gsilSriAdditionalInfo :: Maybe Text
  , gsilSriIvaCode        :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON GenerateSessionInvoiceLineReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = dtoCamelDrop 4
    , rejectUnknownFields = True
    }

data GenerateSessionInvoiceReq = GenerateSessionInvoiceReq
  { gsiCustomerId          :: Maybe Int64
  , gsiCurrency            :: Maybe Text
  , gsiNumber              :: Maybe Text
  , gsiNotes               :: Maybe Text
  , gsiLineItems           :: [GenerateSessionInvoiceLineReq]
  , gsiGenerateReceipt     :: Maybe Bool
  , gsiIssueSri            :: Maybe Bool
  , gsiCertificatePassword :: Maybe Text
  , gsiIdempotencyKey      :: Maybe Text
    -- ^ PAY-INVOICE-ISSUE-001: required when an SRI document is issued
  , gsiSriPortalVerified   :: Maybe Bool
    -- ^ staff confirmed in the SRI portal that an earlier unresolved attempt
    -- for the same invoice issued nothing, so a new key may issue
  } deriving (Show, Generic)
instance FromJSON GenerateSessionInvoiceReq where
  parseJSON raw = do
    withObject "GenerateSessionInvoiceReq" rejectAmbiguousSessionInvoiceFallbacks raw
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      } raw
    where
      rejectAmbiguousSessionInvoiceFallbacks obj = do
        rejectNullField
          "customerId"
          "customerId must be omitted instead of null to use the session client fallback"
          obj
        rejectNullField
          "issueSri"
          "issueSri must be omitted or set to true/false"
          obj

      rejectNullField fieldName message obj =
        case AesonKeyMap.lookup (AesonKey.fromText fieldName) obj of
          Just Null -> fail message
          _ -> pure ()

data SriIssueBuyerDTO = SriIssueBuyerDTO
  { sibRuc       :: Text
  , sibLegalName :: Text
  , sibEmail     :: Maybe Text
  , sibPhone     :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON SriIssueBuyerDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 3, omitNothingFields = True }
instance FromJSON SriIssueBuyerDTO where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

data SriIssueResultDTO = SriIssueResultDTO
  { sirOk                  :: Bool
  , sirStatus              :: Text
  , sirTargetId            :: Maybe Text
  , sirBuyer               :: Maybe SriIssueBuyerDTO
  , sirTotal               :: Maybe Double
  , sirAuthorizationNumber :: Maybe Text
  , sirInvoiceNumber       :: Maybe Text
  , sirBuyerEmail          :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON SriIssueResultDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 3, omitNothingFields = True }
instance FromJSON SriIssueResultDTO where
  parseJSON =
    genericParseJSON defaultOptions
      { fieldLabelModifier = dtoCamelDrop 3
      , rejectUnknownFields = True
      }

dtoCamelDrop :: Int -> String -> String
dtoCamelDrop n xs = case drop n xs of
  (c:cs) -> toLower c : cs
  []     -> []

-- Receipts
data ReceiptLineDTO = ReceiptLineDTO
  { receiptLineId :: Int64
  , rlDescription :: Text
  , rlQuantity    :: Int
  , rlUnitCents   :: Int
  , rlTaxBps      :: Maybe Int
  , rlTotalCents  :: Int
  } deriving (Show, Generic)
instance ToJSON ReceiptLineDTO

data ReceiptDTO = ReceiptDTO
  { receiptId    :: Int64
  , receiptNumber :: Text
  , issuedAt     :: UTCTime
  , issueDate    :: Day
  , buyerName    :: Text
  , buyerEmail   :: Maybe Text
  , currency     :: Text
  , subtotalCents :: Int
  , taxCents     :: Int
  , totalCents   :: Int
  , notes        :: Maybe Text
  , invoiceId    :: Int64
  , lineItems    :: [ReceiptLineDTO]
  } deriving (Show, Generic)
instance ToJSON ReceiptDTO

data CreateReceiptReq = CreateReceiptReq
  { crInvoiceId  :: Int64
  , crBuyerName  :: Maybe Text
  , crBuyerEmail :: Maybe Text
  , crNotes      :: Maybe Text
  , crCurrency   :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON CreateReceiptReq where
  parseJSON = genericParseJSON strictDecodeOptions

-- Auth
data LoginRequest = LoginRequest
  { username :: Text
  , password :: Text
  } deriving (Show, Generic)
instance FromJSON LoginRequest where
  parseJSON = genericParseJSON strictDecodeOptions

data GoogleLoginRequest = GoogleLoginRequest
  { idToken :: Text
  , createNewAccount :: Maybe Bool
  , linkAccount :: Maybe LoginRequest
  , marketingOptIn :: Maybe Bool
  , termsAccepted :: Maybe Bool
  , termsVersion :: Maybe Text
  , onboardingIntent :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON GoogleLoginRequest where
  parseJSON value = do
    rejectNullOptionalFields "GoogleLoginRequest" ["onboardingIntent", "linkAccount", "createNewAccount"] value
    genericParseJSON strictDecodeOptions value

-- | Name parts Apple returns only on the first authorization of an app.
data AppleFullName = AppleFullName
  { givenName :: Maybe Text
  , familyName :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON AppleFullName where
  parseJSON = genericParseJSON strictDecodeOptions

-- | POST /login/apple. Mirrors 'GoogleLoginRequest': an identity token plus the
-- same explicit creation, linking and consent fields.
data AppleLoginRequest = AppleLoginRequest
  { identityToken :: Text
  , nonce :: Maybe Text
  , fullName :: Maybe AppleFullName
  , createNewAccount :: Maybe Bool
  , linkAccount :: Maybe LoginRequest
  , marketingOptIn :: Maybe Bool
  , termsAccepted :: Maybe Bool
  , termsVersion :: Maybe Text
  , onboardingIntent :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON AppleLoginRequest where
  parseJSON value = do
    rejectNullOptionalFields "AppleLoginRequest" ["onboardingIntent", "linkAccount", "createNewAccount", "fullName", "nonce"] value
    genericParseJSON strictDecodeOptions value

data SignupRequest = SignupRequest
  { firstName       :: Text
  , lastName        :: Text
  , email           :: Text
  , phone           :: Maybe Text
  , password        :: Text
  , googleIdToken   :: Maybe Text
  , marketingOptIn  :: Maybe Bool
  , termsAccepted   :: Maybe Bool
  , termsVersion    :: Maybe Text
  , fanArtistIds    :: Maybe [Int64]
  , claimArtistId   :: Maybe Int64
  , onboardingIntent :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON SignupRequest where
  parseJSON value = do
    rejectNullOptionalFields
      "SignupRequest"
      [ "googleIdToken"
      , "fanArtistIds"
      , "claimArtistId"
      , "onboardingIntent"
      ]
      value
    genericParseJSON strictDecodeOptions value

data ChangePasswordRequest = ChangePasswordRequest
  { username        :: Maybe Text
  , currentPassword :: Text
  , newPassword     :: Text
  } deriving (Show, Generic)
instance FromJSON ChangePasswordRequest where
  parseJSON value = do
    rejectNullOptionalFields "ChangePasswordRequest" ["username"] value
    genericParseJSON strictDecodeOptions value

data PasswordResetRequest = PasswordResetRequest
  { email :: Text
  } deriving (Show, Generic)
instance FromJSON PasswordResetRequest where
  parseJSON = genericParseJSON strictDecodeOptions

data PasswordResetConfirmRequest = PasswordResetConfirmRequest
  { token       :: Text
  , newPassword :: Text
  } deriving (Show, Generic)
instance FromJSON PasswordResetConfirmRequest where
  parseJSON = genericParseJSON strictDecodeOptions

data LoginResponse = LoginResponse
  { token   :: Text
  , partyId :: Int64
  , roles   :: [RoleEnum]
  , modules :: [Text]
  , accountCreated :: Maybe Bool
  } deriving (Show, Generic)
instance ToJSON LoginResponse

data SessionResponse = SessionResponse
  { sessionUsername :: Text
  , sessionDisplayName :: Text
  , sessionPartyId :: Int64
  , sessionRoles :: [RoleEnum]
  , sessionModules :: [Text]
  , sessionFeatureFlags :: [Text]
  , sessionPreferences :: LocalePreferencesDTO
  } deriving (Show, Generic)

instance ToJSON SessionResponse where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 7 }

data CommunityReferralClaim = CommunityReferralClaim
  { referralToken :: UUID
  , consentToAttribution :: Bool
  } deriving (Generic)

instance FromJSON CommunityReferralClaim where
  parseJSON = genericParseJSON strictDecodeOptions

data CommunityReferralSummary = CommunityReferralSummary
  { referredAccounts :: Int64
  , activatedAccounts :: Int64
  } deriving (Generic)

instance ToJSON CommunityReferralSummary

data ArtistInvitationRedeemRequest = ArtistInvitationRedeemRequest
  { artistInvitation :: Text
  } deriving (Show, Generic)

instance FromJSON ArtistInvitationRedeemRequest where
  parseJSON = genericParseJSON strictDecodeOptions

-- Staff-issued, single-use artist invitation links. The bearer token is
-- returned only once, at issuance; listings never include it.
data ArtistInvitationLinkCreate = ArtistInvitationLinkCreate
  { ailcInviteeLabel :: Text
  , ailcCampaign :: Maybe Text
  , ailcExpiresInDays :: Maybe Int
  } deriving (Show, Generic)

instance FromJSON ArtistInvitationLinkCreate where
  parseJSON = genericParseJSON strictDecodeOptions { fieldLabelModifier = dtoCamelDrop 4 }

data ArtistInvitationLinkDTO = ArtistInvitationLinkDTO
  { ailId :: Int64
  , ailInviteeLabel :: Text
  , ailCampaign :: Text
  , ailStatus :: Text
  , ailCreatedAt :: UTCTime
  , ailExpiresAt :: UTCTime
  , ailRedeemedAt :: Maybe UTCTime
  , ailRedeemedByPartyId :: Maybe Int64
  , ailRedeemedByName :: Maybe Text
  , ailRevokedAt :: Maybe UTCTime
  } deriving (Show, Generic)

instance ToJSON ArtistInvitationLinkDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 3 }

data ArtistInvitationLinkIssued = ArtistInvitationLinkIssued
  { ailiInvitation :: ArtistInvitationLinkDTO
  , ailiToken :: Text
  } deriving (Show, Generic)

instance ToJSON ArtistInvitationLinkIssued where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 4 }

data OnboardingIntentUpdate = OnboardingIntentUpdate
  { onboardingIntent :: Text
  } deriving (Show, Generic)

instance FromJSON OnboardingIntentUpdate where
  parseJSON = genericParseJSON strictDecodeOptions

data OnboardingCompletionRequest = OnboardingCompletionRequest
  { firstValue :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON OnboardingCompletionRequest where
  parseJSON value = do
    rejectNullOptionalFields "OnboardingCompletionRequest" ["firstValue"] value
    genericParseJSON strictDecodeOptions value

data OnboardingProgressDTO = OnboardingProgressDTO
  { eligible              :: Bool
  , signupCompletedAt     :: Maybe UTCTime
  , onboardingIntent      :: Maybe Text
  , completedAt           :: Maybe UTCTime
  , firstValue            :: Maybe Text
  , firstValueCompletedAt :: Maybe UTCTime
  , updatedAt             :: Maybe UTCTime
  } deriving (Eq, Show, Generic)

instance ToJSON OnboardingProgressDTO

data OnboardingCompletionResult = OnboardingCompletionResult
  { progress       :: OnboardingProgressDTO
  , newlyCompleted :: Bool
  } deriving (Eq, Show, Generic)

instance ToJSON OnboardingCompletionResult

data ExperimentAssignmentDTO = ExperimentAssignmentDTO
  { experimentId       :: Text
  , experimentVersion  :: Int
  , experimentEnabled  :: Bool
  , experimentEligible :: Bool
  , variant            :: Text
  , assignedAt         :: Maybe UTCTime
  , eligibleUntil      :: Maybe UTCTime
  , exposedAt          :: Maybe UTCTime
  , newlyAssigned      :: Bool
  } deriving (Eq, Show, Generic)

instance ToJSON ExperimentAssignmentDTO

data ExperimentExposureResult = ExperimentExposureResult
  { assignment   :: ExperimentAssignmentDTO
  , newlyExposed :: Bool
  } deriving (Eq, Show, Generic)

instance ToJSON ExperimentExposureResult

data FeatureAccessRequestCreate = FeatureAccessRequestCreate
  { featureId     :: Text
  , action        :: Text
  , justification :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON FeatureAccessRequestCreate where
  parseJSON = genericParseJSON strictDecodeOptions

data FeatureAccessRequestDecision = FeatureAccessRequestDecision
  { decision :: Text
  , notes    :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON FeatureAccessRequestDecision where
  parseJSON = genericParseJSON strictDecodeOptions

data FeatureAccessRequestCancel = FeatureAccessRequestCancel
  { cancellationNote :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON FeatureAccessRequestCancel where
  parseJSON = genericParseJSON strictDecodeOptions

data FeatureAccessRequestHistoryDTO = FeatureAccessRequestHistoryDTO
  { farhId          :: Int64
  , farhTransition  :: Text
  , farhFromStatus  :: Maybe Text
  , farhToStatus    :: Text
  , farhNote        :: Maybe Text
  , farhCreatedAt   :: UTCTime
  } deriving (Show, Generic)

instance ToJSON FeatureAccessRequestHistoryDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 4 }

data FeatureAccessRequestDTO = FeatureAccessRequestDTO
  { farId               :: Int64
  , farRequesterPartyId :: Int64
  , farRequesterName    :: Maybe Text
  , farFeatureId        :: Text
  , farAction           :: Text
  , farRoleContext      :: [Text]
  , farModuleContext    :: [Text]
  , farStatus           :: Text
  , farReviewerGroup    :: Text
  , farJustification    :: Maybe Text
  , farReviewerNotes    :: Maybe Text
  , farRequestedAt      :: UTCTime
  , farUpdatedAt        :: UTCTime
  , farDecidedAt        :: Maybe UTCTime
  , farCancelledAt      :: Maybe UTCTime
  , farExpiresAt        :: Maybe UTCTime
  , farHistory          :: [FeatureAccessRequestHistoryDTO]
  } deriving (Show, Generic)

instance ToJSON FeatureAccessRequestDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 3 }

data NavigationPreferenceUpdate = NavigationPreferenceUpdate
  { npuFavorite :: Bool
  , npuPinned   :: Bool
  , npuPinOrder :: Maybe Int
  } deriving (Show, Generic)

instance FromJSON NavigationPreferenceUpdate where
  parseJSON value =
    genericParseJSON strictDecodeOptions { fieldLabelModifier = dtoCamelDrop 3 } value
      -- Preserve previously accepted prefixed payloads while web and OpenAPI
      -- use the canonical unprefixed contract. Both forms reject unknown or
      -- mixed fields rather than silently ignoring a preference update.
      <|> genericParseJSON strictDecodeOptions value

data NavigationPreferenceDTO = NavigationPreferenceDTO
  { npFeatureId     :: Text
  , npFavorite      :: Bool
  , npPinned        :: Bool
  , npPinOrder      :: Maybe Int
  , npLastVisitedAt :: Maybe UTCTime
  , npUseCount      :: Int
  , npUpdatedAt     :: UTCTime
  } deriving (Show, Generic)

instance ToJSON NavigationPreferenceDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 2 }

data LocalePreferencesDTO = LocalePreferencesDTO
  { lpLocaleId :: UUID
  , lpLocale :: Text
  , lpCurrencyId :: UUID
  , lpCurrency :: Text
  , lpTimezone :: Text
  , lpCountryId :: Maybe UUID
  , lpCountryCode :: Maybe Text
  , lpShowEventRsvpsOnProfile :: Bool
  } deriving (Eq, Show, Generic)

instance ToJSON LocalePreferencesDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = dtoCamelDrop 2 }

data LocalePreferencesUpdate = LocalePreferencesUpdate
  { lpuLocaleId :: UUID
  , lpuCurrencyId :: UUID
  , lpuTimezone :: Text
  , lpuCountryId :: Maybe UUID
  , lpuShowEventRsvpsOnProfile :: Maybe Bool
  } deriving (Eq, Show, Generic)

instance FromJSON LocalePreferencesUpdate where
  parseJSON = genericParseJSON strictDecodeOptions
    { fieldLabelModifier = \field ->
        case drop 3 field of
          [] -> field
          first : rest -> toLower first : rest
    }

data CurrencyConversionAuditCreate = CurrencyConversionAuditCreate
  { ccaSourceCurrency :: Text
  , ccaTargetCurrency :: Text
  , ccaSourceMinorUnits :: Int64
  , ccaTargetMinorUnits :: Int64
  , ccaExchangeRate :: Double
  , ccaRateSource :: Text
  } deriving (Eq, Show, Generic)

instance FromJSON CurrencyConversionAuditCreate where
  parseJSON = genericParseJSON strictDecodeOptions
    { fieldLabelModifier = dtoCamelDrop 3 }

-- ============================================================================
-- FAN CLUB DTOs
-- ============================================================================

data FanClubDTO = FanClubDTO
  { fcId          :: Int64
  , fcArtistId    :: Int64
  , fcName        :: Text
  , fcDescription :: Maybe Text
  , fcOfficers    :: [FanClubOfficerDTO]
  , fcFollowerCount :: Int
  , fcArtistImageUrl :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON FanClubDTO

data FanClubOfficerDTO = FanClubOfficerDTO
  { fcoPartyId    :: Int64
  , fcoFanName    :: Text
  , fcoAvatarUrl  :: Maybe Text
  , fcoRole       :: Text
  , fcoElectedAt  :: Maybe UTCTime
  , fcoTermEndsAt :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubOfficerDTO

data FanClubPostDTO = FanClubPostDTO
  { fcpId          :: Int64
  , fcpParentId    :: Maybe Int64
  , fcpTitle       :: Maybe Text
  , fcpContent     :: Text
  , fcpMediaUrls   :: [Text]
  , fcpAuthorId    :: Int64
  , fcpAuthorName  :: Text
  , fcpAvatarUrl   :: Maybe Text
  , fcpIsPinned    :: Bool
  , fcpIsHidden    :: Bool
  , fcpReplies     :: Int
  , fcpReactions   :: ReactionSummaryDTO
  , fcpCreatedAt   :: UTCTime
  , fcpUpdatedAt   :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubPostDTO
instance FromJSON FanClubPostDTO

data FanClubEventDTO = FanClubEventDTO
  { fceId            :: Int64
  , fceTitle         :: Text
  , fceDescription   :: Maybe Text
  , fceStartsAt      :: Maybe UTCTime
  , fceEndsAt        :: Maybe UTCTime
  , fceLocation      :: Maybe Text
  , fceIsArtistConcert :: Bool
  , fceCreatedBy     :: Maybe Int64
  } deriving (Show, Generic)
instance ToJSON FanClubEventDTO

data FanClubElectionDTO = FanClubElectionDTO
  { fceElectionId     :: Int64
  , fceYear           :: Int
  , fceStatus         :: Text
  , fceCandidacyStartsAt :: Maybe UTCTime
  , fceCandidacyEndsAt   :: Maybe UTCTime
  , fceVotingStartsAt    :: Maybe UTCTime
  , fceVotingEndsAt      :: Maybe UTCTime
  , fceMyCandidacies   :: [FanClubCandidacyDTO]
  , fceMyVotes         :: [FanClubVoteDTO]
  } deriving (Show, Generic)
instance ToJSON FanClubElectionDTO

data FanClubCandidacyDTO = FanClubCandidacyDTO
  { fccCandidacyId :: Int64
  , fccFanId       :: Int64
  , fccFanName     :: Text
  , fccAvatarUrl   :: Maybe Text
  , fccRole        :: Text
  , fccManifesto   :: Maybe Text
  , fccVoteCount   :: Int
  } deriving (Show, Generic)
instance ToJSON FanClubCandidacyDTO

data FanClubVoteDTO = FanClubVoteDTO
  { fcvCandidacyId :: Int64
  , fcvRole        :: Text
  } deriving (Show, Generic)
instance ToJSON FanClubVoteDTO

data FanClubMemberProfileDTO = FanClubMemberProfileDTO
  { fcmpId          :: Int64
  , fcmpPartyId     :: Int64
  , fcmpClubId      :: Int64
  , fcmpHandle      :: Maybe Text
  , fcmpBio         :: Maybe Text
  , fcmpAvatarUrl   :: Maybe Text
  , fcmpDisplayName :: Text
  , fcmpJoinedAt    :: UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubMemberProfileDTO

data FanClubMemoryDTO = FanClubMemoryDTO
  { fcmId          :: Int64
  , fcmMemberProfileId :: Int64
  , fcmMemberName  :: Text
  , fcmMemberAvatarUrl :: Maybe Text
  , fcmTitle       :: Text
  , fcmDescription :: Maybe Text
  , fcmMediaUrls   :: [Text]
  , fcmIsHidden    :: Bool
  , fcmIsDeleted   :: Bool
  , fcmReactions   :: ReactionSummaryDTO
  , fcmCreatedAt   :: UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubMemoryDTO

data FanClubMemoryReportDTO = FanClubMemoryReportDTO
  { fcmrId       :: Int64
  , fcmrReporterId :: Int64
  , fcmrMemoryId :: Int64
  , fcmrReason   :: Text
  , fcmrCreatedAt :: UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubMemoryReportDTO

data FanClubFeedItemDTO = FanClubFeedItemDTO
  { fcfId          :: Int64
  , fcfKind        :: Text
  , fcfTitle       :: Maybe Text
  , fcfContent     :: Text
  , fcfAuthorId    :: Int64
  , fcfAuthorName  :: Text
  , fcfAvatarUrl   :: Maybe Text
  , fcfMediaUrls   :: [Text]
  , fcfIsPinned    :: Bool
  , fcfIsOfficer   :: Bool
  , fcfIsHidden    :: Bool
  , fcfReactions   :: ReactionSummaryDTO
  , fcfCreatedAt   :: UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubFeedItemDTO

data FanClubCreateMemoryReq = FanClubCreateMemoryReq
  { fcmReqTitle       :: Text
  , fcmReqDescription :: Maybe Text
  , fcmReqMediaUrls   :: [Text]
  } deriving (Show, Generic)
instance FromJSON FanClubCreateMemoryReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubMemoryReportReq = FanClubMemoryReportReq
  { fcmrReqReason :: Text
  } deriving (Show, Generic)
instance FromJSON FanClubMemoryReportReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubMemberProfileUpdate = FanClubMemberProfileUpdate
  { fcmpuHandle    :: Maybe Text
  , fcmpuBio       :: Maybe Text
  , fcmpuAvatarUrl :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON FanClubMemberProfileUpdate where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubCreatePostReq = FanClubCreatePostReq
  { fcpReqTitle    :: Maybe Text
  , fcpReqContent  :: Text
  , fcpReqParentId :: Maybe Int64
  , fcpReqMediaUrls :: [Text]
  } deriving (Show, Generic)
instance FromJSON FanClubCreatePostReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubCreateEventReq = FanClubCreateEventReq
  { fcevTitle       :: Text
  , fcevDescription :: Maybe Text
  , fcevStartsAt    :: Maybe UTCTime
  , fcevEndsAt      :: Maybe UTCTime
  , fcevLocation    :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON FanClubCreateEventReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubCreateElectionReq = FanClubCreateElectionReq
  { fcelYear             :: Int
  , fcelCandidacyStartsAt :: Maybe UTCTime
  , fcelCandidacyEndsAt   :: Maybe UTCTime
  , fcelVotingStartsAt    :: Maybe UTCTime
  , fcelVotingEndsAt      :: Maybe UTCTime
  } deriving (Show, Generic)
instance FromJSON FanClubCreateElectionReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubCreateCandidacyReq = FanClubCreateCandidacyReq
  { fccrRole      :: Text
  , fccrManifesto :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON FanClubCreateCandidacyReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubVoteReq = FanClubVoteReq
  { fcvCandidacyIds :: [Int64]
  } deriving (Show, Generic)
instance FromJSON FanClubVoteReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubInboxMessageDTO = FanClubInboxMessageDTO
  { fcimId           :: Int64
  , fcimFanId        :: Int64
  , fcimFanName      :: Text
  , fcimFanAvatarUrl :: Maybe Text
  , fcimSubject      :: Maybe Text
  , fcimBody         :: Text
  , fcimStatus       :: Text
  , fcimOfficerId    :: Maybe Int64
  , fcimOfficerName  :: Maybe Text
  , fcimReplyBody    :: Maybe Text
  , fcimCreatedAt    :: UTCTime
  , fcimUpdatedAt    :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON FanClubInboxMessageDTO

data FanClubInboxSendReq = FanClubInboxSendReq
  { fcisReqSubject :: Maybe Text
  , fcisReqBody    :: Text
  } deriving (Show, Generic)
instance FromJSON FanClubInboxSendReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubInboxReplyReq = FanClubInboxReplyReq
  { fcirReqBody :: Text
  } deriving (Show, Generic)
instance FromJSON FanClubInboxReplyReq where
  parseJSON = genericParseJSON strictDecodeOptions

data FanClubInboxStatusReq = FanClubInboxStatusReq
  { fcistReqStatus :: Text
  } deriving (Show, Generic)
instance FromJSON FanClubInboxStatusReq where
  parseJSON = genericParseJSON strictDecodeOptions

-- ============================================================================
-- Content Engagement DTOs
-- ============================================================================

data ReactionSummaryDTO = ReactionSummaryDTO
  { rsItems            :: [ReactionSummaryItemDTO]
  , rsTotal            :: Int
  , rsMyReactionTypeId :: Maybe UUID
  } deriving (Show, Generic)
instance ToJSON ReactionSummaryDTO
instance FromJSON ReactionSummaryDTO

data ReactionSummaryItemDTO = ReactionSummaryItemDTO
  { rsiReactionTypeId :: UUID
  , rsiCode           :: Text
  , rsiNameEs         :: Text
  , rsiNameEn         :: Text
  , rsiDisplaySymbol  :: Text
  , rsiCount          :: Int
  } deriving (Show, Generic)
instance ToJSON ReactionSummaryItemDTO
instance FromJSON ReactionSummaryItemDTO

data ContentReactionReq = ContentReactionReq
  { crrReactionTypeId :: UUID
  } deriving (Show, Generic)
instance FromJSON ContentReactionReq where
  parseJSON = genericParseJSON strictDecodeOptions

data NotificationDTO = NotificationDTO
  { nId          :: Int64
  , nType        :: Text
  , nTitle       :: Text
  , nBody        :: Text
  , nTargetType  :: Maybe Text
  , nTargetId    :: Maybe Int64
  , nTargetKey   :: Maybe Text
  , nIsRead      :: Bool
  , nCreatedAt   :: UTCTime
  } deriving (Show, Generic)
instance ToJSON NotificationDTO

data NotificationCountDTO = NotificationCountDTO
  { ncUnread :: Int
  } deriving (Show, Generic)
instance ToJSON NotificationCountDTO

data LeaderboardEntryDTO = LeaderboardEntryDTO
  { lbPartyId        :: Int64
  , lbDisplayName    :: Text
  , lbAvatarUrl      :: Maybe Text
  , lbTotalReactions :: Int
  , lbBadges         :: [CreatorBadgeDTO]
  , lbRank           :: Int
  } deriving (Show, Generic)
instance ToJSON LeaderboardEntryDTO

data CreatorBadgeDTO = CreatorBadgeDTO
  { cbBadgeTypeId :: UUID
  , cbCode        :: Text
  , cbNameEs      :: Text
  , cbNameEn      :: Text
  , cbAwardedAt   :: UTCTime
  , cbExpiresAt   :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON CreatorBadgeDTO
