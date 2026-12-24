
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module TDF.API where

import TDF.MusicContest (MusicContestAPI)
import TDF.Commerce.DatafastBuyer (DatafastCheckoutRequest)
import TDF.Commerce.DatafastClientIP (DatafastClientRequest)

import qualified TDF.API.Chat as Chat
import TDF.API.NotificationDelivery (NotificationDeliveryAPI)
import TDF.API.EventWatch (EventWatchAPI)
import TDF.VideoCampaigns (VideoCampaignAPI)
import TDF.API.FanFollowing (FollowArtistAPI, UnfollowArtistAPI)
import TDF.API.FanAvatar (FanAvatarAPI)
import TDF.API.SocialRelationships (FollowersAPI, FollowingAPI, FriendsAPI, SuggestionsAPI, AddFriendAPI, RemoveFriendAPI, VCardAPI)
import TDF.API.SocialProfiles (ProfileListAPI, ProfileGetAPI, PhotoWallAPI)
import TDF.Social.API (SocialV2API)
import TDF.Interactions.API (InteractionsAPI, PublicInteractionsAPI)
import           Control.Applicative ((<|>))
import           Servant
import           Database.Persist          (Entity)
import           Data.Int (Int64)
import           Data.List (sort)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime)
import           Data.UUID (UUID)
import           GHC.Generics (Generic)
import           Data.Typeable (TypeRep, Typeable, splitTyConApp, typeRep, tyConModule, tyConName)
import           Data.Char
  ( GeneralCategory(Format, LineSeparator, ParagraphSeparator)
  , generalCategory
  , isControl
  , isSpace
  , toLower
  )
import           Data.Aeson (ToJSON(..), FromJSON(..), Object, Value(..), object, (.=), defaultOptions, genericParseJSON, genericToJSON, fieldLabelModifier, rejectUnknownFields)
import           Data.Aeson.Types (Parser, camelTo2, withObject, (.:?))
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import qualified Data.ByteString.Lazy as BL

import           TDF.API.Admin     (AdminAPI)
import           TDF.API.Future    (FutureAPI)
import           TDF.API.Bands     (BandsAPI)
import           TDF.API.Facebook  (FacebookAPI, FacebookWebhookAPI)
import           TDF.API.Inventory (InventoryAPI, InventoryPublicAPI)
import           TDF.API.Payments (PaymentsAPI)
import           TDF.API.Instagram (InstagramAPI, InstagramWebhookAPI)
import           TDF.API.InstagramOAuth (InstagramOAuthAPI)
import           TDF.API.Internships (InternshipsAPI)
import           TDF.API.Pipelines (PipelinesAPI)
import           TDF.API.Proposals (ProposalsAPI)
import           TDF.API.Rooms     (RoomsAPI, RoomsPublicAPI)
import           TDF.API.Sessions  (SessionsAPI)
import           TDF.API.ArtistPhotos (ArtistPhotoPublicAPI, ArtistPhotoSecureAPI)
import           TDF.API.Drive     (DriveAPI)
import           TDF.API.Types     (ArtistTipRequest, ArtistTipResponse, DatafastCheckoutDTO, PaypalCreateDTO, PartyRelatedDTO, RawJSON, UserRoleSummaryDTO)
import           TDF.API.Radio     (RadioAPI)
import           TDF.DTO
import           TDF.Meta         (MetaAPI)
import           TDF.Version      (VersionInfo)
import qualified TDF.ModelsExtra  as ME
import           TDF.Routes.Academy (AcademyAPI, AcademyAccountAPI)
import           TDF.Routes.Courses (CoursesPublicAPI, CoursesAdminAPI, WhatsAppHooksAPI, WhatsAppWebhookAPI)
import           TDF.Routes.EventTickets (PublicEventTicketsAPI)
import           TDF.Routes.EventTournament (EventTournamentAdminAPI, PublicEventTournamentAPI)
import           TDF.Routes.EventIncentive (EventIncentiveAPI)
import           TDF.Routes.DomoQuotes (PublicDomoQuotesAPI)
import           TDF.API.LiveSessions (LiveSessionsAPI)
import           TDF.API.Feedback    (FeedbackAPI, InternalFeedbackAPI)
import           TDF.API.Calendar    (CalendarAPI)
import           TDF.API.Marketplace (MarketplaceAPI, MarketplaceAdminAPI)
import           TDF.API.Merch (MerchPublicAPI, MerchProtectedAPI)
import           TDF.API.MusicRelease (MusicReleasePublicAPI, MusicReleaseProtectedAPI)
import           TDF.API.Production (ProductionAPI)
import           TDF.API.Label (LabelAPI)
import           TDF.API.Services (ServiceCatalogAPI, ServiceCatalogPublicAPI)
import           TDF.API.SocialEventsAPI (SocialEventsAPI)
import           TDF.API.SocialEventsAPI (PublicUpcomingEventsAPI)
import           TDF.DTO.SocialSyncDTO (ArtistSocialPost)
import           TDF.API.SocialSyncAPI (SocialSyncAPI)
import           TDF.API.SocialDiscoveryAPI (SocialDiscoveryAPI)
import           TDF.Contracts.API (ContractsAPI)
import           TDF.API.DDEX (DDEXAPI)
import           TDF.API.Catalog (CatalogAPI, PublicCatalogAPI, SecurityGrantRevisionDTO, SelfFanRoleRequest)
import           TDF.API.ServiceStorefront (ServiceStorefrontPublicAPI, ServiceStorefrontAdminAPI)
import           TDF.API.CommerceOperations (CommerceOperationsAPI)
import           TDF.API.PaymentCapabilities (PaymentCapabilitiesAPI)
import           TDF.API.ProviderExecution (ProviderExecutionAPI)
import           TDF.API.Directory (DirectoryPublicAPI, DirectoryProtectedAPI)
import           TDF.API.Taxonomy (TaxonomyPublicAPI, TaxonomyProtectedAPI)
import           TDF.API.Reviews (ReviewsPublicAPI, ReviewsProtectedAPI)
import           TDF.Operations.API (OperationsAPI)
import           TDF.EventOperations.API (EventOperationsAPI)
import           TDF.EventOperations.CrmAPI (EventCrmAPI)

-- Compiler-derived API syntax, not a claim about handler authorization or JSON
-- instance behavior. No custom parser of Haskell source or catch-all route rule.
describeApiType :: Typeable api => Proxy api -> Value
describeApiType = describeTypeRep . typeRep

describeTypeRep :: TypeRep -> Value
describeTypeRep representation =
  let (constructor, arguments) = splitTyConApp representation
  in object
    [ "module" .= tyConModule constructor
    , "name" .= tyConName constructor
    , "args" .= map describeTypeRep arguments
    ]

type InventoryItem = ME.Asset
type InputListEntry = ME.InputRow

type VersionAPI = "version" :> Get '[JSON] VersionInfo
type AssetsAPI  = "inventory" :> Raw
type AssetsServeAPI = "assets" :> "serve" :> Raw

type InputListPublicAPI =
       "inventory"
         :> QueryParam "field" Text
         :> QueryParam "sessionId" Text
         :> QueryParam "channel" Int
         :> Get '[JSON] [Entity InventoryItem]

type InputListSeedAPI =
       "inventory" :> "seed" :> AuthProtect "bearer-token" :> SeedAPI
  :<|> "sessions" :> "seed" :> AuthProtect "bearer-token" :> SeedAPI

type InputListAPI = InputListPublicAPI :<|> InputListSeedAPI

type AdsPublicAPI =
       "ads" :> "inquiry" :> Header "Idempotency-Key" Text :> ReqBody '[JSON] AdsInquiry :> Post '[JSON] AdsInquiryOut

-- | Staff assistance draws on internal campaign, ad, studio-knowledge and
-- schedule context, so it is served only to authenticated Social Inbox staff.
type AdsAdminAPI =
       "ads" :> "assist" :> ReqBody '[JSON] AdsAssistRequest :> Post '[JSON] AdsAssistResponse

  :<|> "ads" :> "inquiries" :> Get '[JSON] [AdsInquiryDTO]
  :<|> "ads" :> "campaigns" :> Get '[JSON] [CampaignDTO]
  :<|> "ads" :> "campaigns" :> ReqBody '[JSON] CampaignUpsert :> Post '[JSON] CampaignDTO
  :<|> "ads" :> "campaigns" :> Capture "campaignId" Int64 :> Get '[JSON] CampaignDTO
  :<|> "ads" :> "ads" :> ReqBody '[JSON] AdCreativeUpsert :> Post '[JSON] AdCreativeDTO
  :<|> "ads" :> "campaigns" :> Capture "campaignId" Int64 :> "ads" :> Get '[JSON] [AdCreativeDTO]
  :<|> "ads" :> Capture "adId" Int64 :> "examples" :> Get '[JSON] [AdConversationExampleDTO]
  :<|> "ads" :> Capture "adId" Int64 :> "examples" :> ReqBody '[JSON] AdConversationExampleCreate :> Post '[JSON] AdConversationExampleDTO
  :<|> "ads" :> "automation-templates" :> Get '[JSON] [CampaignAutomationTemplateDTO]
  :<|> "ads" :> "automations" :> Get '[JSON] [CampaignAutomationDTO]
  :<|> "ads" :> "automations" :> ReqBody '[JSON] CampaignAutomationInstall :> Post '[JSON] CampaignAutomationDTO
  :<|> "ads" :> "automations" :> Capture "automationId" Int64 :> "enroll" :> ReqBody '[JSON] CampaignAutomationEnroll :> Post '[JSON] CampaignAutomationEnrollResultDTO
  :<|> "ads" :> "automations" :> Capture "automationId" Int64 :> "enrollments" :> Get '[JSON] [CampaignEnrollmentDTO]
  :<|> "ads" :> "automations" :> Capture "automationId" Int64 :> "preview" :> Get '[JSON] [CampaignPreviewDTO]
  :<|> "ads" :> "automations" :> Capture "automationId" Int64 :> "status" :> ReqBody '[JSON] CampaignAutomationStatusUpdate :> Post '[JSON] CampaignAutomationDTO
  :<|> "ads" :> "automations" :> Capture "automationId" Int64 :> "enrollments" :> Capture "enrollmentId" Int64 :> "status" :> ReqBody '[JSON] CampaignEnrollmentStatusUpdate :> Post '[JSON] CampaignEnrollmentDTO

type CmsPublicAPI =
       "cms" :> "content" :> QueryParam "slug" Text :> QueryParam "locale" Text :> Get '[JSON] CmsContentDTO
  :<|> "cms" :> "contents" :> QueryParam "locale" Text :> QueryParam "slugPrefix" Text :> Get '[JSON] [CmsContentDTO]

type CmsAdminAPI =
       "cms" :> "admin" :> "content" :>
         ( QueryParam "contentId" Text :> QueryParam "locale" Text :> Get '[JSON] [CmsContentDTO]
      :<|> ReqBody '[JSON] CmsContentIn :> Post '[JSON] CmsContentDTO
      :<|> Capture "id" Int :> "publish" :> Post '[JSON] CmsContentDTO
      :<|> Capture "id" Int :> Delete '[JSON] NoContent
         )

type PartyAPI =
       QueryParam "limit" Int :> QueryParam "offset" Int :> Get '[JSON] [PartyDTO]
  :<|> Header "Idempotency-Key" Text :> ReqBody '[JSON] PartyCreate :> Post '[JSON] PartyDTO
  :<|> "search" :>
         QueryParam "q" Text :>
         QueryParam "context" Text :>
         QueryParam "scopeId" Text :>
         QueryParam "kind" Text :>
         QueryParam "accountOnly" Bool :>
         QueryParams "excludePartyId" Int64 :>
         QueryParam "cursor" Int64 :>
         QueryParam "limit" Int :>
         Get '[JSON] PartySelectorPageDTO
      :<|> Capture "partyId" Int64 :> (
           Get '[JSON] PartyDTO
      :<|> ReqBody '[JSON] PartyUpdate :> Put '[JSON] PartyDTO
      :<|> "related" :> Get '[JSON] PartyRelatedDTO
      )

type SocialAPI =
       FollowersAPI
  :<|> FollowingAPI
  :<|> VCardAPI
  :<|> FriendsAPI
  :<|> AddFriendAPI
  :<|> RemoveFriendAPI
  :<|> ProfileListAPI
  :<|> ProfileGetAPI
  :<|> PhotoWallAPI
  :<|> SuggestionsAPI
  :<|> SocialV2API

type ChatAPI = Chat.ChatAPI

type ChatKitSessionAPI =
       ("assistant" :> "chat" :> ReqBody '[JSON] [Text] :> Post '[JSON] Text) :<|>
       "chatkit" :> "sessions" :> ReqBody '[JSON] ChatKitSessionRequest :> Post '[JSON] ChatKitSessionResponse

type TidalAgentAPI =
       "tidal-agent" :> ReqBody '[JSON] TidalAgentRequest :> Post '[JSON] TidalAgentResponse

type MetaBackfillAPI =
       "meta" :> "backfill"
         :> ReqBody '[JSON] Value
         :> Post '[JSON] Value

type WhatsAppMessagesAPI =
       "whatsapp" :> "messages"
         :> QueryParam "limit" Int
         :> QueryParam "direction" Text
         :> QueryParam "repliedOnly" Text
         :> Get '[JSON] Value

data WhatsAppReplyReq = WhatsAppReplyReq
  { wrSenderId   :: Text
  , wrMessage    :: Text
  , wrExternalId :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON WhatsAppReplyReq where
  parseJSON raw = do
    withObject "WhatsAppReplyReq"
      (rejectNullOptionalRequestFields
        [ ("wrExternalId", "wrExternalId must be omitted instead of null")
        ])
      raw
    genericParseJSON defaultOptions { rejectUnknownFields = True } raw
instance ToJSON WhatsAppReplyReq

data WhatsAppOperatorQuestionReq = WhatsAppOperatorQuestionReq
  { woqChannel        :: Text
  , woqSenderId       :: Text
  , woqExternalId     :: Maybe Text
  , woqInboundMessage :: Text
  , woqHoldReason     :: Text
  , woqNeededInfo     :: Text
  } deriving (Show, Generic)

instance FromJSON WhatsAppOperatorQuestionReq where
  parseJSON raw = do
    withObject "WhatsAppOperatorQuestionReq"
      (rejectNullOptionalRequestFields
        [ ("externalId", "externalId must be omitted instead of null")
        ])
      raw
    genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      } raw

type WhatsAppReplyAPI =
       "whatsapp" :> "reply" :> ReqBody '[JSON] WhatsAppReplyReq :> Post '[JSON] Value
  :<|> "whatsapp" :> "operator-question" :> ReqBody '[JSON] WhatsAppOperatorQuestionReq :> Post '[JSON] Value

type WhatsAppConsentRoutes =
       "consent"
         :> ReqBody '[JSON] WhatsAppConsentRequest
         :> Post '[JSON] WhatsAppConsentResponse
  :<|> "opt-out"
         :> ReqBody '[JSON] WhatsAppOptOutRequest
         :> Post '[JSON] WhatsAppConsentResponse
  :<|> "consent"
         :> QueryParam "phone" Text
         :> Get '[JSON] WhatsAppConsentStatus

type WhatsAppConsentAPI =
       "whatsapp" :> WhatsAppConsentRoutes

-- | Public consent is a double opt-in request and never discloses whether a
-- number has consented. The public status lookup keeps its declared shape for
-- client compatibility but is retired (410); the lookup is staff-only.
type WhatsAppConsentPublicAPI =
       "public" :> "whatsapp" :> WhatsAppConsentRoutes

data WhatsAppConsentRequest = WhatsAppConsentRequest
  { wcrPhone       :: Text
  , wcrName        :: Maybe Text
  , wcrConsent     :: Bool
  , wcrSource      :: Maybe Text
  , wcrSendMessage :: Maybe Bool
  } deriving (Show, Generic)

instance FromJSON WhatsAppConsentRequest where
  parseJSON raw = do
    withObject "WhatsAppConsentRequest"
      (rejectNullOptionalRequestFields
        [ ("name", "name must be omitted instead of null")
        , ("source", "source must be omitted instead of null")
        , ("sendMessage", "sendMessage must be omitted instead of null")
        ])
      raw
    req <- genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      } raw
    pure req
      { wcrName = normalizeOptionalRequestText (wcrName req)
      , wcrSource = normalizeOptionalRequestText (wcrSource req)
      }

data WhatsAppOptOutRequest = WhatsAppOptOutRequest
  { worPhone       :: Text
  , worReason      :: Maybe Text
  , worSendMessage :: Maybe Bool
  } deriving (Show, Generic)

instance FromJSON WhatsAppOptOutRequest where
  parseJSON raw = do
    withObject "WhatsAppOptOutRequest"
      (rejectNullOptionalRequestFields
        [ ("reason", "reason must be omitted instead of null")
        , ("sendMessage", "sendMessage must be omitted instead of null")
        ])
      raw
    req <- genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      } raw
    pure req
      { worReason = normalizeOptionalRequestText (worReason req)
      }

normalizeOptionalRequestText :: Maybe Text -> Maybe Text
normalizeOptionalRequestText rawValue =
  case T.strip <$> rawValue of
    Just value | not (T.null value) -> Just value
    _ -> Nothing

rejectNullOptionalRequestField :: Text -> String -> Object -> Parser ()
rejectNullOptionalRequestField fieldName message obj =
  case AesonKeyMap.lookup (AesonKey.fromText fieldName) obj of
    Just Null -> fail message
    _ -> pure ()

rejectNullOptionalRequestFields :: [(Text, String)] -> Object -> Parser ()
rejectNullOptionalRequestFields fields obj =
  mapM_ (\(fieldName, message) -> rejectNullOptionalRequestField fieldName message obj) fields

data WhatsAppConsentStatus = WhatsAppConsentStatus
  { wcsPhone       :: Text
  , wcsConsent     :: Bool
  , wcsConsentedAt :: Maybe UTCTime
  , wcsRevokedAt   :: Maybe UTCTime
  , wcsDisplayName :: Maybe Text
  } deriving (Show, Generic)

instance ToJSON WhatsAppConsentStatus where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data WhatsAppConsentResponse = WhatsAppConsentResponse
  { wcrsStatus      :: WhatsAppConsentStatus
  , wcrsMessageSent :: Bool
  , wcrsMessage     :: Maybe Text
  } deriving (Show, Generic)

instance ToJSON WhatsAppConsentResponse where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }

type BookingAPI =
       QueryParam "bookingId" Int64
         :> QueryParam "partyId" Int64
         :> QueryParam "engineerPartyId" Int64
         :> Get '[JSON] [BookingDTO]
  :<|> ReqBody '[JSON] CreateBookingReq :> Post '[JSON] BookingDTO
  :<|> Capture "bookingId" Int64 :> ReqBody '[JSON] UpdateBookingReq :> Put '[JSON] BookingDTO
  :<|> Capture "bookingId" Int64 :> "commerce" :> Get '[JSON] ServiceBookingCommerceDTO
  :<|> Capture "bookingId" Int64 :> "manual-payment" :> "review"
         :> ReqBody '[JSON] ServiceBookingManualReviewReq
         :> Post '[JSON] ServiceBookingCommerceDTO

type BookingPublicAPI =
       "bookings" :> "public" :> "availability"
         :> QueryParam' '[Required] "serviceOfferingId" UUID
         :> QueryParam' '[Required] "startsAt" UTCTime
         :> QueryParam' '[Required] "durationMinutes" Int
         :> Get '[JSON] PublicBookingAvailabilityDTO
  :<|> "bookings" :> "public"
         :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] PublicBookingReq
         :> Post '[JSON] BookingDTO
  :<|> "bookings" :> "public" :> "checkout"
         :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] PublicBookingCheckoutReq
         :> Post '[JSON] PublicBookingCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> Header "X-Order-Lookup-Token" Text
         :> Get '[JSON] PublicBookingCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "datafast" :> "checkout"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] DatafastCheckoutRequest
         :> DatafastClientRequest :> Post '[JSON] DatafastCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "datafast" :> "status"
         :> Header "X-Order-Lookup-Token" Text
         :> QueryParam' '[Required] "resourcePath" Text
         :> Get '[JSON] PublicBookingCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "paypal" :> "create"
         :> Header "X-Order-Lookup-Token" Text
         :> Post '[JSON] PaypalCreateDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "paypal" :> "capture"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] PublicBookingPaypalCaptureReq
         :> Post '[JSON] PublicBookingCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "manual-payment"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] PublicBookingManualPaymentReq
         :> Post '[JSON] PublicBookingCheckoutDTO
  :<|> "bookings" :> "public" :> "orders" :> Capture "bookingId" Int64
         :> "manual-payment" :> "evidence"
         :> Header "X-Order-Lookup-Token" Text
         :> ReqBody '[JSON] PublicBookingManualEvidenceReq
         :> Post '[JSON] PublicBookingCheckoutDTO

type ServiceMarketplaceAPI =
       "service-marketplace" :> "ads" :> Get '[JSON] [ServiceAdDTO]
  :<|> "service-marketplace" :> "ads" :> ReqBody '[JSON] ServiceAdCreateReq :> Post '[JSON] ServiceAdDTO
  :<|> "service-marketplace" :> "ads" :> Capture "adId" Int64 :> "slots" :> Get '[JSON] [ServiceAdSlotDTO]
  :<|> "service-marketplace" :> "ads" :> Capture "adId" Int64 :> "slots" :> ReqBody '[JSON] ServiceAdSlotCreateReq :> Post '[JSON] ServiceAdSlotDTO
  :<|> "service-marketplace" :> "bookings" :> ReqBody '[JSON] ServiceMarketplaceBookingReq :> Post '[JSON] ServiceMarketplaceBookingDTO
  :<|> "service-marketplace" :> "bookings" :> Capture "bookingId" Int64 :> "complete" :> Post '[JSON] ServiceMarketplaceBookingDTO
  :<|> "service-marketplace" :> "bookings" :> Capture "bookingId" Int64 :> "escrow" :> "release" :> Post '[JSON] ServiceMarketplaceBookingDTO

type PackageAPI =
       "products" :> Get '[JSON] [PackageProductDTO]
  :<|> "purchases" :> ReqBody '[JSON] PackagePurchaseReq :> Post '[JSON] NoContent

type InvoiceAPI =
       Get '[JSON] [InvoiceDTO]
  :<|> ReqBody '[JSON] CreateInvoiceReq :> Post '[JSON] InvoiceDTO
  :<|> Capture "sessionId" Text :> "generate" :> ReqBody '[JSON] Value :> Post '[JSON] Value
  :<|> "by-session" :> Capture "sessionId" Text :> Get '[JSON] Value
  :<|> Capture "invoiceId" Int64 :> Get '[JSON] Value

type ReceiptAPI =
      Get '[JSON] [ReceiptDTO]
  :<|> ReqBody '[JSON] CreateReceiptReq :> Post '[JSON] ReceiptDTO
  :<|> Capture "receiptId" Int64 :> Get '[JSON] ReceiptDTO

type HealthAPI = Get '[JSON] (Headers '[Header "Cache-Control" Text] HealthStatus)
type McpAPI = ReqBody '[JSON] Value :> Post '[JSON] Value

type SessionCookieHeaders = Headers '[Header "Set-Cookie" Text]

-- The forwarded header and the peer give the client address of the
-- per-address login limit (TDF.Auth.ClientAddress).
type LoginAPI =
  Header "X-Forwarded-For" Text :> RemoteHost
    :> ReqBody '[JSON] LoginRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)
-- A provider sign-in may carry an account password to link (linkAccount); that
-- check runs under the same per-address limit.
type GoogleLoginAPI =
  Header "X-Forwarded-For" Text :> RemoteHost
    :> ReqBody '[JSON] GoogleLoginRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)
type AppleLoginAPI =
  Header "X-Forwarded-For" Text :> RemoteHost
    :> ReqBody '[JSON] AppleLoginRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)

type SignupAPI = ReqBody '[JSON] SignupRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)

type PasswordResetAPI = QueryParam "redirect" Text :> QueryParam "locale" Text :> ReqBody '[JSON] PasswordResetRequest :> Post '[JSON] NoContent

type PasswordResetConfirmAPI = ReqBody '[JSON] PasswordResetConfirmRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)

type PasswordAPI = Header "Authorization" Text :> "change" :> ReqBody '[JSON] ChangePasswordRequest :> Post '[JSON] (SessionCookieHeaders LoginResponse)

type UserRolesAPI = "users" :> Get '[JSON] [UserRoleSummaryDTO]

type AuthV1API =
       "signup" :> SignupAPI
  :<|> "password-reset" :> PasswordResetAPI
  :<|> "password-reset" :> "confirm" :> PasswordResetConfirmAPI
  :<|> "password" :> PasswordAPI

type FanPublicAPI =
       "artists" :> Get '[JSON] [ArtistProfileDTO]
  :<|> "artists" :> Capture "artistId" Int64 :> Get '[JSON] ArtistProfileDTO
  :<|> "artists" :> Capture "artistId" Int64 :> "releases" :> Get '[JSON] [ArtistReleaseDTO]
  :<|> "artists" :> Capture "artistId" Int64 :> "fans"
         :> QueryParam "page" Int
         :> QueryParam "pageSize" Int
         :> Get '[JSON] ArtistFansResponse
  :<|> "artists" :> Capture "artistId" Int64 :> "tips"
         :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] ArtistTipRequest
         :> Post '[JSON] ArtistTipResponse
  -- ADR 0137: tips paid with the PayPhone split through the canonical checkout.
  :<|> "artists" :> Capture "artistId" Int64 :> "tip-options" :> Get '[JSON] Value
  :<|> "artists" :> Capture "artistId" Int64 :> "tips" :> "payphone"
         :> Header "Idempotency-Key" Text
         :> ReqBody '[JSON] ArtistTipRequest
         :> Post '[JSON] Value
  :<|> "artists" :> Capture "artistId" Int64 :> "tips" :> "payphone" :> Capture "tipId" Text
         :> Header "X-Checkout-Lookup-Token" Text
         :> Get '[JSON] Value
  :<|> "clubs" :> Capture "artistId" Int64 :> Get '[JSON] FanClubDTO
  :<|> "clubs" :> Capture "artistId" Int64 :> "events" :> Get '[JSON] [FanClubEventDTO]
  :<|> "artists" :> Capture "artistId" Int64 :> "photos" :> ArtistPhotoPublicAPI

type ArtistPublicAPI =
       Get '[JSON] [ArtistProfileDTO]
  :<|> "search" :> QueryParam "q" Text :> QueryParam "genreId" UUID :> QueryParam "genre" Text :> Get '[JSON] [ArtistProfileDTO]
  :<|> Capture "artistRef" Text :> "public" :> Get '[JSON] ArtistProfileDTO
  :<|> Capture "artistId" Int64 :> Get '[JSON] ArtistProfileDTO
  :<|> Capture "artistId" Int64 :> "social-posts" :> Get '[JSON] [ArtistSocialPost]

type FanSecureAPI =
       "me" :> "profile" :>
         ( Get '[JSON] FanProfileDTO
      :<|> ReqBody '[JSON] FanProfileUpdate :> Put '[JSON] FanProfileDTO
      :<|> FanAvatarAPI
         )
  :<|> "me" :> "follows" :>
         ( Get '[JSON] [FanFollowDTO]
      :<|> FollowArtistAPI
      :<|> UnfollowArtistAPI
         )
  :<|> "me" :> "recommendations" :> QueryParam "limit" Int :> Get '[JSON] [ArtistRecommendationDTO]
  :<|> "me" :> "artist-profile" :>
         ( Get '[JSON] ArtistProfileDTO
       :<|> ReqBody '[JSON] ArtistProfileUpsert :> Put '[JSON] ArtistProfileDTO
         )
  :<|> "me" :> "notifications" :>
         ( QueryParam "unreadOnly" Bool :> Get '[JSON] [NotificationDTO]
      :<|> "count" :> Get '[JSON] NotificationCountDTO
      :<|> Capture "notifId" Int64 :> Get '[JSON] NotificationDTO
      :<|> Capture "notifId" Int64 :> "read" :> Post '[JSON] NoContent
      :<|> "read-all" :> Post '[JSON] NoContent
         )
  :<|> "me" :> "role-request"
         :> ReqBody '[JSON] SelfFanRoleRequest
         :> PostAccepted '[JSON] SecurityGrantRevisionDTO
  :<|> "discovery" :> QueryParam "limit" Int :> Get '[JSON] [FanClubFeedItemDTO]
  :<|> "me" :> "clubs" :> Get '[JSON] [FanClubDTO]
  :<|> "me" :> "clubs" :> Capture "artistId" Int64 :>
         ( Get '[JSON] FanClubDTO
      :<|> "feed" :> QueryParam "sort" Text :> QueryParam "period" Text :> Get '[JSON] [FanClubFeedItemDTO]
      :<|> "posts" :> Get '[JSON] [FanClubPostDTO]
      :<|> "posts" :> ReqBody '[JSON] FanClubCreatePostReq :> Post '[JSON] FanClubPostDTO
      :<|> "posts" :> Capture "postId" Int64 :> "pin" :> Post '[JSON] NoContent
      :<|> "posts" :> Capture "postId" Int64 :> "unpin" :> Post '[JSON] NoContent
      :<|> "posts" :> Capture "postId" Int64 :> "hide" :> Post '[JSON] NoContent
      :<|> "posts" :> Capture "postId" Int64 :> "unhide" :> Post '[JSON] NoContent
      :<|> "posts" :> Capture "postId" Int64 :> "react" :> ReqBody '[JSON] ContentReactionReq :> Post '[JSON] ReactionSummaryDTO
      :<|> "memories" :> Capture "memoryId" Int64 :> "react" :> ReqBody '[JSON] ContentReactionReq :> Post '[JSON] ReactionSummaryDTO
      :<|> "leaderboard" :> QueryParam "period" Text :> Get '[JSON] [LeaderboardEntryDTO]
      :<|> "spotlight" :> Get '[JSON] (Maybe FanClubFeedItemDTO)
      :<|> "events" :> Get '[JSON] [FanClubEventDTO]
      :<|> "events" :> ReqBody '[JSON] FanClubCreateEventReq :> Post '[JSON] FanClubEventDTO
      :<|> "elections" :> Get '[JSON] [FanClubElectionDTO]
      :<|> "elections" :> ReqBody '[JSON] FanClubCreateElectionReq :> Post '[JSON] FanClubElectionDTO
      :<|> "elections" :> Capture "electionId" Int64 :> "candidacy" :> ReqBody '[JSON] FanClubCreateCandidacyReq :> Post '[JSON] FanClubCandidacyDTO
      :<|> "elections" :> Capture "electionId" Int64 :> "vote" :> ReqBody '[JSON] FanClubVoteReq :> Post '[JSON] NoContent
      :<|> "memories" :> Get '[JSON] [FanClubMemoryDTO]
      :<|> "memories" :> ReqBody '[JSON] FanClubCreateMemoryReq :> Post '[JSON] FanClubMemoryDTO
      :<|> "memories" :> Capture "memoryId" Int64 :> "hide" :> Post '[JSON] NoContent
      :<|> "memories" :> Capture "memoryId" Int64 :> "unhide" :> Post '[JSON] NoContent
      :<|> "memories" :> Capture "memoryId" Int64 :> "delete" :> Post '[JSON] NoContent
      :<|> "memories" :> Capture "memoryId" Int64 :> "report" :> ReqBody '[JSON] FanClubMemoryReportReq :> Post '[JSON] FanClubMemoryReportDTO
      :<|> "member-profiles" :> Get '[JSON] [FanClubMemberProfileDTO]
      :<|> "member-profiles" :> "me" :> Get '[JSON] FanClubMemberProfileDTO
      :<|> "member-profiles" :> "me" :> ReqBody '[JSON] FanClubMemberProfileUpdate :> Put '[JSON] FanClubMemberProfileDTO
      :<|> "inbox" :> Get '[JSON] [FanClubInboxMessageDTO]
      :<|> "inbox" :> ReqBody '[JSON] FanClubInboxSendReq :> Post '[JSON] FanClubInboxMessageDTO
      :<|> "inbox" :> Capture "messageId" Int64 :> Get '[JSON] FanClubInboxMessageDTO
      :<|> "inbox" :> Capture "messageId" Int64 :> "reply" :> ReqBody '[JSON] FanClubInboxReplyReq :> Post '[JSON] FanClubInboxMessageDTO
      :<|> "inbox" :> Capture "messageId" Int64 :> "status" :> ReqBody '[JSON] FanClubInboxStatusReq :> Post '[JSON] FanClubInboxMessageDTO
         )

type ArtistSecureAPI =
       "me" :> "activate" :> Post '[JSON] ArtistProfileDTO
  :<|> "me" :> "profile" :>
         ( Get '[JSON] ArtistProfileDTO
      :<|> ReqBody '[JSON] ArtistProfileUpsert :> Post '[JSON] ArtistProfileDTO
      :<|> ReqBody '[JSON] ArtistProfileUpsert :> Put '[JSON] ArtistProfileDTO
         )
  :<|> VideoCampaignAPI
  :<|> "me" :> "photo" :> ReqBody '[JSON] ArtistProfilePhotoUpdate :> Post '[JSON] ArtistProfileDTO
  :<|> "me" :> "photos" :> ArtistPhotoSecureAPI

type SeedAPI = Header "X-Seed-Token" Text :> Post '[JSON] NoContent

type SessionAPI =
       Header "Authorization" Text :> Header "Cookie" Text :> "session" :> Get '[JSON] (Maybe SessionResponse)
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "reports" :> Capture "statement" Text
       :> Get '[JSON] (Headers '[Header "Cache-Control" Text] Value)
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "logout" :> Post '[JSON] (SessionCookieHeaders NoContent)
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "preferences" :> Get '[JSON] LocalePreferencesDTO
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "preferences" :> ReqBody '[JSON] LocalePreferencesUpdate :> Put '[JSON] LocalePreferencesDTO
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "currency-conversions" :> ReqBody '[JSON] CurrencyConversionAuditCreate :> Post '[JSON] NoContent
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "onboarding" :> Get '[JSON] OnboardingProgressDTO
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "onboarding" :> "intent" :> ReqBody '[JSON] OnboardingIntentUpdate :> Put '[JSON] OnboardingProgressDTO
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "onboarding" :> "complete" :> ReqBody '[JSON] OnboardingCompletionRequest :> Post '[JSON] OnboardingCompletionResult
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "onboarding" :> "reconcile" :> Post '[JSON] OnboardingCompletionResult
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "artist-invitation" :> ReqBody '[JSON] ArtistInvitationRedeemRequest :> Post '[JSON] SessionResponse
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "experiments" :> Capture "experimentId" Text :> "assignment" :> Get '[JSON] ExperimentAssignmentDTO
  :<|> Header "Authorization" Text :> Header "Cookie" Text :> "session" :> "experiments" :> Capture "experimentId" Text :> "exposure" :> Post '[JSON] ExperimentExposureResult

type AccessRequestsAPI =
       Get '[JSON] [FeatureAccessRequestDTO]
  :<|> ReqBody '[JSON] FeatureAccessRequestCreate :> Post '[JSON] FeatureAccessRequestDTO
  :<|> "review" :> QueryParam "status" Text :> Get '[JSON] [FeatureAccessRequestDTO]
  :<|> Capture "requestId" Int64 :> Get '[JSON] Value
  :<|> Capture "requestId" Int64 :> "decision"
         :> ReqBody '[JSON] FeatureAccessRequestDecision
         :> Patch '[JSON] FeatureAccessRequestDTO
  :<|> Capture "requestId" Int64 :> "cancel"
         :> ReqBody '[JSON] FeatureAccessRequestCancel
         :> Patch '[JSON] FeatureAccessRequestDTO

type CommunityReferralsAPI =
       "code" :> Post '[JSON] Text
  :<|> "claim" :> ReqBody '[JSON] CommunityReferralClaim :> PostNoContent
  :<|> "summary" :> Get '[JSON] CommunityReferralSummary

type ArtistInvitationsAPI =
       Get '[JSON] [ArtistInvitationLinkDTO]
  :<|> ReqBody '[JSON] ArtistInvitationLinkCreate :> Post '[JSON] ArtistInvitationLinkIssued
  :<|> Capture "invitationId" Int64 :> "revoke" :> Post '[JSON] ArtistInvitationLinkDTO

type NavigationPreferencesAPI =
       Get '[JSON] [NavigationPreferenceDTO]
  :<|> Capture "featureId" Text
         :> ReqBody '[JSON] NavigationPreferenceUpdate
         :> Put '[JSON] NavigationPreferenceDTO
  :<|> Capture "featureId" Text :> "visit" :> Post '[JSON] NavigationPreferenceDTO

-- Stripe must be able to deliver this endpoint without an application bearer
-- token. RawJSON preserves the exact bytes covered by Stripe's signature.
type StripeWebhookAPI =
       "social-events" :> "stripe" :> "webhook"
         :> Header "Stripe-Signature" Text
         :> ReqBody '[RawJSON] BL.ByteString
         :> Post '[JSON] NoContent

type ProtectedAPI =
       "parties"  :> PartyAPI
  :<|> "bookings" :> BookingAPI
  :<|> ServiceMarketplaceAPI
  :<|> ProposalsAPI
  :<|> ServiceCatalogAPI
  :<|> "packages" :> PackageAPI
  :<|> "invoices" :> InvoiceAPI
  :<|> "receipts" :> ReceiptAPI
  :<|> "admin"    :> AdminAPI
  :<|> "api"      :> UserRolesAPI
  :<|> "fans"     :> FanSecureAPI
  :<|> "artists"  :> ArtistSecureAPI
  :<|> InventoryAPI
  :<|> BandsAPI
  :<|> SessionsAPI
  :<|> PipelinesAPI
  :<|> RoomsAPI
  :<|> LiveSessionsAPI
  :<|> "marketplace" :> MarketplaceAdminAPI
  :<|> "payments" :> PaymentsAPI
  :<|> InstagramAPI
  :<|> FacebookAPI
  :<|> InstagramOAuthAPI
  :<|> WhatsAppMessagesAPI
  :<|> WhatsAppReplyAPI
  :<|> WhatsAppConsentAPI
  :<|> "social" :> SocialAPI
  :<|> ChatAPI
  :<|> NotificationDeliveryAPI
  :<|> ChatKitSessionAPI
  :<|> TidalAgentAPI
  :<|> "social-sync" :> SocialSyncAPI -- historical double-prefix routes
  :<|> SocialSyncAPI
  :<|> SocialDiscoveryAPI
  :<|> MetaBackfillAPI
  :<|> "social-events" :> SocialEventsAPI
  :<|> ContractsAPI
  :<|> InternshipsAPI
  :<|> "feedback" :> "internal" :> InternalFeedbackAPI
  :<|> AdsAdminAPI
  :<|> AcademyAccountAPI
  :<|> "admin" :> CoursesAdminAPI
  :<|> ProductionAPI
  :<|> "label" :> LabelAPI
  :<|> "calendar" :> CalendarAPI
  :<|> CmsAdminAPI
  :<|> DriveAPI
  :<|> RadioAPI
  :<|> "stubs"    :> FutureAPI
  :<|> "ddex" :> DDEXAPI
  :<|> "catalog" :> CatalogAPI
  :<|> ServiceStorefrontAdminAPI
  :<|> "access-requests" :> AccessRequestsAPI
  :<|> "community-referrals" :> CommunityReferralsAPI
  :<|> "artist-invitations" :> ArtistInvitationsAPI
  :<|> "navigation" :> "preferences" :> NavigationPreferencesAPI
  :<|> DirectoryProtectedAPI
  :<|> TaxonomyProtectedAPI
  :<|> MerchProtectedAPI
  :<|> OperationsAPI
  :<|> EventOperationsAPI
  :<|> EventCrmAPI
  :<|> CommerceOperationsAPI
  :<|> ReviewsProtectedAPI
  :<|> MusicReleaseProtectedAPI
  :<|> InteractionsAPI

type API =
       VersionAPI
  :<|> MusicContestAPI
  :<|> "health" :> HealthAPI
  :<|> "mcp" :> McpAPI
  :<|> EventWatchAPI
  :<|> SessionAPI
  :<|> "login"  :> LoginAPI
  :<|> "login"  :> "google" :> GoogleLoginAPI
  :<|> "login"  :> "apple" :> AppleLoginAPI
  :<|> "signup" :> SignupAPI
  :<|> "password" :> PasswordAPI
  :<|> "v1" :> AuthV1API
  :<|> "fans" :> FanPublicAPI
  :<|> "artists" :> ArtistPublicAPI
  :<|> CoursesPublicAPI
  :<|> PublicDomoQuotesAPI
  :<|> PublicEventTicketsAPI
  :<|> InstagramWebhookAPI
  :<|> FacebookWebhookAPI
  :<|> WhatsAppHooksAPI
  :<|> WhatsAppWebhookAPI
  :<|> MetaAPI
  :<|> AcademyAPI
  :<|> "seed"   :> AuthProtect "bearer-token" :> SeedAPI
  :<|> "input-list" :> InputListAPI
  :<|> AdsPublicAPI
  :<|> CmsPublicAPI
  :<|> WhatsAppConsentPublicAPI
  :<|> InventoryPublicAPI
  :<|> FeedbackAPI
  :<|> PublicCatalogAPI
  :<|> PublicInteractionsAPI
  :<|> DirectoryPublicAPI
  :<|> TaxonomyPublicAPI
  :<|> MerchPublicAPI
  :<|> PublicUpcomingEventsAPI
  :<|> ReviewsPublicAPI
  :<|> PaymentCapabilitiesAPI
  :<|> MusicReleasePublicAPI
  :<|> ProviderExecutionAPI
  -- Keep the authenticated marketplace branch ahead of the public one so
  -- /marketplace/orders is not consumed by the public /marketplace/:id capture.
  :<|> AuthProtect "bearer-token" :> ProtectedAPI
  :<|> "marketplace" :> MarketplaceAPI
  :<|> RoomsPublicAPI
  :<|> ServiceCatalogPublicAPI
  :<|> ServiceStorefrontPublicAPI
  :<|> "engineers" :> Get '[JSON] [PublicEngineerDTO]
  :<|> BookingPublicAPI
  :<|> AssetsAPI
  :<|> AssetsServeAPI
  :<|> StripeWebhookAPI
  -- EVT-TOURNAMENT-001: appended last so no earlier route changes position.
  :<|> PublicEventTournamentAPI
  :<|> AuthProtect "bearer-token" :> EventTournamentAdminAPI
  -- EVT-INCENTIVE-001: appended last, for the same reason.
  :<|> EventIncentiveAPI

data HealthStatus = HealthStatus { status :: String, db :: String }

instance ToJSON HealthStatus where
  toJSON (HealthStatus s d) = object ["status" .= s, "db" .= d]

data CreateBookingReq = CreateBookingReq
  { cbTitle       :: Text
  , cbStartsAt    :: UTCTime
  , cbEndsAt      :: UTCTime
  , cbStatus      :: Text
  , cbNotes       :: Maybe Text
  , cbPartyId     :: Maybe Int64
  , cbEngineerPartyId :: Maybe Int64
  , cbEngineerName :: Maybe Text
  , cbServiceOfferingId :: UUID
  , cbResourceIds :: Maybe [Text]
  } deriving (Show, Generic)
instance FromJSON CreateBookingReq where
  parseJSON = genericParseJSON defaultOptions { rejectUnknownFields = True }

data UpdateBookingReq = UpdateBookingReq
  { ubTitle       :: Maybe Text
  , ubServiceOfferingId :: Maybe UUID
  , ubStatus      :: Maybe Text
  , ubNotes       :: Maybe Text
  , ubStartsAt    :: Maybe UTCTime
  , ubEndsAt      :: Maybe UTCTime
  , ubEngineerPartyId :: Maybe Int64
  , ubEngineerName :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON UpdateBookingReq where
  parseJSON raw@(Object o) = do
    req <- genericParseJSON defaultOptions { rejectUnknownFields = True } raw
    if any (hasNonNullUpdateField o) updateBookingRequestFields
      then pure req
      else fail "UpdateBookingReq must include at least one non-null field"
  parseJSON raw = genericParseJSON defaultOptions { rejectUnknownFields = True } raw

updateBookingRequestFields :: [Text]
updateBookingRequestFields =
  [ "ubTitle"
  , "ubServiceOfferingId"
  , "ubStatus"
  , "ubNotes"
  , "ubStartsAt"
  , "ubEndsAt"
  , "ubEngineerPartyId"
  , "ubEngineerName"
  ]

hasNonNullUpdateField :: Object -> Text -> Bool
hasNonNullUpdateField rawObject fieldName =
  case AesonKeyMap.lookup (AesonKey.fromText fieldName) rawObject of
    Just Null -> False
    Just _ -> True
    Nothing -> False

data PublicBookingReq = PublicBookingReq
  { pbFullName         :: Text
  , pbEmail            :: Text
  , pbPhone            :: Maybe Text
  , pbServiceOfferingId :: UUID
  , pbStartsAt         :: UTCTime
  , pbDurationMinutes  :: Maybe Int
  , pbNotes            :: Maybe Text
  , pbEngineerPartyId  :: Maybe Int64
  , pbEngineerName     :: Maybe Text
  , pbResourceIds      :: Maybe [Text]
  } deriving (Show, Generic)
instance FromJSON PublicBookingReq where
  parseJSON value = do
    withObject "PublicBookingReq" rejectAmbiguousDurationFallback value
    genericParseJSON defaultOptions { rejectUnknownFields = True } value
    where
      rejectAmbiguousDurationFallback obj =
        case AesonKeyMap.lookup (AesonKey.fromText "pbDurationMinutes") obj of
          Just Null ->
            fail $
              "pbDurationMinutes must be omitted instead of null "
                <> "to use the default 60-minute duration"
          _ -> pure ()

data PublicBookingQuoteDTO = PublicBookingQuoteDTO
  { pbqPolicyVersion   :: Text
  , pbqCurrency        :: Text
  , pbqDurationMinutes :: Int
  , pbqSubtotalMinor   :: Int64
  , pbqTaxMinor        :: Int64
  , pbqTotalMinor      :: Int64
  , pbqDepositMinor    :: Int64
  , pbqBalanceMinor    :: Int64
  , pbqDepositBps      :: Int
  , pbqTermsVersion    :: Text
  } deriving (Show, Generic)
instance ToJSON PublicBookingQuoteDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data PublicBookingAvailabilityDTO = PublicBookingAvailabilityDTO
  { pbaAvailable         :: Bool
  , pbaReason            :: Maybe Text
  , pbaServiceOfferingId :: UUID
  , pbaStartsAt          :: UTCTime
  , pbaEndsAt            :: UTCTime
  , pbaResourceIds       :: [Text]
  , pbaResourceNames     :: [Text]
  , pbaQuote             :: Maybe PublicBookingQuoteDTO
  } deriving (Show, Generic)
instance ToJSON PublicBookingAvailabilityDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data PublicBookingCheckoutReq = PublicBookingCheckoutReq
  { pbcFullName          :: Text
  , pbcEmail             :: Text
  , pbcPhone             :: Maybe Text
  , pbcServiceOfferingId :: UUID
  , pbcStartsAt          :: UTCTime
  , pbcDurationMinutes   :: Int
  , pbcNotes             :: Maybe Text
  , pbcEngineerPartyId   :: Maybe Int64
  , pbcEngineerName      :: Maybe Text
  , pbcResourceIds       :: Maybe [Text]
  , pbcTermsAccepted     :: Bool
  } deriving (Show, Generic)
instance ToJSON PublicBookingCheckoutReq
instance FromJSON PublicBookingCheckoutReq where
  parseJSON = genericParseJSON defaultOptions { rejectUnknownFields = True }

data PublicBookingCheckoutDTO = PublicBookingCheckoutDTO
  { pbcBooking           :: BookingDTO
  , pbcCheckoutId        :: Text
  , pbcLookupToken       :: Maybe Text
  , pbcPaymentStatus     :: Text
  , pbcFulfillmentStatus :: Text
  , pbcHoldExpiresAt     :: UTCTime
  , pbcQuote             :: PublicBookingQuoteDTO
  , pbcPaymentMethods    :: [Text]
  , pbcManualPayment     :: Maybe PublicBookingManualPaymentDTO
  } deriving (Show, Generic)
instance ToJSON PublicBookingCheckoutDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data PublicBookingPaypalCaptureReq = PublicBookingPaypalCaptureReq
  { pbpcPaypalOrderId :: Text
  } deriving (Show, Generic)
instance ToJSON PublicBookingPaypalCaptureReq where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }
instance FromJSON PublicBookingPaypalCaptureReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = camelDrop 4
    , rejectUnknownFields = True
    }

data PublicBookingManualPaymentReq = PublicBookingManualPaymentReq
  { pbmprPaymentMethod :: Text
  } deriving (Show, Generic)
instance ToJSON PublicBookingManualPaymentReq where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 5 }
instance FromJSON PublicBookingManualPaymentReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = camelDrop 5
    , rejectUnknownFields = True
    }

data PublicBookingManualEvidenceReq = PublicBookingManualEvidenceReq
  { pbmeCustomerReference :: Text
  } deriving (Show, Generic)
instance ToJSON PublicBookingManualEvidenceReq where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }
instance FromJSON PublicBookingManualEvidenceReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = camelDrop 4
    , rejectUnknownFields = True
    }

data PublicBookingManualPaymentDTO = PublicBookingManualPaymentDTO
  { pbmpPaymentMethod :: Text
  , pbmpStatus        :: Text
  , pbmpSubmittedAt   :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON PublicBookingManualPaymentDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }

data ServiceBookingManualReviewReq = ServiceBookingManualReviewReq
  { sbmrAction      :: Text
  , sbmrReviewNotes :: Text
  } deriving (Show, Generic)
instance ToJSON ServiceBookingManualReviewReq where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }
instance FromJSON ServiceBookingManualReviewReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = camelDrop 4
    , rejectUnknownFields = True
    }

data ServiceBookingManualEvidenceDTO = ServiceBookingManualEvidenceDTO
  { sbmeEvidenceId           :: Text
  , sbmePaymentMethod        :: Text
  , sbmeStatus               :: Text
  , sbmeCustomerReference    :: Maybe Text
  , sbmeSubmittedAmountMinor :: Maybe Int64
  , sbmeCurrency             :: Maybe Text
  , sbmeSubmittedBy          :: Maybe Int64
  , sbmeSubmittedAt          :: Maybe UTCTime
  , sbmeReviewedBy           :: Maybe Int64
  , sbmeReviewedAt           :: Maybe UTCTime
  , sbmeReviewNotes          :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON ServiceBookingManualEvidenceDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }

data ServiceBookingCommerceDTO = ServiceBookingCommerceDTO
  { sbmcBookingId         :: Int64
  , sbmcCheckoutId        :: Text
  , sbmcPaymentStatus     :: Text
  , sbmcFulfillmentStatus :: Text
  , sbmcDepositMinor      :: Int64
  , sbmcCurrency          :: Text
  , sbmcHoldExpiresAt     :: UTCTime
  , sbmcManualEvidence    :: Maybe ServiceBookingManualEvidenceDTO
  } deriving (Show, Generic)
instance ToJSON ServiceBookingCommerceDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 4 }

data PublicEngineerDTO = PublicEngineerDTO
  { peId   :: Int64
  , peName :: Text
  } deriving (Show, Generic)
instance ToJSON PublicEngineerDTO


data ServiceAdDTO = ServiceAdDTO
  { sadId            :: Int64
  , sadProviderPartyId :: Int64
  , sadProviderName  :: Maybe Text
  , sadServiceCatalogId :: Maybe Int64
  , sadRoleTag       :: Text
  , sadHeadline      :: Text
  , sadDescription   :: Maybe Text
  , sadFeeCents      :: Int
  , sadCurrency      :: Text
  , sadSlotMinutes   :: Int
  , sadActive        :: Bool
  , sadCreatedAt     :: UTCTime
  } deriving (Show, Generic)
instance ToJSON ServiceAdDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data ServiceAdCreateReq = ServiceAdCreateReq
  { sacServiceCatalogId :: Maybe Int64
  , sacRoleTag          :: Text
  , sacHeadline         :: Text
  , sacDescription      :: Maybe Text
  , sacFeeCents         :: Int
  , sacCurrency         :: Maybe Text
  , sacSlotMinutes      :: Maybe Int
  } deriving (Show, Generic)
instance FromJSON ServiceAdCreateReq where
  parseJSON value = do
    withObject "ServiceAdCreateReq" rejectAmbiguousDefaultFallbacks value
    genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      }
      value
    where
      rejectAmbiguousDefaultFallbacks obj = do
        rejectNullDefault
          "currency"
          "currency must be omitted instead of null to use the configured default"
          obj
        rejectNullDefault
          "slotMinutes"
          "slotMinutes must be omitted instead of null to use 60"
          obj

      rejectNullDefault fieldName message obj =
        case AesonKeyMap.lookup (AesonKey.fromText fieldName) obj of
          Just Null -> fail message
          _ -> pure ()

data ServiceAdSlotDTO = ServiceAdSlotDTO
  { sasId       :: Int64
  , sasAdId     :: Int64
  , sasStartsAt :: UTCTime
  , sasEndsAt   :: UTCTime
  , sasStatus   :: Text
  } deriving (Show, Generic)
instance ToJSON ServiceAdSlotDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data ServiceAdSlotCreateReq = ServiceAdSlotCreateReq
  { sascStartsAt :: UTCTime
  , sascEndsAt   :: UTCTime
  } deriving (Show, Generic)
instance FromJSON ServiceAdSlotCreateReq where
  parseJSON = genericParseJSON defaultOptions
    { fieldLabelModifier = camelDrop 4
    , rejectUnknownFields = True
    }

data ServiceMarketplaceBookingReq = ServiceMarketplaceBookingReq
  { smbAdId         :: Int64
  , smbSlotId       :: Int64
  , smbTitle        :: Maybe Text
  , smbNotes        :: Maybe Text
  , smbPaymentMethod :: Maybe Text
  } deriving (Show, Generic)
instance FromJSON ServiceMarketplaceBookingReq where
  parseJSON value = do
    withObject "ServiceMarketplaceBookingReq" rejectAmbiguousNullFallbacks value
    req <- genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      } value
    titleValue <- traverse normalizeTitle (smbTitle req)
    paymentMethodValue <- traverse normalizePaymentMethod (smbPaymentMethod req)
    pure req
      { smbTitle = titleValue
      , smbPaymentMethod = paymentMethodValue
      }
    where
      normalizeTitle rawTitle =
        let trimmedTitle = T.strip rawTitle
        in if T.null trimmedTitle
             then fail "title cannot be blank; omit title to use the service ad headline"
             else pure trimmedTitle

      normalizePaymentMethod rawPaymentMethod =
        let trimmedPaymentMethod = T.strip rawPaymentMethod
        in if T.null trimmedPaymentMethod
             then fail "paymentMethod cannot be blank; omit paymentMethod to use other"
             else pure trimmedPaymentMethod

      rejectAmbiguousNullFallbacks obj = do
        rejectNullFallback "title" "title must be omitted instead of null to use the service ad headline" obj
        rejectNullFallback "paymentMethod" "paymentMethod must be omitted instead of null to use other" obj

      rejectNullFallback fieldName message obj =
        case AesonKeyMap.lookup (AesonKey.fromText fieldName) obj of
          Just Null -> fail message
          _ -> pure ()

data ServiceMarketplaceBookingDTO = ServiceMarketplaceBookingDTO
  { smbBookingId         :: Int64
  , smbServiceOrderId    :: Int64
  , smbEscrowId          :: Int64
  , smbEscrowStatus      :: Text
  , smbEscrowAmountCents :: Int
  , smbEscrowCurrency    :: Text
  } deriving (Show, Generic)
instance ToJSON ServiceMarketplaceBookingDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data AdsInquiry = AdsInquiry
  { aiName    :: Maybe Text
  , aiEmail   :: Maybe Text
  , aiPhone   :: Maybe Text
  , aiCourse  :: Maybe Text
  , aiMessage :: Maybe Text
  , aiChannel :: Maybe Text
  } deriving (Show, Generic)
instance ToJSON AdsInquiry where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 2 }
instance FromJSON AdsInquiry where
  parseJSON raw = do
    withObject "AdsInquiry" rejectNullInquiryFallbacks raw
    genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 2
      , rejectUnknownFields = True
      }
      raw
    where
      rejectNullInquiryFallbacks obj =
        rejectNullOptionalRequestFields
          [ ("name", "name must be omitted instead of null")
          , ("email", "email must be omitted instead of null")
          , ("phone", "phone must be omitted instead of null")
          , ("course", "course must be omitted instead of null")
          , ("message", "message must be omitted instead of null")
          , ("channel", "channel must be omitted instead of null")
          ]
          obj

data AdsInquiryDTO = AdsInquiryDTO
  { aidInquiryId :: Int
  , aidCreatedAt :: UTCTime
  , aidName      :: Maybe Text
  , aidEmail     :: Maybe Text
  , aidPhone     :: Maybe Text
  , aidCourse    :: Maybe Text
  , aidMessage   :: Maybe Text
  , aidChannel   :: Maybe Text
  , aidStatus    :: Text
  } deriving (Show, Generic)
instance ToJSON AdsInquiryDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data AdsInquiryOut = AdsInquiryOut
  { aioOk         :: Bool
  , aioInquiryId  :: Int
  , aioPartyId    :: Int
  , aioRepliedVia :: [Text]
  } deriving (Show, Generic)
instance ToJSON AdsInquiryOut where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }
instance FromJSON AdsInquiryOut where
  parseJSON = genericParseJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data CmsContentIn = CmsContentIn
  { cciContentId :: Text
  , cciLocale  :: Text
  , cciTitle   :: Maybe Text
  , cciStatus  :: Maybe Text
  , cciPayload :: Maybe Value
  } deriving (Show, Generic)
instance FromJSON CmsContentIn where
  parseJSON raw = do
    withObject "CmsContentIn" rejectAmbiguousNulls raw
    genericParseJSON defaultOptions
      { fieldLabelModifier = camelDrop 3
      , rejectUnknownFields = True
      } raw
    where
      rejectAmbiguousNulls obj = do
        rejectNullField "payload" "payload must be omitted instead of null" obj
        rejectNullField "status" "status must be omitted instead of null" obj

      rejectNullField fieldName message obj =
        case AesonKeyMap.lookup (AesonKey.fromText fieldName) obj of
          Just Null -> fail message
          _ -> pure ()

data CmsContentDTO = CmsContentDTO
  { ccdId        :: Int
  , ccdContentId :: Maybe Text
  , ccdSlug      :: Text
  , ccdLocale    :: Text
  , ccdVersion   :: Int
  , ccdStatus    :: Text
  , ccdTitle     :: Maybe Text
  , ccdPayload   :: Maybe Value
  , ccdCreatedAt :: UTCTime
  , ccdPublishedAt :: Maybe UTCTime
  } deriving (Show, Generic)
instance ToJSON CmsContentDTO where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 3 }

data ChatKitSessionRequest = ChatKitSessionRequest
  { cksWorkflowId :: Maybe Text
  } deriving (Show, Generic)

normalizeChatKitWorkflowId :: Text -> Text -> Either Text Text
normalizeChatKitWorkflowId fieldName rawWorkflowId
  | T.null trimmedWorkflowId =
      Left (fieldName <> " cannot be blank")
  | T.length trimmedWorkflowId > 256 =
      Left (fieldName <> " must be 256 characters or fewer")
  | T.any isSpace trimmedWorkflowId =
      Left (fieldName <> " must not contain whitespace")
  | T.any isControl trimmedWorkflowId =
      Left (fieldName <> " must not contain control characters")
  | T.any (not . isChatKitWorkflowIdChar) trimmedWorkflowId =
      Left
        ( fieldName
            <> " must use only ASCII letters, digits, '.', '_' or '-'"
        )
  | otherwise =
      Right trimmedWorkflowId
  where
    trimmedWorkflowId = T.strip rawWorkflowId
    isChatKitWorkflowIdChar ch =
      (ch >= 'a' && ch <= 'z')
        || (ch >= 'A' && ch <= 'Z')
        || (ch >= '0' && ch <= '9')
        || ch `elem` ("._-" :: String)

instance FromJSON ChatKitSessionRequest where
  parseJSON = withObject "ChatKitSessionRequest" $ \o -> do
    rejectUnexpectedObjectFields "ChatKitSessionRequest" ["workflowId", "workflow"] o
    rejectNullObjectField "workflowId" o
    rejectNullObjectField "workflow" o
    workflowId <- traverse (normalizeWorkflowId "workflowId") =<< o .:? "workflowId"
    workflow <- o .:? "workflow"
    nestedId <- case workflow of
      Just (Object w) -> do
        rejectUnexpectedObjectFields "ChatKitSessionRequest.workflow" ["id"] w
        mWorkflowId <- w .:? "id"
        case mWorkflowId of
          Nothing -> fail "workflow.id is required when workflow is provided"
          Just rawWorkflowId ->
            Just <$> normalizeWorkflowId "workflow.id" rawWorkflowId
      Just _ -> fail "workflow must be an object"
      _ -> pure Nothing
    case (workflowId, nestedId) of
      (Just topLevelWorkflowId, Just nestedWorkflowId)
        | topLevelWorkflowId /= nestedWorkflowId ->
            fail "workflowId and workflow.id must match when both are provided"
      _ -> pure ()
    pure ChatKitSessionRequest
      { cksWorkflowId = workflowId <|> nestedId
      }
    where
      normalizeWorkflowId fieldName rawWorkflowId =
        either (fail . T.unpack) pure $
          normalizeChatKitWorkflowId fieldName rawWorkflowId

rejectNullObjectField :: Text -> Object -> Parser ()
rejectNullObjectField fieldName rawObject =
  case AesonKeyMap.lookup (AesonKey.fromText fieldName) rawObject of
    Just Null ->
      fail (T.unpack fieldName <> " must be omitted instead of null")
    _ -> pure ()

rejectUnexpectedObjectFields :: String -> [Text] -> Object -> Parser ()
rejectUnexpectedObjectFields objectName allowedFields rawObject =
  case unexpectedFields of
    [] -> pure ()
    _ ->
      fail
        ( objectName
            <> " contains unexpected field(s): "
            <> T.unpack (T.intercalate ", " unexpectedFields)
        )
  where
    allowedSet = sort allowedFields
    presentFields = sort (map AesonKey.toText (AesonKeyMap.keys rawObject))
    unexpectedFields = filter (`notElem` allowedSet) presentFields

data ChatKitSessionResponse = ChatKitSessionResponse
  { ckrClientSecret :: Text
  , ckrExpiresAfter :: Maybe Value
  } deriving (Show, Generic)

instance ToJSON ChatKitSessionResponse where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelTo2 '_' . camelDrop 3 }

data TidalAgentRequest = TidalAgentRequest
  { taPrompt :: Text
  , taModel  :: Maybe Text
  } deriving (Show, Generic)

instance FromJSON TidalAgentRequest where
  parseJSON = withObject "TidalAgentRequest" $ \o -> do
    rejectUnexpectedObjectFields "TidalAgentRequest" ["prompt", "model"] o
    rejectNullObjectField "model" o
    prompt <- normalizeRequiredPrompt =<< o .:? "prompt"
    model <- traverse (normalizeOptionalTextField "model") =<< o .:? "model"
    pure TidalAgentRequest
      { taPrompt = prompt
      , taModel = model
      }
    where
      normalizeRequiredPrompt mRawValue =
        case mRawValue of
          Nothing -> fail "prompt is required"
          Just rawValue ->
            let trimmedValue = T.strip rawValue
            in if T.null trimmedValue
                 then fail "prompt cannot be blank"
                 else validatePromptField trimmedValue

      validatePromptField promptValue
        | T.length promptValue > maxTidalAgentPromptChars =
            fail ("prompt must be " <> show maxTidalAgentPromptChars <> " characters or fewer")
        | T.any isUnsupportedTidalAgentPromptChar promptValue =
            fail "prompt must not contain unsupported control or formatting characters"
        | otherwise =
            pure promptValue

      normalizeOptionalTextField fieldName rawValue =
        let trimmedValue = T.strip rawValue
        in if T.null trimmedValue
             then fail (T.unpack fieldName <> " cannot be blank")
             else validateModelField fieldName trimmedValue

      validateModelField fieldName modelValue
        | T.length modelValue > 256 =
            fail (T.unpack fieldName <> " must be 256 characters or fewer")
        | T.any isSpace modelValue =
            fail (T.unpack fieldName <> " must not contain whitespace")
        | T.any isControl modelValue =
            fail (T.unpack fieldName <> " must not contain control characters")
        | T.any (not . isModelIdChar) modelValue =
            fail
              ( T.unpack fieldName
                  <> " must use only ASCII letters, digits, '.', '_', '-' or ':'"
              )
        | otherwise =
            pure modelValue

      isModelIdChar ch =
        (ch >= 'a' && ch <= 'z')
          || (ch >= 'A' && ch <= 'Z')
          || (ch >= '0' && ch <= '9')
          || ch `elem` ("._-:" :: String)

maxTidalAgentPromptChars :: Int
maxTidalAgentPromptChars = 2000

isUnsupportedTidalAgentPromptChar :: Char -> Bool
isUnsupportedTidalAgentPromptChar ch =
  (isControl ch && ch `notElem` ("\n\r\t" :: String))
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

data TidalAgentResponse = TidalAgentResponse
  { taContent :: Text
  } deriving (Show, Generic)

instance ToJSON TidalAgentResponse where
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = camelDrop 2 }

camelDrop :: Int -> String -> String
camelDrop n xs = case drop n xs of
  (c:cs) -> toLower c : cs
  []     -> []
