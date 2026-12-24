{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module TDF.API.SocialEventsAPI (
    SocialEventsAPI,
    PublicUpcomingEventsAPI,
    EventsRoutes,
    EventCitiesRoutes,
    EventDiscoverySourcesRoutes,
    EventResearchRoutes,
    VenuesRoutes,
    ArtistsRoutes,
    RsvpRoutes,
    InvitationsRoutes,
    MomentsRoutes,
    MemoryInvitationRoutes,
    LiveBroadcastsRoutes,
    TicketsRoutes,
    BudgetRoutes,
    FinanceRoutes,
    LogisticsRoutes,
    EventAdminRoutes,
    EventTicketSaleRoutes,
    EventOrganizerClaimRoutes,
    EventSeriesRoutes,
    IdParam,
    EventImageUploadForm (..),
    EventMemoryMediaUploadForm (..),
    validateEventMemoryMediaUploadForm,
    EventImageUploadDTO (..),
    validateEventImageUploadForm,
) where

import Data.Int (Int64)
import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Char (
    GeneralCategory (Format, LineSeparator, ParagraphSeparator, Space),
    generalCategory,
    isAlphaNum,
    isAscii,
    isControl,
 )
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Servant
import Servant.Multipart (
    FileData,
    FromMultipart (..),
    Input (..),
    MultipartData (..),
    MultipartForm,
    Tmp,
    fdFileCType,
    fdFileName,
    fdInputName,
 )
import System.FilePath (takeExtension)

import TDF.DTO.TicketPaymentReceipt (TicketPaymentReceipt)

import TDF.API.EventResearchAPI (EventResearchRoutes)
import TDF.Contracts.EventWorkspaceAPI (EventWorkspaceAPI)

import TDF.DTO.SocialEventsDTO (
    EventAdminAccessDTO,
    EventAdminInvitationCreateDTO,
    EventAdminInvitationIssuedDTO,
    EventAdminInvitationPreviewDTO,
    EventAdminInvitationTokenDTO,
    EventAdminRosterDTO,
    EventCourtesyTicketDTO,
    EventTicketSaleDTO,
    EventTicketSaleRequestDTO,
    EventOrganizerClaimCreateDTO,
    EventOrganizerClaimDTO,
    EventOrganizerClaimDecisionDTO,
    EventOrganizerClaimReviewDTO,
    EventOrganizerClaimStateDTO,
    EventRepeatDTO,
    EventSeriesDTO,
    ArtistDTO,
    ArtistFollowRequest,
    ArtistFollowerDTO,
    EventBudgetLineDTO,
    EventCityDTO,
    EventCitySubscriptionUpdateDTO,
    DiscoverySourceDTO,
    DiscoverySourceWriteDTO,
    EventDTO,
    RecentMomentDTO,
    PublicUpcomingEventDTO,
    EventFinanceEntryDTO,
    EventFinanceSummaryDTO,
    EventLogisticsActivityDTO,
    EventLogisticsMemberDTO,
    EventLogisticsPlaceDTO,
    EventLogisticsPlanDTO,
    EventLogisticsSettingsDTO,
    EventRouteVerificationDTO,
    EventLiveBroadcastCreateDTO,
    EventLiveBroadcastDTO,
    EventLiveBroadcastEndDTO,
    EventLiveBroadcastHeartbeatDTO,
    EventMomentCommentCreateDTO,
    EventMomentCommentDTO,
    EventMomentCreateDTO,
    EventMomentEditDTO,
    EventMomentDTO,
    EventMomentReactionRequestDTO,
    EventUpdateDTO,
    InvitationDTO,
    InvitationUpdateDTO,
    PromoCodeDTO,
    RefundDTO,
    RefundQueueItemDTO,
    RefundRequestDTO,
    RejectionReasonDTO,
    TicketManualPaymentDTO,
    TicketManualPaymentReviewDTO,
    TicketTaxDocumentDTO,
    BankRefundCompletionDTO,
    RsvpCreateDTO,
    RsvpDTO,
    RsvpSummaryDTO,
    RsvpFeedPageDTO,
    RsvpAdminPageDTO,
    StripePaymentIntentDTO,
    TicketCheckInRequestDTO,
    TicketDTO,
    TicketOrderDTO,
    TicketOrderStatusUpdateDTO,
    TicketPurchaseRequestDTO,
    TicketPurchaseWithPromoDTO,
    TicketTierDTO,
    TicketTransferCreateDTO,
    TicketTransferDTO,
    TicketWithQRDTO,
    VenueDTO,
    VenueUpdateDTO,
    WaitlistEntryDTO,
    WaitlistJoinDTO,
 )

type PublicUpcomingEventsAPI =
    "social-events" :> "upcoming"
        :> QueryParam "city" Text
        :> QueryParam "artistPartyId" Text
        :> QueryParam "startAfter" UTCTime
        :> QueryParam "limit" Int
        :> Get '[JSON] [PublicUpcomingEventDTO]

    :<|> "social-events" :> "recent-moments" :> Get '[JSON] RecentMomentResponse

type RecentMomentResponse = Headers '[Header "Cache-Control" Text] [RecentMomentDTO]

type IdParam = Capture "id" Text

data EventImageUploadForm = EventImageUploadForm
    { eiuFile :: FileData Tmp
    , eiuName :: Maybe Text
    }

validateEventImageUploadForm :: EventImageUploadForm -> Either Text EventImageUploadForm
validateEventImageUploadForm (EventImageUploadForm file rawName) = do
    mName <- traverse normalizeEventImageUploadName rawName
    rejectUnnamedUpload mName file
    validateUploadName "Uploaded browser file name" (fdFileName file)
    validateImageUploadMetadata mName file
    pure
        EventImageUploadForm
            { eiuFile = file
            , eiuName = mName
            }

newtype EventMemoryMediaUploadForm = EventMemoryMediaUploadForm EventImageUploadForm

validateEventMemoryMediaUploadForm :: EventImageUploadForm -> Either Text EventImageUploadForm
validateEventMemoryMediaUploadForm form@(EventImageUploadForm file rawName) = do
    mName <- traverse normalizeEventImageUploadName rawName
    rejectUnnamedUpload mName file
    validateUploadName "Uploaded media file name" (fdFileName file)
    let mime = normalizeUploadMimeType (fdFileCType file)
        extensions = filter (not . T.null) (imageExtension (fdFileName file) : maybe [] (pure . imageExtension) mName)
        allowed = case mime of
            "video/mp4" -> Just [".mp4"]
            "video/quicktime" -> Just [".mov"]
            "video/webm" -> Just [".webm"]
            "audio/mpeg" -> Just [".mp3"]
            "audio/mp4" -> Just [".m4a"]
            "audio/wav" -> Just [".wav"]
            "audio/x-wav" -> Just [".wav"]
            "audio/ogg" -> Just [".ogg"]
            "audio/flac" -> Just [".flac"]
            _ -> allowedImageExtensions mime
    if T.any isUnsafeUploadNameChar (fdFileCType file) || hasUploadContentTypeNameParameter (fdFileCType file)
        then Left "Media MIME type contains unsafe metadata"
        else case allowed of
            Just supported | not (null extensions) && all (`elem` supported) extensions -> pure form
            _ -> Left "Media extension must match a supported image, video or audio MIME type"

instance FromMultipart Tmp EventMemoryMediaUploadForm where
    fromMultipart = fmap EventMemoryMediaUploadForm . parseEventUploadForm False

instance FromMultipart Tmp EventImageUploadForm where
    fromMultipart = parseEventUploadForm True

parseEventUploadForm :: Bool -> MultipartData Tmp -> Either String EventImageUploadForm
parseEventUploadForm imageOnly multipart = do
        rejectUnexpectedParts multipart
        file <- lookupSingleFile "file" multipart
        mName <- lookupOptionalInput "name" multipart
        let uploadForm = EventImageUploadForm{eiuFile = file, eiuName = mName}
        case (if imageOnly then validateEventImageUploadForm else validateEventMemoryMediaUploadForm) uploadForm of
            Left err -> Left (T.unpack err)
            Right validatedForm -> Right validatedForm
      where
        rejectUnexpectedParts mp =
            case (unexpectedInputs, unexpectedFiles) of
                (fieldName : _, _) -> Left ("Unexpected field: " <> T.unpack fieldName)
                (_, fileField : _) -> Left ("Unexpected file field: " <> T.unpack fileField)
                _ -> Right ()
          where
            unexpectedInputs =
                [ name
                | Input name _ <- inputs mp
                , name /= "name"
                ]
            unexpectedFiles =
                [ fdInputName file
                | file <- files mp
                , fdInputName file /= "file"
                ]

        lookupOptionalInput name mp =
            case filter (\(Input inputName _) -> inputName == name) (inputs mp) of
                [] -> Right Nothing
                [Input _ raw] -> Right (Just raw)
                _ -> Left ("Duplicate field: " <> T.unpack name)

        lookupSingleFile name mp =
            case [file | file <- files mp, fdInputName file == name] of
                [] -> Left ("Missing file field: " <> T.unpack name)
                [file] -> Right file
                _ -> Left ("Duplicate file field: " <> T.unpack name)

normalizeEventImageUploadName :: Text -> Either Text Text
normalizeEventImageUploadName rawName =
    let trimmed = T.strip rawName
     in if T.null trimmed
            then Left "name must not be blank; omit it to use the browser file name"
            else validateUploadName "Uploaded image name" trimmed *> Right trimmed

rejectUnnamedUpload :: Maybe Text -> FileData Tmp -> Either Text ()
rejectUnnamedUpload mName file =
    case (mName, T.strip (fdFileName file)) of
        (Nothing, fileName)
            | T.null fileName ->
                Left "Either image name or uploaded browser file name must be provided"
        _ -> Right ()

validateUploadName :: Text -> Text -> Either Text ()
validateUploadName label rawName
    | T.null (T.strip rawName) = Right ()
    | T.any isUnsafeUploadNameChar rawName =
        Left
            ( label
                <> " must not contain control characters or Unicode formatting marks"
                <> ", or non-ASCII spaces"
            )
    | T.any isPathSeparator rawName =
        Left (label <> " must not contain path separators")
    | T.any isUrlDelimiterUploadNameChar rawName =
        Left
            ( label
                <> " must not contain URL delimiters or percent-encoded path markers"
            )
    | hasDangerousInnerUploadExtension rawName =
        Left (label <> " must not hide executable or document extensions")
    | not (hasNonEmptyUploadBaseName rawName) =
        Left (label <> " must include a non-empty base name")
    | hasEmptyUploadNameSegment rawName =
        Left (label <> " must not contain leading, trailing, or repeated dots")
    | T.length (T.strip rawName) > maxUploadNameLength =
        Left (label <> " must be 180 characters or fewer")
    | otherwise = Right ()

maxUploadNameLength :: Int
maxUploadNameLength = 180

isPathSeparator :: Char -> Bool
isPathSeparator ch = ch == '/' || ch == '\\'

isUrlDelimiterUploadNameChar :: Char -> Bool
isUrlDelimiterUploadNameChar ch =
    ch == '?' || ch == '#' || ch == '%'

hasEmptyUploadNameSegment :: Text -> Bool
hasEmptyUploadNameSegment rawName =
    let name = T.strip rawName
        segments = T.splitOn "." name
     in not (T.null name) && any T.null segments

hasDangerousInnerUploadExtension :: Text -> Bool
hasDangerousInnerUploadExtension rawName =
    any (`elem` dangerousInnerUploadExtensionSegments) innerExtensions
  where
    parts = T.splitOn "." (T.toLower (T.strip rawName))
    extensions = drop 1 parts
    innerExtensions =
        case reverse extensions of
            [] -> []
            (_finalExtension : rest) -> reverse rest

dangerousInnerUploadExtensionSegments :: [Text]
dangerousInnerUploadExtensionSegments =
    [ "bat"
    , "cmd"
    , "com"
    , "doc"
    , "docx"
    , "exe"
    , "htm"
    , "html"
    , "jar"
    , "js"
    , "mjs"
    , "pdf"
    , "php"
    , "ppt"
    , "pptx"
    , "ps1"
    , "rtf"
    , "scr"
    , "sh"
    , "svg"
    , "svgz"
    , "xls"
    , "xlsx"
    , "xhtml"
    ]

isUnsafeUploadNameChar :: Char -> Bool
isUnsafeUploadNameChar ch =
    isControl ch
        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]
        || (generalCategory ch == Space && ch /= ' ')

hasNonEmptyUploadBaseName :: Text -> Bool
hasNonEmptyUploadBaseName rawName =
    let trimmed = T.strip rawName
        ext = T.pack (takeExtension (T.unpack trimmed))
        baseName =
            if T.null ext
                then trimmed
                else T.dropEnd (T.length ext) trimmed
     in T.any isStableUploadBaseNameAtom baseName

isStableUploadBaseNameAtom :: Char -> Bool
isStableUploadBaseNameAtom ch =
    isAscii ch && isAlphaNum ch

validateImageUploadMetadata :: Maybe Text -> FileData Tmp -> Either Text ()
validateImageUploadMetadata mName file
    | T.any isUnsafeUploadNameChar (fdFileCType file) =
        Left
            ( "Uploaded image MIME type must not contain control characters "
                <> "or Unicode formatting marks, or non-ASCII spaces"
            )
    | hasUploadContentTypeNameParameter (fdFileCType file) =
        Left "Uploaded image MIME type must not include filename parameters"
    | otherwise =
        let uploadMimeType = normalizeUploadMimeType (fdFileCType file)
            requestedExt = maybe "" imageExtension mName
            browserExt = imageExtension (fdFileName file)
            resolvedExt =
                if T.null requestedExt
                    then browserExt
                    else requestedExt
            providedExts = filter (not . T.null) [requestedExt, browserExt]
         in case allowedImageExtensions uploadMimeType of
                Nothing ->
                    Left
                        ( "Uploaded image must be a raster image "
                            <> "(jpg, jpeg, png, webp, gif, or bmp)"
                        )
                Just allowedExts
                    | T.null resolvedExt ->
                        Left "Uploaded image file name must include a supported image extension"
                    | any (`notElem` allImageExtensions) (resolvedExt : providedExts) ->
                        Left
                            ( "Uploaded image file name must end with "
                                <> ".jpg, .jpeg, .png, .webp, .gif, or .bmp"
                            )
                    | any (`notElem` allowedExts) (resolvedExt : providedExts) ->
                        Left "Uploaded image extension must match its MIME type"
                    | otherwise ->
                        Right ()

normalizeUploadMimeType :: Text -> Text
normalizeUploadMimeType rawContentType =
    T.toLower (T.strip (fst (T.breakOn ";" rawContentType)))

hasUploadContentTypeNameParameter :: Text -> Bool
hasUploadContentTypeNameParameter rawContentType =
    any isNameParameter (drop 1 (T.splitOn ";" rawContentType))
  where
    isNameParameter rawParameter =
        let key = T.toLower (T.strip (fst (T.breakOn "=" rawParameter)))
         in key `elem` ["name", "name*", "filename", "filename*"]
                || "name*" `T.isPrefixOf` key
                || "filename*" `T.isPrefixOf` key

imageExtension :: Text -> Text
imageExtension rawName =
    T.toLower (T.pack (takeExtension (T.unpack (T.strip rawName))))

allowedImageExtensions :: Text -> Maybe [Text]
allowedImageExtensions mimeType =
    case mimeType of
        "image/jpeg" -> Just [".jpg", ".jpeg"]
        "image/png" -> Just [".png"]
        "image/webp" -> Just [".webp"]
        "image/gif" -> Just [".gif"]
        "image/bmp" -> Just [".bmp"]
        _ -> Nothing

allImageExtensions :: [Text]
allImageExtensions =
    [".jpg", ".jpeg", ".png", ".webp", ".gif", ".bmp"]

data EventImageUploadDTO = EventImageUploadDTO
    { eiuEventId :: Text
    , eiuFileName :: Text
    , eiuPath :: Text
    , eiuPublicUrl :: Text
    , eiuImageUrl :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON EventImageUploadDTO
instance FromJSON EventImageUploadDTO

type EventsRoutes =
    "events"
        :> QueryParam "city" Text
        :> QueryParam "scope" Text
        :> QueryParam "start_after" Text
        :> QueryParam "event_type_id" Text
        :> QueryParam "workflow_state_id" Text
        :> QueryParam "artistId" Text
        :> QueryParam "venueId" Text
        :> QueryParam "limit" Int
        :> QueryParam "offset" Int
        -- TAX-FILTER-001: the venue's location and the lineup's genres.
        :> QueryParams "countryIds" UUID
        :> QueryParams "regionIds" UUID
        :> QueryParams "cityIds" UUID
        :> QueryParams "genreIds" UUID
        :> Get '[JSON] [EventDTO]
        -- Kept ahead of "events/:id" so "facets" is never read as an id.
        :<|> "events" :> "facets"
        :> QueryParam "city" Text
        :> QueryParam "scope" Text
        :> QueryParam "start_after" Text
        :> QueryParam "event_type_id" Text
        :> QueryParam "workflow_state_id" Text
        :> QueryParam "artistId" Text
        :> QueryParam "venueId" Text
        :> QueryParams "countryIds" UUID
        :> QueryParams "regionIds" UUID
        :> QueryParams "cityIds" UUID
        :> QueryParams "genreIds" UUID
        :> Get '[JSON] Value
        :<|> "events" :> ReqBody '[JSON] EventDTO :> Post '[JSON] EventDTO
        :<|> "events" :> IdParam :> Get '[JSON] EventDTO
        :<|> "events" :> IdParam :> ReqBody '[JSON] EventUpdateDTO :> Put '[JSON] EventDTO
        :<|> "events" :> IdParam :> "image" :> MultipartForm Tmp EventImageUploadForm :> Post '[JSON] EventImageUploadDTO
        :<|> "events" :> IdParam :> DeleteNoContent

type EventCitiesRoutes =
    "cities"
        :> QueryParam "q" Text
        :> QueryParam "country" Text
        :> Get '[JSON] [EventCityDTO]
        :<|> "me" :> "city-subscriptions" :> Get '[JSON] [EventCityDTO]
        :<|> "me"
            :> "city-subscriptions"
            :> ReqBody '[JSON] EventCitySubscriptionUpdateDTO
            :> Put '[JSON] [EventCityDTO]

type EventDiscoverySourcesRoutes =
    "event-sources" :> Get '[JSON] [DiscoverySourceDTO]
        :<|> "event-sources"
            :> ReqBody '[JSON] DiscoverySourceWriteDTO
            :> Post '[JSON] DiscoverySourceDTO
        :<|> "event-sources"
            :> IdParam
            :> ReqBody '[JSON] DiscoverySourceWriteDTO
            :> Put '[JSON] DiscoverySourceDTO

type VenuesRoutes =
    "venues" :> QueryParam "city" Text :> QueryParam "near" Text :> QueryParam "q" Text :> QueryParam "limit" Int :> QueryParam "offset" Int :> Get '[JSON] [VenueDTO]
        :<|> "venues" :> ReqBody '[JSON] VenueDTO :> Post '[JSON] VenueDTO
        :<|> "venues" :> IdParam :> Get '[JSON] VenueDTO
        :<|> "venues" :> IdParam :> ReqBody '[JSON] VenueUpdateDTO :> Put '[JSON] VenueDTO

type ArtistsRoutes =
    "artists" :> QueryParam "name" Text :> QueryParam "genreId" UUID :> QueryParam "genre" Text :> QueryParam "partyId" Text :> QueryParam "limit" Int :> QueryParam "offset" Int :> Get '[JSON] [ArtistDTO]
        :<|> "artists" :> ReqBody '[JSON] ArtistDTO :> Post '[JSON] ArtistDTO
        :<|> "artists" :> IdParam :> Get '[JSON] ArtistDTO
        :<|> "artists" :> IdParam :> ReqBody '[JSON] ArtistDTO :> Put '[JSON] ArtistDTO
        :<|> "artists" :> Capture "artistId" Text :> "followers" :> Get '[JSON] [ArtistFollowerDTO]
        :<|> "artists" :> Capture "artistId" Text :> "follow" :> ReqBody '[JSON] ArtistFollowRequest :> Post '[JSON] ArtistFollowerDTO
        :<|> "artists" :> Capture "artistId" Text :> "follow" :> QueryParam "follower" Text :> DeleteNoContent

type RsvpRoutes =
    "events" :> Capture "eventId" Text :> "rsvp" :> Get '[JSON] (Maybe RsvpDTO)
        :<|> "events" :> Capture "eventId" Text :> "rsvp" :> ReqBody '[JSON] RsvpCreateDTO :> Put '[JSON] RsvpDTO
        :<|> "events" :> Capture "eventId" Text :> "rsvp" :> DeleteNoContent
        :<|> "events" :> Capture "eventId" Text :> "rsvp-summary" :> Get '[JSON] RsvpSummaryDTO
        :<|> "events" :> Capture "eventId" Text :> "attendees" :> QueryParam' '[Required, Strict] "status" Text :> QueryParam "after" Int64 :> Get '[JSON] Value
        :<|> "events" :> Capture "eventId" Text :> "rsvps" :> QueryParam "cursor" Text :> QueryParam "limit" Int :> Get '[JSON] RsvpAdminPageDTO
        :<|> "profiles" :> Capture "partyId" Text :> "rsvp-feed" :> QueryParam "cursor" Text :> QueryParam "limit" Int :> Get '[JSON] RsvpFeedPageDTO
        :<|> "directory-profiles" :> Capture "slug" Text :> "rsvp-feed" :> QueryParam "cursor" Text :> QueryParam "limit" Int :> Get '[JSON] RsvpFeedPageDTO

type InvitationsRoutes =
    "events"
        :> Capture "eventId" Text
        :> "invitations"
        :> ( Get '[JSON] [InvitationDTO]
                :<|> ReqBody '[JSON] InvitationDTO :> Post '[JSON] InvitationDTO
                :<|> Capture "invitationId" Text :> ReqBody '[JSON] InvitationUpdateDTO :> Put '[JSON] InvitationDTO
           )

-- Internal service invitations; booleans are explicit opt-in/enable commands.
type MemoryInvitationResponse = Headers '[Header "Cache-Control" Text] Value
type MemoryInvitationRoutes =
    "me" :> "memory-invitations" :> Get '[JSON] MemoryInvitationResponse
    :<|> "me" :> "memory-invitations" :> ReqBody '[JSON] Bool :> Put '[JSON] MemoryInvitationResponse
    :<|> "events" :> Capture "eventId" Text :> "memory-invitations" :> Get '[JSON] MemoryInvitationResponse
    :<|> "events" :> Capture "eventId" Text :> "memory-invitations" :> ReqBody '[JSON] Bool :> Put '[JSON] MemoryInvitationResponse
    :<|> "events" :> Capture "eventId" Text :> "memory-invitations" :> Capture "deliveryId" UUID :> "open" :> Post '[JSON] MemoryInvitationResponse

type MomentsRoutes =
    "events" :> Capture "eventId" Text :> "moments" :> QueryFlag "extended" :> Get '[JSON] (Headers '[Header "Cache-Control" Text] [EventMomentDTO])
        :<|> "events" :> Capture "eventId" Text :> "moments" :> ReqBody '[JSON] EventMomentCreateDTO :> Post '[JSON] EventMomentDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> "image" :> MultipartForm Tmp EventImageUploadForm :> Post '[JSON] EventImageUploadDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> "media" :> MultipartForm Tmp EventMemoryMediaUploadForm :> Post '[JSON] EventImageUploadDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> Capture "momentId" Text :> "reactions" :> ReqBody '[JSON] EventMomentReactionRequestDTO :> Post '[JSON] EventMomentDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> Capture "momentId" Text :> "comments" :> ReqBody '[JSON] EventMomentCommentCreateDTO :> Post '[JSON] EventMomentCommentDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> Capture "momentId" Text :> ReqBody '[JSON] EventMomentEditDTO :> Put '[JSON] EventMomentDTO
        :<|> "events" :> Capture "eventId" Text :> "moments" :> Capture "momentId" Text :> DeleteNoContent

    :<|> "me" :> "recent-moments" :> Get '[JSON] RecentMomentResponse

type LiveBroadcastsRoutes =
    "events" :> Capture "eventId" Text :> "live-broadcasts" :> Get '[JSON] [EventLiveBroadcastDTO]
        :<|> "events" :> Capture "eventId" Text :> "live-broadcasts" :> ReqBody '[JSON] EventLiveBroadcastCreateDTO :> Post '[JSON] EventLiveBroadcastDTO
        :<|> "events" :> Capture "eventId" Text :> "live-broadcasts" :> Capture "broadcastId" Text :> "heartbeat" :> ReqBody '[JSON] EventLiveBroadcastHeartbeatDTO :> Post '[JSON] EventLiveBroadcastDTO
        :<|> "events" :> Capture "eventId" Text :> "live-broadcasts" :> Capture "broadcastId" Text :> "end" :> ReqBody '[JSON] EventLiveBroadcastEndDTO :> Post '[JSON] EventLiveBroadcastDTO

type TicketsRoutes =
    -- Existing routes
    "events" :> Capture "eventId" Text :> "ticket-tiers" :> Get '[JSON] [TicketTierDTO]
        :<|> "events" :> Capture "eventId" Text :> "ticket-tiers" :> ReqBody '[JSON] TicketTierDTO :> Post '[JSON] TicketTierDTO
        :<|> "events" :> Capture "eventId" Text :> "ticket-tiers" :> Capture "tierId" Text :> ReqBody '[JSON] TicketTierDTO :> Put '[JSON] TicketTierDTO
        :<|> "ticket-orders" :> QueryParam "status" Text :> Get '[JSON] [TicketOrderDTO]
        :<|> "events"
            :> Capture "eventId" Text
            :> "ticket-orders"
            :> QueryParam "buyerPartyId" Text
            :> QueryParam "status" Text
            :> Get '[JSON] [TicketOrderDTO]
        :<|> "events" :> Capture "eventId" Text :> "ticket-orders" :> ReqBody '[JSON] TicketPurchaseRequestDTO :> Post '[JSON] TicketOrderDTO
        :<|> "events" :> Capture "eventId" Text :> "ticket-orders" :> Capture "orderId" Text :> "status" :> ReqBody '[JSON] TicketOrderStatusUpdateDTO :> Put '[JSON] TicketOrderDTO
        :<|> "events"
            :> Capture "eventId" Text
            :> "tickets"
            :> QueryParam "orderId" Text
            :> QueryParam "status" Text
            :> Get '[JSON] [TicketDTO]
        :<|> "events" :> Capture "eventId" Text :> "tickets" :> "check-in" :> ReqBody '[JSON] TicketCheckInRequestDTO :> Post '[JSON] TicketDTO
        -- Promo Codes
        :<|> "events" :> Capture "eventId" Text :> "promo-codes" :> Get '[JSON] [PromoCodeDTO]
        :<|> "events" :> Capture "eventId" Text :> "promo-codes" :> ReqBody '[JSON] PromoCodeDTO :> Post '[JSON] PromoCodeDTO
        :<|> "events" :> Capture "eventId" Text :> "promo-codes" :> Capture "codeId" Text :> ReqBody '[JSON] PromoCodeDTO :> Put '[JSON] PromoCodeDTO
        :<|> "events"
            :> Capture "eventId" Text
            :> "promo-codes"
            :> Capture "codeId" Text
            :> "validate"
            :> QueryParam "code" Text
            :> QueryParam "tierId" Text
            :> Get '[JSON] PromoCodeDTO
        -- Stripe Payment
        :<|> "stripe" :> "create-payment-intent" :> ReqBody '[JSON] TicketPurchaseWithPromoDTO :> Post '[JSON] StripePaymentIntentDTO
        -- Refunds
        :<|> "events"
            :> Capture "eventId" Text
            :> "ticket-orders"
            :> Capture "orderId" Text
            :> "refund"
            :> ReqBody '[JSON] RefundRequestDTO
            :> Post '[JSON] RefundDTO
        :<|> "events" :> Capture "eventId" Text :> "refunds" :> Get '[JSON] [RefundDTO]
        :<|> "events" :> Capture "eventId" Text :> "refunds" :> Capture "refundId" Text :> "approve" :> Post '[JSON] RefundDTO
        :<|> "events"
            :> Capture "eventId" Text
            :> "refunds"
            :> Capture "refundId" Text
            :> "reject"
            :> ReqBody '[JSON] RejectionReasonDTO
            :> Post '[JSON] RefundDTO
        -- Ticket refund requests across the events the caller manages
        :<|> "refunds" :> QueryParam "status" Text :> Get '[JSON] [RefundQueueItemDTO]
        -- Manual bank transfer review
        :<|> "events" :> Capture "eventId" Text :> "manual-payments" :> Get '[JSON] [TicketManualPaymentDTO]
        :<|> "events"
            :> Capture "eventId" Text
            :> "ticket-orders"
            :> Capture "orderId" Text
            :> "manual-payment"
            :> "review"
            :> ReqBody '[JSON] TicketManualPaymentReviewDTO
            :> Post '[JSON] TicketManualPaymentDTO
        :<|> "events" :> Capture "eventId" Text :> "ticket-orders"
            :> Capture "orderId" Text :> "manual-payment" :> "receipt"
            :> Get '[JSON] (Headers '[Header "Cache-Control" Text] TicketPaymentReceipt)
        -- SRI electronic invoices
        :<|> "events" :> Capture "eventId" Text :> "tax-documents" :> Get '[JSON] [TicketTaxDocumentDTO]
        :<|> "events" :> Capture "eventId" Text :> "tax-documents" :> Capture "documentId" Text :> "retry" :> Post '[JSON] [TicketTaxDocumentDTO]
        :<|> "events"
            :> Capture "eventId" Text
            :> "refunds"
            :> Capture "refundId" Text
            :> "bank-transfer-complete"
            :> ReqBody '[JSON] BankRefundCompletionDTO
            :> Post '[JSON] RefundDTO
        -- Transfers
        :<|> "events"
            :> Capture "eventId" Text
            :> "tickets"
            :> Capture "ticketId" Text
            :> "transfer"
            :> ReqBody '[JSON] TicketTransferCreateDTO
            :> Post '[JSON] TicketTransferDTO
        :<|> "events" :> Capture "eventId" Text :> "tickets" :> Capture "ticketId" Text :> "transfers" :> Get '[JSON] [TicketTransferDTO]
        :<|> "ticket-transfers" :> Capture "transferCode" Text :> "accept" :> Post '[JSON] TicketDTO
        :<|> "ticket-transfers" :> Capture "transferCode" Text :> "cancel" :> Post '[JSON] TicketTransferDTO
        -- Waitlist
        :<|> "events" :> Capture "eventId" Text :> "waitlist" :> ReqBody '[JSON] WaitlistJoinDTO :> Post '[JSON] WaitlistEntryDTO
        :<|> "events"
            :> Capture "eventId" Text
            :> "waitlist"
            :> QueryParam "tierId" Text
            :> Get '[JSON] [WaitlistEntryDTO]
        :<|> "events" :> Capture "eventId" Text :> "waitlist" :> Capture "entryId" Text :> "notify" :> Post '[JSON] WaitlistEntryDTO
        :<|> "events" :> Capture "eventId" Text :> "waitlist" :> Capture "entryId" Text :> DeleteNoContent
        -- QR Codes
        :<|> "events" :> Capture "eventId" Text :> "tickets" :> Capture "ticketId" Text :> "qr" :> Get '[JSON] TicketWithQRDTO
        :<|> "tickets" :> Get '[JSON] [TicketDTO]

type BudgetRoutes =
    "events" :> Capture "eventId" Text :> "budget-lines" :> Get '[JSON] [EventBudgetLineDTO]
        :<|> "events" :> Capture "eventId" Text :> "budget-lines" :> ReqBody '[JSON] EventBudgetLineDTO :> Post '[JSON] EventBudgetLineDTO
        :<|> "events" :> Capture "eventId" Text :> "budget-lines" :> Capture "lineId" Text :> ReqBody '[JSON] EventBudgetLineDTO :> Put '[JSON] EventBudgetLineDTO

type FinanceRoutes =
    "events"
        :> Capture "eventId" Text
        :> "finance-entries"
        :> QueryParam "direction" Text
        :> QueryParam "source" Text
        :> QueryParam "status" Text
        :> Get '[JSON] [EventFinanceEntryDTO]
        :<|> "events" :> Capture "eventId" Text :> "finance-entries" :> ReqBody '[JSON] EventFinanceEntryDTO :> Post '[JSON] EventFinanceEntryDTO
        :<|> "events" :> Capture "eventId" Text :> "finance-entries" :> Capture "entryId" Text :> ReqBody '[JSON] EventFinanceEntryDTO :> Put '[JSON] EventFinanceEntryDTO
        :<|> "events" :> Capture "eventId" Text :> "finance-summary" :> Get '[JSON] EventFinanceSummaryDTO

type LogisticsRoutes =
    "events"
        :> Capture "eventId" Text
        :> "logistics"
        :> ( Get '[JSON] EventLogisticsPlanDTO
                :<|> "settings" :> ReqBody '[JSON] EventLogisticsSettingsDTO :> Put '[JSON] EventLogisticsSettingsDTO
                :<|> "members" :> ReqBody '[JSON] EventLogisticsMemberDTO :> Post '[JSON] EventLogisticsMemberDTO
                :<|> "members" :> Capture "partyId" Text :> ReqBody '[JSON] EventLogisticsMemberDTO :> Put '[JSON] EventLogisticsMemberDTO
                :<|> "members" :> Capture "partyId" Text :> DeleteNoContent
                :<|> "places" :> ReqBody '[JSON] EventLogisticsPlaceDTO :> Post '[JSON] EventLogisticsPlaceDTO
                :<|> "places" :> Capture "placeId" Text :> ReqBody '[JSON] EventLogisticsPlaceDTO :> Put '[JSON] EventLogisticsPlaceDTO
                :<|> "places" :> Capture "placeId" Text :> DeleteNoContent
                :<|> "activities" :> ReqBody '[JSON] EventLogisticsActivityDTO :> Post '[JSON] EventLogisticsActivityDTO
                :<|> "activities" :> Capture "activityId" Text :> ReqBody '[JSON] EventLogisticsActivityDTO :> Put '[JSON] EventLogisticsActivityDTO
                :<|> "activities" :> Capture "activityId" Text :> DeleteNoContent
                :<|> "activities" :> Capture "activityId" Text :> "verify-route" :> Post '[JSON] EventRouteVerificationDTO
                :<|> "verify-routes" :> Post '[JSON] [EventRouteVerificationDTO]
           )

-- Delegated administration of one event and the courtesy tickets its
-- managers issue. Token routes take the secret in the body, never the URL.
type EventAdminRoutes =
    "events" :> Capture "eventId" Text :> "admins" :> Get '[JSON] EventAdminRosterDTO
        :<|> "events" :> Capture "eventId" Text :> "admin-access" :> Get '[JSON] EventAdminAccessDTO
        :<|> "events" :> Capture "eventId" Text :> "admin-invitations" :> ReqBody '[JSON] EventAdminInvitationCreateDTO :> Post '[JSON] EventAdminInvitationIssuedDTO
        :<|> "events" :> Capture "eventId" Text :> "admin-invitations" :> Capture "invitationId" Text :> DeleteNoContent
        :<|> "events" :> Capture "eventId" Text :> "admins" :> Capture "partyId" Text :> DeleteNoContent
        :<|> "admin-invitations" :> "preview" :> ReqBody '[JSON] EventAdminInvitationTokenDTO :> Post '[JSON] EventAdminInvitationPreviewDTO
        :<|> "admin-invitations" :> "accept" :> ReqBody '[JSON] EventAdminInvitationTokenDTO :> Post '[JSON] EventAdminAccessDTO
        :<|> "events" :> Capture "eventId" Text :> "courtesy-tickets" :> ReqBody '[JSON] EventCourtesyTicketDTO :> Post '[JSON] TicketOrderDTO

-- EVT-TICKET-SALE-001: an event manager asks to sell paid tickets under the
-- standard terms; a strict administrator approves or declines the request.
type EventTicketSaleRoutes =
    "events" :> Capture "eventId" Text :> "ticket-sale" :> Get '[JSON] EventTicketSaleDTO
        :<|> "events" :> Capture "eventId" Text :> "ticket-sale" :> "request" :> Post '[JSON] EventTicketSaleDTO
        :<|> "ticket-sale-requests" :> Get '[JSON] [EventTicketSaleRequestDTO]
        :<|> "ticket-sale-requests" :> Capture "requestId" Text :> "approve" :> Post '[JSON] EventTicketSaleDTO
        :<|> "ticket-sale-requests" :> Capture "requestId" Text :> "decline" :> Post '[JSON] EventTicketSaleDTO

-- Reviewed claims on an event without an organizer (EVT-ORGANIZER-CLAIM-001).
-- The two collection routes are for strict administrators.
type EventOrganizerClaimRoutes =
    "events" :> Capture "eventId" Text :> "organizer-claim" :> Get '[JSON] EventOrganizerClaimStateDTO
        :<|> "events" :> Capture "eventId" Text :> "organizer-claims" :> ReqBody '[JSON] EventOrganizerClaimCreateDTO :> Post '[JSON] EventOrganizerClaimDTO
        :<|> "organizer-claims" :> Get '[JSON] [EventOrganizerClaimReviewDTO]
        :<|> "organizer-claims" :> Capture "claimId" Text :> "decision" :> ReqBody '[JSON] EventOrganizerClaimDecisionDTO :> Post '[JSON] EventOrganizerClaimReviewDTO

-- EVT-SERIES-001: the event's manager copies it to later dates, as one series.
type EventSeriesRoutes =
    "events" :> Capture "eventId" Text :> "repeat" :> ReqBody '[JSON] EventRepeatDTO :> Post '[JSON] EventSeriesDTO

type SocialEventsAPI =
    EventsRoutes
        :<|> EventCitiesRoutes
        :<|> EventDiscoverySourcesRoutes
        :<|> EventResearchRoutes
        :<|> VenuesRoutes
        :<|> ArtistsRoutes
        :<|> RsvpRoutes
        :<|> InvitationsRoutes
        :<|> MomentsRoutes
        :<|> LiveBroadcastsRoutes
        :<|> TicketsRoutes
        :<|> BudgetRoutes
        :<|> FinanceRoutes
        :<|> LogisticsRoutes
        :<|> EventAdminRoutes
        :<|> EventOrganizerClaimRoutes
        :<|> MemoryInvitationRoutes
        :<|> EventWorkspaceAPI
        :<|> EventTicketSaleRoutes
        :<|> EventSeriesRoutes
