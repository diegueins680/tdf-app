{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.DTO.SocialEventsDTO (
    ArtistDTO (..),
    ArtistSocialLinksDTO (..),
    ArtistFollowerDTO (..),
    ArtistFollowRequest (..),
    NullableFieldUpdate (..),
    VenueDTO (..),
    VenueContactUpdateDTO (..),
    VenueUpdateDTO (..),
    EventCityDTO (..),
    EventCityInputDTO (..),
    EventCitySubscriptionUpdateDTO (..),
    EventSourceDTO (..),
    DiscoverySourceDTO (..),
    DiscoverySourceWriteDTO (..),
    EventDTO (..),
    RecentMomentDTO (..),
    PublicUpcomingEventDTO (..),
    EventMetadataUpdateDTO (..),
    EventUpdateDTO (..),
    RsvpCreateDTO (..),
    RsvpDTO (..),
    RsvpSummaryDTO (..),
    RsvpFeedItemDTO (..),
    RsvpFeedPageDTO (..),
    RsvpAdminDTO (..),
    RsvpAdminPageDTO (..),
    InvitationDTO (..),
    InvitationUpdateDTO (..),
    EventMomentDTO (..),
    EventMomentCreateDTO (..),
    EventMomentEditDTO (..),
    EventMomentReactionDTO (..),
    EventMomentReactionRequestDTO (..),
    EventMomentCommentDTO (..),
    EventMomentCommentCreateDTO (..),
    EventLiveBroadcastDTO (..),
    EventLiveBroadcastCreateDTO (..),
    EventLiveBroadcastEndDTO (..),
    EventLiveBroadcastHeartbeatDTO (..),
    TicketTierDTO (..),
    TicketPurchaseRequestDTO (..),
    maxTicketPurchaseQuantity,
    TicketOrderStatusUpdateDTO (..),
    TicketCheckInRequestDTO (..),
    TicketDTO (..),
    TicketOrderDTO (..),
    PromoCodeDTO (..),
    TicketPurchaseWithPromoDTO (..),
    RefundRequestDTO (..),
    RefundDTO (..),
    RefundQueueItemDTO (..),
    RejectionReasonDTO (..),
    TicketManualPaymentDTO (..),
    TicketManualPaymentReviewDTO (..),
    TicketTaxDocumentDTO (..),
    BankRefundCompletionDTO (..),
    TicketTransferCreateDTO (..),
    TicketTransferDTO (..),
    WaitlistJoinDTO (..),
    WaitlistEntryDTO (..),
    StripePaymentIntentDTO (..),
    PaymentSheetParamsDTO (..),
    TicketWithQRDTO (..),
    EventBudgetLineDTO (..),
    EventFinanceEntryDTO (..),
    EventFinanceSummaryDTO (..),
    EventLogisticsSettingsDTO (..),
    EventAdminMemberDTO (..),
    EventAdminInvitationDTO (..),
    EventAdminRosterDTO (..),
    EventAdminAccessDTO (..),
    EventAdminInvitationCreateDTO (..),
    EventAdminInvitationIssuedDTO (..),
    EventAdminInvitationTokenDTO (..),
    EventAdminInvitationPreviewDTO (..),
    EventCourtesyTicketDTO (..),
    EventTicketSaleDTO (..),
    EventTicketSaleRequestDTO (..),
    EventRepeatDTO (..),
    EventSeriesDTO (..),
    EventSeriesDateDTO (..),
    EventTicketSaleTermsDTO (..),
    EventTicketSaleTierDTO (..),
    EventOrganizerClaimDTO (..),
    EventOrganizerClaimStateDTO (..),
    EventOrganizerClaimCreateDTO (..),
    EventOrganizerClaimReviewDTO (..),
    EventOrganizerClaimDecisionDTO (..),
    EventLogisticsMemberDTO (..),
    EventLogisticsPlaceDTO (..),
    EventLogisticsAssignmentDTO (..),
    EventLogisticsActivityDTO (..),
    EventRouteVerificationDTO (..),
    EventScheduleIssueDTO (..),
    EventLogisticsPlanDTO (..),
) where

import Data.Aeson (FromJSON, ToJSON, Value (..), defaultOptions, genericParseJSON, object, parseJSON, rejectUnknownFields, toJSON, withObject, (.!=), (.:), (.:!), (.:?), (.=))
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import Data.Aeson.Types (Object, Parser)
import Data.Char (isAscii, isControl, isSpace)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import GHC.Generics (Generic)
import Text.Read (readMaybe)

data NullableFieldUpdate a
    = FieldMissing
    | FieldNull
    | FieldValue a
    deriving (Show, Eq, Generic)

nullableFieldFromParsed :: Maybe (Maybe a) -> NullableFieldUpdate a
nullableFieldFromParsed Nothing = FieldMissing
nullableFieldFromParsed (Just Nothing) = FieldNull
nullableFieldFromParsed (Just (Just value)) = FieldValue value

rejectUnknownObjectFields :: String -> [Text] -> Object -> Parser ()
rejectUnknownObjectFields typeName allowedKeys obj =
    case filter (`notElem` allowedKeys) (map AesonKey.toText (AesonKeyMap.keys obj)) of
        [] -> pure ()
        unexpected ->
            fail (typeName <> " contains unknown fields: " <> T.unpack (T.intercalate ", " unexpected))

rejectNullObjectFields :: [Text] -> Object -> Parser ()
rejectNullObjectFields fieldNames obj =
    case filter isNullField fieldNames of
        [] -> pure ()
        fieldName : _ ->
            fail (T.unpack fieldName <> " must be omitted instead of null")
  where
    isNullField fieldName =
        AesonKeyMap.lookup (AesonKey.fromText fieldName) obj == Just Null

data ArtistSocialLinksDTO = ArtistSocialLinksDTO
    { aslSpotify :: Maybe Text
    , aslInstagram :: Maybe Text
    , aslTwitter :: Maybe Text
    , aslYoutube :: Maybe Text
    , aslSoundcloud :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON ArtistSocialLinksDTO where
    toJSON ArtistSocialLinksDTO{..} =
        object
            [ "spotify" .= aslSpotify
            , "instagram" .= aslInstagram
            , "twitter" .= aslTwitter
            , "youtube" .= aslYoutube
            , "soundcloud" .= aslSoundcloud
            ]

instance FromJSON ArtistSocialLinksDTO where
    parseJSON = withObject "ArtistSocialLinksDTO" $ \o -> do
        rejectUnknownObjectFields
            "ArtistSocialLinksDTO"
            artistSocialLinksAllowedKeys
            o
        ArtistSocialLinksDTO
            <$> o .:? "spotify"
            <*> o .:? "instagram"
            <*> o .:? "twitter"
            <*> o .:? "youtube"
            <*> o .:? "soundcloud"

artistSocialLinksAllowedKeys :: [Text]
artistSocialLinksAllowedKeys =
    [ "spotify"
    , "instagram"
    , "twitter"
    , "youtube"
    , "soundcloud"
    ]

data ArtistDTO = ArtistDTO
    { artistId :: Maybe Text
    , artistPartyId :: Maybe Text
    , artistName :: Text
    , artistGenres :: [Text]
    , artistGenreIds :: [UUID]
    , artistBio :: Maybe Text
    , artistAvatarUrl :: Maybe Text
    , artistSocialLinks :: Maybe ArtistSocialLinksDTO
    , artistCreatedAt :: Maybe UTCTime
    , artistUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON ArtistDTO
instance FromJSON ArtistDTO where
    parseJSON = withObject "ArtistDTO" $ \o -> do
        rejectUnknownObjectFields
            "ArtistDTO"
            artistAllowedKeys
            o
        rejectNullObjectFields
            [ "artistName"
            , "artistGenreIds"
            ]
            o
        artistId <- o .:? "artistId"
        artistPartyId <- o .:? "artistPartyId"
        mName <- o .:? "artistName"
        mGenreIds <- o .:? "artistGenreIds"
        artistBio <- o .:? "artistBio"
        artistAvatarUrl <- o .:? "artistAvatarUrl"
        artistSocialLinks <- o .:? "artistSocialLinks"
        artistCreatedAt <- o .:? "artistCreatedAt"
        artistUpdatedAt <- o .:? "artistUpdatedAt"
        pure
            ArtistDTO
                { artistId = artistId
                , artistPartyId = artistPartyId
                , artistName = maybe "" id mName
                , artistGenres = []
                , artistGenreIds = maybe [] id mGenreIds
                , artistBio = artistBio
                , artistAvatarUrl = artistAvatarUrl
                , artistSocialLinks = artistSocialLinks
                , artistCreatedAt = artistCreatedAt
                , artistUpdatedAt = artistUpdatedAt
                }

artistAllowedKeys :: [Text]
artistAllowedKeys =
    [ "artistId"
    , "artistPartyId"
    , "artistName"
    , "artistGenreIds"
    , "artistBio"
    , "artistAvatarUrl"
    , "artistSocialLinks"
    , "artistCreatedAt"
    , "artistUpdatedAt"
    ]

data ArtistFollowerDTO = ArtistFollowerDTO
    { afFollowId :: Maybe Text
    , afArtistId :: Maybe Text
    , afFollowerPartyId :: Text
    , afCreatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON ArtistFollowerDTO where
    toJSON ArtistFollowerDTO{..} =
        object
            [ "followId" .= afFollowId
            , "artistId" .= afArtistId
            , "followerPartyId" .= afFollowerPartyId
            , "createdAt" .= afCreatedAt
            ]

instance FromJSON ArtistFollowerDTO where
    parseJSON = withObject "ArtistFollowerDTO" $ \o ->
        ArtistFollowerDTO
            <$> o .:? "followId"
            <*> o .:? "artistId"
            <*> o .: "followerPartyId"
            <*> o .:? "createdAt"

data ArtistFollowRequest = ArtistFollowRequest
    { afrFollowerPartyId :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON ArtistFollowRequest where
    toJSON ArtistFollowRequest{..} =
        object
            [ "followerPartyId" .= afrFollowerPartyId
            ]

instance FromJSON ArtistFollowRequest where
    parseJSON = withObject "ArtistFollowRequest" $ \o -> do
        rejectUnknownObjectFields
            "ArtistFollowRequest"
            [ "followerPartyId"
            ]
            o
        ArtistFollowRequest
            <$> o .: "followerPartyId"

data VenueDTO = VenueDTO
    { venueId :: Maybe Text
    , venueName :: Text
    , venueAddress :: Maybe Text
    , venueCity :: Maybe Text
    , venueCountry :: Maybe Text
    , venueLat :: Maybe Double
    , venueLng :: Maybe Double
    , venueCapacity :: Maybe Int
    , venueContact :: Maybe Text
    , venuePhone :: Maybe Text
    , venueWebsite :: Maybe Text
    , venueState :: Maybe Text
    , venueZipCode :: Maybe Text
    , venueImageUrl :: Maybe Text
    , venueCreatedAt :: Maybe UTCTime
    , venueUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON VenueDTO
instance FromJSON VenueDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data VenueContactUpdateDTO = VenueContactUpdateDTO
    { vcuPhone :: NullableFieldUpdate Text
    , vcuWebsite :: NullableFieldUpdate Text
    , vcuState :: NullableFieldUpdate Text
    , vcuZipCode :: NullableFieldUpdate Text
    , vcuImageUrl :: NullableFieldUpdate Text
    }
    deriving (Show, Eq, Generic)

data VenueUpdateDTO = VenueUpdateDTO
    { vudVenue :: VenueDTO
    , vudContactUpdate :: VenueContactUpdateDTO
    }
    deriving (Show, Eq, Generic)

instance FromJSON VenueUpdateDTO where
    parseJSON value@(Object o) = do
        rejectUnknownObjectFields "VenueUpdateDTO" venueUpdateAllowedKeys o
        phoneUpdate <- nullableFieldFromParsed <$> (o .:! "venuePhone")
        legacyContactUpdate <- nullableFieldFromParsed <$> (o .:! "venueContact")
        resolvedPhoneUpdate <- resolveVenuePhoneUpdate phoneUpdate legacyContactUpdate
        VenueUpdateDTO
            <$> parseJSON value
            <*> ( VenueContactUpdateDTO
                    <$> pure resolvedPhoneUpdate
                    <*> (nullableFieldFromParsed <$> (o .:! "venueWebsite"))
                    <*> (nullableFieldFromParsed <$> (o .:! "venueState"))
                    <*> (nullableFieldFromParsed <$> (o .:! "venueZipCode"))
                    <*> (nullableFieldFromParsed <$> (o .:! "venueImageUrl"))
                )
    parseJSON _ = fail "VenueUpdateDTO must be an object"

resolveVenuePhoneUpdate ::
    NullableFieldUpdate Text ->
    NullableFieldUpdate Text ->
    Parser (NullableFieldUpdate Text)
resolveVenuePhoneUpdate phoneUpdate legacyContactUpdate = do
    rejectStructuredVenueContact legacyContactUpdate
    case (phoneUpdate, legacyContactUpdate) of
        (FieldMissing, legacyUpdate) -> pure legacyUpdate
        (phoneUpdateValue, FieldMissing) -> pure phoneUpdateValue
        (FieldNull, FieldNull) -> pure FieldNull
        (FieldValue phoneValue, FieldValue contactValue)
            | T.strip phoneValue == T.strip contactValue -> pure (FieldValue phoneValue)
        _ ->
            fail "VenueUpdateDTO contains conflicting venuePhone and venueContact values"

rejectStructuredVenueContact :: NullableFieldUpdate Text -> Parser ()
rejectStructuredVenueContact (FieldValue rawContact)
    | looksStructured (T.strip rawContact) =
        fail "VenueUpdateDTO venueContact updates must use explicit venuePhone fields"
  where
    looksStructured value =
        "{" `T.isPrefixOf` value || "[" `T.isPrefixOf` value
rejectStructuredVenueContact _ = pure ()

venueUpdateAllowedKeys :: [Text]
venueUpdateAllowedKeys =
    [ "venueId"
    , "venueName"
    , "venueAddress"
    , "venueCity"
    , "venueCountry"
    , "venueLat"
    , "venueLng"
    , "venueCapacity"
    , "venueContact"
    , "venuePhone"
    , "venueWebsite"
    , "venueState"
    , "venueZipCode"
    , "venueImageUrl"
    , "venueCreatedAt"
    , "venueUpdatedAt"
    ]

data EventCityDTO = EventCityDTO
    { eventCityId :: Text
    , eventCityName :: Text
    , eventCityCountryCode :: Text
    , eventCityTimeZone :: Maybe Text
    , eventCitySubscribed :: Bool
    }
    deriving (Show, Eq, Generic)

instance ToJSON EventCityDTO
instance FromJSON EventCityDTO

data EventCityInputDTO = EventCityInputDTO
    { eventCityInputName :: Text
    , eventCityInputCountryCode :: Text
    , eventCityInputTimeZone :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON EventCityInputDTO
instance FromJSON EventCityInputDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

newtype EventCitySubscriptionUpdateDTO = EventCitySubscriptionUpdateDTO
    { eventCities :: [EventCityInputDTO]
    }
    deriving (Show, Eq, Generic)

instance ToJSON EventCitySubscriptionUpdateDTO
instance FromJSON EventCitySubscriptionUpdateDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data EventSourceDTO = EventSourceDTO
    { eventSourceProvider :: Text
    , eventSourceLabel :: Text
    , eventSourceUrl :: Maybe Text
    , eventSourcePriceCents :: Maybe Int
    , eventSourceCurrency :: Maybe Text
    , eventSourceStatus :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON EventSourceDTO
instance FromJSON EventSourceDTO

data DiscoverySourceDTO = DiscoverySourceDTO
    { discoverySourceId :: Text
    , discoverySourceKey :: Text
    , discoverySourceName :: Text
    , discoverySourceType :: Text
    , discoverySourceFeedUrl :: Maybe Text
    , discoverySourceCityId :: Maybe Text
    , discoverySourceCityName :: Maybe Text
    , discoverySourceCountryCode :: Maybe Text
    , discoverySourceEnabled :: Bool
    , discoverySourcePriority :: Int
    , discoverySourceConsecutiveFailures :: Int
    , discoverySourceLastSuccessAt :: Maybe UTCTime
    , discoverySourceLastError :: Maybe Text
    , discoverySourceUpdatedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON DiscoverySourceDTO
instance FromJSON DiscoverySourceDTO

data DiscoverySourceWriteDTO = DiscoverySourceWriteDTO
    { discoverySourceWriteKey :: Text
    , discoverySourceWriteName :: Text
    , discoverySourceWriteType :: Text
    , discoverySourceWriteFeedUrl :: Maybe Text
    , discoverySourceWriteCityId :: Maybe Text
    , discoverySourceWriteEnabled :: Bool
    , discoverySourceWritePriority :: Int
    }
    deriving (Show, Eq, Generic)

instance ToJSON DiscoverySourceWriteDTO
instance FromJSON DiscoverySourceWriteDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data EventDTO = EventDTO
    { eventId :: Maybe Text
    , eventOrganizerPartyId :: Maybe Text
    , eventTitle :: Text
    , eventDescription :: Maybe Text
    , eventStart :: UTCTime
    , eventEnd :: Maybe UTCTime
    , eventTimezone :: Maybe Text
    , eventVenueId :: Maybe Text
    , eventPriceCents :: Maybe Int
    , eventCapacity :: Maybe Int
    , eventTicketUrl :: Maybe Text
    , eventImageUrl :: Maybe Text
    , eventIsPublic :: Maybe Bool
    , eventTypeId :: Maybe Text
    , eventWorkflowStateId :: Maybe Text
    , eventWorkflowStateCode :: Maybe Text
    , eventWorkflowStateNameEs :: Maybe Text
    , eventWorkflowStateNameEn :: Maybe Text
    , eventPublicListable :: Maybe Bool
    , eventRsvpEligible :: Maybe Bool
    , eventTicketPurchaseEnabled :: Maybe Bool
    , eventCurrency :: Maybe Text
    , eventBudgetCents :: Maybe Int
    , eventSources :: Maybe [EventSourceDTO]
    , eventCreatedAt :: Maybe UTCTime
    , eventUpdatedAt :: Maybe UTCTime
    , eventArtists :: [ArtistDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventDTO
instance FromJSON EventDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

-- Deliberately excludes organizer identifiers, source history, finance fields,
-- and other authenticated event-management data.
data PublicUpcomingEventDTO = PublicUpcomingEventDTO
    { publicUpcomingEventId :: Text
    , publicUpcomingEventTitle :: Text
    , publicUpcomingEventDescription :: Maybe Text
    , publicUpcomingEventStart :: UTCTime
    , publicUpcomingEventEnd :: Maybe UTCTime
    , publicUpcomingEventTimezone :: Maybe Text
    , publicUpcomingEventVenueName :: Maybe Text
    , publicUpcomingEventCity :: Maybe Text
    , publicUpcomingEventPriceCents :: Maybe Int
    , publicUpcomingEventCurrency :: Maybe Text
    , publicUpcomingEventTicketUrl :: Maybe Text
    , publicUpcomingEventImageUrl :: Maybe Text
    , publicUpcomingEventWorkflowStateCode :: Text
    , -- Lowest price among ticket tiers that are on sale and in stock right now.
      -- Absent when nothing is on sale, or when tiers use different currencies.
      publicUpcomingEventTicketFromPriceCents :: Maybe Int
    , publicUpcomingEventTicketCurrency :: Maybe Text
    , -- True only when tiers are on sale and none has inventory left.
      publicUpcomingEventTicketsSoldOut :: Bool
    }
    deriving (Show, Eq, Generic)
instance ToJSON PublicUpcomingEventDTO

data RecentMomentDTO = RecentMomentDTO
    { recentEventId :: Text
    , recentEventTitle :: Text
    , recentMomentId :: Text
    , recentPublishedAt :: UTCTime
    , recentMomentCount :: Int
    , recentPreviewKind :: Text
    , recentPreviewUrl :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON RecentMomentDTO

data EventMetadataUpdateDTO = EventMetadataUpdateDTO
    { emuTicketUrl :: NullableFieldUpdate Text
    , emuImageUrl :: NullableFieldUpdate Text
    , emuIsPublic :: NullableFieldUpdate Bool
    , emuCurrency :: NullableFieldUpdate Text
    , emuBudgetCents :: NullableFieldUpdate Int
    }
    deriving (Show, Eq, Generic)

data EventUpdateDTO = EventUpdateDTO
    { eudEvent :: EventDTO
    , eudWorkflowStateIdUpdate :: NullableFieldUpdate Text
    , eudMetadataUpdate :: EventMetadataUpdateDTO
    }
    deriving (Show, Eq, Generic)

instance FromJSON EventUpdateDTO where
    parseJSON value@(Object o) = do
        rejectUnknownObjectFields "EventUpdateDTO" eventUpdateAllowedKeys o
        EventUpdateDTO
            <$> parseJSON value
            <*> (nullableFieldFromParsed <$> (o .:! "eventWorkflowStateId"))
            <*> ( EventMetadataUpdateDTO
                    <$> (nullableFieldFromParsed <$> (o .:! "eventTicketUrl"))
                    <*> (nullableFieldFromParsed <$> (o .:! "eventImageUrl"))
                    <*> (nullableFieldFromParsed <$> (o .:! "eventIsPublic"))
                    <*> (nullableFieldFromParsed <$> (o .:! "eventCurrency"))
                    <*> (nullableFieldFromParsed <$> (o .:! "eventBudgetCents"))
                )
    parseJSON _ = fail "EventUpdateDTO must be an object"

eventUpdateAllowedKeys :: [Text]
eventUpdateAllowedKeys =
    [ "eventId"
    , "eventOrganizerPartyId"
    , "eventTitle"
    , "eventDescription"
    , "eventStart"
    , "eventEnd"
    , "eventTimezone"
    , "eventVenueId"
    , "eventPriceCents"
    , "eventCapacity"
    , "eventTicketUrl"
    , "eventImageUrl"
    , "eventIsPublic"
    , "eventTypeId"
    , "eventWorkflowStateId"
    , "eventWorkflowStateCode"
    , "eventWorkflowStateNameEs"
    , "eventWorkflowStateNameEn"
    , "eventPublicListable"
    , "eventRsvpEligible"
    , "eventTicketPurchaseEnabled"
    , "eventCurrency"
    , "eventBudgetCents"
    , "eventCreatedAt"
    , "eventUpdatedAt"
    , "eventArtists"
    ]

data RsvpDTO = RsvpDTO
    { rsvpEventId :: Text
    , rsvpStatus :: Text -- accepted | maybe | declined
    , rsvpShowOnProfile :: Bool
    , rsvpCreatedAt :: Maybe UTCTime
    , rsvpUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpDTO

data RsvpCreateDTO = RsvpCreateDTO
    { rsvpStatus :: Text -- accepted | maybe | declined
    , rsvpShowOnProfile :: Bool
    }
    deriving (Show, Eq, Generic)
instance FromJSON RsvpCreateDTO where
    parseJSON = withObject "RsvpCreateDTO" $ \o -> do
        rejectUnknownObjectFields
            "RsvpCreateDTO"
            [ "rsvpStatus"
            , "rsvpShowOnProfile"
            ]
            o
        status <- o .: "rsvpStatus" >>= normalizeRsvpStatusText
        showOnProfile <- o .: "rsvpShowOnProfile"
        pure (RsvpCreateDTO status showOnProfile)

instance FromJSON RsvpDTO

normalizeRsvpStatusText :: Text -> Parser Text
normalizeRsvpStatusText rawStatus =
    case T.toLower (T.strip rawStatus) of
        "accepted" -> pure "accepted"
        "declined" -> pure "declined"
        "maybe" -> pure "maybe"
        _ -> fail "rsvpStatus must be one of: accepted, declined, maybe"

data RsvpSummaryDTO = RsvpSummaryDTO
    { rsvpAcceptedCount :: Int
    , rsvpMaybeCount :: Int
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpSummaryDTO

data RsvpFeedItemDTO = RsvpFeedItemDTO
    { feedItemType :: Text
    , feedEventId :: Text
    , feedStatus :: Text
    , feedShowOnProfile :: Bool
    , feedEventTitle :: Text
    , feedEventStart :: UTCTime
    , feedEventTimezone :: Maybe Text
    , feedEventImageUrl :: Maybe Text
    , feedVenueName :: Maybe Text
    , feedCity :: Maybe Text
    , feedWorkflowStateCode :: Text
    , feedActionAt :: UTCTime
    , feedCanonicalUrl :: Text
    , feedCanEdit :: Bool
    , feedCanShare :: Bool
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpFeedItemDTO

data RsvpFeedPageDTO = RsvpFeedPageDTO
    { feedItems :: [RsvpFeedItemDTO]
    , feedNextCursor :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpFeedPageDTO

data RsvpAdminDTO = RsvpAdminDTO
    { adminRsvpId :: Text
    , adminRsvpPartyId :: Text
    , adminRsvpStatus :: Text
    , adminRsvpShowOnProfile :: Bool
    , adminRsvpCreatedAt :: UTCTime
    , adminRsvpUpdatedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpAdminDTO

data RsvpAdminPageDTO = RsvpAdminPageDTO
    { adminRsvpItems :: [RsvpAdminDTO]
    , adminRsvpNextCursor :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON RsvpAdminPageDTO

data InvitationDTO = InvitationDTO
    { invitationId :: Maybe Text
    , invitationEventId :: Maybe Text
    , invitationFromPartyId :: Maybe Text
    , invitationToPartyId :: Text
    , invitationStatus :: Maybe Text
    , invitationMessage :: Maybe Text
    , invitationCreatedAt :: Maybe UTCTime
    , invitationUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON InvitationDTO
instance FromJSON InvitationDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data InvitationUpdateDTO = InvitationUpdateDTO
    { iudInvitation :: InvitationDTO
    , iudMessageUpdate :: NullableFieldUpdate Text
    }
    deriving (Show, Eq, Generic)

instance FromJSON InvitationUpdateDTO where
    parseJSON value@(Object o) = do
        rejectUnknownObjectFields "InvitationUpdateDTO" invitationUpdateAllowedKeys o
        InvitationUpdateDTO
            <$> parseJSON value
            <*> (nullableFieldFromParsed <$> (o .:! "invitationMessage"))
    parseJSON _ = fail "InvitationUpdateDTO must be an object"

invitationUpdateAllowedKeys :: [Text]
invitationUpdateAllowedKeys =
    [ "invitationId"
    , "invitationEventId"
    , "invitationFromPartyId"
    , "invitationToPartyId"
    , "invitationStatus"
    , "invitationMessage"
    , "invitationCreatedAt"
    , "invitationUpdatedAt"
    ]

data EventMomentReactionDTO = EventMomentReactionDTO
    { emrReactionTypeId :: Text
    , emrReactionCode :: Text
    , emrReactionNameEs :: Text
    , emrReactionNameEn :: Text
    , emrReactionEmoji :: Text
    , emrPartyId :: Maybe Text
    , emrCreatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentReactionDTO
instance FromJSON EventMomentReactionDTO

data EventMomentCommentDTO = EventMomentCommentDTO
    { emcId :: Maybe Text
    , emcMomentId :: Maybe Text
    , emcAuthorPartyId :: Maybe Text
    , emcAuthorName :: Text
    , emcBody :: Text
    , emcCreatedAt :: Maybe UTCTime
    , emcUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentCommentDTO
instance FromJSON EventMomentCommentDTO

data EventMomentDTO = EventMomentDTO
    { emId :: Maybe Text
    , emEventId :: Maybe Text
    , emAuthorPartyId :: Maybe Text
    , emAuthorName :: Text
    , emCaption :: Maybe Text
    , emMediaUrl :: Text
    , emMediaType :: Text
    , emMediaWidth :: Maybe Int
    , emMediaHeight :: Maybe Int
    , emMediaDurationMs :: Maybe Int
    , emCreatedAt :: Maybe UTCTime
    , emUpdatedAt :: Maybe UTCTime
    , emReactions :: [EventMomentReactionDTO]
    , emComments :: [EventMomentCommentDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentDTO
instance FromJSON EventMomentDTO

data EventMomentCreateDTO = EventMomentCreateDTO
    { emCreateAuthorName :: Maybe Text
    , emCreateCaption :: Maybe Text
    , emCreateMediaUrl :: Text
    , emCreateMediaType :: Text
    , emCreateMediaWidth :: Maybe Int
    , emCreateMediaHeight :: Maybe Int
    , emCreateMediaDurationMs :: Maybe Int
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentCreateDTO
instance FromJSON EventMomentCreateDTO where
    parseJSON = withObject "EventMomentCreateDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventMomentCreateDTO"
            [ "emCreateAuthorName"
            , "emCreateCaption"
            , "emCreateMediaUrl"
            , "emCreateMediaType"
            , "emCreateMediaWidth"
            , "emCreateMediaHeight"
            , "emCreateMediaDurationMs"
            ]
            o
        rejectNullObjectFields
            [ "emCreateAuthorName"
            , "emCreateCaption"
            , "emCreateMediaWidth"
            , "emCreateMediaHeight"
            , "emCreateMediaDurationMs"
            ]
            o
        mediaType <-
            o .: "emCreateMediaType"
                >>= normalizeMomentCreateMediaType
        mediaUrl <- if mediaType == "text"
            then do
                url <- o .:? "emCreateMediaUrl" .!= ""
                if T.null (T.strip url) then pure "" else fail "Text memories cannot contain a media URL"
            else o .: "emCreateMediaUrl" >>= normalizeRequiredText "emCreateMediaUrl"
        mediaWidth <-
            o .:? "emCreateMediaWidth"
                >>= validateOptionalPositiveInt "emCreateMediaWidth"
        mediaHeight <-
            o .:? "emCreateMediaHeight"
                >>= validateOptionalPositiveInt "emCreateMediaHeight"
        mediaDurationMs <-
            o .:? "emCreateMediaDurationMs"
                >>= validateOptionalNonNegativeInt "emCreateMediaDurationMs"
        EventMomentCreateDTO
            <$> o .:? "emCreateAuthorName"
            <*> o .:? "emCreateCaption"
            <*> pure mediaUrl
            <*> pure mediaType
            <*> pure mediaWidth
            <*> pure mediaHeight
            <*> pure mediaDurationMs

normalizeRequiredText :: String -> Text -> Parser Text
normalizeRequiredText fieldName rawValue =
    let trimmed = T.strip rawValue
     in if T.null trimmed
            then fail (fieldName <> " must not be blank")
            else pure trimmed

normalizeOptionalText :: Maybe Text -> Parser (Maybe Text)
normalizeOptionalText Nothing = pure Nothing
normalizeOptionalText (Just rawValue) =
    let trimmed = T.strip rawValue
     in pure (if T.null trimmed then Nothing else Just trimmed)

normalizeMomentCreateMediaType :: Text -> Parser Text
normalizeMomentCreateMediaType rawValue =
    case T.toLower (T.strip rawValue) of
        "image" -> pure "image"
        "photo" -> pure "image"
        "picture" -> pure "image"
        "video" -> pure "video"
        "clip" -> pure "video"
        "audio" -> pure "audio"
        "text" -> pure "text"
        _ -> fail "emCreateMediaType must be one of: image, video, audio, text"

validateOptionalPositiveInt :: String -> Maybe Int -> Parser (Maybe Int)
validateOptionalPositiveInt _ Nothing = pure Nothing
validateOptionalPositiveInt fieldName (Just value)
    | value > 0 = pure (Just value)
    | otherwise = fail (fieldName <> " must be greater than 0")

validateOptionalNonNegativeInt :: String -> Maybe Int -> Parser (Maybe Int)
validateOptionalNonNegativeInt _ Nothing = pure Nothing
validateOptionalNonNegativeInt fieldName (Just value)
    | value >= 0 = pure (Just value)
    | otherwise = fail (fieldName <> " must be greater than or equal to 0")

data EventMomentEditDTO = EventMomentEditDTO
    { emeCaption :: Text
    , emeExpectedUpdatedAt :: UTCTime
    } deriving (Show, Eq, Generic)
instance ToJSON EventMomentEditDTO
instance FromJSON EventMomentEditDTO where
    parseJSON = withObject "EventMomentEditDTO" $ \o -> do
        rejectUnknownObjectFields "EventMomentEditDTO" ["emeCaption", "emeExpectedUpdatedAt"] o
        EventMomentEditDTO <$> o .: "emeCaption" <*> o .: "emeExpectedUpdatedAt"

data EventMomentReactionRequestDTO = EventMomentReactionRequestDTO
    { emrrReactionTypeId :: Text
    , emrrActive :: Maybe Bool
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentReactionRequestDTO
instance FromJSON EventMomentReactionRequestDTO where
    parseJSON = withObject "EventMomentReactionRequestDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventMomentReactionRequestDTO"
            [ "emrrReactionTypeId"
            , "emrrActive"
            ]
            o
        rawReactionTypeId <- o .: "emrrReactionTypeId"
        reactionTypeId <-
            maybe
                (fail "emrrReactionTypeId must be a canonical UUID")
                (pure . UUID.toText)
                (UUID.fromText (T.strip rawReactionTypeId))
        EventMomentReactionRequestDTO reactionTypeId <$> o .:? "emrrActive"

data EventMomentCommentCreateDTO = EventMomentCommentCreateDTO
    { emccAuthorName :: Maybe Text
    , emccBody :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventMomentCommentCreateDTO
instance FromJSON EventMomentCommentCreateDTO where
    parseJSON = withObject "EventMomentCommentCreateDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventMomentCommentCreateDTO"
            [ "emccAuthorName"
            , "emccBody"
            ]
            o
        EventMomentCommentCreateDTO
            <$> o .:? "emccAuthorName"
            <*> o .: "emccBody"

data EventLiveBroadcastDTO = EventLiveBroadcastDTO
    { elbId :: Maybe Text
    , elbEventId :: Maybe Text
    , elbArtistId :: Text
    , elbArtistName :: Text
    , elbBroadcasterName :: Text
    , elbBroadcasterPartyId :: Maybe Text
    , elbTitle :: Text
    , elbDescription :: Maybe Text
    , elbStatus :: Text
    , elbPlaybackUrl :: Maybe Text
    , elbIngestUrl :: Maybe Text
    , elbWhipUrl :: Maybe Text
    , elbStreamKey :: Maybe Text
    , elbViewerCount :: Int
    , elbStartedAt :: Maybe UTCTime
    , elbEndedAt :: Maybe UTCTime
    , elbLastHeartbeatAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLiveBroadcastDTO
instance FromJSON EventLiveBroadcastDTO

data EventLiveBroadcastCreateDTO = EventLiveBroadcastCreateDTO
    { elbCreateArtistId :: Text
    , elbCreateArtistName :: Maybe Text
    , elbCreateBroadcasterName :: Maybe Text
    , elbCreateBroadcasterPartyId :: Maybe Text
    , elbCreateTitle :: Maybe Text
    , elbCreateDescription :: Maybe Text
    , elbCreateQuality :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLiveBroadcastCreateDTO
instance FromJSON EventLiveBroadcastCreateDTO where
    parseJSON = withObject "EventLiveBroadcastCreateDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventLiveBroadcastCreateDTO"
            [ "elbCreateArtistId"
            , "elbCreateArtistName"
            , "elbCreateBroadcasterName"
            , "elbCreateBroadcasterPartyId"
            , "elbCreateTitle"
            , "elbCreateDescription"
            , "elbCreateQuality"
            ]
            o
        rejectNullObjectFields
            [ "elbCreateArtistName"
            , "elbCreateBroadcasterName"
            , "elbCreateBroadcasterPartyId"
            , "elbCreateTitle"
            , "elbCreateDescription"
            , "elbCreateQuality"
            ]
            o
        artistName <- o .:? "elbCreateArtistName" >>= normalizeOptionalText
        broadcasterName <- o .:? "elbCreateBroadcasterName" >>= normalizeOptionalText
        broadcasterPartyId <- o .:? "elbCreateBroadcasterPartyId" >>= normalizeOptionalText
        title <- o .:? "elbCreateTitle" >>= normalizeOptionalText
        description <- o .:? "elbCreateDescription" >>= normalizeOptionalText
        quality <- o .:? "elbCreateQuality" >>= normalizeOptionalText
        EventLiveBroadcastCreateDTO
            <$> (o .: "elbCreateArtistId" >>= normalizeRequiredText "elbCreateArtistId")
            <*> pure artistName
            <*> pure broadcasterName
            <*> pure broadcasterPartyId
            <*> pure title
            <*> pure description
            <*> pure quality

data EventLiveBroadcastEndDTO = EventLiveBroadcastEndDTO
    { elbEndBroadcasterPartyId :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLiveBroadcastEndDTO
instance FromJSON EventLiveBroadcastEndDTO where
    parseJSON = withObject "EventLiveBroadcastEndDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventLiveBroadcastEndDTO"
            [ "elbEndBroadcasterPartyId"
            ]
            o
        rejectNullObjectFields
            [ "elbEndBroadcasterPartyId"
            ]
            o
        EventLiveBroadcastEndDTO
            <$> (o .:? "elbEndBroadcasterPartyId" >>= normalizeOptionalText)

data EventLiveBroadcastHeartbeatDTO = EventLiveBroadcastHeartbeatDTO
    { elbhViewerDelta :: Maybe Int
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLiveBroadcastHeartbeatDTO
instance FromJSON EventLiveBroadcastHeartbeatDTO where
    parseJSON = withObject "EventLiveBroadcastHeartbeatDTO" $ \o -> do
        rejectUnknownObjectFields
            "EventLiveBroadcastHeartbeatDTO"
            [ "elbhViewerDelta"
            ]
            o
        rejectNullObjectFields
            [ "elbhViewerDelta"
            ]
            o
        EventLiveBroadcastHeartbeatDTO
            <$> o .:? "elbhViewerDelta"

data TicketTierDTO = TicketTierDTO
    { ticketTierId :: Maybe Text
    , ticketTierEventId :: Maybe Text
    , ticketTierCode :: Text
    , ticketTierName :: Text
    , ticketTierDescription :: Maybe Text
    , ticketTierPriceCents :: Int
    , ticketTierCurrency :: Text
    , ticketTierQuantityTotal :: Int
    , ticketTierQuantitySold :: Int
    , ticketTierSalesStart :: Maybe UTCTime
    , ticketTierSalesEnd :: Maybe UTCTime
    , ticketTierActive :: Bool
    , ticketTierPosition :: Maybe Int
    , ticketTierRequiresRecordingConsent :: Maybe Bool
    -- ^ Buyers must accept recording consent. Omitted on update keeps the stored value.
    }
    deriving (Show, Eq, Generic)
instance ToJSON TicketTierDTO
instance FromJSON TicketTierDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data TicketPurchaseRequestDTO = TicketPurchaseRequestDTO
    { ticketPurchaseTierId :: Text
    , ticketPurchaseQuantity :: Int
    , ticketPurchaseBuyerPartyId :: Maybe Text
    , ticketPurchaseBuyerName :: Maybe Text
    , ticketPurchaseBuyerEmail :: Maybe Text
    }
    deriving (Show, Eq, Generic)

maxTicketPurchaseQuantity :: Int
maxTicketPurchaseQuantity = 100

instance ToJSON TicketPurchaseRequestDTO
instance FromJSON TicketPurchaseRequestDTO where
    parseJSON = withObject "TicketPurchaseRequestDTO" $ \o -> do
        rejectUnknownObjectFields
            "TicketPurchaseRequestDTO"
            [ "ticketPurchaseTierId"
            , "ticketPurchaseQuantity"
            , "ticketPurchaseBuyerPartyId"
            , "ticketPurchaseBuyerName"
            , "ticketPurchaseBuyerEmail"
            ]
            o
        parseTicketPurchaseRequestObject o

parseTicketPurchaseRequestObject :: Object -> Parser TicketPurchaseRequestDTO
parseTicketPurchaseRequestObject o = do
    rejectNullObjectFields
        [ "ticketPurchaseBuyerPartyId"
        , "ticketPurchaseBuyerName"
        , "ticketPurchaseBuyerEmail"
        ]
        o
    tierId <-
        o .: "ticketPurchaseTierId"
            >>= normalizePositiveIdText "ticketPurchaseTierId"
    quantity <- o .: "ticketPurchaseQuantity"
    if quantity <= (0 :: Int)
        then fail "ticketPurchaseQuantity must be greater than 0"
        else
            if quantity > maxTicketPurchaseQuantity
                then fail "ticketPurchaseQuantity exceeds the per-order limit"
                else
                    TicketPurchaseRequestDTO tierId quantity
                        <$> o .:? "ticketPurchaseBuyerPartyId"
                        <*> o .:? "ticketPurchaseBuyerName"
                        <*> o .:? "ticketPurchaseBuyerEmail"

normalizePositiveIdText :: String -> Text -> Parser Text
normalizePositiveIdText fieldName rawValue =
    let trimmed = T.strip rawValue
     in if T.null trimmed || not (T.all isAsciiDigitText trimmed)
            then fail (fieldName <> " must be a positive integer")
            else case readMaybe (T.unpack trimmed) :: Maybe Int64 of
                Just value | value > 0 -> pure (T.pack (show value))
                _ -> fail (fieldName <> " must be a positive integer")

isAsciiDigitText :: Char -> Bool
isAsciiDigitText ch =
    ch >= '0' && ch <= '9'

data TicketOrderStatusUpdateDTO = TicketOrderStatusUpdateDTO
    { ticketOrderStatus :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON TicketOrderStatusUpdateDTO
instance FromJSON TicketOrderStatusUpdateDTO where
    parseJSON = withObject "TicketOrderStatusUpdateDTO" $ \o -> do
        rejectUnknownObjectFields
            "TicketOrderStatusUpdateDTO"
            [ "ticketOrderStatus"
            ]
            o
        rawStatus <- o .: "ticketOrderStatus"
        normalizedStatus <- normalizeTicketOrderStatusUpdate rawStatus
        pure (TicketOrderStatusUpdateDTO normalizedStatus)

normalizeTicketOrderStatusUpdate :: Text -> Parser Text
normalizeTicketOrderStatusUpdate rawStatus =
    case T.toLower (T.strip rawStatus) of
        "paid" -> pure "paid"
        "cancelled" -> pure "cancelled"
        "canceled" -> pure "cancelled"
        "refunded" -> pure "refunded"
        _ -> fail "ticketOrderStatus must be one of: paid, cancelled, refunded"

data TicketCheckInRequestDTO = TicketCheckInRequestDTO
    { ticketCheckInTicketId :: Maybe Text
    , ticketCheckInTicketCode :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON TicketCheckInRequestDTO
instance FromJSON TicketCheckInRequestDTO where
    parseJSON = withObject "TicketCheckInRequestDTO" $ \o -> do
        rejectUnknownObjectFields
            "TicketCheckInRequestDTO"
            [ "ticketCheckInTicketId"
            , "ticketCheckInTicketCode"
            ]
            o
        rejectNullObjectFields
            [ "ticketCheckInTicketId"
            , "ticketCheckInTicketCode"
            ]
            o
        ticketId <-
            o .:? "ticketCheckInTicketId"
                >>= traverse (normalizeTicketCheckInLookupField "ticketCheckInTicketId")
        ticketCode <-
            o .:? "ticketCheckInTicketCode"
                >>= traverse (normalizeTicketCheckInLookupField "ticketCheckInTicketCode")
        case (ticketId, ticketCode) of
            (Just _, Just _) ->
                fail "TicketCheckInRequestDTO requires exactly one ticket lookup field"
            (Nothing, Nothing) ->
                fail "TicketCheckInRequestDTO requires ticketCheckInTicketId or ticketCheckInTicketCode"
            _ ->
                pure (TicketCheckInRequestDTO ticketId ticketCode)

normalizeTicketCheckInLookupField :: String -> Text -> Parser Text
normalizeTicketCheckInLookupField fieldName rawValue =
    let trimmed = T.strip rawValue
     in if T.null trimmed
            then fail (fieldName <> " must not be blank")
            else pure trimmed

data TicketDTO = TicketDTO
    { ticketId :: Maybe Text
    , ticketEventId :: Maybe Text
    , ticketTierId :: Maybe Text
    , ticketOrderId :: Maybe Text
    , ticketCode :: Text
    , ticketStatus :: Text
    , ticketHolderName :: Maybe Text
    , ticketHolderEmail :: Maybe Text
    , ticketCheckedInAt :: Maybe UTCTime
    , ticketCreatedAt :: Maybe UTCTime
    , ticketUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON TicketDTO
instance FromJSON TicketDTO

data TicketOrderDTO = TicketOrderDTO
    { ticketOrderId :: Maybe Text
    , ticketOrderEventId :: Maybe Text
    , ticketOrderTierId :: Maybe Text
    , ticketOrderBuyerPartyId :: Maybe Text
    , ticketOrderBuyerName :: Maybe Text
    , ticketOrderBuyerEmail :: Maybe Text
    , ticketOrderQuantity :: Int
    , ticketOrderFaceValueCents :: Int
    , ticketOrderBuyerPlatformFeeCents :: Int
    , ticketOrderOrganizerPlatformFeeCents :: Int
    , ticketOrderAmountCents :: Int
    , ticketOrderCurrency :: Text
    , ticketOrderStatusValue :: Text
    , ticketOrderPurchasedAt :: Maybe UTCTime
    , ticketOrderCreatedAt :: Maybe UTCTime
    , ticketOrderUpdatedAt :: Maybe UTCTime
    , ticketOrderTickets :: [TicketDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON TicketOrderDTO
instance FromJSON TicketOrderDTO

-- =============================================================================
-- PROMO CODES
-- =============================================================================

data PromoCodeDTO = PromoCodeDTO
    { promoCodeId :: Maybe Text
    , promoCodeEventId :: Maybe Text
    , promoCodeCode :: Text
    , promoCodeDescription :: Maybe Text
    , promoCodeDiscountType :: Text
    , promoCodeDiscountValue :: Int
    , promoCodeCurrency :: Text
    , promoCodeMaxRedemptions :: Maybe Int
    , promoCodeCurrentRedemptions :: Int
    , promoCodeValidFrom :: Maybe UTCTime
    , promoCodeValidUntil :: Maybe UTCTime
    , promoCodeTierIds :: Maybe [Text]
    , promoCodeMinPurchaseAmountCents :: Maybe Int
    , promoCodeIsActive :: Bool
    , promoCodeCreatedAt :: Maybe UTCTime
    , promoCodeUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON PromoCodeDTO
instance FromJSON PromoCodeDTO where
    parseJSON = withObject "PromoCodeDTO" $ \o -> do
        rejectUnknownObjectFields "PromoCodeDTO" promoCodeAllowedKeys o
        code <- o .: "promoCodeCode" >>= validatePromoCode
        discountType <- o .: "promoCodeDiscountType" >>= validateDiscountType
        discountValue <- o .: "promoCodeDiscountValue"
        validatedValue <- validateDiscountValue discountType discountValue
        PromoCodeDTO
            <$> o .:? "promoCodeId"
            <*> o .:? "promoCodeEventId"
            <*> pure code
            <*> o .:? "promoCodeDescription"
            <*> pure discountType
            <*> pure validatedValue
            <*> (o .:? "promoCodeCurrency" .!= "USD")
            <*> o .:? "promoCodeMaxRedemptions"
            <*> (o .:? "promoCodeCurrentRedemptions" .!= 0)
            <*> o .:? "promoCodeValidFrom"
            <*> o .:? "promoCodeValidUntil"
            <*> o .:? "promoCodeTierIds"
            <*> o .:? "promoCodeMinPurchaseAmountCents"
            <*> (o .:? "promoCodeIsActive" .!= True)
            <*> o .:? "promoCodeCreatedAt"
            <*> o .:? "promoCodeUpdatedAt"

promoCodeAllowedKeys :: [Text]
promoCodeAllowedKeys =
    [ "promoCodeId"
    , "promoCodeEventId"
    , "promoCodeCode"
    , "promoCodeDescription"
    , "promoCodeDiscountType"
    , "promoCodeDiscountValue"
    , "promoCodeCurrency"
    , "promoCodeMaxRedemptions"
    , "promoCodeCurrentRedemptions"
    , "promoCodeValidFrom"
    , "promoCodeValidUntil"
    , "promoCodeTierIds"
    , "promoCodeMinPurchaseAmountCents"
    , "promoCodeIsActive"
    , "promoCodeCreatedAt"
    , "promoCodeUpdatedAt"
    ]

validatePromoCode :: Text -> Parser Text
validatePromoCode rawCode =
    let code = T.toUpper (T.strip rawCode)
     in if T.null code
            then fail "Promo code must not be empty"
            else
                if T.length code > 50
                    then fail "Promo code must be 50 characters or fewer"
                    else
                        if not (T.all isValidPromoChar code)
                            then fail "Promo code must contain only letters, numbers, and hyphens"
                            else pure code
  where
    isValidPromoChar c = (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-'

validateDiscountType :: Text -> Parser Text
validateDiscountType rawType =
    case T.toLower (T.strip rawType) of
        "percentage" -> pure "percentage"
        "fixed_amount" -> pure "fixed_amount"
        "fixed" -> pure "fixed_amount"
        _ -> fail "Discount type must be 'percentage' or 'fixed_amount'"

validateDiscountValue :: Text -> Int -> Parser Int
validateDiscountValue discountType value
    | value < 0 = fail "Discount value must be non-negative"
    | discountType == "percentage" && value > 10000 =
        fail "Percentage discount cannot exceed 100% (10000 basis points)"
    | otherwise = pure value

data TicketPurchaseWithPromoDTO = TicketPurchaseWithPromoDTO
    { tpwpPurchase :: TicketPurchaseRequestDTO
    , tpwpPromoCode :: Maybe Text
    , tpwpMobileSdkStripeVersion :: Maybe Text
    , tpwpIdempotencyKey :: Maybe Text
    -- ^ When present, signals the request originates from a mobile PaymentSheet
    -- and carries the Stripe-Version the mobile SDK was built against. The server
    -- creates an attached Customer + ephemeral key and returns 'spiPaymentSheet'.
    , tpwpAcceptedTermsVersion :: Maybe Text
    -- ^ Terms version of the event's approved ticket policy that the buyer accepted.
    , tpwpRecordingConsentVersion :: Maybe Text
    -- ^ Recording consent version the buyer accepted; required by tiers that need it.
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketPurchaseWithPromoDTO where
    toJSON TicketPurchaseWithPromoDTO{..} =
        object
            [ "ticketPurchaseTierId" .= ticketPurchaseTierId tpwpPurchase
            , "ticketPurchaseQuantity" .= ticketPurchaseQuantity tpwpPurchase
            , "ticketPurchaseBuyerPartyId" .= ticketPurchaseBuyerPartyId tpwpPurchase
            , "ticketPurchaseBuyerName" .= ticketPurchaseBuyerName tpwpPurchase
            , "ticketPurchaseBuyerEmail" .= ticketPurchaseBuyerEmail tpwpPurchase
            , "ticketPurchasePromoCode" .= tpwpPromoCode
            , "ticketPurchaseMobileSdkStripeVersion" .= tpwpMobileSdkStripeVersion
            , "ticketPurchaseIdempotencyKey" .= tpwpIdempotencyKey
            , "ticketPurchaseAcceptedTermsVersion" .= tpwpAcceptedTermsVersion
            , "ticketPurchaseRecordingConsentVersion" .= tpwpRecordingConsentVersion
            ]

instance FromJSON TicketPurchaseWithPromoDTO where
    parseJSON (Object o) = do
        rejectUnknownObjectFields "TicketPurchaseWithPromoDTO" ticketPurchaseWithPromoKeys o
        purchase <- parseTicketPurchaseRequestObject o
        promoCode <- o .:? "ticketPurchasePromoCode" >>= traverse validateOptionalPromoCode
        mobileSdkVer <-
            o .:? "ticketPurchaseMobileSdkStripeVersion"
                >>= traverse validateOptionalStripeVersion
        idempotencyKey <-
            o .:? "ticketPurchaseIdempotencyKey"
                >>= traverse validateTicketPurchaseIdempotencyKey
        acceptedTermsVersion <-
            o .:? "ticketPurchaseAcceptedTermsVersion"
                >>= traverse (validateTicketPurchaseAcceptedVersion "ticketPurchaseAcceptedTermsVersion")
        recordingConsentVersion <-
            o .:? "ticketPurchaseRecordingConsentVersion"
                >>= traverse (validateTicketPurchaseAcceptedVersion "ticketPurchaseRecordingConsentVersion")
        pure $
            TicketPurchaseWithPromoDTO
                purchase
                promoCode
                mobileSdkVer
                idempotencyKey
                acceptedTermsVersion
                recordingConsentVersion
    parseJSON _ = fail "TicketPurchaseWithPromoDTO must be an object"

ticketPurchaseWithPromoKeys :: [Text]
ticketPurchaseWithPromoKeys =
    [ "ticketPurchaseTierId"
    , "ticketPurchaseQuantity"
    , "ticketPurchaseBuyerPartyId"
    , "ticketPurchaseBuyerName"
    , "ticketPurchaseBuyerEmail"
    , "ticketPurchasePromoCode"
    , "ticketPurchaseMobileSdkStripeVersion"
    , "ticketPurchaseIdempotencyKey"
    , "ticketPurchaseAcceptedTermsVersion"
    , "ticketPurchaseRecordingConsentVersion"
    ]

validateTicketPurchaseAcceptedVersion :: String -> Text -> Parser Text
validateTicketPurchaseAcceptedVersion fieldName rawVersion =
    let version = T.strip rawVersion
     in if T.null version || T.length version > 80
            then fail (fieldName <> " must be between 1 and 80 characters")
            else pure version

validateTicketPurchaseIdempotencyKey :: Text -> Parser Text
validateTicketPurchaseIdempotencyKey rawKey =
    let key = T.strip rawKey
     in if T.length key < 8 || T.length key > 128
            then fail "ticketPurchaseIdempotencyKey must be between 8 and 128 characters"
            else
                if T.any (\ch -> not (isAscii ch) || isControl ch || isSpace ch) key
                    then fail "ticketPurchaseIdempotencyKey must use visible ASCII characters without whitespace"
                    else pure key

{- | Reject empty/whitespace values; we use this as a feature flag for the
PaymentSheet branch so it must be unambiguous when set.
-}
validateOptionalStripeVersion :: Text -> Parser Text
validateOptionalStripeVersion ver =
    let trimmed = T.strip ver
     in if T.null trimmed
            then fail "ticketPurchaseMobileSdkStripeVersion must not be blank if provided"
            else pure trimmed

validateOptionalPromoCode :: Text -> Parser Text
validateOptionalPromoCode code =
    if T.null (T.strip code)
        then fail "Promo code must not be blank if provided"
        else validatePromoCode code

-- =============================================================================
-- REFUNDS
-- =============================================================================

data RefundRequestDTO = RefundRequestDTO
    { refundRequestReason :: Maybe Text
    , refundRequestAmountCents :: Maybe Int
    }
    deriving (Show, Eq, Generic)

instance ToJSON RefundRequestDTO
instance FromJSON RefundRequestDTO where
    parseJSON = withObject "RefundRequestDTO" $ \o -> do
        rejectUnknownObjectFields "RefundRequestDTO" refundRequestAllowedKeys o
        RefundRequestDTO
            <$> o .:? "refundRequestReason"
            <*> o .:? "refundRequestAmountCents"

refundRequestAllowedKeys :: [Text]
refundRequestAllowedKeys =
    [ "refundRequestReason"
    , "refundRequestAmountCents"
    ]

data RefundDTO = RefundDTO
    { refundId :: Maybe Text
    , refundOrderId :: Text
    , refundRequestedByPartyId :: Maybe Text
    , refundReason :: Maybe Text
    , refundAmountCents :: Int
    , refundCurrency :: Text
    , refundStatus :: Text
    , refundApprovedByPartyId :: Maybe Text
    , refundApprovedAt :: Maybe UTCTime
    , refundRejectionReason :: Maybe Text
    , refundStripeRefundId :: Maybe Text
    , refundProcessedAt :: Maybe UTCTime
    , refundCreatedAt :: Maybe UTCTime
    , refundUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON RefundDTO
instance FromJSON RefundDTO

-- | One ticket refund request in the cross-event approval queue. The caller can
-- approve it only when they manage the event (organizer or strict admin), the
-- request is pending, and someone else requested it.
data RefundQueueItemDTO = RefundQueueItemDTO
    { rqiRefund :: RefundDTO
    , rqiEventId :: Text
    , rqiEventTitle :: Text
    , rqiBuyerName :: Maybe Text
    , rqiBuyerEmail :: Maybe Text
    , rqiRequestedByYou :: Bool
    , rqiCanApprove :: Bool
    }
    deriving (Show, Eq, Generic)

instance ToJSON RefundQueueItemDTO
instance FromJSON RefundQueueItemDTO

data RejectionReasonDTO = RejectionReasonDTO
    { rrReason :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON RejectionReasonDTO
instance FromJSON RejectionReasonDTO where
    parseJSON = withObject "RejectionReasonDTO" $ \o -> do
        rejectUnknownObjectFields "RejectionReasonDTO" ["rrReason"] o
        RejectionReasonDTO <$> o .: "rrReason"

-- | Staff view of a public ticket order paid by manual bank transfer.
data TicketManualPaymentDTO = TicketManualPaymentDTO
    { tmpOrderId :: Text
    , tmpPaymentReference :: Text
    , tmpBuyerName :: Maybe Text
    , tmpBuyerEmail :: Maybe Text
    , tmpQuantity :: Int
    , tmpAmountMinor :: Int
    , tmpCurrency :: Text
    , tmpEvidenceStatus :: Text
    , tmpCustomerReference :: Maybe Text
    , tmpHasReceipt :: Bool
    , tmpSubmittedAt :: Maybe UTCTime
    , tmpReviewedAt :: Maybe UTCTime
    , tmpReviewNotes :: Maybe Text
    , tmpCheckoutStatus :: Text
    , tmpHoldExpiresAt :: UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketManualPaymentDTO
instance FromJSON TicketManualPaymentDTO

-- | Bank reference of the money staff returned for a bank-transfer ticket order.
data BankRefundCompletionDTO = BankRefundCompletionDTO
    { brcReference :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON BankRefundCompletionDTO
instance FromJSON BankRefundCompletionDTO where
    parseJSON = withObject "BankRefundCompletionDTO" $ \o -> do
        rejectUnknownObjectFields "BankRefundCompletionDTO" ["brcReference"] o
        BankRefundCompletionDTO <$> o .: "brcReference"

-- | Staff view of the SRI electronic invoice for a paid ticket order.
data TicketTaxDocumentDTO = TicketTaxDocumentDTO
    { ttdId :: Text
    , ttdKind :: Text
    , ttdOrderId :: Text
    , ttdNumber :: Text
    , ttdStatus :: Text
    , ttdAmountMinor :: Int
    , ttdAccessKey :: Maybe Text
    , ttdAuthorizationNumber :: Maybe Text
    , ttdAuthorizedAt :: Maybe UTCTime
    , ttdLastError :: Maybe Text
    , ttdEnvironment :: Text
    , ttdCreatedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketTaxDocumentDTO
instance FromJSON TicketTaxDocumentDTO

data TicketManualPaymentReviewDTO = TicketManualPaymentReviewDTO
    { tmprAction :: Text
    , tmprNotes :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketManualPaymentReviewDTO
instance FromJSON TicketManualPaymentReviewDTO where
    parseJSON = withObject "TicketManualPaymentReviewDTO" $ \o -> do
        rejectUnknownObjectFields "TicketManualPaymentReviewDTO" ["tmprAction", "tmprNotes"] o
        TicketManualPaymentReviewDTO <$> o .: "tmprAction" <*> o .: "tmprNotes"

-- =============================================================================
-- TICKET TRANSFERS
-- =============================================================================

data TicketTransferCreateDTO = TicketTransferCreateDTO
    { ttcToEmail :: Text
    , ttcToName :: Maybe Text
    , ttcMessage :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketTransferCreateDTO
instance FromJSON TicketTransferCreateDTO where
    parseJSON = withObject "TicketTransferCreateDTO" $ \o -> do
        rejectUnknownObjectFields "TicketTransferCreateDTO" transferCreateAllowedKeys o
        email <- o .: "ttcToEmail" >>= validateTransferEmail
        TicketTransferCreateDTO email
            <$> o .:? "ttcToName"
            <*> o .:? "ttcMessage"

transferCreateAllowedKeys :: [Text]
transferCreateAllowedKeys =
    [ "ttcToEmail"
    , "ttcToName"
    , "ttcMessage"
    ]

validateTransferEmail :: Text -> Parser Text
validateTransferEmail raw =
    let trimmed = T.strip raw
     in if T.null trimmed
            then fail "Transfer recipient email is required"
            else
                if not ("@" `T.isInfixOf` trimmed)
                    then fail "Invalid email format"
                    else pure trimmed

data TicketTransferDTO = TicketTransferDTO
    { ttId :: Maybe Text
    , ttTicketId :: Text
    , ttFromPartyId :: Maybe Text
    , ttToEmail :: Text
    , ttToName :: Maybe Text
    , ttStatus :: Text
    , ttTransferCode :: Text
    , ttMessage :: Maybe Text
    , ttExpiresAt :: Maybe UTCTime
    , ttAcceptedAt :: Maybe UTCTime
    , ttCreatedAt :: Maybe UTCTime
    , ttUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketTransferDTO
instance FromJSON TicketTransferDTO

-- =============================================================================
-- WAITLIST
-- =============================================================================

data WaitlistJoinDTO = WaitlistJoinDTO
    { wjEmail :: Text
    , wjName :: Maybe Text
    , wjTierId :: Maybe Text
    , wjQuantity :: Int
    }
    deriving (Show, Eq, Generic)

instance ToJSON WaitlistJoinDTO
instance FromJSON WaitlistJoinDTO where
    parseJSON = withObject "WaitlistJoinDTO" $ \o -> do
        rejectUnknownObjectFields "WaitlistJoinDTO" waitlistJoinAllowedKeys o
        email <- o .: "wjEmail" >>= validateWaitlistEmail
        quantity <- o .:? "wjQuantity" .!= 1
        if quantity < 1 || quantity > 10
            then fail "Waitlist quantity must be between 1 and 10"
            else
                WaitlistJoinDTO email
                    <$> o .:? "wjName"
                    <*> o .:? "wjTierId"
                    <*> pure quantity

waitlistJoinAllowedKeys :: [Text]
waitlistJoinAllowedKeys =
    [ "wjEmail"
    , "wjName"
    , "wjTierId"
    , "wjQuantity"
    ]

validateWaitlistEmail :: Text -> Parser Text
validateWaitlistEmail raw =
    let trimmed = T.strip raw
     in if T.null trimmed
            then fail "Email is required"
            else
                if not ("@" `T.isInfixOf` trimmed)
                    then fail "Invalid email format"
                    else pure trimmed

data WaitlistEntryDTO = WaitlistEntryDTO
    { weId :: Maybe Text
    , weEventId :: Text
    , weTierId :: Maybe Text
    , weEmail :: Text
    , weName :: Maybe Text
    , weQuantity :: Int
    , weStatus :: Text
    , wePriority :: Int
    , weNotifiedAt :: Maybe UTCTime
    , weExpiresAt :: Maybe UTCTime
    , weConvertedOrderId :: Maybe Text
    , weCreatedAt :: Maybe UTCTime
    , weUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)

instance ToJSON WaitlistEntryDTO
instance FromJSON WaitlistEntryDTO

-- =============================================================================
-- STRIPE
-- =============================================================================

data StripePaymentIntentDTO = StripePaymentIntentDTO
    { spiClientSecret :: Text
    , spiOrderId :: Text
    , spiAmountCents :: Int
    , spiCurrency :: Text
    , spiPaymentSheet :: Maybe PaymentSheetParamsDTO
    , spiLookupToken :: Maybe Text
    -- ^ Present only when the request supplied @ticketPurchaseMobileSdkStripeVersion@.
    -- Carries the extra parameters mobile PaymentSheet needs (customer, ephemeral
    -- key, publishable key) so the client can call @initPaymentSheet@.
    }
    deriving (Show, Eq, Generic)

instance ToJSON StripePaymentIntentDTO
instance FromJSON StripePaymentIntentDTO

{- | Parameters mobile PaymentSheet ('@stripe/stripe-react-native') expects from
@initPaymentSheet({ customerId, customerEphemeralKeySecret, paymentIntentClientSecret })@.
@paymentIntentClientSecret@ is the same value as 'spiClientSecret'; we duplicate
it here so the mobile client only reads one object.
-}
data PaymentSheetParamsDTO = PaymentSheetParamsDTO
    { psCustomerId :: Text
    , psEphemeralKeySecret :: Text
    , psPaymentIntentClientSecret :: Text
    , psPublishableKey :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON PaymentSheetParamsDTO
instance FromJSON PaymentSheetParamsDTO

-- =============================================================================
-- QR CODES
-- =============================================================================

data TicketWithQRDTO = TicketWithQRDTO
    { twqTicket :: TicketDTO
    , twqQRData :: Text
    , twqQRImageUrl :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON TicketWithQRDTO
instance FromJSON TicketWithQRDTO

data EventBudgetLineDTO = EventBudgetLineDTO
    { eblId :: Maybe Text
    , eblEventId :: Maybe Text
    , eblCode :: Text
    , eblName :: Text
    , eblType :: Text
    , eblCategory :: Text
    , eblPlannedCents :: Int
    , eblActualCents :: Maybe Int
    , eblNotes :: Maybe Text
    , eblCreatedAt :: Maybe UTCTime
    , eblUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventBudgetLineDTO
instance FromJSON EventBudgetLineDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data EventFinanceEntryDTO = EventFinanceEntryDTO
    { efeId :: Maybe Text
    , efeEventId :: Maybe Text
    , efeBudgetLineId :: Maybe Text
    , efeDirection :: Text
    , efeSource :: Text
    , efeCategory :: Text
    , efeConcept :: Text
    , efeAmountCents :: Int
    , efeCurrency :: Text
    , efeStatus :: Text
    , efeExternalRef :: Maybe Text
    , efeNotes :: Maybe Text
    , efeOccurredAt :: UTCTime
    , efeRecordedByPartyId :: Maybe Text
    , efeCreatedAt :: Maybe UTCTime
    , efeUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventFinanceEntryDTO
instance FromJSON EventFinanceEntryDTO where
    parseJSON =
        genericParseJSON
            defaultOptions
                { rejectUnknownFields = True
                }

data EventFinanceSummaryDTO = EventFinanceSummaryDTO
    { efsEventId :: Text
    , efsCurrency :: Text
    , efsBudgetCents :: Maybe Int
    , efsPlannedIncomeCents :: Int
    , efsPlannedExpenseCents :: Int
    , efsActualIncomeCents :: Int
    , efsActualExpenseCents :: Int
    , efsNetCents :: Int
    , efsTicketPaidRevenueCents :: Int
    , efsTicketRefundedRevenueCents :: Int
    , efsTicketPendingRevenueCents :: Int
    , efsAccountsPayableCents :: Int
    , efsAccountsReceivableCents :: Int
    , efsContractCommittedCents :: Int
    , efsContractPaidCents :: Int
    , efsProcurementCommittedCents :: Int
    , efsProcurementPaidCents :: Int
    , efsAssetInvestmentCents :: Int
    , efsLiabilityBalanceCents :: Int
    , efsBudgetVarianceCents :: Maybe Int
    , efsBudgetUtilizationPct :: Maybe Double
    , efsGeneratedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventFinanceSummaryDTO
instance FromJSON EventFinanceSummaryDTO

data EventLogisticsSettingsDTO = EventLogisticsSettingsDTO
    { elsTimezone :: Text
    , elsDefaultTravelMode :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsSettingsDTO
instance FromJSON EventLogisticsSettingsDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventLogisticsMemberDTO = EventLogisticsMemberDTO
    { elmPartyId :: Text
    , elmDisplayName :: Maybe Text
    , elmEmail :: Maybe Text
    , elmRole :: Text
    , elmCreatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsMemberDTO
instance FromJSON EventLogisticsMemberDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

-- Delegated event administration. The organizer issues a single-use link;
-- the account that accepts it administers that one event.
data EventAdminMemberDTO = EventAdminMemberDTO
    { eamPartyId :: Text
    , eamDisplayName :: Maybe Text
    , eamGrantedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminMemberDTO
instance FromJSON EventAdminMemberDTO

data EventAdminInvitationDTO = EventAdminInvitationDTO
    { eaiId :: Text
    , eaiInviteeName :: Text
    , eaiStatus :: Text
    , eaiCreatedAt :: UTCTime
    , eaiExpiresAt :: UTCTime
    , eaiAcceptedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminInvitationDTO
instance FromJSON EventAdminInvitationDTO

data EventAdminRosterDTO = EventAdminRosterDTO
    { earAccess :: Text
    , earAdmins :: [EventAdminMemberDTO]
    , earInvitations :: [EventAdminInvitationDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminRosterDTO
instance FromJSON EventAdminRosterDTO

data EventAdminAccessDTO = EventAdminAccessDTO
    { eaaEventId :: Text
    , eaaAccess :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminAccessDTO
instance FromJSON EventAdminAccessDTO

newtype EventAdminInvitationCreateDTO = EventAdminInvitationCreateDTO
    { eaicInviteeName :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminInvitationCreateDTO
instance FromJSON EventAdminInvitationCreateDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

-- The raw token leaves the server once, in this response; only its digest is stored.
data EventAdminInvitationIssuedDTO = EventAdminInvitationIssuedDTO
    { eaisInvitation :: EventAdminInvitationDTO
    , eaisToken :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminInvitationIssuedDTO
instance FromJSON EventAdminInvitationIssuedDTO

newtype EventAdminInvitationTokenDTO = EventAdminInvitationTokenDTO
    { eaitToken :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminInvitationTokenDTO
instance FromJSON EventAdminInvitationTokenDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventAdminInvitationPreviewDTO = EventAdminInvitationPreviewDTO
    { eaipEventId :: Text
    , eaipEventTitle :: Text
    , eaipEventStart :: UTCTime
    , eaipInviteeName :: Text
    , eaipExpiresAt :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventAdminInvitationPreviewDTO
instance FromJSON EventAdminInvitationPreviewDTO

data EventCourtesyTicketDTO = EventCourtesyTicketDTO
    { ectTierId :: Text
    , ectQuantity :: Int
    , ectHolderName :: Text
    , ectHolderEmail :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventCourtesyTicketDTO
instance FromJSON EventCourtesyTicketDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

-- | EVT-TICKET-SALE-001: the commercial terms TDF applies to every paid
-- ticket sale it approves. The organizer sees them before asking.
data EventTicketSaleTermsDTO = EventTicketSaleTermsDTO
    { etstCurrency :: Text
    , etstBuyerFeeBps :: Int
    , etstOrganizerFeeBps :: Int
    , etstTaxBps :: Int
    , etstHoldMinutes :: Int
    , etstMaxTicketsPerOrder :: Int
    , etstRefundPolicy :: Text
    , etstTermsSummary :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventTicketSaleTermsDTO
instance FromJSON EventTicketSaleTermsDTO

-- | Where one event stands on paid ticket sales: @none@, @requested@,
-- @approved@ or @declined@.
data EventTicketSaleDTO = EventTicketSaleDTO
    { etsEventId :: Text
    , etsStatus :: Text
    , etsRequestId :: Maybe Text
    , etsRequestedAt :: Maybe UTCTime
    , etsDecidedAt :: Maybe UTCTime
    , etsCanRequest :: Bool
    , etsBlockedReason :: Maybe Text
    , etsCanDecide :: Bool
    , etsTerms :: EventTicketSaleTermsDTO
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventTicketSaleDTO
instance FromJSON EventTicketSaleDTO

data EventTicketSaleTierDTO = EventTicketSaleTierDTO
    { etstiName :: Text
    , etstiPriceCents :: Int
    , etstiCurrency :: Text
    , etstiQuantityTotal :: Int
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventTicketSaleTierDTO
instance FromJSON EventTicketSaleTierDTO

-- | One pending request in the strict administrators' review queue.
data EventTicketSaleRequestDTO = EventTicketSaleRequestDTO
    { etsrRequestId :: Text
    , etsrEventId :: Text
    , etsrEventTitle :: Text
    , etsrEventStartsAt :: UTCTime
    , etsrOrganizerName :: Maybe Text
    , etsrRequestedAt :: UTCTime
    , etsrTiers :: [EventTicketSaleTierDTO]
    , etsrTerms :: EventTicketSaleTermsDTO
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventTicketSaleRequestDTO
instance FromJSON EventTicketSaleRequestDTO

-- EVT-SERIES-001: the later dates of a repeating event, as instants.
newtype EventRepeatDTO = EventRepeatDTO
    { erStarts :: [UTCTime]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventRepeatDTO
instance FromJSON EventRepeatDTO

data EventSeriesDateDTO = EventSeriesDateDTO
    { esdEventId :: Text
    , esdStart :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventSeriesDateDTO
instance FromJSON EventSeriesDateDTO

-- | Every date of the series in order, the original first.
data EventSeriesDTO = EventSeriesDTO
    { esSeriesId :: Text
    , esDates :: [EventSeriesDateDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventSeriesDTO
instance FromJSON EventSeriesDTO

-- Reviewed claims on an event without an organizer. The claimant sees the
-- state of their own claim; evidence and review notes go to reviewers only.
data EventOrganizerClaimDTO = EventOrganizerClaimDTO
    { eocId :: Text
    , eocEventId :: Text
    , eocStatus :: Text
    , eocSubmittedAt :: UTCTime
    , eocReviewedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventOrganizerClaimDTO
instance FromJSON EventOrganizerClaimDTO

data EventOrganizerClaimStateDTO = EventOrganizerClaimStateDTO
    { eocsEventId :: Text
    , eocsClaimable :: Bool
    , eocsClaim :: Maybe EventOrganizerClaimDTO
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventOrganizerClaimStateDTO
instance FromJSON EventOrganizerClaimStateDTO

newtype EventOrganizerClaimCreateDTO = EventOrganizerClaimCreateDTO
    { eoccEvidence :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventOrganizerClaimCreateDTO
instance FromJSON EventOrganizerClaimCreateDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventOrganizerClaimReviewDTO = EventOrganizerClaimReviewDTO
    { eocrId :: Text
    , eocrEventId :: Text
    , eocrEventTitle :: Text
    , eocrEventStart :: UTCTime
    , eocrEventHasOrganizer :: Bool
    , eocrClaimantPartyId :: Text
    , eocrClaimantName :: Maybe Text
    , eocrEvidence :: Text
    , eocrStatus :: Text
    , eocrSubmittedAt :: UTCTime
    , eocrReviewerPartyId :: Maybe Text
    , eocrReviewerNotes :: Maybe Text
    , eocrReviewedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventOrganizerClaimReviewDTO
instance FromJSON EventOrganizerClaimReviewDTO

data EventOrganizerClaimDecisionDTO = EventOrganizerClaimDecisionDTO
    { eocdDecision :: Text
    , eocdNotes :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventOrganizerClaimDecisionDTO
instance FromJSON EventOrganizerClaimDecisionDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventLogisticsPlaceDTO = EventLogisticsPlaceDTO
    { elpId :: Maybe Text
    , elpVenueId :: Maybe Text
    , elpLabel :: Text
    , elpType :: Text
    , elpAddress :: Maybe Text
    , elpGooglePlaceId :: Maybe Text
    , elpLatitude :: Double
    , elpLongitude :: Double
    , elpInstructions :: Maybe Text
    , elpContactName :: Maybe Text
    , elpContactPhone :: Maybe Text
    , elpCreatedAt :: Maybe UTCTime
    , elpUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsPlaceDTO
instance FromJSON EventLogisticsPlaceDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventLogisticsAssignmentDTO = EventLogisticsAssignmentDTO
    { elaPartyId :: Maybe Text
    , elaDisplayName :: Maybe Text
    , elaExternalName :: Maybe Text
    , elaExternalPhone :: Maybe Text
    , elaExternalEmail :: Maybe Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsAssignmentDTO
instance FromJSON EventLogisticsAssignmentDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventRouteVerificationDTO = EventRouteVerificationDTO
    { ervId :: Maybe Text
    , ervActivityVersion :: Int
    , ervProvider :: Text
    , ervTravelMode :: Text
    , ervDepartureTime :: UTCTime
    , ervDurationSeconds :: Maybe Int
    , ervStaticDurationSeconds :: Maybe Int
    , ervDistanceMeters :: Maybe Int
    , ervBufferSeconds :: Int
    , ervAllocatedSeconds :: Int
    , ervVerdict :: Text
    , ervEncodedPolyline :: Maybe Text
    , ervErrorMessage :: Maybe Text
    , ervCheckpoint :: Maybe Text
    , ervVerifiedAt :: UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventRouteVerificationDTO
instance FromJSON EventRouteVerificationDTO

data EventLogisticsActivityDTO = EventLogisticsActivityDTO
    { eacId :: Maybe Text
    , eacType :: Text
    , eacTitle :: Text
    , eacNotes :: Maybe Text
    , eacStart :: UTCTime
    , eacEnd :: Maybe UTCTime
    , eacPlaceId :: Maybe Text
    , eacOriginPlaceId :: Maybe Text
    , eacDestinationPlaceId :: Maybe Text
    , eacTravelMode :: Maybe Text
    , eacBufferMinutes :: Maybe Int
    , eacPriority :: Text
    , eacStatus :: Text
    , eacVersion :: Maybe Int
    , eacAssignments :: [EventLogisticsAssignmentDTO]
    , eacDependencyIds :: [Text]
    , eacLatestVerification :: Maybe EventRouteVerificationDTO
    , eacCreatedAt :: Maybe UTCTime
    , eacUpdatedAt :: Maybe UTCTime
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsActivityDTO
instance FromJSON EventLogisticsActivityDTO where
    parseJSON = genericParseJSON defaultOptions{rejectUnknownFields = True}

data EventScheduleIssueDTO = EventScheduleIssueDTO
    { esiCode :: Text
    , esiSeverity :: Text
    , esiActivityId :: Maybe Text
    , esiMessage :: Text
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventScheduleIssueDTO
instance FromJSON EventScheduleIssueDTO

data EventLogisticsPlanDTO = EventLogisticsPlanDTO
    { elgEventId :: Text
    , elgAccessRole :: Text
    , elgSettings :: EventLogisticsSettingsDTO
    , elgMembers :: [EventLogisticsMemberDTO]
    , elgPlaces :: [EventLogisticsPlaceDTO]
    , elgActivities :: [EventLogisticsActivityDTO]
    , elgIssues :: [EventScheduleIssueDTO]
    }
    deriving (Show, Eq, Generic)
instance ToJSON EventLogisticsPlanDTO
instance FromJSON EventLogisticsPlanDTO
