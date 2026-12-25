{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module TDF.Models where

import           Data.Aeson (ToJSON(..), FromJSON(..), withText, Value(String))
import           GHC.Generics (Generic)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime, Day, TimeOfDay)
import           Data.Int (Int64)
import           Data.UUID (UUID)
import           Database.Persist.TH
import           TDF.UUIDInstances ()

-- Enums
data ServiceKind = Recording | Mixing | Mastering | Rehearsal | Classes | EventProduction
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "ServiceKind"

data PricingModel = Hourly | PerSong | Package | Quote | Retainer
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "PricingModel"

data RoleEnum
  = Admin
  | Manager
  | StudioManager
  | Engineer
  | Teacher
  | Reception
  | Accounting
  | LiveSessionsProducer
  | Intern
  | Artist
  | Artista
  | Webmaster
  | Promotor
  | Promoter
  | Producer
  | Agency
  | Songwriter
  | DJ
  | Publicist
  | TourManager
  | LabelRep
  | StageManager
  | RoadCrew
  | Photographer
  | AandR
  | Student
  | Vendor
  | ReadOnly
  | Customer
  | Fan
  | Maintenance
  deriving (Show, Read, Eq, Ord, Enum, Bounded, Generic)
derivePersistField "RoleEnum"

data ResourceType = Room | Person | Equipment
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "ResourceType"

data BookingStatus = Tentative | Confirmed | InProgress | Completed | Cancelled | NoShow
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "BookingStatus"

data AttendanceStatus = Enrolled | Attended | Absent | MakeUpNeeded | CompletedA | CancelledA
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "AttendanceStatus"

data UnitsKind = Hours | Lessons | Credits | Sessions
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "UnitsKind"

data RefundPolicy = CreditOnly | Cash | None
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "RefundPolicy"

data PaymentMethod = CashM | BankTransferM | CardPOSM | PayPalM | StripeM | WompiM | PayPhoneM | CryptoM | OtherM
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "PaymentMethod"

data InvoiceStatus = Draft | Sent | PartiallyPaid | Paid | CancelledI
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "InvoiceStatus"

data TicketStatus = OpenT | InProgressT | WaitingParts | DoneT | ClosedT
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "TicketStatus"

data StockTxnReason = Purchase | Consumption | Adjustment | Return | Transfer
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "StockTxnReason"

data FanClubOfficerRole = President | VicePresident | Secretary | Treasurer | Coordinator
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "FanClubOfficerRole"

data ElectionStatus = Upcoming | CandidacyOpen | VotingOpen | Closed
  deriving (Show, Read, Eq, Enum, Bounded, Generic)
derivePersistField "ElectionStatus"

-- Provide JSON instances for enums (via Generic)
instance ToJSON ServiceKind
instance FromJSON ServiceKind
instance ToJSON PricingModel
instance FromJSON PricingModel
instance ToJSON RoleEnum where
  toJSON = String . roleToText

instance FromJSON RoleEnum where
  parseJSON = withText "RoleEnum" $ \txt ->
    maybe (fail $ "Invalid role: " <> T.unpack txt) pure (roleFromText txt)
instance ToJSON ResourceType
instance FromJSON ResourceType
instance ToJSON BookingStatus
instance FromJSON BookingStatus
instance ToJSON AttendanceStatus
instance FromJSON AttendanceStatus
instance ToJSON UnitsKind
instance FromJSON UnitsKind
instance ToJSON RefundPolicy
instance FromJSON RefundPolicy
instance ToJSON PaymentMethod
instance FromJSON PaymentMethod
instance ToJSON InvoiceStatus
instance FromJSON InvoiceStatus
instance ToJSON TicketStatus
instance FromJSON TicketStatus

roleToText :: RoleEnum -> Text
roleToText Admin         = "Admin"
roleToText Manager       = "Manager"
roleToText StudioManager = "Studio Manager"
roleToText Engineer      = "Engineer"
roleToText Teacher       = "Teacher"
roleToText Reception     = "Reception"
roleToText Accounting    = "Accounting"
roleToText LiveSessionsProducer = "Live Sessions Producer"
roleToText Intern        = "Intern"
roleToText Artist        = "Artist"
roleToText Artista       = "Artista"
roleToText Webmaster     = "Webmaster"
roleToText Promotor      = "Promotor"
roleToText Promoter      = "Promoter"
roleToText Producer      = "Producer"
roleToText Agency        = "Agency"
roleToText Songwriter    = "Songwriter"
roleToText DJ            = "DJ"
roleToText Publicist     = "Publicist"
roleToText TourManager   = "TourManager"
roleToText LabelRep      = "LabelRep"
roleToText StageManager  = "StageManager"
roleToText RoadCrew      = "RoadCrew"
roleToText Photographer  = "Photographer"
roleToText AandR         = "A&R"
roleToText Student       = "Student"
roleToText Vendor        = "Vendor"
roleToText ReadOnly      = "ReadOnly"
roleToText Customer      = "Customer"
roleToText Fan           = "Fan"
roleToText Maintenance   = "Maintenance"

roleFromText :: Text -> Maybe RoleEnum
roleFromText raw = 
  let normalized = T.toLower (T.strip raw)
  in case normalized of
    "admin"        -> Just Admin
    "manager"      -> Just Manager
    "studio-manager" -> Just StudioManager
    "studiomanager" -> Just StudioManager
    "studio manager" -> Just StudioManager
    "engineer"     -> Just Engineer
    "teacher"      -> Just Teacher
    "reception"    -> Just Reception
    "accounting"   -> Just Accounting
    "live-sessions-producer" -> Just LiveSessionsProducer
    "livesessionsproducer" -> Just LiveSessionsProducer
    "live-session-producer" -> Just LiveSessionsProducer
    "live sessions producer" -> Just LiveSessionsProducer
    "live session producer" -> Just LiveSessionsProducer
    "intern"       -> Just Intern
    "pasante"      -> Just Intern
    "practicante"  -> Just Intern
    "artist"       -> Just Artist
    "artista"      -> Just Artista
    "webmaster"    -> Just Webmaster
    "promotor"     -> Just Promotor
    "promoter"     -> Just Promoter
    "producer"     -> Just Producer
    "agency"       -> Just Agency
    "songwriter"   -> Just Songwriter
    "dj"           -> Just DJ
    "publicist"    -> Just Publicist
    "tourmanager"  -> Just TourManager
    "labelrep"     -> Just LabelRep
    "stagemanager" -> Just StageManager
    "roadcrew"     -> Just RoadCrew
    "photographer" -> Just Photographer
    "a&r"          -> Just AandR
    "aandr"        -> Just AandR
    "ar"           -> Just AandR
    "student"      -> Just Student
    "vendor"       -> Just Vendor
    "readonly"     -> Just ReadOnly
    "customer"     -> Just Customer
    "fan"          -> Just Fan
    "maintenance"  -> Just Maintenance
    _              -> Nothing

-- Stable compile-time identifiers used only to bind exhaustive backend
-- enforcement to the persisted security registry. Labels, ordering and grants
-- remain database-authoritative.
roleRegistryCode :: RoleEnum -> Text
roleRegistryCode role = case role of
  Admin -> "admin"
  Manager -> "manager"
  StudioManager -> "studio-manager"
  Engineer -> "engineer"
  Teacher -> "teacher"
  Reception -> "reception"
  Accounting -> "accounting"
  LiveSessionsProducer -> "live-sessions-producer"
  Intern -> "intern"
  Artist -> "artist"
  Artista -> "artista"
  Webmaster -> "webmaster"
  Promotor -> "promotor"
  Promoter -> "promoter"
  Producer -> "producer"
  Agency -> "agency"
  Songwriter -> "songwriter"
  DJ -> "dj"
  Publicist -> "publicist"
  TourManager -> "tour-manager"
  LabelRep -> "label-rep"
  StageManager -> "stage-manager"
  RoadCrew -> "road-crew"
  Photographer -> "photographer"
  AandR -> "a-and-r"
  Student -> "student"
  Vendor -> "vendor"
  ReadOnly -> "read-only"
  Customer -> "customer"
  Fan -> "fan"
  Maintenance -> "maintenance"

roleFromRegistryCode :: Text -> Maybe RoleEnum
roleFromRegistryCode code =
  let normalized = T.toLower (T.strip code)
  in lookup normalized [(roleRegistryCode role, role) | role <- [minBound .. maxBound]]
instance ToJSON StockTxnReason
instance FromJSON StockTxnReason
instance ToJSON FanClubOfficerRole
instance FromJSON FanClubOfficerRole
instance ToJSON ElectionStatus
instance FromJSON ElectionStatus

-- ApiToken.issuedAtEpoch / expiresAtEpoch: server-side validity window in UTC
-- Unix seconds from the database clock, half-open [issued, expires). Interactive
-- session tokens (password/google login) must carry one and are rejected once it
-- has elapsed. Service and custom-label tokens may leave it NULL and remain valid
-- until revoked.
share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
ApiToken
    token            Text
    partyId          PartyId
    label            Text Maybe
    active           Bool
    issuedAtEpoch    Int64 Maybe
    expiresAtEpoch   Int64 Maybe
    UniqueApiToken   token
    deriving Show Generic
UserCredential
    partyId          PartyId
    username         Text
    passwordHash     Text
    active           Bool
    UniqueCredentialUsername username
    deriving Show Generic
Party
    legalName        Text Maybe
    displayName      Text
    isOrg            Bool
    taxId            Text Maybe
    primaryEmail     Text Maybe
    primaryPhone     Text Maybe
    whatsapp         Text Maybe
    instagram        Text Maybe
    emergencyContact Text Maybe
    notes            Text Maybe
    stripeCustomerId Text Maybe
    -- Legacy import/display value. Catalog cutover backfills this into the
    -- persisted country reference before the text column is retired.
    countryCode      Text Maybe
    countryId        UUID Maybe
    createdAt        UTCTime
    deriving Show Generic
UserLocalePreference sql=user_locale_preferences
    userId           PartyId
    -- Preserved migration evidence only. Runtime reads and writes localeId
    -- and currencyId; new writes clear these copied codes.
    locale           Text Maybe
    currency         Text Maybe
    timezone         Text
    countryCode      Text Maybe
    localeId         UUID Maybe
    currencyId       UUID Maybe
    countryId        UUID Maybe
    showEventRsvpsOnProfile Bool default=TRUE
    updatedAt        UTCTime
    UniqueUserLocalePreference userId
    deriving Show Generic
UserOnboardingProgress sql=user_onboarding_progress
    partyId               PartyId
    signupCompletedAt     UTCTime Maybe
    intent                Text Maybe
    completedAt           UTCTime Maybe
    firstValue            Text Maybe
    firstValueCompletedAt UTCTime Maybe
    updatedAt             UTCTime
    UniqueUserOnboardingProgress partyId
    deriving Show Generic
UserExperimentAssignment sql=user_experiment_assignment
    partyId          PartyId
    experimentId     Text
    experimentVersion Int
    variant          Text
    assignedAt       UTCTime
    eligibleUntil    UTCTime
    exposedAt        UTCTime Maybe
    UniqueUserExperimentAssignment partyId experimentId experimentVersion
    deriving Show Generic
CurrencyConversionAudit sql=currency_conversion_audit
    userId           PartyId Maybe
    sourceCurrency   Text
    targetCurrency   Text
    sourceMinorUnits Int64
    targetMinorUnits Int64
    exchangeRate     Double
    rateSource       Text
    rateObservedAt   UTCTime
    createdAt        UTCTime
    deriving Show Generic
ArtistProfile
    artistPartyId    PartyId
    slug             Text Maybe
    bio              Text Maybe
    city             Text Maybe
    -- Legacy import/display value; never accepted as a canonical catalog ID.
    countryCode      Text Maybe
    countryId        UUID Maybe
    heroImageUrl     Text Maybe
    spotifyArtistId  Text Maybe
    spotifyUrl       Text Maybe
    youtubeChannelId Text Maybe
    youtubeUrl       Text Maybe
    websiteUrl       Text Maybe
    featuredVideoUrl Text Maybe
    genres           Text Maybe
    highlights       Text Maybe
    stripeAccountId  Text Maybe
    createdAt        UTCTime
    updatedAt        UTCTime Maybe
    UniqueArtistProfile artistPartyId
    deriving Show Generic
ArtistProfileGenreMembership sql=artist_profile_genre_membership
    artistPartyId    PartyId
    genreId          UUID
    sortOrder        Int default=0
    createdAt        UTCTime default=CURRENT_TIMESTAMP
    Primary artistPartyId genreId
    deriving Show Generic
ArtistPromoSlot
    artistPartyId    PartyId
    day              Day
    startTime        TimeOfDay
    medium           Text
    program          Text
    interviewerHost  Text
    bandMembers      Text
    status           Text Maybe
    notes            Text Maybe
    createdAt        UTCTime
    updatedAt        UTCTime
    deriving Show Generic
ArtistRelease
    artistPartyId    PartyId
    title            Text
    releaseDate      Day Maybe
    description      Text Maybe
    coverImageUrl    Text Maybe
    spotifyUrl       Text Maybe
    youtubeUrl       Text Maybe
    createdAt        UTCTime
    deriving Show Generic
ArtistProfileEnrichment
    artistPartyId    PartyId
    officialName     Text Maybe
    country          Text Maybe
    instagramUrl     Text Maybe
    socialLinks      Text Maybe
    discography      Text Maybe
    achievements     Text Maybe
    heroOriginalUrl  Text Maybe
    heroSquareUrl    Text Maybe
    heroLandscapeUrl Text Maybe
    heroResponsiveUrls Text Maybe
    heroFocalPoint   Text Maybe
    lastVerifiedAt   UTCTime Maybe
    confidence       Double Maybe
    reviewStatus     Text default='unverified'
    createdAt        UTCTime
    updatedAt        UTCTime
    UniqueArtistProfileEnrichment artistPartyId
    deriving Show Generic
ArtistInventoryReference
    idempotencyKey   Text
    sourceType       Text
    sourceRecordId   Text
    originalName     Text
    normalizedName   Text
    artistPartyId    PartyId Maybe
    socialArtistId   Int64 Maybe
    aliases          Text Maybe
    evidence         Text Maybe
    confidence       Double Maybe
    disposition      Text default='discovered'
    firstSeenAt      UTCTime
    lastSeenAt       UTCTime
    UniqueArtistInventoryReference idempotencyKey
    deriving Show Generic
ArtistResearchSource
    artistPartyId    PartyId Maybe
    inventoryReferenceId ArtistInventoryReferenceId Maybe
    sourceUrl        Text
    sourceType       Text
    retrievedAt      UTCTime
    supportedFields  Text
    attribution      Text Maybe
    contentHash      Text Maybe
    idempotencyKey   Text
    UniqueArtistResearchSource idempotencyKey
    deriving Show Generic
ArtistEnrichmentSuggestion
    artistPartyId    PartyId Maybe
    inventoryReferenceId ArtistInventoryReferenceId Maybe
    fieldName        Text
    currentValue     Text Maybe
    proposedValue    Text Maybe
    confidence       Double
    status           Text default='pending'
    autoPublish      Bool default=False
    evidence         Text
    idempotencyKey   Text
    createdAt        UTCTime
    updatedAt        UTCTime
    decidedAt        UTCTime Maybe
    decidedBy        PartyId Maybe
    decisionNote     Text Maybe
    UniqueArtistEnrichmentSuggestion idempotencyKey
    deriving Show Generic
ArtistFieldChange
    artistPartyId    PartyId
    suggestionId     ArtistEnrichmentSuggestionId Maybe
    fieldName        Text
    previousValue    Text Maybe
    newValue         Text Maybe
    evidence         Text
    confidence       Double
    actor             Text
    changedAt        UTCTime
    idempotencyKey   Text
    UniqueArtistFieldChange idempotencyKey
    deriving Show Generic
ArtistEnrichmentRun
    runKey           Text
    mode             Text
    scope            Text
    requestedArtistId PartyId Maybe
    status           Text
    phase            Text
    checkpoint       Text Maybe
    counters         Text Maybe
    errorSummary     Text Maybe
    startedAt        UTCTime
    heartbeatAt      UTCTime
    finishedAt       UTCTime Maybe
    UniqueArtistEnrichmentRun runKey
    deriving Show Generic
ArtistIdentityCandidate
    inventoryReferenceId ArtistInventoryReferenceId
    artistPartyId    PartyId Maybe
    provider         Text
    externalId       Text Maybe
    candidateUrl     Text Maybe
    evidence         Text
    confidence       Double
    status           Text default='pending'
    idempotencyKey   Text
    createdAt        UTCTime
    updatedAt        UTCTime
    decidedAt        UTCTime Maybe
    decidedBy        PartyId Maybe
    decisionNote     Text Maybe
    UniqueArtistIdentityCandidate idempotencyKey
    deriving Show Generic
ArtistMediaAsset
    artistPartyId    PartyId
    assetKind        Text
    sourceUrl        Text
    sourceAttribution Text
    retrievedAt      UTCTime
    sourceContentHash Text
    sourceWidth      Int
    sourceHeight     Int
    sourceMimeType   Text
    sourceByteSize   Int64
    contentHash      Text
    width            Int
    height           Int
    mimeType         Text
    byteSize         Int64
    rightsStatus     Text
    driveFileId      Text
    publicUrl        Text
    parentAssetId    ArtistMediaAssetId Maybe
    focalPoint       Text Maybe
    idempotencyKey   Text
    createdAt        UTCTime
    UniqueArtistMediaAsset idempotencyKey
    UniqueArtistMediaDriveFile driveFileId
    deriving Show Generic
ArtistProfilePhoto
    artistPartyId    PartyId
    publicUrl        Text
    storagePath      Text
    contentHash      Text
    mimeType         Text
    byteSize         Int64
    createdAt        UTCTime
    UniqueArtistProfilePhoto artistPartyId contentHash
    deriving Show Generic
FanProfile
    fanPartyId       PartyId
    displayName      Text Maybe
    avatarUrl        Text Maybe
    favoriteGenres   Text Maybe
    bio              Text Maybe
    city             Text Maybe
    createdAt        UTCTime
    updatedAt        UTCTime Maybe
    UniqueFanProfile fanPartyId
    deriving Show Generic
FanProfileGenreMembership sql=fan_profile_genre_membership
    fanPartyId       PartyId
    genreId          UUID
    sortOrder        Int default=0
    createdAt        UTCTime default=CURRENT_TIMESTAMP
    Primary fanPartyId genreId
    deriving Show Generic
FanFollow
    fanPartyId       PartyId
    artistPartyId    PartyId
    createdAt        UTCTime
    UniqueFanFollow  fanPartyId artistPartyId
    deriving Show Generic
EngagementEvent
    actorPartyId     PartyId Maybe
    targetArtistId   PartyId Maybe
    entityType       Text
    entityId         Int Maybe
    eventType        Text
    metadata         Text Maybe
    createdAt        UTCTime
    deriving Show Generic
PartyFollow
    followerPartyId  PartyId
    followingPartyId PartyId
    viaNfc           Bool
    createdAt        UTCTime
    UniquePartyFollow followerPartyId followingPartyId
    deriving Show Generic
ChatThread
    dmPartyA         PartyId
    dmPartyB         PartyId
    createdAt        UTCTime
    updatedAt        UTCTime
    UniqueChatThread dmPartyA dmPartyB
    deriving Show Generic
ChatMessage
    threadId         ChatThreadId
    senderPartyId    PartyId
    body             Text
    createdAt        UTCTime
    deriving Show Generic
    -- Non-unique history index is governed by SQL; a Persistent unique here
    -- would incorrectly limit the conversation to one message.
PartyRadioPresence
    partyId          PartyId
    streamUrl        Text
    stationName      Text Maybe
    stationId        Text Maybe
    updatedAt        UTCTime
    UniquePartyPresence partyId
    deriving Show Generic
ServiceCatalog
    name             Text
    kind             ServiceKind
    pricingModel     PricingModel
    defaultRateCents Int Maybe
    taxBps           Int Maybe
    currency         Text default='USD'
    billingUnit      Text Maybe
    active           Bool
    deriving Show Generic
ServiceOrder
    customerId       PartyId
    artistId         PartyId Maybe
    catalogId        ServiceCatalogId
    serviceOfferingId UUID Maybe
    serviceKind      ServiceKind
    title            Text Maybe
    description      Text Maybe
    status           Text
    priceQuotedCents Int Maybe
    quoteSentAt      UTCTime Maybe
    scheduledStart   UTCTime Maybe
    scheduledEnd     UTCTime Maybe
    createdAt        UTCTime
    deriving Show Generic
ServiceStatusChange
    serviceOrderId   ServiceOrderId
    status           Text
    notes            Text Maybe
    changedBy        PartyId Maybe
    createdAt        UTCTime
    deriving Show Generic
ServiceAd
    providerPartyId  PartyId
    serviceCatalogId ServiceCatalogId Maybe
    roleTag          Text
    headline         Text
    description      Text Maybe
    feeCents         Int
    currency         Text default='USD'
    slotMinutes      Int default=60
    active           Bool default=True
    createdAt        UTCTime
    UniqueServiceAd providerPartyId headline
    deriving Show Generic
ServiceAdSlot
    adId             ServiceAdId
    startsAt         UTCTime
    endsAt           UTCTime
    status           Text default='open'
    createdAt        UTCTime
    UniqueServiceAdSlot adId startsAt endsAt
    deriving Show Generic
ServiceEscrow
    bookingId        BookingId
    serviceOrderId   ServiceOrderId
    adId             ServiceAdId
    patronPartyId    PartyId
    providerPartyId  PartyId
    amountCents      Int
    currency         Text default='USD'
    status           Text
    heldPaymentId    PaymentId Maybe
    releasedPaymentId PaymentId Maybe
    heldAt           UTCTime
    releasedAt       UTCTime Maybe
    UniqueServiceEscrowBooking bookingId
    deriving Show Generic
Resource
    name             Text
    slug             Text
    resourceType     ResourceType
    capacity         Int Maybe
    active           Bool
    UniqueResourceSlug slug
    deriving Show Generic
Booking
    title            Text
    serviceOrderId   ServiceOrderId Maybe
    partyId          PartyId Maybe
    serviceType      Text Maybe
    serviceOfferingId UUID Maybe
    bookingTypeId    UUID Maybe
    workflowStateId  UUID Maybe
    engineerPartyId  PartyId Maybe
    engineerName     Text Maybe
    startsAt         UTCTime
    endsAt           UTCTime
    status           BookingStatus
    createdBy        PartyId Maybe
    notes            Text Maybe
    createdAt        UTCTime
    deriving Show Generic
BookingResource
    bookingId        BookingId
    resourceId       ResourceId
    role             Text
    UniqueBookingRes bookingId resourceId role
    deriving Show Generic
Attendance
    bookingId        BookingId
    partyId          PartyId
    status           AttendanceStatus
    notes            Text Maybe
    UniqueAttendance bookingId partyId
    deriving Show Generic
PackageProduct
    name             Text
    serviceKind      ServiceKind
    unitsKind        UnitsKind
    unitsQty         Int
    priceCents       Int
    expiresDays      Int Maybe
    transferable     Bool
    refundPolicy     RefundPolicy
    active           Bool
    deriving Show Generic
PackagePurchase
    buyerId          PartyId
    productId        PackageProductId
    purchasedAt      UTCTime
    priceCents       Int
    expiresAt        UTCTime Maybe
    remainingUnits   Int
    status           Text
    deriving Show Generic
PackageLedger
    purchaseId       PackagePurchaseId
    bookingId        BookingId Maybe
    deltaUnits       Int
    notes            Text Maybe
    createdAt        UTCTime
    deriving Show Generic
Invoice
    customerId       PartyId
    issueDate        Day
    dueDate          Day
    number           Text Maybe
    status           InvoiceStatus
    currency         Text
    subtotalCents    Int
    taxCents         Int
    totalCents       Int
    sriDocumentId    Text Maybe
    notes            Text Maybe
    createdAt        UTCTime
    UniqueInvoiceNumber number !force
    deriving Show Generic
InvoiceLine
    invoiceId        InvoiceId
    serviceOrderId   ServiceOrderId Maybe
    packagePurchaseId PackagePurchaseId Maybe
    description      Text
    quantity         Int
    unitCents        Int
    taxBps           Int
    totalCents       Int
    deriving Show Generic
Receipt
    invoiceId        InvoiceId
    number           Text
    issueDate        Day
    issuedAt         UTCTime
    buyerPartyId     PartyId Maybe
    buyerName        Text
    buyerEmail       Text Maybe
    currency         Text
    subtotalCents    Int
    taxCents         Int
    totalCents       Int
    notes            Text Maybe
    createdAt        UTCTime
    UniqueReceiptNumber number !force
    UniqueReceiptInvoice invoiceId
    deriving Show Generic
ReceiptLine
    receiptId        ReceiptId
    description      Text
    quantity         Int
    unitCents        Int
    taxBps           Int Maybe
    totalCents       Int
    deriving Show Generic
Payment
    invoiceId        InvoiceId Maybe
    orderId          ServiceOrderId Maybe
    partyId          PartyId
    method           PaymentMethod
    amountCents      Int
    currency         Text default='USD'
    receivedAt       UTCTime
    reference        Text Maybe
    concept          Text Maybe
    period           Text Maybe
    attachment       Text Maybe
    createdBy        PartyId Maybe
    createdAt        UTCTime Maybe
    deriving Show Generic
PaymentSplit
    paymentId        PaymentId
    payerId          PartyId
    amountCents      Int
    deriving Show Generic

InstagramMessage
    externalId         Text
    senderId           Text
    senderName         Text Maybe
    text               Text Maybe
    direction          Text
    adExternalId       Text Maybe
    adName             Text Maybe
    campaignExternalId Text Maybe
    campaignName       Text Maybe
    metadata           Text Maybe
    replyStatus        Text default='pending'
    holdReason         Text Maybe
    holdRequiredFields Text Maybe -- JSON array or comma-separated list
    lastAttemptAt      UTCTime Maybe
    attemptCount       Int default=0
    repliedAt          UTCTime Maybe
    replyText          Text Maybe
    replyError         Text Maybe
    deletedAt          UTCTime Maybe
    createdAt          UTCTime
    UniqueInstagramMessage externalId
    deriving Show Generic
SocialSyncAccount
    partyId          PartyId Maybe
    artistProfileId  ArtistProfileId Maybe
    platform         Text
    externalUserId   Text
    handle           Text Maybe
    accessToken      Text Maybe
    tokenExpiresAt   UTCTime Maybe
    status           Text
    lastSyncedAt     UTCTime Maybe
    createdAt        UTCTime
    updatedAt        UTCTime Maybe
    -- AUTHORITY-094: platform delivery only through designated accounts;
    -- OAuth-connected accounts belong to the party that connected them.
    deliveryDesignated   Bool default=FALSE
    connectedByPartyId   PartyId Maybe
    designatedByPartyId  PartyId Maybe
    designatedAt         UTCTime Maybe
    UniqueSocialSyncAccount platform externalUserId
    deriving Show Generic
SocialSyncAccountEvent
    accountId        SocialSyncAccountId
    actorPartyId     PartyId Maybe
    eventType        Text
    fromPartyId      PartyId Maybe
    toPartyId        PartyId Maybe
    createdAt        UTCTime default=now()
    deriving Show Generic
SocialSyncPost
    accountId        SocialSyncAccountId Maybe
    platform         Text
    externalPostId   Text
    artistPartyId    PartyId Maybe
    artistProfileId  ArtistProfileId Maybe
    caption          Text Maybe
    permalink        Text Maybe
    mediaUrls        Text Maybe
    postedAt         UTCTime Maybe
    fetchedAt        UTCTime
    tags             Text Maybe
    summary          Text Maybe
    ingestSource     Text
    likeCount        Int Maybe
    commentCount     Int Maybe
    shareCount       Int Maybe
    viewCount        Int Maybe
    createdAt        UTCTime
    updatedAt        UTCTime
    sourcePublic     Bool default=FALSE
    UniqueSocialSyncPost platform externalPostId
    deriving Show Generic
SocialDiscoveryReview
    socialSyncPostId  SocialSyncPostId
    status            Text
    reviewNotes       Text Maybe
    reviewedByPartyId PartyId Maybe
    reviewedAt        UTCTime Maybe
    createdAt         UTCTime
    updatedAt         UTCTime
    UniqueSocialDiscoveryReview socialSyncPostId
    deriving Show Generic
SocialSyncRun
    platform         Text
    ingestSource     Text
    startedAt        UTCTime
    endedAt          UTCTime Maybe
    status           Text
    newPosts         Int
    updatedPosts     Int
    errorMessage     Text Maybe
    deriving Show Generic
ExternalCalendarMapping
    resourceId       ResourceId
    googleCalendarId Text
    direction        Text
    UniqueCalMap     resourceId
    deriving Show Generic
AuditLog
    actorId          PartyId Maybe
    entity           Text
    entityId         Text
    action           Text
    diff             Text Maybe
    createdAt        UTCTime
    deriving Show Generic

AcademyUser
    Id UUID default=gen_random_uuid()
    email     Text
    role      Text
    platform  Text Maybe
    createdAt UTCTime default=now()
    UniqueAcademyUserEmail email
    deriving Show Generic

AcademyMicrocourse
    Id UUID default=gen_random_uuid()
    slug     Text
    title    Text
    summary  Text Maybe
    createdAt UTCTime default=now()
    UniqueAcademyMicrocourseSlug slug
    deriving Show Generic

AcademyLesson
    Id UUID default=gen_random_uuid()
    microcourseId AcademyMicrocourseId
    day      Int
    title    Text
    body     Text
    UniqueAcademyLesson microcourseId day
    deriving Show Generic

AcademyProgress
    userId   AcademyUserId
    lessonId AcademyLessonId
    completedAt UTCTime default=now()
    Primary userId lessonId
    deriving Show Generic

ReferralCode
    Id Text
    ownerUserId AcademyUserId Maybe
    createdAt   UTCTime default=now()
    deriving Show Generic

ReferralClaim
    Id UUID default=gen_random_uuid()
    codeId         ReferralCodeId
    claimantUserId AcademyUserId Maybe
    email          Text
    claimedAt      UTCTime default=now()
    UniqueReferralClaim codeId email
    deriving Show Generic

Cohort
    Id UUID default=gen_random_uuid()
    slug     Text
    title    Text
    startsAt UTCTime
    endsAt   UTCTime
    seatCap  Int
    UniqueCohortSlug slug
    deriving Show Generic

CohortEnrollment
    cohortId CohortId
    userId   AcademyUserId
    createdAt UTCTime default=now()
    Primary cohortId userId
    deriving Show Generic

RadioStream
    streamUrl      Text
    name           Text Maybe
    -- Preserved migration evidence only; runtime reads and writes countryId.
    country        Text Maybe
    countryId      UUID Maybe
    -- Preserved migration evidence and historical display fallback only.
    genre          Text Maybe
    genreId        UUID Maybe
    isActive       Bool
    lastCheckedAt  UTCTime Maybe
    createdAt      UTCTime default=now()
    updatedAt      UTCTime default=now()
    UniqueRadioStreamUrl streamUrl
    deriving Show Generic

RadioStreamGenreObservation sql=radio_stream_genre_observation
    streamId         RadioStreamId
    originalValue    Text
    normalizedValue  Text
    genreId          UUID Maybe
    status           Text
    source            Text
    firstObservedAt  UTCTime default=now()
    lastObservedAt   UTCTime default=now()
    observationCount Int default=1
    UniqueRadioStreamGenreObservation streamId normalizedValue source
    deriving Show Generic

RadioStreamGenreObservationCandidate sql=radio_stream_genre_observation_candidate
    observationId RadioStreamGenreObservationId
    genreId       UUID
    active        Bool default=True
    firstMatchedAt UTCTime default=now()
    lastMatchedAt  UTCTime default=now()
    Primary observationId genreId
    deriving Show Generic

RadioStreamCountryObservation sql=radio_stream_country_observation
    streamId         RadioStreamId
    originalValue    Text
    normalizedValue  Text
    countryId        UUID Maybe
    status           Text
    source            Text
    firstObservedAt  UTCTime default=now()
    lastObservedAt   UTCTime default=now()
    observationCount Int default=1
    UniqueRadioStreamCountryObservation streamId normalizedValue source
    deriving Show Generic

RadioStreamCountryObservationCandidate sql=radio_stream_country_observation_candidate
    observationId RadioStreamCountryObservationId
    countryId     UUID
    active        Bool default=True
    firstMatchedAt UTCTime default=now()
    lastMatchedAt  UTCTime default=now()
    Primary observationId countryId
    deriving Show Generic

FanClub
    artistPartyId  PartyId
    name           Text
    description    Text Maybe
    createdAt      UTCTime default=now()
    UniqueFanClubArtist artistPartyId
    deriving Show Generic

FanClubOfficer
    clubId         FanClubId
    fanPartyId     PartyId
    role           FanClubOfficerRole
    electedAt      UTCTime Maybe
    termEndsAt     UTCTime Maybe
    createdAt      UTCTime default=now()
    UniqueFanClubOfficer clubId role
    deriving Show Generic

FanClubElection
    clubId            FanClubId
    year              Int
    candidacyStartsAt UTCTime Maybe
    candidacyEndsAt   UTCTime Maybe
    votingStartsAt    UTCTime Maybe
    votingEndsAt      UTCTime Maybe
    status            ElectionStatus
    createdAt         UTCTime default=now()
    UniqueFanClubElection clubId year
    deriving Show Generic

FanClubCandidacy
    electionId   FanClubElectionId
    fanPartyId   PartyId
    role         FanClubOfficerRole
    manifesto    Text Maybe
    createdAt    UTCTime default=now()
    UniqueFanClubCandidacy electionId fanPartyId role
    deriving Show Generic

FanClubVote
    electionId   FanClubElectionId
    fanPartyId   PartyId
    candidacyId  FanClubCandidacyId
    role         FanClubOfficerRole
    createdAt    UTCTime default=now()
    UniqueFanClubVote electionId fanPartyId role
    deriving Show Generic

FanClubPost
    clubId       FanClubId
    fanPartyId   PartyId
    parentId     FanClubPostId Maybe
    title        Text Maybe
    content      Text
    mediaUrls    Text Maybe
    isPinned     Bool default=False
    isHidden     Bool default=False
    createdAt    UTCTime default=now()
    updatedAt    UTCTime Maybe
    deriving Show Generic

FanClubEvent
    clubId            FanClubId
    title             Text
    description       Text Maybe
    startsAt          UTCTime Maybe
    endsAt            UTCTime Maybe
    location          Text Maybe
    isArtistConcert   Bool default=False
    createdByPartyId  PartyId Maybe
    createdAt         UTCTime default=now()
    deriving Show Generic

FanClubMemberProfile
    partyId          PartyId
    clubId           FanClubId
    handle           Text Maybe
    bio              Text Maybe
    avatarUrl        Text Maybe
    joinedAt         UTCTime default=now()
    UniqueFanClubMemberProfile partyId clubId
    deriving Show Generic

FanClubMemory
    memberProfileId  FanClubMemberProfileId
    title            Text
    description      Text Maybe
    mediaUrls        Text Maybe
    isHidden         Bool default=False
    isDeleted        Bool default=False
    createdAt        UTCTime default=now()
    deriving Show Generic

FanClubMemoryReport
    reporterId       PartyId
    memoryId         FanClubMemoryId
    reason           Text
    createdAt        UTCTime default=now()
    deriving Show Generic

FanClubInboxMessage
    clubId           FanClubId
    fanPartyId       PartyId
    subject          Text Maybe
    body             Text
    status           Text default='unread'
    officerPartyId   PartyId Maybe
    replyBody        Text Maybe
    createdAt        UTCTime default=now()
    updatedAt        UTCTime Maybe
    deriving Show Generic

FanClubPostReaction sql=fan_club_post_reaction
    Id UUID default=gen_random_uuid()
    postId           FanClubPostId
    reactorPartyId   PartyId
    reactionTypeId   UUID
    createdAt        UTCTime default=now()
    UniqueFanClubPostReaction postId reactorPartyId
    deriving Show Generic

FanClubMemoryReaction sql=fan_club_memory_reaction
    Id UUID default=gen_random_uuid()
    memoryId         FanClubMemoryId
    reactorPartyId   PartyId
    reactionTypeId   UUID
    createdAt        UTCTime default=now()
    UniqueFanClubMemoryReaction memoryId reactorPartyId
    deriving Show Generic

Notification
    recipientPartyId  PartyId
    notifType         Text
    title             Text
    body              Text
    targetType        Text Maybe
    targetId          Int Maybe
    targetKey         Text Maybe
    isRead            Bool default=False
    createdAt         UTCTime default=now()
    deriving Show Generic

CreatorBadge
    partyId      PartyId
    clubId       FanClubId
    badgeTypeId  UUID
    awardedAt    UTCTime default=now()
    expiresAt    UTCTime Maybe
    UniqueCreatorBadge partyId clubId badgeTypeId
    deriving Show Generic

BoostedContent
    targetType       Text
    targetId         Int
    clubId           FanClubId
    totalReactions   Int
    boostedAt        UTCTime default=now()
    surfacedToArtist Bool default=False
    UniqueBoostedContent targetType targetId
    deriving Show Generic
|]
