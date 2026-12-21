{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Profiles.Artist
  ( activateOwnArtistProfile
  , deadlineClockAfterLock
  , lockPendingOnboardingRequests
  , upsertArtistProfileRecord
  , validateArtistProfileUpsert
  , loadArtistProfileDTO
  , loadArtistProfileBySlugDTO
  , loadOrCreateArtistProfileDTO
  , ensureArtistProfileEntity
  , loadAllArtistProfilesDTO
  , searchArtistProfilesDTO
  , buildArtistProfileDTOs
  , fetchPartyNameMap
  , replacePlaceholderPartyName
  , fetchFollowerCounts
  , fetchArtistProfileMap
  , resolvePublishedGenreSelections
  ) where

import           Control.Monad             (forM, forM_, when)
import           Control.Monad.IO.Class    (MonadIO, liftIO)
import           Data.Char                 ( GeneralCategory (Format, LineSeparator, ParagraphSeparator)
                                           , generalCategory
                                           , isAsciiLower
                                           , isControl
                                           , isDigit
                                           , isSpace
                                           )
import           Data.Int                  (Int64)
import qualified Data.Map.Strict           as Map
import qualified Data.Set                  as Set
import           Data.Maybe                (listToMaybe)
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import           Data.Time                 (UTCTime, getCurrentTime)
import           Data.UUID                 (UUID)
import qualified Data.UUID                 as UUID
import           Database.Persist
import           Database.Persist.Sql      (Single(..), SqlPersistT, fromSqlKey, rawSql, updateWhereCount)

import           TDF.Auth.AccountName      (initialAccountName)
import           TDF.Catalog.Security (applySecurityRoleAssignmentPolicy, hasCanonicalPartyRole)
import qualified TDF.Catalog.Models        as Catalog
import           TDF.DTO                   ( ArtistProfileDTO(..)
                                           , ArtistProfileUpsert(..)
                                           )
import           TDF.Models
import qualified TDF.Models                as M
import qualified TDF.ModelsExtra           as ME
import qualified TDF.PublicUrl             as PublicUrl (isValidHttpUrl)

-- The caller supplies only the authenticated identity. Serialize repeated web/mobile
-- activation on that Party so role, audit and profile creation are idempotent.
activateOwnArtistProfile :: PartyId -> UTCTime -> SqlPersistT IO (Either Text ArtistProfileDTO)
activateOwnArtistProfile partyId now = do
  -- Requests before the Party: a reviewer's decision locks the request and then
  -- provisions the same role assignment, so taking the Party first would let the
  -- two wait on each other. The deadline is read once these rows are owned, not
  -- when the caller sampled `now` (it may have waited for a connection or a lock).
  lockPendingOnboardingRequests partyId
  deadline <- deadlineClockAfterLock now
  _ <- rawSql "SELECT ?? FROM party WHERE id = ? FOR UPDATE" [toPersistValue partyId] :: SqlPersistT IO [Entity Party]
  credentials <- count [UserCredentialPartyId ==. partyId, UserCredentialActive ==. True]
  if credentials /= 1
    then pure (Left "Artist activation requires one active user account")
    else do
      -- Administrators already have profile access. Adding a mixed Artist role
      -- would remove their strict administrative scope after session refresh.
      isAdmin <- hasCanonicalPartyRole partyId Admin
      result <- if isAdmin
        then pure (Right Admin)
        else applySecurityRoleAssignmentPolicy
          "artist.self-service.artist" partyId False (Just partyId)
          "artist-self-service" ("artist-self-service:" <> T.pack (show (fromSqlKey partyId))) now
      case result of
        Left message -> pure (Left message)
        Right _ -> do
          profile <- loadOrCreateArtistProfileDTO partyId
          -- A request past its deadline is not completed here: approving it would
          -- resurrect an expired request. Activation itself still succeeds.
          -- The Party lock and the role/profile work above can outlast a deadline
          -- that was still ahead when the requests were locked, so judge it again
          -- now; the rows are owned, only the clock can have moved.
          settledDeadline <- deadlineClockAfterLock deadline
          pending <- selectList
            ([ ME.FeatureAccessRequestRequesterPartyId ==. partyId
             , ME.FeatureAccessRequestFeatureId ==. "artist.onboarding"
             , ME.FeatureAccessRequestAction ==. "create"
             , ME.FeatureAccessRequestStatus ==. "pending"
             ] <> ([ME.FeatureAccessRequestExpiresAt ==. Nothing] ||. [ME.FeatureAccessRequestExpiresAt >. Just settledDeadline])) []
          forM_ pending $ \(Entity key _) -> do
            let note = Just "Perfil de artista activado por su titular, sin aprobación manual."
            -- Recheck status and deadline in the UPDATE itself: a concurrent
            -- rejection, cancellation or expiry after the SELECT must win, and no
            -- approval evidence is written unless this row actually changed.
            changed <- updateWhereCount
              ([ ME.FeatureAccessRequestId ==. key
               , ME.FeatureAccessRequestStatus ==. "pending"
               ] <> ([ME.FeatureAccessRequestExpiresAt ==. Nothing] ||. [ME.FeatureAccessRequestExpiresAt >. Just settledDeadline]))
              [ ME.FeatureAccessRequestStatus =. "approved"
              , ME.FeatureAccessRequestReviewerPartyId =. Nothing
              , ME.FeatureAccessRequestReviewerNotes =. note
              , ME.FeatureAccessRequestUpdatedAt =. now
              , ME.FeatureAccessRequestDecidedAt =. Just now
              , ME.FeatureAccessRequestExpiresAt =. Nothing
              ]
            when (changed == 1) $ do
              insert_ ME.FeatureAccessRequestHistory
                { ME.featureAccessRequestHistoryRequestId = key
                , ME.featureAccessRequestHistoryActorPartyId = Just partyId
                , ME.featureAccessRequestHistoryTransition = "automatically_approved"
                , ME.featureAccessRequestHistoryFromStatus = Just "pending"
                , ME.featureAccessRequestHistoryToStatus = "approved"
                , ME.featureAccessRequestHistoryNote = note
                , ME.featureAccessRequestHistoryCreatedAt = now
                }
              insert_ AuditLog
                { auditLogActorId = Just partyId
                , auditLogEntity = "feature_access_request"
                , auditLogEntityId = T.pack (show (fromSqlKey key))
                , auditLogAction = "access_request_automatically_approved"
                , auditLogDiff = Just "{\"featureId\":\"artist.onboarding\",\"action\":\"create\",\"status\":\"approved\"}"
                , auditLogCreatedAt = now
                }
          pure (Right profile)

-- | Own the Party's pending artist-onboarding requests for the rest of the
-- transaction. Every path that decides one takes this lock before any other.
lockPendingOnboardingRequests :: PartyId -> SqlPersistT IO ()
lockPendingOnboardingRequests partyId = do
  _ <- rawSql
    "SELECT id FROM feature_access_requests WHERE requester_party_id = ? AND feature_id = 'artist.onboarding' AND action = 'create' AND status = 'pending' ORDER BY id FOR UPDATE"
    [toPersistValue partyId] :: SqlPersistT IO [Single Int64]
  pure ()

-- | The instant against which a request deadline is judged. Call it only after
-- the request rows are locked: it reads the database clock at that point and
-- never returns a time earlier than the caller's own sample.
deadlineClockAfterLock :: UTCTime -> SqlPersistT IO UTCTime
deadlineClockAfterLock sampled = do
  rows <- rawSql "SELECT clock_timestamp()" [] :: SqlPersistT IO [Single UTCTime]
  pure (foldr (\(Single databaseNow) acc -> max databaseNow acc) sampled rows)

cleanOptionalText :: Maybe Text -> Maybe Text
cleanOptionalText = (>>= nonBlank)
  where
    nonBlank txt =
      let trimmed = T.strip txt
      in if T.null trimmed then Nothing else Just trimmed

validateArtistProfileUpsert :: ArtistProfileUpsert -> Either Text ArtistProfileUpsert
validateArtistProfileUpsert payload@ArtistProfileUpsert{..} = do
  normalizedSlug <- validateArtistProfileSlug apuSlug
  normalizedHeroImageUrl <- validateArtistProfileUrl "heroImageUrl" apuHeroImageUrl
  normalizedSpotifyUrl <- validateArtistProfileUrl "spotifyUrl" apuSpotifyUrl
  normalizedYoutubeUrl <- validateArtistProfileUrl "youtubeUrl" apuYoutubeUrl
  normalizedWebsiteUrl <- validateArtistProfileUrl "websiteUrl" apuWebsiteUrl
  normalizedFeaturedVideoUrl <- validateArtistProfileUrl "featuredVideoUrl" apuFeaturedVideoUrl
  pure payload
    { apuSlug = normalizedSlug
    , apuHeroImageUrl = normalizedHeroImageUrl
    , apuSpotifyUrl = normalizedSpotifyUrl
    , apuYoutubeUrl = normalizedYoutubeUrl
    , apuWebsiteUrl = normalizedWebsiteUrl
    , apuFeaturedVideoUrl = normalizedFeaturedVideoUrl
    }

validateArtistProfileSlug :: Maybe Text -> Either Text (Maybe Text)
validateArtistProfileSlug Nothing = Right Nothing
validateArtistProfileSlug (Just rawSlug) =
  case cleanOptionalText (Just rawSlug) of
    Nothing -> Right Nothing
    Just slugVal
      | T.length normalizedSlug > maxArtistProfileSlugChars ->
          Left "artist profile slug must be 96 characters or fewer"
      | isValidArtistProfileSlug normalizedSlug ->
          Right (Just normalizedSlug)
      | otherwise ->
          Left "artist profile slug must contain only lowercase ASCII letters, numbers, and hyphens"
      where
        normalizedSlug = T.toLower slugVal

maxArtistProfileSlugChars :: Int
maxArtistProfileSlugChars = 96

isValidArtistProfileSlug :: Text -> Bool
isValidArtistProfileSlug slugVal =
  T.any isArtistProfileSlugAtom slugVal
    && T.all isArtistProfileSlugChar slugVal
    && T.head slugVal /= '-'
    && T.last slugVal /= '-'

isArtistProfileSlugChar :: Char -> Bool
isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-'

isArtistProfileSlugAtom :: Char -> Bool
isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch

validateArtistProfileUrl :: Text -> Maybe Text -> Either Text (Maybe Text)
validateArtistProfileUrl _ Nothing = Right Nothing
validateArtistProfileUrl fieldName (Just rawUrl) =
  case cleanOptionalText (Just rawUrl) of
    Nothing -> Right Nothing
    Just urlVal
      | T.length urlVal > maxArtistProfileUrlChars ->
          Left (fieldName <> " must be 2048 characters or fewer")
      | T.any isUnsafeArtistProfileUrlChar urlVal ->
          Left
            ( fieldName
                <> " must not contain whitespace, control, or hidden formatting characters"
            )
      | isAbsoluteArtistProfileHttpUrl urlVal ->
          Right (Just urlVal)
      | otherwise ->
          Left (fieldName <> " must be an absolute public http or https URL")

maxArtistProfileUrlChars :: Int
maxArtistProfileUrlChars = 2048

isAbsoluteArtistProfileHttpUrl :: Text -> Bool
isAbsoluteArtistProfileHttpUrl = PublicUrl.isValidHttpUrl

isUnsafeArtistProfileUrlChar :: Char -> Bool
isUnsafeArtistProfileUrlChar ch =
  isSpace ch
    || isControl ch
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

upsertArtistProfileRecord
  :: MonadIO m
  => PartyId
  -> ArtistProfileUpsert
  -> UTCTime
  -> SqlPersistT m (Either Text ArtistProfileDTO)
upsertArtistProfileRecord artistKey ArtistProfileUpsert{..} now = do
  resolvedGenres <- resolvePublishedGenreSelections "apuGenreIds" apuGenreIds
  case resolvedGenres of
    Left err -> pure (Left err)
    Right genres -> Right <$> persistProfile genres
  where
    persistProfile genres = do
      let trimmedDisplay = cleanOptionalText apuDisplayName
          normalizedSlug = cleanOptionalText apuSlug
          normalizedBio = cleanOptionalText apuBio
          normalizedCity = cleanOptionalText apuCity
          normalizedHeroImageUrl = cleanOptionalText apuHeroImageUrl
          normalizedSpotifyArtistId = cleanOptionalText apuSpotifyArtistId
          normalizedSpotifyUrl = cleanOptionalText apuSpotifyUrl
          normalizedYoutubeChannelId = cleanOptionalText apuYoutubeChannelId
          normalizedYoutubeUrl = cleanOptionalText apuYoutubeUrl
          normalizedWebsiteUrl = cleanOptionalText apuWebsiteUrl
          normalizedFeaturedVideoUrl = cleanOptionalText apuFeaturedVideoUrl
          normalizedHighlights = cleanOptionalText apuHighlights
          displayUpdate =
            case trimmedDisplay of
              Just name | not (T.null name) -> Just (M.PartyDisplayName =. name)
              _                             -> Nothing
      case displayUpdate of
        Just upd -> update artistKey [upd]
        Nothing  -> pure ()
      _ <- upsert
        ArtistProfile
          { artistProfileArtistPartyId    = artistKey
          , artistProfileSlug             = normalizedSlug
          , artistProfileBio              = normalizedBio
          , artistProfileCity             = normalizedCity
          , artistProfileHeroImageUrl     = normalizedHeroImageUrl
          , artistProfileSpotifyArtistId  = normalizedSpotifyArtistId
          , artistProfileSpotifyUrl       = normalizedSpotifyUrl
          , artistProfileYoutubeChannelId = normalizedYoutubeChannelId
          , artistProfileYoutubeUrl       = normalizedYoutubeUrl
          , artistProfileWebsiteUrl       = normalizedWebsiteUrl
          , artistProfileFeaturedVideoUrl = normalizedFeaturedVideoUrl
          , artistProfileGenres           = Nothing
          , artistProfileHighlights       = normalizedHighlights
          , artistProfileStripeAccountId  = Nothing
          , artistProfileCountryCode       = Nothing
          , artistProfileCountryId         = Nothing
          , artistProfileCreatedAt        = now
          , artistProfileUpdatedAt        = Just now
          }
        [ ArtistProfileSlug             =. normalizedSlug
        , ArtistProfileBio              =. normalizedBio
        , ArtistProfileCity             =. normalizedCity
        , ArtistProfileHeroImageUrl     =. normalizedHeroImageUrl
        , ArtistProfileSpotifyArtistId  =. normalizedSpotifyArtistId
        , ArtistProfileSpotifyUrl       =. normalizedSpotifyUrl
        , ArtistProfileYoutubeChannelId =. normalizedYoutubeChannelId
        , ArtistProfileYoutubeUrl       =. normalizedYoutubeUrl
        , ArtistProfileWebsiteUrl       =. normalizedWebsiteUrl
        , ArtistProfileFeaturedVideoUrl =. normalizedFeaturedVideoUrl
        , ArtistProfileHighlights       =. normalizedHighlights
        , ArtistProfileUpdatedAt        =. Just now
        ]
      deleteWhere [ArtistProfileGenreMembershipArtistPartyId ==. artistKey]
      forM_ (zip [0 :: Int ..] genres) $ \(position, (genreId, _)) ->
        insert_ ArtistProfileGenreMembership
          { artistProfileGenreMembershipArtistPartyId = artistKey
          , artistProfileGenreMembershipGenreId = genreId
          , artistProfileGenreMembershipSortOrder = position
          , artistProfileGenreMembershipCreatedAt = now
          }
      mDto <- loadArtistProfileDTO artistKey
      case mDto of
        Just dto -> pure dto
        Nothing -> do
          hasAccount <- artistHasUserAccount [artistKey]
          pure (emptyDto artistKey hasAccount)

resolvePublishedGenreSelections
  :: MonadIO m
  => Text
  -> [UUID]
  -> SqlPersistT m (Either Text [(UUID, Text)])
resolvePublishedGenreSelections fieldName rawGenreIds
  | Set.size uniqueGenreIds /= length rawGenreIds =
      pure (Left (fieldName <> " must not contain duplicates"))
  | otherwise = sequence <$> forM rawGenreIds resolveOne
  where
    uniqueGenreIds = Set.fromList rawGenreIds
    resolveOne genreId = do
      mGenre <- get (Catalog.GenreKey genreId)
      case mGenre of
        Nothing -> pure (Left (fieldName <> " contains an unknown genre id: " <> UUID.toText genreId))
        Just genre -> do
          mCatalog <- get (Catalog.genreCatalogId genre)
          mState <- get (Catalog.genreWorkflowStateId genre)
          pure $
            if Catalog.genreActive genre
                && maybe False ((== "genres") . Catalog.catalogDefinitionCode) mCatalog
                && maybe False
                  (\state -> Catalog.workflowStateActive state && Catalog.workflowStateCode state == "published")
                  mState
              then Right (genreId, Catalog.genreNameEs genre)
              else Left (fieldName <> " contains a genre that is not active and published: " <> UUID.toText genreId)

emptyDto :: PartyId -> Bool -> ArtistProfileDTO
emptyDto artistKey hasAccount = ArtistProfileDTO
  { apArtistId         = fromSqlKey artistKey
  , apDisplayName      = ""
  , apSlug             = Nothing
  , apBio              = Nothing
  , apCity             = Nothing
  , apHeroImageUrl     = Nothing
  , apSpotifyArtistId  = Nothing
  , apSpotifyUrl       = Nothing
  , apYoutubeChannelId = Nothing
  , apYoutubeUrl       = Nothing
  , apWebsiteUrl       = Nothing
  , apFeaturedVideoUrl = Nothing
  , apGenres           = Nothing
  , apGenreIds         = []
  , apHighlights       = Nothing
  , apOfficialName     = Nothing
  , apCountry          = Nothing
  , apInstagramUrl     = Nothing
  , apSocialLinks      = Nothing
  , apDiscography      = Nothing
  , apAchievements     = Nothing
  , apHeroOriginalUrl  = Nothing
  , apHeroSquareUrl    = Nothing
  , apHeroLandscapeUrl = Nothing
  , apHeroResponsiveUrls = Nothing
  , apHeroFocalPoint   = Nothing
  , apLastVerifiedAt   = Nothing
  , apConfidence       = Nothing
  , apReviewStatus     = Nothing
  , apFollowerCount    = 0
  , apHasUserAccount   = hasAccount
  }

loadAllArtistProfilesDTO :: MonadIO m => SqlPersistT m [ArtistProfileDTO]
loadAllArtistProfilesDTO = do
  profiles <- selectList [] [Asc ArtistProfileArtistPartyId]
  buildArtistProfileDTOs profiles

loadArtistProfileDTO :: MonadIO m => PartyId -> SqlPersistT m (Maybe ArtistProfileDTO)
loadArtistProfileDTO artistId = do
  mEntity <- getBy (UniqueArtistProfile artistId)
  case mEntity of
    Nothing    -> pure Nothing
    Just entity -> do
      dtos <- buildArtistProfileDTOs [entity]
      pure (listToMaybe dtos)

loadArtistProfileBySlugDTO :: MonadIO m => Text -> SqlPersistT m (Maybe ArtistProfileDTO)
loadArtistProfileBySlugDTO rawSlug = do
  let slugVal = T.toLower (T.strip rawSlug)
  if T.null slugVal
    then pure Nothing
    else do
      mEntity <- selectFirst [ArtistProfileSlug ==. Just slugVal] [Asc ArtistProfileArtistPartyId]
      case mEntity of
        Nothing     -> pure Nothing
        Just entity -> do
          dtos <- buildArtistProfileDTOs [entity]
          pure (listToMaybe dtos)

loadOrCreateArtistProfileDTO :: MonadIO m => PartyId -> SqlPersistT m ArtistProfileDTO
loadOrCreateArtistProfileDTO artistId = do
  _ <- ensureArtistProfileEntity artistId
  mDto <- loadArtistProfileDTO artistId
  case mDto of
    Just dto -> pure dto
    Nothing -> do
      hasAccount <- artistHasUserAccount [artistId]
      pure (emptyDto artistId hasAccount)

ensureArtistProfileEntity :: MonadIO m => PartyId -> SqlPersistT m (Entity ArtistProfile)
ensureArtistProfileEntity artistId = do
  mProfile <- getBy (UniqueArtistProfile artistId)
  case mProfile of
    Just ent -> pure ent
    Nothing -> do
      now <- liftIO getCurrentTime
      let record = ArtistProfile
            { artistProfileArtistPartyId    = artistId
            , artistProfileSlug             = Nothing
            , artistProfileBio              = Nothing
            , artistProfileCity             = Nothing
            , artistProfileHeroImageUrl     = Nothing
            , artistProfileSpotifyArtistId  = Nothing
            , artistProfileSpotifyUrl       = Nothing
            , artistProfileYoutubeChannelId = Nothing
            , artistProfileYoutubeUrl       = Nothing
            , artistProfileWebsiteUrl       = Nothing
            , artistProfileFeaturedVideoUrl = Nothing
            , artistProfileGenres           = Nothing
            , artistProfileHighlights       = Nothing
            , artistProfileStripeAccountId  = Nothing
            , artistProfileCountryCode       = Nothing
            , artistProfileCountryId         = Nothing
            , artistProfileCreatedAt        = now
            , artistProfileUpdatedAt        = Nothing
            }
      inserted <- insertBy record
      pure (either id (\key -> Entity key record) inserted)

searchArtistProfilesDTO
  :: MonadIO m
  => Maybe Text
  -> Maybe UUID
  -> SqlPersistT m [ArtistProfileDTO]
searchArtistProfilesDTO rawQuery genreId = do
  dtos <- loadAllArtistProfilesDTO
  let mQuery = normalizeSearchTerm rawQuery
  pure
    [ dto
    | dto <- dtos
    , profileMatchesQuery mQuery dto
    , profileMatchesGenre genreId dto
    ]

normalizeSearchTerm :: Maybe Text -> Maybe Text
normalizeSearchTerm raw =
  T.toCaseFold <$> cleanOptionalText raw

profileMatchesQuery :: Maybe Text -> ArtistProfileDTO -> Bool
profileMatchesQuery Nothing _ = True
profileMatchesQuery (Just needle) ArtistProfileDTO{..} =
  any (matchesText needle)
    [ Just apDisplayName
    , apSlug
    , apBio
    , apCity
    , apGenres
    , apHighlights
    ]

profileMatchesGenre :: Maybe UUID -> ArtistProfileDTO -> Bool
profileMatchesGenre Nothing _ = True
profileMatchesGenre (Just genreId) ArtistProfileDTO{..} =
  genreId `elem` apGenreIds

matchesText :: Text -> Maybe Text -> Bool
matchesText needle raw =
  maybe False (T.isInfixOf needle . T.toCaseFold) raw

buildArtistProfileDTOs :: MonadIO m => [Entity ArtistProfile] -> SqlPersistT m [ArtistProfileDTO]
buildArtistProfileDTOs profiles = do
  let artistIds = map (artistProfileArtistPartyId . entityVal) profiles
  nameMap <- fetchPartyNameMap artistIds
  followerCounts <- fetchFollowerCounts artistIds
  accountMap <- fetchArtistAccountMap artistIds
  genreSelectionMap <- fetchArtistGenreSelectionMap artistIds
  enrichmentMap <- fetchArtistEnrichmentMap artistIds
  pure (map (artistProfileEntityToDTO nameMap followerCounts accountMap genreSelectionMap enrichmentMap) profiles)

fetchArtistGenreSelectionMap
  :: MonadIO m
  => [PartyId]
  -> SqlPersistT m (Map.Map PartyId [(UUID, Text)])
fetchArtistGenreSelectionMap artistIds
  | null artistIds = pure Map.empty
  | otherwise = do
      memberships <- selectList
        [ArtistProfileGenreMembershipArtistPartyId <-. artistIds]
        [ Asc ArtistProfileGenreMembershipArtistPartyId
        , Asc ArtistProfileGenreMembershipSortOrder
        ]
      let genreIds = Set.toList . Set.fromList $
            map (artistProfileGenreMembershipGenreId . entityVal) memberships
      genres <- if null genreIds
        then pure []
        else selectList [Catalog.GenreId <-. map Catalog.GenreKey genreIds] []
      let genreMap = Map.fromList
            [ (genreId, Catalog.genreNameEs genre)
            | Entity (Catalog.GenreKey genreId) genre <- genres
            ]
      pure $ foldl' (appendMembership genreMap) Map.empty memberships
  where
    appendMembership genreMap acc (Entity _ membership) =
      let artistId = artistProfileGenreMembershipArtistPartyId membership
          genreId = artistProfileGenreMembershipGenreId membership
      in case Map.lookup genreId genreMap of
          Nothing -> acc
          Just label -> Map.insertWith (flip (++)) artistId [(genreId, label)] acc

fetchArtistAccountMap :: MonadIO m => [PartyId] -> SqlPersistT m (Map.Map PartyId Bool)
fetchArtistAccountMap ids
  | null ids  = pure Map.empty
  | otherwise = do
      creds <- selectList [UserCredentialPartyId <-. ids] []
      let partyIds = Set.fromList (map (userCredentialPartyId . entityVal) creds)
      pure $ Map.fromList [ (pid, True) | pid <- Set.toList partyIds ]

fetchPartyNameMap :: MonadIO m => [PartyId] -> SqlPersistT m (Map.Map PartyId Text)
fetchPartyNameMap partyIds = do
  parties <- if null partyIds then pure [] else selectList [PartyId <-. partyIds] []
  pure $ Map.fromList [ (entityKey p, M.partyDisplayName (entityVal p)) | p <- parties ]

-- | Accounts created without a name carry a placeholder. The first public name
-- the owner saves becomes the account name too. The check and the write are one
-- statement, so a name that staff save at the same time is never replaced.
replacePlaceholderPartyName :: MonadIO m => PartyId -> Text -> SqlPersistT m ()
replacePlaceholderPartyName partyId chosenName =
  updateWhere
    [PartyId ==. partyId, PartyDisplayName ==. initialAccountName Nothing]
    [PartyDisplayName =. chosenName]

fetchFollowerCounts :: MonadIO m => [PartyId] -> SqlPersistT m (Map.Map PartyId Int)
fetchFollowerCounts ids
  | null ids  = pure Map.empty
  | otherwise = do
      follows <- selectList [FanFollowArtistPartyId <-. ids] []
      pure $ foldl' (\acc (Entity _ fol) -> Map.insertWith (+) (fanFollowArtistPartyId fol) 1 acc) Map.empty follows

fetchArtistProfileMap :: MonadIO m => [PartyId] -> SqlPersistT m (Map.Map PartyId ArtistProfile)
fetchArtistProfileMap ids
  | null ids  = pure Map.empty
  | otherwise = do
      profiles <- selectList [ArtistProfileArtistPartyId <-. ids] []
      pure $ Map.fromList [ (artistProfileArtistPartyId (entityVal ap), entityVal ap) | ap <- profiles ]

fetchArtistEnrichmentMap :: MonadIO m => [PartyId] -> SqlPersistT m (Map.Map PartyId ArtistProfileEnrichment)
fetchArtistEnrichmentMap ids
  | null ids = pure Map.empty
  | otherwise = do
      rows <- selectList [ArtistProfileEnrichmentArtistPartyId <-. ids] []
      pure $ Map.fromList
        [ (artistProfileEnrichmentArtistPartyId (entityVal row), entityVal row)
        | row <- rows
        ]

artistProfileEntityToDTO
  :: Map.Map PartyId Text
  -> Map.Map PartyId Int
  -> Map.Map PartyId Bool
  -> Map.Map PartyId [(UUID, Text)]
  -> Map.Map PartyId ArtistProfileEnrichment
  -> Entity ArtistProfile
  -> ArtistProfileDTO
artistProfileEntityToDTO nameMap followMap accountMap genreSelectionMap enrichmentMap (Entity _ prof) =
  let artistId = artistProfileArtistPartyId prof
      displayName = Map.findWithDefault "Artista" artistId nameMap
      followerCount = Map.findWithDefault 0 artistId followMap
      hasAccount = Map.findWithDefault False artistId accountMap
      genreSelections = Map.findWithDefault [] artistId genreSelectionMap
      genreLabels = map snd genreSelections
      enrichment = Map.lookup artistId enrichmentMap
      displayGenres =
        if null genreLabels
          then artistProfileGenres prof
          else Just (T.intercalate ", " genreLabels)
  in ArtistProfileDTO
      { apArtistId         = fromSqlKey artistId
      , apDisplayName      = displayName
      , apSlug             = artistProfileSlug prof
      , apBio              = artistProfileBio prof
      , apCity             = artistProfileCity prof
      , apHeroImageUrl     = artistProfileHeroImageUrl prof
      , apSpotifyArtistId  = artistProfileSpotifyArtistId prof
      , apSpotifyUrl       = artistProfileSpotifyUrl prof
      , apYoutubeChannelId = artistProfileYoutubeChannelId prof
      , apYoutubeUrl       = artistProfileYoutubeUrl prof
      , apWebsiteUrl       = artistProfileWebsiteUrl prof
      , apFeaturedVideoUrl = artistProfileFeaturedVideoUrl prof
      , apGenres           = displayGenres
      , apGenreIds         = map fst genreSelections
      , apHighlights       = artistProfileHighlights prof
      , apOfficialName     = enrichment >>= artistProfileEnrichmentOfficialName
      , apCountry          = enrichment >>= artistProfileEnrichmentCountry
      , apInstagramUrl     = enrichment >>= artistProfileEnrichmentInstagramUrl
      , apSocialLinks      = enrichment >>= artistProfileEnrichmentSocialLinks
      , apDiscography      = enrichment >>= artistProfileEnrichmentDiscography
      , apAchievements     = enrichment >>= artistProfileEnrichmentAchievements
      , apHeroOriginalUrl  = enrichment >>= artistProfileEnrichmentHeroOriginalUrl
      , apHeroSquareUrl    = enrichment >>= artistProfileEnrichmentHeroSquareUrl
      , apHeroLandscapeUrl = enrichment >>= artistProfileEnrichmentHeroLandscapeUrl
      , apHeroResponsiveUrls = enrichment >>= artistProfileEnrichmentHeroResponsiveUrls
      , apHeroFocalPoint   = enrichment >>= artistProfileEnrichmentHeroFocalPoint
      , apLastVerifiedAt   = enrichment >>= artistProfileEnrichmentLastVerifiedAt
      , apConfidence       = enrichment >>= artistProfileEnrichmentConfidence
      , apReviewStatus     = artistProfileEnrichmentReviewStatus <$> enrichment
      , apFollowerCount    = followerCount
      , apHasUserAccount   = hasAccount
      }

artistHasUserAccount :: MonadIO m => [PartyId] -> SqlPersistT m Bool
artistHasUserAccount [] = pure False
artistHasUserAccount ids = do
  let keySet = Set.fromList ids
  creds <- selectList [UserCredentialPartyId <-. Set.toList keySet] [LimitTo 1]
  pure (not (null creds))
