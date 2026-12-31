{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module TDF.ServerAdmin
  ( adminServer
  , dedupeAdminEmailRecipients
  , buildAdminUsernameCandidate
  , normalizeAdminEmailAddress
  , normalizeAdminUsername
  , normalizeAdminEmailBodyLines
  , resolveAdminEmailTestBody
  , validateAdminEmailBodyLines
  , parseSocialErrorsChannel
  , SocialUnholdLookup(..)
  , validateSocialUnholdLookup
  , validateSocialUnholdNote
  , validateSocialErrorsLimit
  , validateAdminLogsLimit
  , validateUserCommunicationHistoryLimit
  , validateAdminWhatsAppSendMode
  , validateAdminWhatsAppMessageBody
  , resolveAdminWhatsAppSendPhone
  , resolveAdminWhatsAppResendPhone
  , resolveAdminWhatsAppResendBody
  , validateAdminEmailSubject
  , validateOptionalAdminEmailName
  , validateAdminEmailCtaUrl
  , validateAdminEmailBroadcastLimit
  , validateOptionalAdminUsername
  , validateAdminPassword
  , validateDropdownOptionCategory
  , validateDropdownOptionValue
  , validateDropdownOptionLabel
  , validateBrainEntryId
  , validateBrainEntryTitle
  , validateBrainEntryBody
  , validateBrainEntryCategory
  , normalizeBrainEntryTags
  ) where

import TDF.Server.DomoRefunds (domoRefundAdminServer, domoCancellationView)
import TDF.Server.RecordsIngestion (recordsIngestionServer)
import           Control.Exception      (SomeException, try)
import           Control.Applicative    ((<|>))
import           Control.Monad          (forM, unless, when)
import           Control.Monad.Except   (MonadError)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Reader   (MonadReader, asks)
import           Crypto.BCrypt          (hashPasswordUsingPolicy, slowerBcryptHashingPolicy)
import           Data.Foldable          (for_)
import           Data.Char              ( GeneralCategory
                                          ( Format
                                          , LineSeparator
                                          , ParagraphSeparator
                                          )
                                        , generalCategory
                                        , isAlphaNum
                                        , isAsciiLower
                                        , isControl
                                        , isDigit
                                        , isSpace
                                        )
import           Data.List              (nub)
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (catMaybes, fromMaybe, isJust, isNothing)
import           Data.Int               (Int64)
import qualified Data.Set               as Set
import           Data.Text              (Text)
import qualified Data.Text              as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Lazy   as BL
import           Data.Time              (diffUTCTime, getCurrentTime)
import           Database.Persist       ( (==.), (!=.), (<-.), (||.)
                                        , (=.)
                                        , count
                                        , updateWhere
                                        , Entity(..)
                                        , Update
                                        , SelectOpt(..)
                                        , selectFirst
                                        , selectList
                                        , get
                                        , getBy
                                        , getJust
                                        , update
                                        , getEntity
                                        , getJustEntity
                                        , insert
                                        )
import           Database.Persist.Sql   ( SqlPersistT
                                        , Single(..)
                                        , fromSqlKey
                                        , rawSql
                                        , runSqlPool
                                        , toSqlKey
                                        )
import           Servant
import           Web.PathPieces         (PathPiece, fromPathPiece, toPathPiece)

import           TDF.API.Admin          ( AdminAPI
                                        , SocialDeliveryDesignation(..)
                                        , DomoQuoteCancelRequest(..)
                                        , AdminEmailBroadcastRecipientDTO(..)
                                        , AdminEmailBroadcastRequest(..)
                                        , AdminEmailBroadcastResponse(..)
                                        , AdminWhatsAppResendRequest(..)
                                        , AdminWhatsAppSendRequest(..)
                                        , AdminWhatsAppSendResponse(..)
                                        , ArtistEnrichmentOverviewDTO(..)
                                        , ArtistEnrichmentRunRequest(..)
                                        , BrainEntryCreate(..)
                                        , BrainEntryDTO(..)
                                        , BrainEntryUpdate(..)
                                        , ConnectOnboardingLinkRequest(..)
                                        , ConnectOnboardingLinkResponse(..)
                                        , EmailTestRequest(..)
                                        , EmailTestResponse(..)
                                        , RagIndexStatus(..)
                                        , RagRefreshResponse(..)
                                        , SocialUnholdRequest(..)
                                        , UserCommunicationHistoryDTO(..)
                                        , WhatsAppMessageAdminDTO(..)
                                        )
import qualified TDF.Services.Stripe    as Stripe
import qualified TDF.Commerce.DomoCancellation as DomoCancellation
import qualified TDF.Commerce.DomoCancellationStore as DomoCancel
import qualified Data.UUID              as UUID
import           TDF.API.Types          ( DropdownOptionCreate(..)
                                        , DropdownOptionDTO(..)
                                        , DropdownOptionUpdate(..)
                                        , UserAccountCreate(..)
                                        , UserAccountDTO(..)
                                        , UserAccountUpdate(..)
                                        )
import           TDF.DTO                ( ArtistProfileUpsert(..)
                                        , ArtistReleaseDTO(..)
                                        , ArtistReleaseUpsert(..)
                                        )
import           TDF.Auth               ( AuthedUser
                                        , ModuleAccess(..)
                                        , auPartyId
                                        , lockCredentialForSession
                                        , revokeInteractiveSessions
                                        , hasStrictAdminAccess
                                        , validateModuleAccess
                                        , moduleName
                                        , secretTokenMatches
                                        )
import           TDF.DB                 (Env(..))
import           TDF.Catalog.Security   (loadCanonicalPartyRoles)
import           TDF.Auth.ProviderPicture (ensureFanProfileIfMissing)
import           TDF.Config             ( defaultLocale
                                        , defaultTimezone
                                        , ragRefreshHours
                                        , seedTriggerToken
                                        , stripeSecretKey
                                        , stripeWebhookSecret
                                        , isWebadorSmtpHost
                                        , smtpHost
                                        )
import           TDF.Models
import           TDF.Internationalization (normalizeCountryCode)
import qualified TDF.Catalog.Models as Catalog
import           TDF.ModelsExtra (DropdownOption(..))
import qualified TDF.ModelsExtra as ME
import           TDF.WhatsApp.History   ( OutgoingWhatsAppRecord(..)
                                        , cleanMaybeText
                                        , isWhatsAppTemplatePlaceholder
                                        , messageBelongsToParty
                                        , normalizeWhatsAppPhone
                                        , phoneLookupAliases
                                        , recordOutgoingWhatsAppMessage
                                        , resolvePartyPhones
                                        )
import           TDF.WhatsApp.Transport (loadWhatsAppEnv, sendWhatsAppTextIO)
import qualified TDF.CampaignAutomation as CampaignAutomation
import qualified TDF.Trials.Server      as TrialsServer
                                            ( hasAmbiguousPublicUrlPath
                                            , isValidHttpUrl
                                            )
import           Data.Aeson (object, withObject, (.:), (.=))
import           Data.Aeson.Types (parseMaybe)
import           TDF.Seed               (seedAll)
import qualified TDF.Email              as Email
import qualified TDF.Email.Service      as EmailSvc
import           TDF.Artists.Promotion  ( createArtistPromoSlotRecord
                                        , deleteArtistPromoSlotRecord
                                        , generateArtistPromoDayReportPdf
                                        , listArtistPromoSlotsForDay
                                        , loadArtistPromoDayReport
                                        , updateArtistPromoSlotRecord
                                        )
import           TDF.Artists.Enrichment ( createArtistMediaAsset
                                        , createArtistIdentityCandidate
                                        , createArtistResearchSource
                                        , createArtistSuggestion
                                        , decideArtistIdentityCandidate
                                        , decideArtistSuggestion
                                        , decideArtistSuggestionSet
                                        , loadArtistEnrichmentOverview
                                        , runArtistEnrichment
                                        , updateArtistEnrichmentRun
                                        )
import qualified TDF.Handlers.InputList as InputList
import           TDF.Profiles.Artist    ( loadAllArtistProfilesDTO
                                        , upsertArtistProfileRecord
                                        , validateArtistProfileUpsert
                                        )
import           TDF.LogBuffer          ( LogEntry(..), LogLevel(..), addLog, getRecentLogs, clearLogs )
import           TDF.DTO                ( LogEntryDTO(..) )
import           TDF.RagStore           (getRagIndexStats, refreshRagIndex)
import           TDF.UserActivity       ( listRecentUserActivities
                                        , recordUserActivity
                                        , validateUserActivityLimit
                                        )
import           System.IO              (hPutStrLn, stderr)

data SocialUnholdLookup
  = SocialUnholdByExternalId Text
  | SocialUnholdBySenderId Text
  deriving (Show, Eq)

ensureAdminSeedToken
  :: ( MonadReader Env m
     , MonadError ServerError m
     )
  => Maybe Text
  -> m ()
ensureAdminSeedToken rawToken = do
  cfg <- asks envConfig
  let encodeBody = BL.fromStrict . TE.encodeUtf8
      missingHeader =
        throwError err401 { errBody = encodeBody "Missing X-Seed-Token header" }
      disabled =
        throwError err403 { errBody = encodeBody "Seeding endpoint disabled" }
      invalid =
        throwError err403 { errBody = encodeBody "Invalid seed token" }
      malformed =
        throwError err400 { errBody = encodeBody "Malformed X-Seed-Token header" }
      invalidTokenChar ch =
        isSpace ch
          || isControl ch
          || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]
  secret <- maybe disabled pure (seedTriggerToken cfg)
  token <- maybe missingHeader pure rawToken
  when (T.null (T.strip token)) missingHeader
  when (token /= T.strip token || T.any invalidTokenChar token) malformed
  unless (secretTokenMatches token secret) invalid

adminServer
  :: ( MonadReader Env m
     , MonadIO m
     , MonadError ServerError m
     )
  => AuthedUser
  -> ServerT AdminAPI m
adminServer user =
       seedHandler
  :<|> dropdownRouter
  :<|> usersRouter
  :<|> userCommunicationsRouter
  :<|> artistsRouter
  :<|> logsRouter
  :<|> activityHandler
  :<|> emailTestHandler
  :<|> brainRouter
  :<|> ragRouter
  :<|> socialRouter
  :<|> domoRouter
  :<|> domoRefundAdminServer user
  :<|> recordsIngestionServer user
  where
    domoRouter = domoCancelHandler

    -- PAY-DOMO-CANCEL-001: strict administrators cancel Domo quotes; the
    -- approved policy prices the refund and the request is created with the
    -- administrator as requester (a different party must approve it).
    domoCancelHandler rawQuoteId DomoQuoteCancelRequest{..} = do
      ensureStrictAdmin user
      ensureModule ModuleAdmin user
      let encodeBody = BL.fromStrict . TE.encodeUtf8
      quoteId <- case UUID.fromText (T.strip rawQuoteId) of
        Just parsed -> pure (UUID.toText parsed)
        Nothing -> throwError err400 { errBody = "quoteId must be a UUID" }
      canceller <- case T.toLower (T.strip dqcCanceller) of
        "customer" -> pure DomoCancellation.CancelledByCustomer
        "tdf" -> pure DomoCancellation.CancelledByTdf
        _ -> throwError err400 { errBody = "canceller must be \"customer\" or \"tdf\"" }
      note <- either throwError pure (validateSocialUnholdNote dqcNote)
      now <- liftIO getCurrentTime
      outcome <- withPool $ DomoCancel.cancelDomoQuote DomoCancel.CancellationRequest
        { DomoCancel.crQuoteId = quoteId
        , DomoCancel.crActor = DomoCancel.OperatorActor (fromSqlKey (auPartyId user))
        , DomoCancel.crCanceller = canceller
        , DomoCancel.crNote = note
        , DomoCancel.crNow = now
        }
      record <- case outcome of
        Left DomoCancel.CancellationNotFound -> throwError err404 { errBody = "Domo quote not found" }
        Left (DomoCancel.CancellationNotAllowed message) -> throwError err409 { errBody = encodeBody message }
        Left (DomoCancel.CancellationPolicyUnavailable message) -> throwError err503 { errBody = encodeBody message }
        Left (DomoCancel.CancellationRefundRejected message) -> throwError err409 { errBody = encodeBody message }
        Right record -> pure record
      recordActivity "domo_quote" quoteId
        (if DomoCancel.dcrReplayed record then "cancellation_refund_requested" else "cancelled") $
        Just (object
          [ "canceller" .= DomoCancel.dcrCanceller record
          , "refundDueMinor" .= DomoCancel.dcrRefundDueMinor record
          , "retainedMinor" .= DomoCancel.dcrRetainedMinor record
          , "refundStatus" .= DomoCancel.dcrRefundStatus record
          , "policyVersion" .= DomoCancel.dcrPolicyVersion record
          ])
      pure (domoCancellationView record)

    seedHandler rawToken = do
      ensureStrictAdmin user
      ensureModule ModuleAdmin user
      ensureAdminSeedToken rawToken
      withPool seedAll
      pure NoContent

    dropdownRouter rawCategory =
           listOptions rawCategory
      :<|> createOption rawCategory
      :<|> updateOption rawCategory

    usersRouter =
           listUsers
      :<|> createUser
      :<|> userById

    userCommunicationsRouter =
           userCommunicationHistoryHandler
      :<|> userCommunicationSendHandler
      :<|> userCommunicationResendHandler
      :<|> registeredUserEmailBroadcastHandler

    userById userId =
           getUser userId
      :<|> updateUser userId

    artistsRouter =
      (listArtistProfilesAdmin :<|> upsertArtistProfileAdmin)
      :<|> (createArtistReleaseAdmin :<|> updateArtistReleaseAdmin)
      :<|> artistConnectOnboardingLinkAdmin
      :<|> artistPromotionsRouter
      :<|> artistEnrichmentRouter

    artistEnrichmentRouter =
         artistEnrichmentOverviewHandler
      :<|> (artistEnrichmentRunsHandler :<|> artistEnrichmentRunHandler :<|> artistEnrichmentRunUpdateHandler)
      :<|> artistEnrichmentRerunHandler
      :<|> artistResearchSourceCreateHandler
      :<|> artistSuggestionCreateHandler
      :<|> artistSuggestionDecisionHandler
      :<|> artistSuggestionSetDecisionHandler
      :<|> (artistIdentityCreateHandler :<|> artistIdentityDecisionHandler)
      :<|> artistMediaCreateHandler

    artistEnrichmentOverviewHandler mStatus mArtistId = do
      ensureStrictAdmin user
      withPool (loadArtistEnrichmentOverview mStatus mArtistId)

    artistEnrichmentRunsHandler = do
      ensureStrictAdmin user
      aeoRuns <$> withPool (loadArtistEnrichmentOverview Nothing Nothing)

    artistEnrichmentRunHandler request = do
      ensureStrictAdmin user
      withPool (runArtistEnrichment enrichmentActor request)

    artistEnrichmentRunUpdateHandler runId request = do
      ensureStrictAdmin user
      withPool (updateArtistEnrichmentRun runId request)

    artistEnrichmentRerunHandler rawArtistId request = do
      ensureStrictAdmin user
      artistId <- either throwError pure (validatePositiveAdminLookupId "artistId" rawArtistId)
      let scopedRequest = request { aerrArtistId = Just artistId }
      withPool (runArtistEnrichment enrichmentActor scopedRequest)

    artistResearchSourceCreateHandler request = do
      ensureStrictAdmin user
      now <- liftIO getCurrentTime
      withPool (createArtistResearchSource now request)

    artistSuggestionCreateHandler request = do
      ensureStrictAdmin user
      now <- liftIO getCurrentTime
      withPool (createArtistSuggestion now request)

    artistSuggestionDecisionHandler suggestionId decision = do
      ensureStrictAdmin user
      withPool (decideArtistSuggestion enrichmentActor (auPartyId user) suggestionId decision)

    artistSuggestionSetDecisionHandler artistId decision = do
      ensureStrictAdmin user
      withPool (decideArtistSuggestionSet enrichmentActor (auPartyId user) artistId decision)

    artistIdentityCreateHandler request = do
      ensureStrictAdmin user
      now <- liftIO getCurrentTime
      withPool (createArtistIdentityCandidate now request)

    artistIdentityDecisionHandler candidateId decision = do
      ensureStrictAdmin user
      withPool (decideArtistIdentityCandidate (auPartyId user) candidateId decision)

    artistMediaCreateHandler request = do
      ensureStrictAdmin user
      now <- liftIO getCurrentTime
      withPool (createArtistMediaAsset now request)

    enrichmentActor = "admin:" <> T.pack (show (fromSqlKey (auPartyId user)))

    logsRouter =
      listLogsHandler :<|> clearLogsProtected

    activityHandler mLimit = do
      ensureModule ModuleAdmin user
      limit <- either throwError pure (validateUserActivityLimit mLimit)
      withPool (listRecentUserActivities limit)

    listLogsHandler mLimit = do
      ensureModule ModuleAdmin user
      limit <- either throwError pure (validateAdminLogsLimit mLimit)
      getLogs limit

    clearLogsProtected = do
      ensureModule ModuleAdmin user
      result <- clearLogsHandler
      recordActivity "server_logs" "buffer" "clear" Nothing
      pure result

    emailTestHandler EmailTestRequest{..} = do
      ensureModule ModuleAdmin user
      cfg <- asks envConfig
      targetEmail <- maybe
        (throwError err400 { errBody = "Invalid email address" })
        pure
        (normalizeAdminEmailAddress etrEmail)
      subj <- either throwError pure $
        maybe (Right "Correo de prueba TDF") validateAdminEmailSubject etrSubject
      targetName <- either throwError pure (validateOptionalAdminEmailName etrName)
      ctaUrl <- either throwError pure (validateAdminEmailCtaUrl etrCtaUrl)
      body <- either throwError pure (resolveAdminEmailTestBody etrBody)
      let emailSvc = EmailSvc.mkEmailService cfg
          preMsg = "[Admin][EmailTest] Sending to " <> targetEmail <> " | subject: " <> subj
      liftIO $ addLog LogInfo preMsg
      sendResult <- liftIO $ try $
        EmailSvc.sendTestEmail
          emailSvc
          targetName
          targetEmail
          subj
          body
          ctaUrl
      case sendResult of
        Left (err :: SomeException) -> do
          let msg = "[Admin][EmailTest] Failed for " <> targetEmail <> ": " <> T.pack (show err)
          liftIO $ addLog LogError msg
          liftIO $ hPutStrLn stderr (T.unpack msg)
          recordActivity "admin_email_test" "test" "failed" $
            Just (object ["email" .= targetEmail, "subject" .= subj])
          pure EmailTestResponse { status = "error", message = Just msg }
        Right () -> do
          let msg = "[Admin][EmailTest] Sent to " <> targetEmail
          liftIO $ addLog LogInfo msg
          liftIO $ hPutStrLn stderr (T.unpack msg)
          recordActivity "admin_email_test" "test" "sent" $
            Just (object ["email" .= targetEmail, "subject" .= subj])
          pure EmailTestResponse { status = "sent", message = Nothing }

    brainRouter =
      brainListHandler :<|> brainCreateHandler :<|> brainUpdateHandler

    ragRouter =
      ragStatusHandler :<|> ragRefreshHandler

    socialRouter =
      socialUnholdHandler :<|> socialStatusHandler :<|> socialErrorsHandler
        :<|> socialDeliveryDesignationHandler

    -- AUTHORITY-094: only a strict administrator designates platform delivery
    -- channels; every change is recorded in social_sync_account_event.
    socialDeliveryDesignationHandler accountIdRaw SocialDeliveryDesignation{..} = do
      ensureStrictAdmin user
      ensureModule ModuleAdmin user
      when (accountIdRaw <= 0) $ throwError err400 { errBody = "accountId must be positive" }
      now <- liftIO getCurrentTime
      let accountKey = toSqlKey accountIdRaw :: SocialSyncAccountId
          actor = auPartyId user
      outcome <- withPool $ do
        mAccount <- get accountKey
        case mAccount of
          Nothing -> pure Nothing
          Just account -> do
            update accountKey $
              if sddDesignated
                then [ SocialSyncAccountDeliveryDesignated =. True
                     , SocialSyncAccountDesignatedByPartyId =. Just actor
                     , SocialSyncAccountDesignatedAt =. Just now
                     , SocialSyncAccountUpdatedAt =. Just now ]
                else [ SocialSyncAccountDeliveryDesignated =. False
                     , SocialSyncAccountDesignatedByPartyId =. Nothing
                     , SocialSyncAccountDesignatedAt =. Nothing
                     , SocialSyncAccountUpdatedAt =. Just now ]
            _ <- insert SocialSyncAccountEvent
              { socialSyncAccountEventAccountId = accountKey
              , socialSyncAccountEventActorPartyId = Just actor
              , socialSyncAccountEventEventType = if sddDesignated then "designated" else "undesignated"
              , socialSyncAccountEventFromPartyId = socialSyncAccountPartyId account
              , socialSyncAccountEventToPartyId = socialSyncAccountPartyId account
              , socialSyncAccountEventCreatedAt = now
              }
            pure (Just account)
      case outcome of
        Nothing -> throwError err404 { errBody = "Social sync account not found" }
        Just account -> do
          recordActivity "social_sync_account" (T.pack (show accountIdRaw))
            (if sddDesignated then "designate_delivery" else "undesignate_delivery")
            (Just (object ["platform" .= socialSyncAccountPlatform account, "note" .= sddNote]))
          pure (object
            [ "status" .= ("ok" :: Text)
            , "accountId" .= accountIdRaw
            , "platform" .= socialSyncAccountPlatform account
            , "externalUserId" .= socialSyncAccountExternalUserId account
            , "deliveryDesignated" .= sddDesignated
            , "ts" .= T.pack (show now)
            ])

    recordActivity entity entityId action details = do
      pool <- asks envPool
      result <- liftIO $ try $
        runSqlPool (recordUserActivity (Just (auPartyId user)) entity entityId action details) pool
      case result of
        Left (err :: SomeException) -> do
          liftIO $ addLog LogWarning $
            "[Admin][Activity] Failed to record "
              <> action
              <> " "
              <> entity
              <> "#"
              <> entityId
              <> ": "
              <> T.pack (show err)
        Right () -> pure ()

    socialUnholdHandler SocialUnholdRequest{..} = do
      ensureStrictAdmin user
      ensureModule ModuleAdmin user
      now <- liftIO getCurrentTime
      channel <- either throwError pure (parseSocialErrorsChannel (Just surChannel))
      lookupMode <- either throwError pure (validateSocialUnholdLookup surExternalId surSenderId)
      note <- either throwError pure (validateSocialUnholdNote surNote)
      case lookupMode of
        SocialUnholdByExternalId extId -> do
          found <- unholdByExternalId channel extId
          ensureSocialUnholdTargetFound channel found
          liftIO $ addLog LogInfo ("[Admin][Social] Unhold " <> channel <> " extId=" <> extId <> auditNoteSuffix note)
          recordActivity "social_message" extId "unhold" $
            Just (object ["channel" .= channel, "note" .= note])
          pure (object $
            [ "status" .= ("ok" :: Text)
            , "channel" .= channel
            , "externalId" .= extId
            , "ts" .= T.pack (show now)
            ] ++ maybe [] (\noteText -> ["note" .= noteText]) note)
        SocialUnholdBySenderId sid -> do
          res <- unholdLatestBySender channel sid note
          pure res

    socialStatusHandler = do
      ensureModule ModuleAdmin user
      ig <- withPool $ do
        pending <- count [InstagramMessageReplyStatus ==. "pending", InstagramMessageDirection ==. "incoming", InstagramMessageDeletedAt ==. Nothing]
        hold <- count [InstagramMessageReplyStatus ==. "hold", InstagramMessageDirection ==. "incoming", InstagramMessageDeletedAt ==. Nothing]
        err <- count [InstagramMessageReplyStatus ==. "error", InstagramMessageDirection ==. "incoming", InstagramMessageDeletedAt ==. Nothing]
        pure (pending, hold, err)
      fb <- withPool $ do
        pending <- count [ME.FacebookMessageReplyStatus ==. "pending", ME.FacebookMessageDirection ==. "incoming", ME.FacebookMessageDeletedAt ==. Nothing]
        hold <- count [ME.FacebookMessageReplyStatus ==. "hold", ME.FacebookMessageDirection ==. "incoming", ME.FacebookMessageDeletedAt ==. Nothing]
        err <- count [ME.FacebookMessageReplyStatus ==. "error", ME.FacebookMessageDirection ==. "incoming", ME.FacebookMessageDeletedAt ==. Nothing]
        pure (pending, hold, err)
      wa <- withPool $ do
        pending <- count [ME.WhatsAppMessageReplyStatus ==. "pending", ME.WhatsAppMessageDirection ==. "incoming"]
        hold <- count [ME.WhatsAppMessageReplyStatus ==. "hold", ME.WhatsAppMessageDirection ==. "incoming"]
        err <- count [ME.WhatsAppMessageReplyStatus ==. "error", ME.WhatsAppMessageDirection ==. "incoming"]
        pure (pending, hold, err)
      pure $ object
        [ "instagram" .= object ["pending" .= (let (p,_,_) = ig in p), "hold" .= (let (_,h,_) = ig in h), "error" .= (let (_,_,e) = ig in e)]
        , "facebook" .= object ["pending" .= (let (p,_,_) = fb in p), "hold" .= (let (_,h,_) = fb in h), "error" .= (let (_,_,e) = fb in e)]
        , "whatsapp" .= object ["pending" .= (let (p,_,_) = wa in p), "hold" .= (let (_,h,_) = wa in h), "error" .= (let (_,_,e) = wa in e)]
        ]

    socialErrorsHandler mChannel mLimit = do
      ensureModule ModuleAdmin user
      channel <- either throwError pure (parseSocialErrorsChannel mChannel)
      limit <- either throwError pure (validateSocialErrorsLimit mLimit)
      case channel of
        "instagram" -> do
          rows <- withPool $ selectList
            [ InstagramMessageDirection ==. "incoming"
            , InstagramMessageReplyStatus ==. "error"
            , InstagramMessageDeletedAt ==. Nothing
            ]
            [Desc InstagramMessageCreatedAt, LimitTo limit]
          pure $ object
            [ "channel" .= channel
            , "items" .= map (\(Entity _ m) -> object
                [ "externalId" .= instagramMessageExternalId m
                , "senderId" .= instagramMessageSenderId m
                , "text" .= instagramMessageText m
                , "replyError" .= instagramMessageReplyError m
                , "createdAt" .= instagramMessageCreatedAt m
                ]) rows
            ]
        "facebook" -> do
          rows <- withPool $ selectList
            [ ME.FacebookMessageDirection ==. "incoming"
            , ME.FacebookMessageReplyStatus ==. "error"
            , ME.FacebookMessageDeletedAt ==. Nothing
            ]
            [Desc ME.FacebookMessageCreatedAt, LimitTo limit]
          pure $ object
            [ "channel" .= channel
            , "items" .= map (\(Entity _ m) -> object
                [ "externalId" .= ME.facebookMessageExternalId m
                , "senderId" .= ME.facebookMessageSenderId m
                , "text" .= ME.facebookMessageText m
                , "replyError" .= ME.facebookMessageReplyError m
                , "createdAt" .= ME.facebookMessageCreatedAt m
                ]) rows
            ]
        "whatsapp" -> do
          rows <- withPool $ selectList
            [ ME.WhatsAppMessageDirection ==. "incoming"
            , ME.WhatsAppMessageReplyStatus ==. "error"
            ]
            [Desc ME.WhatsAppMessageCreatedAt, LimitTo limit]
          pure $ object
            [ "channel" .= channel
            , "items" .= map (\(Entity _ m) -> object
                [ "externalId" .= ME.whatsAppMessageExternalId m
                , "senderId" .= ME.whatsAppMessageSenderId m
                , "text" .= ME.whatsAppMessageText m
                , "replyError" .= ME.whatsAppMessageReplyError m
                , "createdAt" .= ME.whatsAppMessageCreatedAt m
                ]) rows
            ]
        _ -> throwError err400 { errBody = "channel inválido (instagram|facebook|whatsapp)" }

    -- A message already answered ("sent") is never put back in the reply queue:
    -- unholding it would make the auto-reply worker answer it a second time.
    unholdByExternalId channel extId =
      case channel of
        "instagram" -> withPool $ do
          let filters =
                [ InstagramMessageExternalId ==. extId
                , InstagramMessageDirection ==. "incoming"
                , InstagramMessageDeletedAt ==. Nothing
                , InstagramMessageReplyStatus !=. "sent"
                ]
          mRow <- selectFirst filters []
          case mRow of
            Nothing -> pure False
            Just _ -> do
              updateWhere
                filters
                [ InstagramMessageReplyStatus =. "pending"
                , InstagramMessageHoldReason =. Nothing
                , InstagramMessageHoldRequiredFields =. Nothing
                , InstagramMessageLastAttemptAt =. Nothing
                , InstagramMessageReplyError =. Nothing
                ]
              pure True
        "facebook" -> withPool $ do
          let filters =
                [ ME.FacebookMessageExternalId ==. extId
                , ME.FacebookMessageDirection ==. "incoming"
                , ME.FacebookMessageDeletedAt ==. Nothing
                , ME.FacebookMessageReplyStatus !=. "sent"
                ]
          mRow <- selectFirst filters []
          case mRow of
            Nothing -> pure False
            Just _ -> do
              updateWhere
                filters
                [ ME.FacebookMessageReplyStatus =. "pending"
                , ME.FacebookMessageHoldReason =. Nothing
                , ME.FacebookMessageHoldRequiredFields =. Nothing
                , ME.FacebookMessageLastAttemptAt =. Nothing
                , ME.FacebookMessageReplyError =. Nothing
                ]
              pure True
        "whatsapp" -> withPool $ do
          let filters =
                [ ME.WhatsAppMessageExternalId ==. extId
                , ME.WhatsAppMessageDirection ==. "incoming"
                , ME.WhatsAppMessageReplyStatus !=. "sent"
                ]
          mRow <- selectFirst filters []
          case mRow of
            Nothing -> pure False
            Just _ -> do
              updateWhere
                filters
                [ ME.WhatsAppMessageReplyStatus =. "pending"
                , ME.WhatsAppMessageHoldReason =. Nothing
                , ME.WhatsAppMessageHoldRequiredFields =. Nothing
                , ME.WhatsAppMessageLastAttemptAt =. Nothing
                , ME.WhatsAppMessageReplyError =. Nothing
                ]
              pure True
        _ -> throwError err400 { errBody = "channel inválido (instagram|facebook|whatsapp)" }

    unholdLatestBySender channel senderId note = do
      now <- liftIO getCurrentTime
      mExt <- case channel of
        "instagram" -> withPool $ do
          mRow <- selectFirst [InstagramMessageSenderId ==. senderId, InstagramMessageReplyStatus ==. "hold", InstagramMessageDirection ==. "incoming", InstagramMessageDeletedAt ==. Nothing] [Desc InstagramMessageCreatedAt]
          pure (fmap (instagramMessageExternalId . entityVal) mRow)
        "facebook" -> withPool $ do
          mRow <- selectFirst [ME.FacebookMessageSenderId ==. senderId, ME.FacebookMessageReplyStatus ==. "hold", ME.FacebookMessageDirection ==. "incoming", ME.FacebookMessageDeletedAt ==. Nothing] [Desc ME.FacebookMessageCreatedAt]
          pure (fmap (ME.facebookMessageExternalId . entityVal) mRow)
        "whatsapp" -> withPool $ do
          mRow <- selectFirst [ME.WhatsAppMessageSenderId ==. senderId, ME.WhatsAppMessageReplyStatus ==. "hold", ME.WhatsAppMessageDirection ==. "incoming"] [Desc ME.WhatsAppMessageCreatedAt]
          pure (fmap (ME.whatsAppMessageExternalId . entityVal) mRow)
        _ -> throwError err400 { errBody = "channel inválido (instagram|facebook|whatsapp)" }
      case mExt of
        Nothing ->
          throwError err404
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 ("No held incoming " <> channel <> " message found for senderId"))
            }
        Just extId -> do
          _ <- unholdByExternalId channel extId
          liftIO $ addLog LogInfo ("[Admin][Social] Unhold latest hold " <> channel <> " senderId=" <> senderId <> " extId=" <> extId <> auditNoteSuffix note)
          recordActivity "social_message" extId "unhold_latest" $
            Just (object ["channel" .= channel, "senderId" .= senderId, "note" .= note])
          pure (object $
            [ "status" .= ("ok" :: Text)
            , "channel" .= channel
            , "senderId" .= senderId
            , "externalId" .= extId
            , "ts" .= T.pack (show now)
            ] ++ maybe [] (\noteText -> ["note" .= noteText]) note)

    brainListHandler mIncludeInactive = do
      ensureModule ModuleAdmin user
      rows <- withPool $ do
        let filters =
              case mIncludeInactive of
                Just True -> []
                _ -> [ME.StudioBrainEntryActive ==. True]
        selectList filters [Desc ME.StudioBrainEntryUpdatedAt, LimitTo 200]
      pure (map brainEntryToDTO rows)

    brainCreateHandler BrainEntryCreate{..} = do
      ensureModule ModuleAdmin user
      title <- either throwError pure (validateBrainEntryTitle becTitle)
      body <- either throwError pure (validateBrainEntryBody becBody)
      category <- either throwError pure (validateBrainEntryCategory becCategory)
      let active = fromMaybe True becActive
      tags <- either throwError pure (normalizeBrainEntryTags becTags)
      now <- liftIO getCurrentTime
      entryId <- withPool $ insert ME.StudioBrainEntry
        { ME.studioBrainEntryTitle = title
        , ME.studioBrainEntryBody = body
        , ME.studioBrainEntryCategory = category
        , ME.studioBrainEntryTags = tags
        , ME.studioBrainEntryActive = active
        , ME.studioBrainEntryCreatedAt = now
        , ME.studioBrainEntryUpdatedAt = now
        }
      row <- withPool $ getJust entryId
      recordActivity "studio_brain_entry" (T.pack (show (fromSqlKey entryId))) "create" $
        Just (object ["title" .= title, "active" .= active])
      pure (brainEntryToDTO (Entity entryId row))

    brainUpdateHandler rawEntryId BrainEntryUpdate{..} = do
      ensureModule ModuleAdmin user
      entryId <- either throwError pure (validateBrainEntryId rawEntryId)
      let entryKey = toSqlKey entryId :: ME.StudioBrainEntryId
      titleUpdate <- traverse (either throwError pure . validateBrainEntryTitle) beuTitle
      bodyUpdate <- traverse (either throwError pure . validateBrainEntryBody) beuBody
      categoryUpdate <- case beuCategory of
        Nothing -> pure Nothing
        Just rawCategory ->
          fmap (Just . (ME.StudioBrainEntryCategory =.)) $
            either throwError pure (validateBrainEntryCategory rawCategory)
      tagsUpdate <- case beuTags of
        Nothing -> pure Nothing
        Just rawTags ->
          fmap (Just . (ME.StudioBrainEntryTags =.)) $
            either throwError pure (normalizeBrainEntryTags (Just rawTags))
      now <- liftIO getCurrentTime
      let updates = catMaybes
            [ (ME.StudioBrainEntryTitle =.) <$> titleUpdate
            , (ME.StudioBrainEntryBody =.) <$> bodyUpdate
            , categoryUpdate
            , tagsUpdate
            , (ME.StudioBrainEntryActive =.) <$> beuActive
            ]
      let updates' = updates <> [ME.StudioBrainEntryUpdatedAt =. now]
      result <- withPool $ do
        mEntry <- get entryKey
        case mEntry of
          Nothing -> pure (Left err404)
          Just _ -> do
            if null updates
              then pure (Left err400 { errBody = "Sin cambios para actualizar" })
              else do
                update entryKey updates'
                Right <$> getEntity entryKey
      case result of
        Left err -> throwError err
        Right maybeEntry -> do
          recordActivity "studio_brain_entry" (T.pack (show entryId)) "update" $
            Just (object ["updatedFields" .= catMaybes
              [ ("title" :: Text) <$ beuTitle
              , ("body" :: Text) <$ beuBody
              , ("category" :: Text) <$ beuCategory
              , ("tags" :: Text) <$ beuTags
              , ("active" :: Text) <$ beuActive
              ]])
          maybe (throwError err404) (pure . brainEntryToDTO) maybeEntry

    ragStatusHandler = do
      ensureModule ModuleAdmin user
      pool <- asks envPool
      cfg <- asks envConfig
      (countVal, updatedAt) <- liftIO $ getRagIndexStats pool
      now <- liftIO getCurrentTime
      let stale = case updatedAt of
            Nothing -> True
            Just ts ->
              let hours = realToFrac (diffUTCTime now ts) / 3600 :: Double
              in hours >= fromIntegral (ragRefreshHours cfg)
      pure RagIndexStatus
        { risCount = countVal
        , risUpdatedAt = updatedAt
        , risStale = stale
        }

    ragRefreshHandler = do
      ensureModule ModuleAdmin user
      pool <- asks envPool
      cfg <- asks envConfig
      result <- liftIO $ refreshRagIndex cfg pool
      case result of
        Left err ->
          throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 err) }
        Right chunkCount -> do
          recordActivity "rag_index" "default" "refresh" $
            Just (object ["chunks" .= chunkCount])
          pure RagRefreshResponse
            { rrrStatus = "ok"
            , rrrChunks = chunkCount
            }

    brainEntryToDTO (Entity key entry) = BrainEntryDTO
      { bedId = fromSqlKey key
      , bedTitle = ME.studioBrainEntryTitle entry
      , bedBody = ME.studioBrainEntryBody entry
      , bedCategory = ME.studioBrainEntryCategory entry
      , bedTags = fromMaybe [] (ME.studioBrainEntryTags entry)
      , bedActive = ME.studioBrainEntryActive entry
      , bedUpdatedAt = ME.studioBrainEntryUpdatedAt entry
      }

    listArtistProfilesAdmin = do
      ensureModule ModuleAdmin user
      withPool loadAllArtistProfilesDTO

    upsertArtistProfileAdmin payload@ArtistProfileUpsert{..} = do
      ensureModule ModuleAdmin user
      artistId <- either throwError pure (validatePositiveAdminLookupId "artistId" apuArtistId)
      let artistKey = toSqlKey artistId
      validated <-
        either (throwError . artistProfileValidationError) pure
          (validateArtistProfileUpsert payload)
      mParty <- withPool $ get artistKey
      case mParty of
        Nothing -> throwError err404
        Just _ -> do
          now <- liftIO getCurrentTime
          result <- withPool $ upsertArtistProfileRecord artistKey validated now
          dto <- either (throwError . artistProfileValidationError) pure result
          recordActivity "artist_profile" (T.pack (show artistId)) "upsert" $
            Just (object
              [ "artistId" .= artistId
              , "slug" .= apuSlug
              ])
          pure dto

    createArtistReleaseAdmin ArtistReleaseUpsert{..} = do
      ensureModule ModuleAdmin user
      now <- liftIO getCurrentTime
      artistId <- either throwError pure (validatePositiveAdminLookupId "artistId" aruArtistId)
      let artistKey = toSqlKey artistId
      dto <- withPool $ do
        mProfile <- getBy (UniqueArtistProfile artistKey)
        case mProfile of
          Nothing -> pure Nothing
          Just _ -> do
            releaseId <- insert ArtistRelease
              { artistReleaseArtistPartyId = artistKey
              , artistReleaseTitle         = aruTitle
              , artistReleaseReleaseDate   = aruReleaseDate
              , artistReleaseDescription   = aruDescription
              , artistReleaseCoverImageUrl = aruCoverImageUrl
              , artistReleaseSpotifyUrl    = aruSpotifyUrl
              , artistReleaseYoutubeUrl    = aruYoutubeUrl
              , artistReleaseCreatedAt     = now
              }
            entity <- getJustEntity releaseId
            pure (Just (artistReleaseEntityToDTOAdmin entity))
      maybe (throwError err404) pure dto
        >>= \result -> do
          recordActivity "artist_release" (T.pack (show (arReleaseId result))) "create" $
            Just (object ["artistId" .= aruArtistId, "title" .= aruTitle])
          pure result

    updateArtistReleaseAdmin releaseId ArtistReleaseUpsert{..} = do
      ensureModule ModuleAdmin user
      releaseIdValid <- either throwError pure (validatePositiveAdminLookupId "releaseId" releaseId)
      artistId <- either throwError pure (validatePositiveAdminLookupId "artistId" aruArtistId)
      let releaseKey = toSqlKey releaseIdValid
          artistKey  = toSqlKey artistId
      mRelease <- withPool $ get releaseKey
      case mRelease of
        Nothing -> throwError err404
        Just release -> do
          when (artistReleaseArtistPartyId release /= artistKey) $
            throwError err400 { errBody = "El release no pertenece a este artista" }
          withPool $ update releaseKey
            [ ArtistReleaseTitle        =. aruTitle
            , ArtistReleaseReleaseDate  =. aruReleaseDate
            , ArtistReleaseDescription  =. aruDescription
            , ArtistReleaseCoverImageUrl =. aruCoverImageUrl
            , ArtistReleaseSpotifyUrl   =. aruSpotifyUrl
            , ArtistReleaseYoutubeUrl   =. aruYoutubeUrl
            ]
          entity <- withPool $ getJustEntity releaseKey
          let result = artistReleaseEntityToDTOAdmin entity
          recordActivity "artist_release" (T.pack (show releaseIdValid)) "update" $
            Just (object ["artistId" .= artistId, "title" .= aruTitle])
          pure result

    artistConnectOnboardingLinkAdmin artistIdRaw req = do
      ensureModule ModuleAdmin user
      artistId <- either throwError pure
        (validatePositiveAdminLookupId "artistProfileId" artistIdRaw)
      let refreshUrl = T.strip (colRefreshUrl req)
          returnUrl = T.strip (colReturnUrl req)
      when (not ("https://" `T.isPrefixOf` refreshUrl) ||
            not ("https://" `T.isPrefixOf` returnUrl)) $
        throwError err400
          { errBody = "colRefreshUrl and colReturnUrl must be https URLs" }
      let profileKey = toSqlKey artistId :: ArtistProfileId
      mProfile <- withPool $ get profileKey
      profile <- maybe (throwError err404) pure mProfile
      cfg <- asks envConfig
      case (stripeSecretKey cfg, stripeWebhookSecret cfg) of
        (Just secretKey, Just webhookSecret) -> do
          let stripeCfg = Stripe.StripeConfig
                { Stripe.stripeSecretKey = secretKey
                , Stripe.stripeWebhookSecret = webhookSecret
                , Stripe.stripeApiVersion = Stripe.defaultStripeApiVersion
                }
          (accountId, accountCreated) <- case artistProfileStripeAccountId profile of
            Just existing -> pure (existing, False)
            Nothing -> do
              mStoredPreferences <- withPool $
                getBy (UniqueUserLocalePreference (artistProfileArtistPartyId profile))
              let storedCountry =
                    mStoredPreferences >>= userLocalePreferenceCountryCode . entityVal
                  requestedCountry = colCountry req <|> storedCountry
              country <-
                case requestedCountry >>= normalizeCountryCode of
                  Just value -> pure value
                  Nothing -> throwError err400
                    { errBody =
                        "colCountry is required for a new Stripe account when the artist has no country preference"
                    }
              mEmail <- withPool $ do
                mParty <- get (artistProfileArtistPartyId profile)
                pure (mParty >>= partyPrimaryEmail)
              acctResult <- liftIO $
                Stripe.createConnectExpressAccount stripeCfg country mEmail Nothing
              accountJson <- case acctResult of
                Left err -> throwError err500
                  { errBody = BL.fromStrict (TE.encodeUtf8 ("Stripe account error: " <> err)) }
                Right val -> pure val
              newId <- case parseMaybe (withObject "account" (.: "id")) accountJson of
                Just sid -> pure sid
                Nothing -> throwError err500
                  { errBody = "Could not parse Stripe account id" }
              withPool $ update profileKey
                [ArtistProfileStripeAccountId =. Just newId]
              pure (newId, True)
          linkResult <- liftIO $
            Stripe.createAccountLink stripeCfg accountId refreshUrl returnUrl
          linkJson <- case linkResult of
            Left err -> throwError err500
              { errBody = BL.fromStrict (TE.encodeUtf8 ("Stripe account link error: " <> err)) }
            Right val -> pure val
          onboardingUrl <- case parseMaybe (withObject "account_link" (.: "url")) linkJson of
            Just url -> pure url
            Nothing -> throwError err500
              { errBody = "Could not parse Stripe account link url" }
          recordActivity "artist_profile" (T.pack (show artistId)) "connect_onboarding_link" $
            Just (object ["accountCreated" .= accountCreated])
          pure ConnectOnboardingLinkResponse
            { colAccountId = accountId
            , colOnboardingUrl = onboardingUrl
            , colAccountCreated = accountCreated
            }
        _ -> throwError err500 { errBody = "Stripe is not configured" }

    artistPromotionsRouter rawArtistId =
           listArtistPromoSlotsAdmin rawArtistId
      :<|> createArtistPromoSlotAdmin rawArtistId
      :<|> updateArtistPromoSlotAdmin rawArtistId
      :<|> deleteArtistPromoSlotAdmin rawArtistId
      :<|> artistPromoDayReportAdmin rawArtistId
      :<|> artistPromoDayReportPdfAdmin rawArtistId

    listArtistPromoSlotsAdmin rawArtistId dayVal = do
      ensureModule ModuleAdmin user
      artistKey <- resolveArtistKey rawArtistId
      withPool $ listArtistPromoSlotsForDay artistKey dayVal

    createArtistPromoSlotAdmin rawArtistId payload = do
      ensureModule ModuleAdmin user
      artistKey <- resolveArtistKey rawArtistId
      now <- liftIO getCurrentTime
      action <- either
        (\errMsg -> throwError err400 { errBody = BL.fromStrict (TE.encodeUtf8 errMsg) })
        pure
        (createArtistPromoSlotRecord artistKey payload now)
      withPool action

    updateArtistPromoSlotAdmin rawArtistId rawPromotionId payload = do
      ensureModule ModuleAdmin user
      promotionId <- either throwError pure $
        validatePositiveAdminLookupId "promotionId" rawPromotionId
      artistKey <- resolveArtistKey rawArtistId
      let promotionKey = toSqlKey promotionId
      now <- liftIO getCurrentTime
      action <- either
        (\errMsg -> throwError err400 { errBody = BL.fromStrict (TE.encodeUtf8 errMsg) })
        pure
        (updateArtistPromoSlotRecord artistKey promotionKey payload now)
      mDto <- withPool action
      maybe (throwError err404) pure mDto

    deleteArtistPromoSlotAdmin rawArtistId rawPromotionId = do
      ensureModule ModuleAdmin user
      promotionId <- either throwError pure $
        validatePositiveAdminLookupId "promotionId" rawPromotionId
      artistKey <- resolveArtistKey rawArtistId
      let promotionKey = toSqlKey promotionId
      deleted <- withPool $ deleteArtistPromoSlotRecord artistKey promotionKey
      unless deleted (throwError err404)
      pure NoContent

    artistPromoDayReportAdmin rawArtistId dayVal = do
      ensureModule ModuleAdmin user
      artistKey <- resolveArtistKey rawArtistId
      (locale, timezone) <- artistPromoLocalePreferences
      mReport <- withPool $ loadArtistPromoDayReport locale timezone artistKey dayVal
      maybe (throwError err404) pure mReport

    artistPromoDayReportPdfAdmin rawArtistId dayVal = do
      ensureModule ModuleAdmin user
      artistKey <- resolveArtistKey rawArtistId
      let artistId = fromSqlKey artistKey
      (locale, timezone) <- artistPromoLocalePreferences
      mReport <- withPool $ loadArtistPromoDayReport locale timezone artistKey dayVal
      report <- maybe (throwError err404) pure mReport
      pdfResult <- liftIO (generateArtistPromoDayReportPdf report)
      pdf <- either
        (\errMsg -> throwError err500 { errBody = BL.fromStrict (TE.encodeUtf8 errMsg) })
        pure
        pdfResult
      let rawFileName = T.concat
            [ "promo-diario-artista-"
            , T.pack (show artistId)
            , "-"
            , T.pack (show dayVal)
            ]
          fileName = InputList.sanitizeFileName rawFileName <> ".pdf"
          disposition = T.concat ["attachment; filename=\"", fileName, "\""]
      pure (addHeader disposition pdf)

    artistPromoLocalePreferences = do
      cfg <- asks envConfig
      mStored <- withPool $ getBy (UniqueUserLocalePreference (auPartyId user))
      case mStored of
        Nothing -> pure (defaultLocale cfg, defaultTimezone cfg)
        Just (Entity _ preferences) -> do
          mLocale <- case userLocalePreferenceLocaleId preferences of
            Nothing -> pure Nothing
            Just localeId -> withPool $ get (Catalog.LocaleReferenceKey localeId)
          pure
            ( maybe (defaultLocale cfg) Catalog.localeReferenceCode mLocale
            , userLocalePreferenceTimezone preferences
            )

    resolveArtistKey rawArtistId = do
      artistId <- either throwError pure $
        validatePositiveAdminLookupId "artistId" rawArtistId
      let artistKey = toSqlKey artistId
      mProfile <- withPool $ getBy (UniqueArtistProfile artistKey)
      case mProfile of
        Nothing -> throwError err404
        Just _ -> pure artistKey

    listOptions rawCategory mIncludeInactive = do
      ensureModule ModuleAdmin user
      categoryKey <- either throwError pure (validateDropdownOptionCategory rawCategory)
      let includeInactive = fromMaybe False mIncludeInactive
          filters = [ME.DropdownOptionCategory ==. categoryKey]
                 ++ [ME.DropdownOptionActive ==. True | not includeInactive]
          ordering =
            [ Asc ME.DropdownOptionSortOrder
            , Asc ME.DropdownOptionLabel
            , Asc ME.DropdownOptionValue
            ]
      entities <- withPool $ selectList filters ordering
      pure (map toDTO entities)

    createOption rawCategory DropdownOptionCreate{..} = do
      ensureModule ModuleAdmin user
      categoryKey <- either throwError pure (validateDropdownOptionCategory rawCategory)
      valueTxt <- either throwError pure (validateDropdownOptionValue docValue)
      labelValue <- either throwError pure (validateDropdownOptionLabel docLabel)
      let sortOrderValue = docSortOrder
          activeValue    = fromMaybe True docActive
      conflict <- withPool $ selectFirst
        [ ME.DropdownOptionCategory ==. categoryKey
        , ME.DropdownOptionValue ==. valueTxt
        ]
        []
      when (isJust conflict) $
        throwError err409 { errBody = "Option already exists for category" }
      now <- liftIO getCurrentTime
      entity <- withPool $ do
        optionId <- insert DropdownOption
          { dropdownOptionCategory  = categoryKey
          , dropdownOptionValue     = valueTxt
          , dropdownOptionLabel     = labelValue
          , dropdownOptionActive    = activeValue
          , dropdownOptionSortOrder = sortOrderValue
          , dropdownOptionCreatedAt = now
          , dropdownOptionUpdatedAt = now
          }
        getJustEntity optionId
      recordActivity "dropdown_option" rawCategory "create" $
        Just (object
          [ "category" .= categoryKey
          , "value" .= valueTxt
          , "active" .= activeValue
          ])
      pure (toDTO entity)

    updateOption rawCategory rawId DropdownOptionUpdate{..} = do
      ensureModule ModuleAdmin user
      categoryKey <- either throwError pure (validateDropdownOptionCategory rawCategory)
      valueUpdate <- either throwError pure (traverse validateDropdownOptionValue douValue)
      optionId <- parseKey rawId
      mOption <- withPool $ getEntity optionId
      case mOption of
        Nothing -> throwError err404
        Just (Entity key option)
          | dropdownOptionCategory option /= categoryKey -> throwError err404
          | otherwise -> do
              case valueUpdate of
                Nothing -> pure ()
                Just newValue -> do
                  conflict <- withPool $ selectFirst
                    [ ME.DropdownOptionCategory ==. categoryKey
                    , ME.DropdownOptionValue ==. newValue
                    , ME.DropdownOptionId !=. key
                    ]
                    []
                  when (isJust conflict) $
                    throwError err409 { errBody = "Option already exists for category" }
              labelUpdate <- either throwError pure (traverse validateDropdownOptionLabel douLabel)
              let
                  sortOrderUpdate = douSortOrder
                  activeUpdate = douActive
              now <- liftIO getCurrentTime
              let baseUpdates = concat
                    [ maybe [] (\v -> [ME.DropdownOptionValue =. v]) valueUpdate
                    , maybe [] (\lbl -> [ME.DropdownOptionLabel =. lbl]) labelUpdate
                    , maybe [] (\s -> [ME.DropdownOptionSortOrder =. s]) sortOrderUpdate
                    , maybe [] (\flag -> [ME.DropdownOptionActive =. flag]) activeUpdate
                    ]
                  updates = if null baseUpdates
                    then []
                    else baseUpdates ++ [ME.DropdownOptionUpdatedAt =. now]
              entity <- if null updates
                then pure (Entity key option)
                else withPool $ do
                  update key updates
                  getJustEntity key
              recordActivity "dropdown_option" rawId "update" $
                Just (object
                  [ "category" .= categoryKey
                  , "updated" .= not (null updates)
                  , "fields" .= catMaybes
                    [ ("value" :: Text) <$ valueUpdate
                    , ("label" :: Text) <$ douLabel
                    , ("sortOrder" :: Text) <$ douSortOrder
                    , ("active" :: Text) <$ activeUpdate
                    ]
                  ])
              pure (toDTO entity)

    listUsers mIncludeInactive = do
      ensureStrictAdmin user
      let includeInactive = fromMaybe False mIncludeInactive
          filters = [UserCredentialActive ==. True | not includeInactive]
      withPool $ do
        creds <- selectList filters [Asc UserCredentialId]
        mapM loadUserAccount creds

    createUser UserAccountCreate{..} = do
      ensureStrictAdmin user
      config <- asks envConfig
      let partyKey = toSqlKey uacPartyId :: PartyId
          activeValue = fromMaybe True uacActive
          emailSvc = EmailSvc.mkEmailService config
      partyEnt <- do
        mParty <- withPool $ getEntity partyKey
        maybe (throwError err404 { errBody = "Party not found" }) pure mParty
      existingCredential <- withPool $ selectFirst [UserCredentialPartyId ==. partyKey] []
      when (isJust existingCredential) $
        throwError err409 { errBody = "Party already has a user account" }
      emailAddress <- case partyPrimaryEmail (entityVal partyEnt) of
        Nothing -> throwError err400 { errBody = "Party must have a primary email before creating a user" }
        Just addr ->
          maybe
            (throwError err400 { errBody = "Party must have a valid primary email before creating a user" })
            pure
            (normalizeAdminEmailAddress addr)
      explicitUsername <- either throwError pure (validateOptionalAdminUsername uacUsername)
      baseUsername <-
        case explicitUsername of
          Just provided -> pure provided
          Nothing       -> pure (deriveUsername partyEnt emailAddress)
      uniqueUsername <- generateUniqueUsername baseUsername
      tempPassword <- case uacPassword of
        Nothing -> liftIO Email.generateTempPassword
        Just rawPassword ->
          either throwError pure (validateAdminPassword rawPassword)
      hashed <- liftIO (hashPasswordText tempPassword)
      createdAt <- liftIO getCurrentTime
      (credId, account) <- withPool $ do -- one transaction: the account and its fan profile
        newId <- insert UserCredential
          { userCredentialPartyId = partyKey, userCredentialUsername = uniqueUsername
          , userCredentialPasswordHash = hashed, userCredentialActive = activeValue }
        ensureFanProfileIfMissing partyKey (partyDisplayName (entityVal partyEnt)) createdAt
        (,) newId <$> (getJustEntity newId >>= loadUserAccount)
      recordActivity "user_account" (T.pack (show (fromSqlKey credId))) "create" $
        Just (object
          [ "partyId" .= uacPartyId
          , "username" .= uniqueUsername
          , "active" .= activeValue
          ])
      welcomeResult <- liftIO $ try $
        EmailSvc.sendWelcome
          emailSvc
          (partyDisplayName (entityVal partyEnt))
          emailAddress
          uniqueUsername
          tempPassword
      case welcomeResult of
        Left (err :: SomeException) -> do
          let msg = "[Admin][Users] Created account but failed to send welcome email to " <> emailAddress <> ": " <> T.pack (show err)
          liftIO $ do
            addLog LogWarning msg
            hPutStrLn stderr (T.unpack msg)
        Right () -> pure ()
      pure account
      where
        deriveUsername :: Entity Party -> Text -> Text
        deriveUsername (Entity pid party) emailVal
          | not (T.null emailVal) = T.toLower emailVal
          | otherwise =
              let slug = T.filter (\c -> isAlphaNum c || c == '.') . T.toLower $ partyDisplayName party
              in if T.null slug
                   then "tdf-user-" <> T.pack (show (fromSqlKey pid))
                   else slug

        generateUniqueUsername base = go (0 :: Int)
          where
            normalizedBase = sanitizeGeneratedAdminUsername base
            root = if T.null normalizedBase then "tdf-user" else normalizedBase
            go attempt = do
              let candidate = buildAdminUsernameCandidate root attempt
              conflict <- withPool $ getBy (UniqueCredentialUsername candidate)
              case conflict of
                Nothing -> pure candidate
                Just _  -> go (attempt + 1)

    getUser userId = do
      ensureStrictAdmin user
      userIdValid <- either throwError pure (validatePositiveAdminLookupId "userId" userId)
      let credKey = toSqlKey userIdValid :: UserCredentialId
      mCred <- withPool $ getEntity credKey
      case mCred of
        Nothing       -> throwError err404
        Just credEnt  -> withPool (loadUserAccount credEnt)

    updateUser userId UserAccountUpdate{..} = do
      ensureStrictAdmin user
      userIdValid <- either throwError pure (validatePositiveAdminLookupId "userId" userId)
      let credKey = toSqlKey userIdValid :: UserCredentialId
      usernameUpdate <- either throwError pure (validateOptionalAdminUsername uauUsername)
      passwordHash <- case uauPassword of
        Nothing -> pure Nothing
        Just rawPwd -> do
          passwordValue <- either throwError pure (validateAdminPassword rawPwd)
          Just <$> liftIO (hashPasswordText passwordValue)
      result <- withPool $ do
        mCred <- lockCredentialForSession credKey
        case mCred of
          Nothing -> pure (Left err404)
          Just (Entity _ cred) -> do
            conflict <- case usernameUpdate of
              Just newUsername | newUsername /= userCredentialUsername cred ->
                getBy (UniqueCredentialUsername newUsername)
              _ -> pure Nothing
            case conflict of
              Just (Entity otherId _) | otherId /= credKey ->
                pure (Left err409 { errBody = "Username already exists" })
              _ -> do
                let updates :: [Update UserCredential]
                    updates = concat
                      [ maybe [] (\name -> [UserCredentialUsername =. name]) usernameUpdate
                      , maybe [] (\flag -> [UserCredentialActive =. flag]) uauActive
                      , maybe [] (\hash -> [UserCredentialPasswordHash =. hash]) passwordHash
                      ]
                    mustRevoke = uauActive == Just False || isJust passwordHash
                      || maybe False (/= userCredentialUsername cred) usernameUpdate
                unless (null updates) $ update credKey updates
                when mustRevoke $ revokeInteractiveSessions (userCredentialPartyId cred)
                fresh <- getJustEntity credKey
                Right <$> loadUserAccount fresh
      account <- either throwError pure result
      recordActivity "user_account" (T.pack (show userIdValid)) "update" $
        Just (object
          [ "fields" .= catMaybes
            [ ("username" :: Text) <$ usernameUpdate
            , ("active" :: Text) <$ uauActive
            , ("password" :: Text) <$ passwordHash
            ]
          ])
      pure account

    userCommunicationHistoryHandler userId mLimit = do
      ensureStrictAdmin user
      userIdValid <- either throwError pure (validatePositiveAdminLookupId "userId" userId)
      limit <- either throwError pure (validateUserCommunicationHistoryLimit mLimit)
      mContext <- withPool (loadUserCommunicationContext userIdValid)
      case mContext of
        Nothing -> throwError err404
        Just context -> withPool (buildUserCommunicationHistory context limit)

    userCommunicationSendHandler userId AdminWhatsAppSendRequest{..} = do
      ensureStrictAdmin user
      userIdValid <- either throwError pure (validatePositiveAdminLookupId "userId" userId)
      body <- either throwError pure (validateAdminWhatsAppMessageBody awsrMessage)
      mode <- either throwError pure (validateAdminWhatsAppSendMode awsrMode awsrReplyToMessageId)
      mContext <- withPool (loadUserCommunicationContext userIdValid)
      (_, partyEnt) <- maybe (throwError err404) pure mContext
      let partyKey = entityKey partyEnt
          partyVal = entityVal partyEnt
          candidatePhones = resolvePartyPhones partyVal
      replyTarget <- case (mode, awsrReplyToMessageId) of
        ("reply", Just replyId) -> do
          let msgKey = toSqlKey replyId :: ME.WhatsAppMessageId
          mMsg <- withPool (getEntity msgKey)
          case mMsg of
            Nothing -> throwError err404 { errBody = BL.fromStrict (TE.encodeUtf8 "Mensaje de referencia no encontrado") }
            Just msgEnt ->
              if messageBelongsToParty partyKey candidatePhones (entityVal msgEnt)
                then pure (Just msgEnt)
                else throwError err400 { errBody = BL.fromStrict (TE.encodeUtf8 "El mensaje no pertenece a este usuario") }
        _ -> pure Nothing
      phone <- either throwError pure $
        resolveAdminWhatsAppSendPhone mode candidatePhones (entityVal <$> replyTarget)
      rejectWithdrawnWhatsAppRecipient phone
      now <- liftIO getCurrentTime
      waEnv <- liftIO loadWhatsAppEnv
      sendResult <- liftIO $ sendWhatsAppTextIO waEnv phone body
      sentEntity <- withPool $
        recordOutgoingWhatsAppMessage now OutgoingWhatsAppRecord
          { owrRecipientPhone = phone
          , owrRecipientPartyId = Just partyKey
          , owrRecipientName = Just (partyDisplayName partyVal)
          , owrRecipientEmail = partyPrimaryEmail partyVal
          , owrActorPartyId = Just (auPartyId user)
          , owrBody = body
          , owrSource = Just (if mode == "reply" then "admin_reply" else "admin_notify")
          , owrReplyToMessageId = entityKey <$> replyTarget
          , owrReplyToExternalId = fmap (ME.whatsAppMessageExternalId . entityVal) replyTarget
          , owrResendOfMessageId = Nothing
          , owrMetadata = Nothing
          }
          sendResult
      pure (buildSendResponse sendResult sentEntity)

    userCommunicationResendHandler messageId AdminWhatsAppResendRequest{..} = do
      ensureStrictAdmin user
      messageIdValid <- either throwError pure (validatePositiveAdminLookupId "messageId" messageId)
      let msgKey = toSqlKey messageIdValid :: ME.WhatsAppMessageId
      msgEnt <- withPool (getEntity msgKey) >>= maybe (throwError err404) pure
      let msg = entityVal msgEnt
      when (ME.whatsAppMessageDirection msg /= "outgoing") $
        throwError err400 { errBody = "Solo se pueden reenviar mensajes salientes" }
      originalBody <- maybe
        (throwError err400 { errBody = "El mensaje original no tiene contenido de texto" })
        pure
        (cleanMaybeText (ME.whatsAppMessageText msg))
      resendBody <- either throwError pure $
        resolveAdminWhatsAppResendBody originalBody (cleanMaybeText awrrMessage)
      targetPhone <- either throwError pure (resolveAdminWhatsAppResendPhone msg)
      rejectWithdrawnWhatsAppRecipient targetPhone
      now <- liftIO getCurrentTime
      waEnv <- liftIO loadWhatsAppEnv
      sendResult <- liftIO $ sendWhatsAppTextIO waEnv targetPhone resendBody
      sentEntity <- withPool $
        recordOutgoingWhatsAppMessage now OutgoingWhatsAppRecord
          { owrRecipientPhone = targetPhone
          , owrRecipientPartyId = ME.whatsAppMessagePartyId msg
          , owrRecipientName = ME.whatsAppMessageSenderName msg
          , owrRecipientEmail = ME.whatsAppMessageContactEmail msg
          , owrActorPartyId = Just (auPartyId user)
          , owrBody = resendBody
          , owrSource = Just "admin_resend"
          , owrReplyToMessageId = Nothing
          , owrReplyToExternalId = Nothing
          , owrResendOfMessageId = Just (entityKey msgEnt)
          , owrMetadata = Nothing
          }
          sendResult
      pure (buildSendResponse sendResult sentEntity)

    registeredUserEmailBroadcastHandler AdminEmailBroadcastRequest{..} = do
      ensureStrictAdmin user
      subject <- either throwError pure (validateAdminEmailSubject aebrSubject)
      bodyLines <- either throwError pure (validateAdminEmailBodyLines aebrBodyLines)
      let dryRun = fromMaybe False aebrDryRun
          includeInactive = fromMaybe False aebrIncludeInactive
      limitValue <- either throwError pure (validateAdminEmailBroadcastLimit aebrLimit)
      cfg <- asks envConfig
      let emailSvc = EmailSvc.mkEmailService cfg
      when (not dryRun && isNothing (EmailSvc.esConfig emailSvc)) $
        throwError err409 { errBody = "SMTP not configured" }
      when (not dryRun && maybe False (isWebadorSmtpHost . smtpHost) (EmailSvc.esConfig emailSvc)) $
        throwError err409
          { errBody = "Webador does not support bulk campaigns. Sending is paused; preview remains available. Configure a consent-based campaign service before sending." }
      rawRecipients <- withPool (loadRegisteredUserEmailRecipients includeInactive)
      let matchedUsers = length rawRecipients
          uniqueRecipients = dedupeAdminEmailRecipients rawRecipients
          recipientsToProcess = maybe uniqueRecipients (`take` uniqueRecipients) limitValue
          processedRecipients = length recipientsToProcess
      liftIO $ addLog LogInfo $
        T.concat
          [ "[Admin][EmailBroadcast] Starting registered-user broadcast | subject="
          , subject
          , " | dryRun="
          , if dryRun then "true" else "false"
          , " | matchedUsers="
          , T.pack (show matchedUsers)
          , " | uniqueRecipients="
          , T.pack (show (length uniqueRecipients))
          , " | processedRecipients="
          , T.pack (show processedRecipients)
          ]
      recipientResults <-
        if dryRun
          then pure
            [ AdminEmailBroadcastRecipientDTO
                { aerdEmail = emailAddr
                , aerdName = name
                , aerdStatus = "dry_run"
                , aerdMessage = Nothing
                }
            | (name, emailAddr) <- recipientsToProcess
            ]
          else forM recipientsToProcess $ \(name, emailAddr) -> do
            sendResult <- liftIO $ try $
              EmailSvc.sendTestEmail emailSvc name emailAddr subject bodyLines Nothing
            case sendResult of
              Left (err :: SomeException) -> do
                let msg = T.pack (show err)
                liftIO $ addLog LogError $
                  "[Admin][EmailBroadcast] Failed for " <> emailAddr <> ": " <> msg
                pure AdminEmailBroadcastRecipientDTO
                  { aerdEmail = emailAddr
                  , aerdName = name
                  , aerdStatus = "failed"
                  , aerdMessage = Just msg
                  }
              Right () -> do
                liftIO $ addLog LogInfo $
                  "[Admin][EmailBroadcast] Sent to " <> emailAddr
                pure AdminEmailBroadcastRecipientDTO
                  { aerdEmail = emailAddr
                  , aerdName = name
                  , aerdStatus = "sent"
                  , aerdMessage = Nothing
                  }
      let sentCount = length [() | result <- recipientResults, aerdStatus result == "sent"]
          failedCount = length [() | result <- recipientResults, aerdStatus result == "failed"]
          finalStatus
            | failedCount == 0 = "ok"
            | sentCount == 0 = "error"
            | otherwise = "partial"
      liftIO $ addLog LogInfo $
        T.concat
          [ "[Admin][EmailBroadcast] Completed registered-user broadcast | status="
          , finalStatus
          , " | sent="
          , T.pack (show sentCount)
          , " | failed="
          , T.pack (show failedCount)
          ]
      recordActivity "admin_email_broadcast" "registered-users" finalStatus $
        Just (object
          [ "dryRun" .= dryRun
          , "matchedUsers" .= matchedUsers
          , "uniqueRecipients" .= length uniqueRecipients
          , "processedRecipients" .= processedRecipients
          , "sentCount" .= sentCount
          , "failedCount" .= failedCount
          ])
      pure AdminEmailBroadcastResponse
        { aersStatus = finalStatus
        , aersDryRun = dryRun
        , aersMatchedUsers = matchedUsers
        , aersUniqueRecipients = length uniqueRecipients
        , aersProcessedRecipients = processedRecipients
        , aersSentCount = sentCount
        , aersFailedCount = failedCount
        , aersRecipients = recipientResults
        }

-- | An admin send or resend reaches nobody who withdrew WhatsApp consent
-- (MSG-STAFF-OUTBOUND-001): 409, nothing sent or recorded.
rejectWithdrawnWhatsAppRecipient
  :: (MonadReader Env m, MonadIO m, MonadError ServerError m)
  => Text
  -> m ()
rejectWithdrawnWhatsAppRecipient phone = do
  withdrawn <- withPool (CampaignAutomation.whatsAppRecipientConsentWithdrawn phone)
  when withdrawn $
    throwError err409
      { errBody = BL.fromStrict (TE.encodeUtf8 CampaignAutomation.whatsAppConsentWithdrawnMessage) }

withPool
  :: (MonadReader Env m, MonadIO m)
  => SqlPersistT IO a
  -> m a
withPool action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

parseKey
  :: forall record m.
     ( PathPiece (Key record)
     , MonadError ServerError m
     )
  => Text
  -> m (Key record)
parseKey raw =
  let trimmed = T.strip raw
      isSignedNegativeInt =
        case T.uncons trimmed of
          Just ('-', digits) -> not (T.null digits) && T.all isDigit digits
          _ -> False
      isNonPositiveDigits =
        T.null trimmed || (T.all isDigit trimmed && T.all (== '0') trimmed)
  in
    if isSignedNegativeInt || isNonPositiveDigits
      then throwError err400 { errBody = "identifier must be a positive integer" }
      else case fromPathPiece trimmed of
        Just key -> pure key
        Nothing ->
          throwError err400 { errBody = "Invalid identifier" }

normaliseCategory :: Text -> Text
normaliseCategory = T.toLower . T.strip

validateDropdownOptionCategory :: Text -> Either ServerError Text
validateDropdownOptionCategory rawCategory
  | T.null category =
      Left err400 { errBody = "Dropdown category is required" }
  | T.length category > maxDropdownCategoryChars =
      Left err400 { errBody = "Dropdown category must be 64 characters or fewer" }
  | T.any isControl category =
      Left err400 { errBody = "Dropdown category must not contain control characters" }
  | T.any isUnsupportedAdminAuditChar category =
      Left err400 { errBody = "Dropdown category must not contain hidden format characters" }
  | not (T.all isDropdownCategoryChar category) =
      Left err400
        { errBody =
            "Dropdown category must use only ASCII letters, numbers, hyphens, or underscores"
        }
  | not (isDropdownCategoryAtom (T.head category))
      || not (isDropdownCategoryAtom (T.last category)) =
      Left err400
        { errBody = "Dropdown category must start and end with an ASCII letter or number" }
  | otherwise =
      Right category
  where
    category = normaliseCategory rawCategory
    isDropdownCategoryAtom ch = isAsciiLower ch || isDigit ch
    isDropdownCategoryChar ch =
      isDropdownCategoryAtom ch || ch == '-' || ch == '_'

maxDropdownCategoryChars :: Int
maxDropdownCategoryChars = 64

normaliseText :: Maybe Text -> Maybe Text
normaliseText Nothing = Nothing
normaliseText (Just txt) =
  let trimmed = T.strip txt
  in if T.null trimmed then Nothing else Just trimmed

validateDropdownOptionValue :: Text -> Either ServerError Text
validateDropdownOptionValue rawValue
  | T.null value =
      Left err400 { errBody = "Value is required" }
  | T.length value > maxDropdownValueChars =
      Left err400 { errBody = "Value must be 160 characters or fewer" }
  | T.any isControl value =
      Left err400 { errBody = "Value must not contain control characters" }
  | T.any isUnsupportedAdminAuditChar value =
      Left err400 { errBody = "Value must not contain hidden format characters" }
  | otherwise =
      Right value
  where
    value = T.strip rawValue

maxDropdownValueChars :: Int
maxDropdownValueChars = 160

validateDropdownOptionLabel :: Maybe Text -> Either ServerError (Maybe Text)
validateDropdownOptionLabel Nothing = Right Nothing
validateDropdownOptionLabel (Just rawLabel)
  | T.null label =
      Right Nothing
  | T.length label > maxDropdownLabelChars =
      Left err400 { errBody = "Label must be 160 characters or fewer" }
  | T.any isControl label =
      Left err400 { errBody = "Label must not contain control characters" }
  | T.any isUnsupportedAdminAuditChar label =
      Left err400 { errBody = "Label must not contain hidden format characters" }
  | otherwise =
      Right (Just label)
  where
    label = T.strip rawLabel

maxDropdownLabelChars :: Int
maxDropdownLabelChars = 160

ensureModule
  :: (MonadError ServerError m)
  => ModuleAccess
  -> AuthedUser
  -> m ()
ensureModule moduleTag user =
  case validateModuleAccess moduleTag user of
    Right () -> pure ()
    Left err
      | errBody err == missingModuleBody ->
          throwError err403 { errBody = "Missing required module access" }
      | otherwise ->
          throwError err
  where
    missingModuleBody =
      BL.fromStrict (TE.encodeUtf8 ("Missing access to module: " <> moduleName moduleTag))

ensureStrictAdmin
  :: (MonadError ServerError m)
  => AuthedUser
  -> m ()
ensureStrictAdmin user =
  unless (hasStrictAdminAccess user) $
    throwError err403 { errBody = "Admin role required" }

ensureSocialUnholdTargetFound
  :: MonadError ServerError m
  => Text
  -> Bool
  -> m ()
ensureSocialUnholdTargetFound channel found =
  unless found $
    throwError err404
      { errBody =
          BL.fromStrict
            (TE.encodeUtf8 ("No incoming " <> channel <> " message found for externalId"))
      }

parseSocialErrorsChannel :: Maybe Text -> Either ServerError Text
parseSocialErrorsChannel mChannel =
  case mChannel of
    Nothing -> missingChannel
    Just rawChannel
      | T.null channel -> missingChannel
      | T.any isControl rawChannel ->
          Left err400 { errBody = "channel must not contain control characters" }
      | T.any isAdminHiddenFormatChar rawChannel ->
          Left err400 { errBody = "channel must not contain hidden format characters" }
      | channel == "instagram" -> Right "instagram"
      | channel == "facebook" -> Right "facebook"
      | channel == "whatsapp" -> Right "whatsapp"
      | otherwise -> Left err400 { errBody = "channel inválido (instagram|facebook|whatsapp)" }
  where
    channel =
      maybe "" (T.toLower . T.strip) mChannel
    missingChannel =
      Left err400 { errBody = "channel requerido (instagram|facebook|whatsapp)" }

isAdminHiddenFormatChar :: Char -> Bool
isAdminHiddenFormatChar ch =
  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

validateSocialUnholdLookup :: Maybe Text -> Maybe Text -> Either ServerError SocialUnholdLookup
validateSocialUnholdLookup mExternalId mSenderId =
  case (normaliseText mExternalId, normaliseText mSenderId) of
    (Just extId, Nothing) ->
      SocialUnholdByExternalId <$> validateSocialUnholdIdentifier "externalId" extId
    (Nothing, Just senderId) ->
      SocialUnholdBySenderId <$> validateSocialUnholdIdentifier "senderId" senderId
    (Nothing, Nothing) ->
      Left err400 { errBody = "Provide externalId or senderId" }
    (Just _, Just _) ->
      Left err400 { errBody = "Provide only one of externalId or senderId" }

validateSocialUnholdNote :: Maybe Text -> Either ServerError (Maybe Text)
validateSocialUnholdNote Nothing = Right Nothing
validateSocialUnholdNote (Just rawNote)
  | T.null note = Right Nothing
  | T.length note > 500 =
      Left err400 { errBody = "note must be 500 characters or fewer" }
  | T.any isUnsupportedAdminAuditChar note =
      Left err400
        { errBody = "note must not contain control characters or hidden format characters" }
  | otherwise = Right (Just note)
  where
    note = T.strip rawNote

validateSocialUnholdIdentifier :: Text -> Text -> Either ServerError Text
validateSocialUnholdIdentifier fieldName value
  | T.length value > 256 =
      invalid (" must be 256 characters or fewer")
  | not (T.any isAlphaNum value) =
      invalid (" must include letters or numbers")
  | T.any isControl value =
      invalid (" must not contain control characters")
  | T.any isSpace value =
      invalid (" must not contain whitespace")
  | T.any isUnsupportedAdminAuditChar value =
      invalid (" must not contain hidden format characters")
  | otherwise = Right value
  where
    invalid reason =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> reason)) }

isUnsupportedAdminAuditChar :: Char -> Bool
isUnsupportedAdminAuditChar ch =
  isControl ch
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

auditNoteSuffix :: Maybe Text -> Text
auditNoteSuffix Nothing = ""
auditNoteSuffix (Just note) = " note=" <> note

validateSocialErrorsLimit :: Maybe Int -> Either ServerError Int
validateSocialErrorsLimit Nothing = Right 50
validateSocialErrorsLimit (Just rawLimit)
  | rawLimit < 1 || rawLimit > 200 =
      Left err400 { errBody = "limit debe estar entre 1 y 200" }
  | otherwise = Right rawLimit

validateAdminLogsLimit :: Maybe Int -> Either ServerError Int
validateAdminLogsLimit Nothing = Right 100
validateAdminLogsLimit (Just rawLimit)
  | rawLimit < 1 || rawLimit > 1000 =
      Left err400 { errBody = "limit must be between 1 and 1000" }
  | otherwise = Right rawLimit

validateUserCommunicationHistoryLimit :: Maybe Int -> Either ServerError Int
validateUserCommunicationHistoryLimit Nothing = Right 150
validateUserCommunicationHistoryLimit (Just rawLimit)
  | rawLimit < 1 || rawLimit > 300 =
      Left err400 { errBody = "limit must be between 1 and 300" }
  | otherwise = Right rawLimit

validatePositiveAdminLookupId :: Text -> Int64 -> Either ServerError Int64
validatePositiveAdminLookupId fieldName rawId
  | rawId <= 0 =
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must be a positive integer"))
        }
  | otherwise = Right rawId

artistProfileValidationError :: Text -> ServerError
artistProfileValidationError msg =
  err400 { errBody = BL.fromStrict (TE.encodeUtf8 msg) }

validateBrainEntryId :: Int64 -> Either ServerError Int64
validateBrainEntryId =
  validatePositiveAdminLookupId "entryId"

validateAdminWhatsAppSendMode :: Text -> Maybe Int64 -> Either ServerError Text
validateAdminWhatsAppSendMode rawMode mReplyToMessageId =
  if T.any isUnsupportedAdminAuditChar rawMode
    then
      Left err400
        { errBody =
            BL.fromStrict
              (TE.encodeUtf8 "mode no debe contener caracteres de control o formato no soportados")
        }
    else
      case T.toLower (T.strip rawMode) of
        "reply" ->
          case mReplyToMessageId of
            Nothing ->
              Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "replyToMessageId requerido para responder") }
            Just replyId
              | replyId <= 0 ->
                  Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "replyToMessageId debe ser un entero positivo") }
              | otherwise -> Right "reply"
        "notify"
          | isJust mReplyToMessageId ->
              Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "replyToMessageId solo se permite en mode=reply") }
          | otherwise -> Right "notify"
        _ ->
          Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "mode inválido (reply|notify)") }

validateAdminWhatsAppMessageBody :: Text -> Either ServerError Text
validateAdminWhatsAppMessageBody rawBody
  | T.null body =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Mensaje vacío") }
  | T.length body > adminWhatsAppMessageMaxLength =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Mensaje demasiado largo (max 4096 caracteres)") }
  | T.any isUnsupportedAdminWhatsAppMessageChar body =
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Mensaje no debe contener caracteres de control o formato no soportados") }
  | otherwise =
      Right body
  where
    body = T.strip rawBody

adminWhatsAppMessageMaxLength :: Int
adminWhatsAppMessageMaxLength = 4096

isUnsupportedAdminWhatsAppMessageChar :: Char -> Bool
isUnsupportedAdminWhatsAppMessageChar ch =
  (isControl ch && ch `notElem` ("\n\r\t" :: String))
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

resolveAdminWhatsAppSendPhone :: Text -> [Text] -> Maybe ME.WhatsAppMessage -> Either ServerError Text
resolveAdminWhatsAppSendPhone "reply" _ (Just msg) =
  case resolveMessagePhone storedPhone senderPhone of
    Right (Just phone) -> Right phone
    Right Nothing ->
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "No se pudo determinar el número destino del mensaje de referencia") }
    Left errBodyText ->
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 errBodyText) }
  where
    storedPhone = cleanMaybeText (ME.whatsAppMessagePhoneE164 msg) >>= normalizeWhatsAppPhone
    senderPhone = normalizeWhatsAppPhone (ME.whatsAppMessageSenderId msg)
resolveAdminWhatsAppSendPhone "reply" _ Nothing =
  Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Mensaje de referencia requerido para responder") }
resolveAdminWhatsAppSendPhone _ candidatePhones _ =
  case candidatePhones of
    [] ->
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "El usuario no tiene WhatsApp o teléfono configurado") }
    [phone] ->
      Right phone
    _ ->
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "El usuario tiene más de un número WhatsApp posible; responde a un mensaje existente para elegir destino") }

-- | Body for an admin resend. A template send stores only a placeholder, so
-- it can be resent only with a replacement text.
resolveAdminWhatsAppResendBody :: Text -> Maybe Text -> Either ServerError Text
resolveAdminWhatsAppResendBody originalBody mReplacement =
  case mReplacement of
    Just replacement -> validateAdminWhatsAppMessageBody replacement
    Nothing
      | isWhatsAppTemplatePlaceholder originalBody ->
          Left err409
            { errBody = BL.fromStrict (TE.encodeUtf8
                "Este mensaje se envió con una plantilla de WhatsApp y su texto no se guardó; envía un mensaje nuevo en lugar de reenviarlo")
            }
      | otherwise -> validateAdminWhatsAppMessageBody originalBody

resolveAdminWhatsAppResendPhone :: ME.WhatsAppMessage -> Either ServerError Text
resolveAdminWhatsAppResendPhone msg =
  case resolveMessagePhone storedPhone senderPhone of
    Right (Just phone) -> Right phone
    Right Nothing ->
      Left err400
        { errBody = BL.fromStrict (TE.encodeUtf8 "No se pudo determinar el número destino")
        }
    Left errBodyText ->
      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 errBodyText) }
  where
    storedPhone =
      cleanMaybeText (ME.whatsAppMessagePhoneE164 msg) >>= normalizeWhatsAppPhone
    senderPhone = normalizeWhatsAppPhone (ME.whatsAppMessageSenderId msg)

resolveMessagePhone :: Maybe Text -> Maybe Text -> Either Text (Maybe Text)
resolveMessagePhone (Just storedPhone) (Just senderPhone)
  | storedPhone == senderPhone = Right (Just storedPhone)
  | otherwise = Left "Número destino ambiguo en el historial de WhatsApp"
resolveMessagePhone storedPhone senderPhone = Right (storedPhone <|> senderPhone)

validateAdminEmailSubject :: Text -> Either ServerError Text
validateAdminEmailSubject rawSubject
  | T.any isEmailHeaderLineBreak rawSubject =
      Left err400 { errBody = "Subject must be a single line" }
  | T.any isControl rawSubject =
      Left err400 { errBody = "Subject must not contain control characters" }
  | T.any isHiddenAdminTextChar rawSubject =
      Left err400 { errBody = "Subject must not contain hidden format characters" }
  | T.null subject =
      Left err400 { errBody = "Subject must not be empty" }
  | T.length subject > adminEmailSubjectMaxLength =
      Left err400 { errBody = "Subject must be 160 characters or fewer" }
  | otherwise = Right subject
  where
    subject = T.strip rawSubject
    isEmailHeaderLineBreak c = c == '\r' || c == '\n'

adminEmailSubjectMaxLength :: Int
adminEmailSubjectMaxLength = 160

validateOptionalAdminEmailName :: Maybe Text -> Either ServerError Text
validateOptionalAdminEmailName Nothing = Right ""
validateOptionalAdminEmailName (Just rawName)
  | T.any isEmailHeaderLineBreak rawName =
      Left err400 { errBody = "Name must be a single line" }
  | T.any isUnsupportedAdminAuditChar rawName =
      Left err400 { errBody = "Name must not contain control or hidden format characters" }
  | T.null name =
      Right ""
  | T.length name > adminEmailNameMaxLength =
      Left err400 { errBody = "Name must be 120 characters or fewer" }
  | otherwise =
      Right name
  where
    name = T.strip rawName
    isEmailHeaderLineBreak c = c == '\r' || c == '\n'

adminEmailNameMaxLength :: Int
adminEmailNameMaxLength = 120

validateAdminEmailCtaUrl :: Maybe Text -> Either ServerError (Maybe Text)
validateAdminEmailCtaUrl Nothing = Right Nothing
validateAdminEmailCtaUrl (Just rawUrl)
  | T.any isControl rawUrl =
      Left err400 { errBody = "CTA URL must not contain control characters" }
  | T.any isAdminHiddenFormatChar rawUrl =
      Left err400 { errBody = "CTA URL must not contain hidden formatting characters" }
  | T.null url =
      Right Nothing
  | T.length url > 2048 =
      Left err400 { errBody = "CTA URL must be 2048 characters or fewer" }
  | T.any isSpace url =
      Left err400 { errBody = "CTA URL must not contain whitespace" }
  | not ("https://" `T.isPrefixOf` lowerUrl) =
      Left err400 { errBody = "CTA URL must be an absolute https URL" }
  | T.null authority =
      Left err400 { errBody = "CTA URL must include a host" }
  | T.any (== '@') authority =
      Left err400 { errBody = "CTA URL must not include user info" }
  | not (TrialsServer.isValidHttpUrl url) =
      Left err400 { errBody = "CTA URL must be an absolute public https URL" }
  | "#" `T.isInfixOf` url =
      Left err400 { errBody = "CTA URL must not include a URL fragment" }
  | TrialsServer.hasAmbiguousPublicUrlPath url =
      Left err400
        { errBody = "CTA URL path must not contain empty, dot, or dot-dot segments" }
  | otherwise =
      Right (Just url)
  where
    url = T.strip rawUrl
    lowerUrl = T.toLower url
    authority =
      T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') (T.drop 8 url)

validateAdminEmailBroadcastLimit :: Maybe Int -> Either ServerError (Maybe Int)
validateAdminEmailBroadcastLimit Nothing = Right Nothing
validateAdminEmailBroadcastLimit (Just rawLimit)
  | rawLimit < 1 || rawLimit > 5000 =
      Left err400 { errBody = "limit must be between 1 and 5000" }
  | otherwise = Right (Just rawLimit)

maxBrainEntryTags :: Int
maxBrainEntryTags = 20

maxBrainEntryTagChars :: Int
maxBrainEntryTagChars = 40

brainEntryTitleMaxChars :: Int
brainEntryTitleMaxChars = 160

brainEntryBodyMaxChars :: Int
brainEntryBodyMaxChars = 20000

brainEntryCategoryMaxChars :: Int
brainEntryCategoryMaxChars = 80

validateBrainEntryTitle :: Text -> Either ServerError Text
validateBrainEntryTitle rawTitle
  | T.null title =
      Left err400 { errBody = "Brain entry title is required" }
  | T.length title > brainEntryTitleMaxChars =
      Left err400 { errBody = "Brain entry title must be 160 characters or fewer" }
  | T.any isControl title =
      Left err400 { errBody = "Brain entry title must not contain control characters" }
  | T.any isUnsupportedAdminAuditChar title =
      Left err400
        { errBody = "Brain entry title must not contain hidden format characters" }
  | otherwise =
      Right title
  where
    title = T.strip rawTitle

validateBrainEntryBody :: Text -> Either ServerError Text
validateBrainEntryBody rawBody
  | T.null body =
      Left err400 { errBody = "Brain entry body is required" }
  | T.length body > brainEntryBodyMaxChars =
      Left err400 { errBody = "Brain entry body must be 20000 characters or fewer" }
  | T.any isUnsupportedBrainEntryBodyChar body =
      Left err400
        { errBody =
            "Brain entry body must not contain unsupported control or hidden format characters"
        }
  | otherwise =
      Right body
  where
    body = T.strip rawBody

validateBrainEntryCategory :: Maybe Text -> Either ServerError (Maybe Text)
validateBrainEntryCategory Nothing = Right Nothing
validateBrainEntryCategory (Just rawCategory)
  | T.null category =
      Right Nothing
  | T.length category > brainEntryCategoryMaxChars =
      Left err400 { errBody = "Brain entry category must be 80 characters or fewer" }
  | T.any isControl category =
      Left err400 { errBody = "Brain entry category must not contain control characters" }
  | T.any isUnsupportedAdminAuditChar category =
      Left err400
        { errBody = "Brain entry category must not contain hidden format characters" }
  | otherwise =
      Right (Just category)
  where
    category = T.strip rawCategory

isUnsupportedBrainEntryBodyChar :: Char -> Bool
isUnsupportedBrainEntryBodyChar ch =
  (isControl ch && ch `notElem` ['\n', '\r', '\t'])
    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

normalizeBrainEntryTags :: Maybe [Text] -> Either ServerError (Maybe [Text])
normalizeBrainEntryTags Nothing = Right Nothing
normalizeBrainEntryTags (Just rawTags) =
  let cleanedTags =
        filter (not . T.null) (map T.strip rawTags)
      normalizedTags = nub cleanedTags
  in
    if length cleanedTags > maxBrainEntryTags
      then Left err400 { errBody = "brain entry tags must include at most 20 values" }
      else
        case traverse validateTag normalizedTags of
          Left err -> Left err
          Right [] -> Right Nothing
          Right tags -> Right (Just tags)
  where
    validateTag tag
      | T.length tag > maxBrainEntryTagChars =
          Left err400 { errBody = "brain entry tags must be 40 characters or fewer" }
      | T.any isControl tag =
          Left err400 { errBody = "brain entry tags must not contain control characters" }
      | T.any isUnsupportedAdminAuditChar tag =
          Left err400
            { errBody = "brain entry tags must not contain hidden format characters" }
      | otherwise =
          Right tag

loadUserAccount :: Entity UserCredential -> SqlPersistT IO UserAccountDTO
loadUserAccount (Entity credId cred) = do
  party <- getJustEntity (userCredentialPartyId cred)
  canonicalRoles <- loadCanonicalPartyRoles (userCredentialPartyId cred)
  roleList <- either
    (liftIO . ioError . userError . T.unpack)
    pure
    canonicalRoles
  persistedDetails <- loadPersistedRoleDetails
  let modulesByRole = Map.fromList
        [ (roleRegistryCode persistedRole, Set.fromList persistedModuleCodes)
        | (roleCode, _, persistedModuleCodes) <- persistedDetails
        , Just persistedRole <- [roleFromRegistryCode roleCode]
        ]
      missingRoleCodes =
        [ code
        | assignedRole <- roleList
        , let code = roleRegistryCode assignedRole
        , Map.notMember code modulesByRole
        ]
      effectiveModuleCodes = Set.toAscList (Set.unions
        [ Map.findWithDefault Set.empty (roleRegistryCode assignedRole) modulesByRole
        | assignedRole <- roleList
        ])
  unless (null missingRoleCodes) $
    liftIO . ioError . userError $
      "Missing persisted security roles for assigned codes: " <> show missingRoleCodes
  pure UserAccountDTO
    { userId    = fromSqlKey credId
    , partyId   = fromSqlKey (entityKey party)
    , partyName = partyDisplayName (entityVal party)
    , username  = userCredentialUsername cred
    , primaryEmail = partyPrimaryEmail (entityVal party)
    , primaryPhone = partyPrimaryPhone (entityVal party)
    , whatsapp = partyWhatsapp (entityVal party)
    , active    = userCredentialActive cred
    , roles     = roleList
    , modules   = effectiveModuleCodes
    }

loadPersistedRoleDetails :: SqlPersistT IO [(Text, Text, [Text])]
loadPersistedRoleDetails = do
  roles <- rawSql
    "SELECT code, name_es FROM security_role WHERE active=TRUE ORDER BY sort_order, code"
    [] :: SqlPersistT IO [(Single Text, Single Text)]
  moduleRows <- rawSql
    "SELECT r.code, m.code FROM security_role r JOIN role_permission rp ON rp.role_id=r.id JOIN security_permission p ON p.id=rp.permission_id JOIN security_action a ON a.id=p.action_id JOIN security_module m ON m.id=p.module_id WHERE r.active=TRUE AND rp.active=TRUE AND p.active=TRUE AND a.active=TRUE AND m.active=TRUE AND p.resource_scope='module' AND a.code='access' ORDER BY r.sort_order, r.code, m.sort_order, m.code"
    [] :: SqlPersistT IO [(Single Text, Single Text)]
  let modulesByRole = Map.fromListWith (flip (++))
        [ (roleCode, [moduleCode])
        | (Single roleCode, Single moduleCode) <- moduleRows
        ]
  pure
    [ (roleCode, roleLabel, nub (Map.findWithDefault [] roleCode modulesByRole))
    | (Single roleCode, Single roleLabel) <- roles
    ]

loadUserCommunicationContext
  :: Int64
  -> SqlPersistT IO (Maybe (Entity UserCredential, Entity Party))
loadUserCommunicationContext userId = do
  let credKey = toSqlKey userId :: UserCredentialId
  mCred <- getEntity credKey
  case mCred of
    Nothing -> pure Nothing
    Just credEnt -> do
      partyEnt <- getJustEntity (userCredentialPartyId (entityVal credEnt))
      pure (Just (credEnt, partyEnt))

buildUserCommunicationHistory
  :: (Entity UserCredential, Entity Party)
  -> Int
  -> SqlPersistT IO UserCommunicationHistoryDTO
buildUserCommunicationHistory (Entity credId cred, Entity partyKey party) limit = do
  let phones = resolvePartyPhones party
      senderAliases = nub (concatMap phoneLookupAliases phones)
      linkedFilters = [ME.WhatsAppMessagePartyId ==. Just partyKey]
      phoneFilters = if null phones then [] else [ME.WhatsAppMessagePhoneE164 <-. map Just phones]
      senderFilters = if null senderAliases then [] else [ME.WhatsAppMessageSenderId <-. senderAliases]
      filters =
        case (null phoneFilters, null senderFilters) of
          (True, True) -> linkedFilters
          (False, True) -> linkedFilters ||. phoneFilters
          (True, False) -> linkedFilters ||. senderFilters
          (False, False) -> (linkedFilters ||. phoneFilters) ||. senderFilters
  rows <- selectList filters [Desc ME.WhatsAppMessageCreatedAt, LimitTo limit]
  pure UserCommunicationHistoryDTO
    { uchUserId = fromSqlKey credId
    , uchPartyId = fromSqlKey partyKey
    , uchPartyName = partyDisplayName party
    , uchUsername = userCredentialUsername cred
    , uchPrimaryEmail = partyPrimaryEmail party
    , uchPrimaryPhone = partyPrimaryPhone party
    , uchWhatsapp = partyWhatsapp party
    , uchMessages = map toWhatsAppMessageAdminDTO rows
    }

toWhatsAppMessageAdminDTO :: Entity ME.WhatsAppMessage -> WhatsAppMessageAdminDTO
toWhatsAppMessageAdminDTO (Entity msgKey msg) =
  WhatsAppMessageAdminDTO
    { wmdId = fromSqlKey msgKey
    , wmdExternalId = ME.whatsAppMessageExternalId msg
    , wmdPartyId = fmap fromSqlKey (ME.whatsAppMessagePartyId msg)
    , wmdActorPartyId = fmap fromSqlKey (ME.whatsAppMessageActorPartyId msg)
    , wmdSenderId = ME.whatsAppMessageSenderId msg
    , wmdSenderName = ME.whatsAppMessageSenderName msg
    , wmdPhoneE164 = ME.whatsAppMessagePhoneE164 msg
    , wmdContactEmail = ME.whatsAppMessageContactEmail msg
    , wmdText = ME.whatsAppMessageText msg
    , wmdDirection = ME.whatsAppMessageDirection msg
    , wmdReplyStatus = ME.whatsAppMessageReplyStatus msg
    , wmdReplyError = ME.whatsAppMessageReplyError msg
    , wmdRepliedAt = ME.whatsAppMessageRepliedAt msg
    , wmdReplyText = ME.whatsAppMessageReplyText msg
    , wmdDeliveryStatus = ME.whatsAppMessageDeliveryStatus msg
    , wmdDeliveryUpdatedAt = ME.whatsAppMessageDeliveryUpdatedAt msg
    , wmdDeliveryError = ME.whatsAppMessageDeliveryError msg
    , wmdSource = ME.whatsAppMessageSource msg
    , wmdResendOfMessageId = fmap fromSqlKey (ME.whatsAppMessageResendOfMessageId msg)
    , wmdCreatedAt = ME.whatsAppMessageCreatedAt msg
    }

buildSendResponse
  :: Either Text sendResult
  -> Entity ME.WhatsAppMessage
  -> AdminWhatsAppSendResponse
buildSendResponse sendResult (Entity msgKey msg) =
  AdminWhatsAppSendResponse
    { awspStatus = either (const "error") (const "ok") sendResult
    , awspMessageId = Just (fromSqlKey msgKey)
    , awspDeliveryStatus = ME.whatsAppMessageDeliveryStatus msg
    , awspMessage = either Just (const (Just "sent")) sendResult
    }

normalizeAdminEmailBodyLines :: [Text] -> [Text]
normalizeAdminEmailBodyLines =
  filter (not . T.null) . map T.strip

resolveAdminEmailTestBody :: Maybe Text -> Either ServerError [Text]
resolveAdminEmailTestBody Nothing = Right ["Correo de prueba desde TDF HQ."]
resolveAdminEmailTestBody (Just rawBody) =
  validateAdminEmailBodyLines [rawBody]

validateAdminEmailBodyLines :: [Text] -> Either ServerError [Text]
validateAdminEmailBodyLines rawLines
  | null bodyLines =
      Left err400 { errBody = "At least one non-empty body line is required" }
  | length bodyLines > adminEmailBodyLineMaxCount =
      Left err400 { errBody = "Body must include at most 50 non-empty lines" }
  | any ((> adminEmailBodyLineMaxLength) . T.length) bodyLines =
      Left err400 { errBody = "Body lines must be 1000 characters or fewer" }
  | any (T.any isControl) bodyLines =
      Left err400 { errBody = "Body lines must not contain control characters" }
  | any (T.any isHiddenAdminTextChar) bodyLines =
      Left err400 { errBody = "Body lines must not contain hidden format characters" }
  | otherwise =
      Right bodyLines
  where
    bodyLines = normalizeAdminEmailBodyLines rawLines

isHiddenAdminTextChar :: Char -> Bool
isHiddenAdminTextChar ch =
  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

adminEmailBodyLineMaxCount :: Int
adminEmailBodyLineMaxCount = 50

adminEmailBodyLineMaxLength :: Int
adminEmailBodyLineMaxLength = 1000

normalizeAdminEmailAddress :: Text -> Maybe Text
normalizeAdminEmailAddress raw =
  let normalized = T.toLower (T.strip raw)
  in if isValidAdminEmailAddress normalized then Just normalized else Nothing

maxAdminEmailChars :: Int
maxAdminEmailChars = 254

maxAdminEmailLocalPartChars :: Int
maxAdminEmailLocalPartChars = 64

maxAdminEmailDomainLabelChars :: Int
maxAdminEmailDomainLabelChars = 63

adminUsernameMaxLength :: Int
adminUsernameMaxLength = 60

isAdminUsernameChar :: Char -> Bool
isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)

hasAdminUsernameIdentifierChar :: Text -> Bool
hasAdminUsernameIdentifierChar = T.any isAlphaNum

sanitizeGeneratedAdminUsername :: Text -> Text
sanitizeGeneratedAdminUsername =
  T.take adminUsernameMaxLength . T.filter isAdminUsernameChar . T.toLower . T.strip

normalizeAdminUsername :: Text -> Maybe Text
normalizeAdminUsername raw =
  let normalized = T.toLower (T.strip raw)
  in
    if T.null normalized
         || T.length normalized > adminUsernameMaxLength
         || not (hasAdminUsernameIdentifierChar normalized)
         || not (T.all isAdminUsernameChar normalized)
      then Nothing
      else Just normalized

buildAdminUsernameCandidate :: Text -> Int -> Text
buildAdminUsernameCandidate root attempt =
  let suffix = if attempt == 0 then "" else "-" <> T.pack (show attempt)
      rootBudget = max 0 (adminUsernameMaxLength - T.length suffix)
  in T.take rootBudget root <> suffix

validateOptionalAdminUsername :: Maybe Text -> Either ServerError (Maybe Text)
validateOptionalAdminUsername Nothing = Right Nothing
validateOptionalAdminUsername (Just raw) =
  let trimmed = T.toLower (T.strip raw)
  in case normalizeAdminUsername raw of
    Just normalized -> Right (Just normalized)
    Nothing
      | T.null trimmed ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "Username must contain at least one letter, number, dot, dash, or underscore")
            }
      | T.length trimmed > adminUsernameMaxLength ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "Username must be 60 characters or fewer")
            }
      | not (T.all isAdminUsernameChar trimmed) ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "Username may only contain letters, numbers, dots, dashes, or underscores")
            }
      | not (hasAdminUsernameIdentifierChar trimmed) ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "Username must include at least one letter or number")
            }
      | otherwise ->
          Left err400
            { errBody =
                BL.fromStrict
                  (TE.encodeUtf8 "Username may only contain letters, numbers, dots, dashes, or underscores")
            }

validateAdminPassword :: Text -> Either ServerError Text
validateAdminPassword rawPassword
  | T.any isControl rawPassword =
      Left err400 { errBody = "Password must not contain control characters" }
  | T.any isHiddenAdminTextChar rawPassword =
      Left err400 { errBody = "Password must not contain hidden formatting characters" }
  | T.null trimmed =
      Left err400 { errBody = "Password must not be empty" }
  | T.length trimmed < 8 =
      Left err400 { errBody = "Password must be at least 8 characters" }
  | BS.length (TE.encodeUtf8 trimmed) > maxAdminPasswordBytes =
      Left err400 { errBody = "Password must be 72 bytes or fewer" }
  | otherwise =
      Right trimmed
  where
    trimmed = T.strip rawPassword

maxAdminPasswordBytes :: Int
maxAdminPasswordBytes = 72

isValidAdminEmailAddress :: Text -> Bool
isValidAdminEmailAddress candidate =
  case T.splitOn "@" candidate of
    [localPart, domain] ->
      T.length candidate <= maxAdminEmailChars
        && isValidAdminEmailLocalPart localPart
        && not (T.null domain)
        && not (T.any isSpace candidate)
        && not (T.isPrefixOf "." domain)
        && not (T.isSuffixOf "." domain)
        && T.isInfixOf "." domain
        && all isValidAdminEmailDomainLabel (T.splitOn "." domain)
    _ -> False

isValidAdminEmailLocalPart :: Text -> Bool
isValidAdminEmailLocalPart localPart =
  not (T.null localPart)
    && T.length localPart <= maxAdminEmailLocalPartChars
    && not (T.isPrefixOf "." localPart)
    && not (T.isSuffixOf "." localPart)
    && not (".." `T.isInfixOf` localPart)
    && T.all isValidAdminEmailLocalChar localPart

isValidAdminEmailLocalChar :: Char -> Bool
isValidAdminEmailLocalChar c =
  isAsciiLower c || isDigit c || c `elem` ("!#$%&'*+/=?^_`{|}~.-" :: String)

isValidAdminEmailDomainLabel :: Text -> Bool
isValidAdminEmailDomainLabel label =
  not (T.null label)
    && T.length label <= maxAdminEmailDomainLabelChars
    && not (T.isPrefixOf "-" label)
    && not (T.isSuffixOf "-" label)
    && T.all isValidAdminEmailDomainChar label

isValidAdminEmailDomainChar :: Char -> Bool
isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'

dedupeAdminEmailRecipients :: [(Text, Text)] -> [(Text, Text)]
dedupeAdminEmailRecipients = reverse . snd . foldl step (Set.empty, [])
  where
    step (seen, acc) (rawName, rawEmail) =
      case normalizeAdminEmailAddress rawEmail of
        Nothing -> (seen, acc)
        Just emailAddr ->
          let name = T.strip rawName
          in if Set.member emailAddr seen
               then (seen, acc)
               else (Set.insert emailAddr seen, (name, emailAddr) : acc)

loadRegisteredUserEmailRecipients :: Bool -> SqlPersistT IO [(Text, Text)]
loadRegisteredUserEmailRecipients includeInactive = do
  let filters = [UserCredentialActive ==. True | not includeInactive]
  creds <- selectList filters [Asc UserCredentialId]
  pairs <- forM creds $ \(Entity _ cred) -> do
    party <- getJust (userCredentialPartyId cred)
    pure $
      case partyPrimaryEmail party of
        Nothing -> Nothing
        Just emailAddr ->
          case normalizeAdminEmailAddress emailAddr of
            Nothing -> Nothing
            Just normalizedEmail -> Just (partyDisplayName party, normalizedEmail)
  pure (catMaybes pairs)

artistReleaseEntityToDTOAdmin :: Entity ArtistRelease -> ArtistReleaseDTO
artistReleaseEntityToDTOAdmin (Entity releaseId release) =
  ArtistReleaseDTO
    { arArtistId      = fromSqlKey (artistReleaseArtistPartyId release)
    , arReleaseId     = fromSqlKey releaseId
    , arTitle         = artistReleaseTitle release
    , arReleaseDate   = artistReleaseReleaseDate release
    , arDescription   = artistReleaseDescription release
    , arCoverImageUrl = artistReleaseCoverImageUrl release
    , arSpotifyUrl    = artistReleaseSpotifyUrl release
    , arYoutubeUrl    = artistReleaseYoutubeUrl release
    }

hashPasswordText :: Text -> IO Text
hashPasswordText pwd = do
  let raw = TE.encodeUtf8 pwd
  mHash <- hashPasswordUsingPolicy slowerBcryptHashingPolicy raw
  case mHash of
    Nothing   -> fail "Failed to hash password"
    Just hash -> pure (TE.decodeUtf8 hash)

toDTO :: Entity DropdownOption -> DropdownOptionDTO
toDTO (Entity key option) = DropdownOptionDTO
  { optionId  = toPathPiece key
  , category  = dropdownOptionCategory option
  , value     = dropdownOptionValue option
  , label     = dropdownOptionLabel option
  , active    = dropdownOptionActive option
  , sortOrder = dropdownOptionSortOrder option
  }

-- Log handlers
getLogs :: (MonadIO m) => Int -> m [LogEntryDTO]
getLogs limit = do
  entries <- liftIO $ getRecentLogs limit
  pure $ map logEntryToDTO entries

clearLogsHandler :: (MonadIO m) => m NoContent
clearLogsHandler = do
  liftIO clearLogs
  pure NoContent

logEntryToDTO :: LogEntry -> LogEntryDTO
logEntryToDTO LogEntry{..} = LogEntryDTO
  { logTimestamp = logTimestamp
  , logLevel = levelToText logLevel
  , logMessage = logMessage
  }

levelToText :: LogLevel -> Text
levelToText LogInfo = "info"
levelToText LogWarning = "warning"
levelToText LogError = "error"
