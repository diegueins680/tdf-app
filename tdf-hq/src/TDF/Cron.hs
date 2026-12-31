{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NamedFieldPuns #-}
module TDF.Cron
  ( startCoursePaymentReminderJob
  , insertSocialPostIdentity
  , startCourseFollowUpReminderJob
  , courseFollowUpReminderBody
  , startEventDiscoveryJob
  , startInstagramSyncJob
  , startSocialAutoReplyJob
  , startEventLogisticsRecheckJob
  , startArtistEnrichmentJob
  , startArtistSimilarityJob
  , Directive(..)
  , parseDirective
  , selectInstagramSyncAccessToken
  ) where

import Web.PathPieces (toPathPiece)
import           Control.Concurrent      (forkIO, threadDelay)
import           Control.Exception
  ( SomeAsyncException
  , SomeException
  , displayException
  , bracket
  , finally
  , fromException
  , throwIO
  , try
  )
import           Control.Applicative    ((<|>))
import           Control.Monad           (foldM, forM_, forever, void, when)
import           Control.Monad.IO.Class  (liftIO)
import           Data.Foldable           (for_)
import           Data.Int                (Int64)
import           Data.List                  (find, nub, sortOn)
import qualified Data.Map.Strict         as Map
import           Data.Maybe              (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import           Data.Pool               (withResource)
import           Data.Text               (Text)
import qualified Data.Text               as T
import           Data.Time               ( LocalTime(..)
                                         , TimeOfDay(..)
                                         , NominalDiffTime
                                         , UTCTime(..)
                                         , ZonedTime(..)
                                         , addUTCTime
                                         , addDays
                                         , diffUTCTime
                                         , defaultTimeLocale
                                         , formatTime
                                         , getCurrentTime
                                         , getZonedTime
                                         , secondsToDiffTime
                                         , toModifiedJulianDay
                                         , utctDay
                                         , utctDayTime
                                         , zonedTimeToUTC
                                         )
import           Database.Persist        ( (!=.)
                                         , (<=.)
                                         , (==.)
                                         , (>=.)
                                         , Entity(..)
                                         , SelectOpt(..)
                                         , count
                                         , selectList
                                         , selectFirst
                                         , getBy
                                         , get
                                         , insert
                                         , insert_
                                         , insertEntity
                                         , insertUnique
                                         , toPersistValue
                                         , delete
                                         , update
                                         , (=.)
                                         , (+=.)
                                          )
import           Database.Persist.Sql    (Single(..), SqlPersistT, fromSqlKey, rawSql, runSqlConn, runSqlPool, updateWhereCount)
import           Database.Persist.Sql    (IsolationLevel (RepeatableRead), runSqlConnWithIsolation)
import           System.Random           (randomRIO)
import           System.IO               (hPutStrLn, stderr)

import           TDF.DB                  (Env(..), ConnectionPool)
import           TDF.API.Admin           (ArtistEnrichmentRunRequest(..))
import           TDF.Artists.Enrichment  (runArtistEnrichmentWithKey)
import           TDF.Fans.ArtistSimilarity
  ( GenerationSummary (..)
  , runSimilarityGeneration
  )
import qualified TDF.Email.Service       as EmailSvc
import qualified TDF.LogBuffer           as LogBuf
import qualified TDF.ModelsExtra         as ME
import           TDF.Models
import           TDF.Services.InstagramMessaging (sendInstagramText)
import           TDF.Services.FacebookMessaging (sendFacebookText)
import           TDF.Services.InstagramSync (InstagramMedia(..), fetchUserMedia)
import           TDF.Services.EventDiscovery
  ( DiscoveryInventory(..)
  , DiscoverySyncStats(..)
  , DiscoveredEvent(..)
  , DiscoveredVenue(..)
  , EventDiscoveryCity(..)
  , eventDiscoveryDailySlot
  , eventDiscoveryFullReconciliation
  , beginEventDiscoveryRun
  , discoveredEventFitsPilotLimit
  , failEventDiscoveryRun
  , fetchBuenPlanEvents
  , fetchStructuredFeedEvents
  , fetchTicketmasterEventsForCity
  , completeEventDiscoverySourceRun
  , loadRegistryDiscoveryCities
  , loadSubscribedDiscoveryCities
  , reconcileImportedEvents
  , syncDiscoveredEvent
  , syncDiscoveredEventDraft
  )
import           TDF.Services.EventDiscoveryLinkedData (fetchLinkedDataEvents, keepSharedPageIdentities)
import           TDF.Services.EventLogisticsRoutes
  ( RouteEstimateInput(..)
  , RouteEstimateResult(..)
  , computeGoogleRoute
  )
import qualified TDF.Models.SocialEventsModels as Social
import           TDF.Routes.Courses      (CourseMetadata(..))
import           TDF.Courses.Metadata    ( buildLandingUrl
                                         , courseMetadataFor
                                         , toCourseMetadata
                                         , normalizeSlug
                                         , productionCourseSlug
                                         , productionCoursePrice
                                         , productionCourseCapacity
                                         )
import           TDF.Services.LlmChat    ( loadAdExamples
                                         , runRagChatWithStatus
                                         )
import           TDF.RagStore            (ensureRagIndex, retrieveRagContext)
import qualified TDF.Trials.Models       as Trials
import           TDF.Config
  ( AppConfig
  , eventDiscoveryHourLocal
  , eventDiscoveryEnabled
  , eventDiscoveryAutoPublish
  , eventDiscoveryPilotLimit
  , instagramAppToken
  , ticketmasterApiKey
  , eventLogisticsRecheckEnabled
  , artistEnrichmentEnabled
  , fanMultiSignalRecommendationsEnabled
  , artistEnrichmentAutoPublish
  , artistEnrichmentHourLocal
  , artistEnrichmentBatchSize
  , artistEnrichmentStaleDays
  , googleRoutesApiBase
  , googleRoutesApiKey
  , defaultCurrency
  , defaultLocale
  )
import           Web.PathPieces          (fromPathPiece)
import           TDF.WhatsApp.Client     (SendTextResult)
import           TDF.WhatsApp.History    (OutgoingWhatsAppRecord(..), recordOutgoingWhatsAppMessage)
import           TDF.WhatsApp.Transport  (WhatsAppEnv(..), loadWhatsAppEnv, sendWhatsAppTextIO)
import qualified TDF.CampaignAutomation as CampaignAutomation

-- Auto-reply directive parsing
data Directive = Send Text | Hold Text (Maybe Text) deriving (Show, Eq)

parseDirective :: Text -> Either Text Directive
parseDirective raw0 =
  let raw = T.strip raw0
      stripPrefixCI prefix text =
        let stripped = T.strip text
            prefixLen = T.length prefix
            (candidate, rest) = T.splitAt prefixLen stripped
        in if T.toCaseFold candidate == T.toCaseFold prefix
             then Just (T.strip rest)
             else Nothing
      parseNeedLine line = do
        value <- stripPrefixCI "NEED:" line
        let cleaned = T.strip value
        if T.null cleaned then Nothing else Just cleaned
      isNeedLine line =
        let cleaned = T.strip line
        in T.toCaseFold "NEED:" `T.isPrefixOf` T.toCaseFold cleaned
      isDirectiveLine line =
        let cleaned = T.strip line
            lowered = T.toCaseFold cleaned
        in any (`T.isPrefixOf` lowered) ["send:", "hold:", "need:"]
      isNestedHoldDirectiveLine line =
        let cleaned = T.strip line
            lowered = T.toCaseFold cleaned
        in any (`T.isPrefixOf` lowered) ["send:", "hold:"]
      validateSendBody msg
        | T.null msg = Left "SEND directive empty"
        | any isDirectiveLine (filter (not . T.null) (map T.strip (T.lines msg))) =
            Left "SEND directive contains nested directive line"
        | otherwise = Right (Send msg)
      parseHoldBody body =
        let lines0 = filter (not . T.null) (map T.strip (T.lines body))
            needLines = [need | line <- lines0, Just need <- [parseNeedLine line]]
            needLineCount = length [() | line <- lines0, isNeedLine line]
            reason = listToMaybe [line | line <- lines0, not (isNeedLine line)]
        in if any isNestedHoldDirectiveLine lines0
             then Left "HOLD directive contains nested directive line"
             else if needLineCount > 1
               then Left "HOLD directive must include at most one NEED line"
               else case reason of
                 Nothing -> Left "HOLD directive empty"
                 Just value -> Right (Hold value (listToMaybe needLines))
  in case () of
      _ | Just rest <- stripPrefixCI "SEND:" raw ->
            let msg = T.strip rest
            in validateSendBody msg
        | Just rest <- stripPrefixCI "HOLD:" raw ->
            parseHoldBody rest
        | otherwise -> Left "Invalid directive: expected SEND: or HOLD:"

uniq :: Ord a => [a] -> [a]
uniq = nub

-- | Launch a background thread that sends payment reminders every day at 09:00 (server local time).
startCoursePaymentReminderJob :: Env -> IO ()
startCoursePaymentReminderJob env = do
  void (forkIO (cronLoop env))
  LogBuf.addLog LogBuf.LogInfo "[Cron][CoursePayment] Scheduled daily reminder at 09:00 local time."

cronLoop :: Env -> IO ()
cronLoop env = forever $ do
  target <- nextNineAMUtc
  waitUntil target
  result <- try (sendCoursePaymentReminders env) :: IO (Either SomeException ())
  case result of
    Left err -> do
      let msg = "[Cron][CoursePayment] Job failed: " <> T.pack (show err)
      hPutStrLn stderr (T.unpack msg)
      LogBuf.addLog LogBuf.LogError msg
    Right () ->
      LogBuf.addLog LogBuf.LogInfo "[Cron][CoursePayment] Reminder job finished."

-- | Every five minutes, put each due course follow-up reminder in the bell of
-- the admin who scheduled it. Reminders older than two days are skipped so a
-- restart never floods the bell with stale alarms.
startCourseFollowUpReminderJob :: Env -> IO ()
startCourseFollowUpReminderJob env = do
  void . forkIO $ do
    threadDelay (30 * 1000000)
    forever $ do
      result <- tryNonAsync (runCourseFollowUpRemindersWithLeaderLock env)
      case result of
        Left err -> LogBuf.addLog LogBuf.LogError ("[Cron][CourseFollowUp] Reminder run failed: " <> T.pack (displayException err))
        Right () -> pure ()
      threadDelay (5 * 60 * 1000000)
  LogBuf.addLog LogBuf.LogInfo "[Cron][CourseFollowUp] Scheduled follow-up reminders every 5 minutes."

runCourseFollowUpRemindersWithLeaderLock :: Env -> IO ()
runCourseFollowUpRemindersWithLeaderLock env@Env{envPool} =
  withResource envPool $ \backend -> do
    lockRows <- runSqlConn (rawSql "SELECT pg_try_advisory_lock(8401320250714)" [] :: SqlPersistT IO [Single Bool]) backend
    case lockRows of
      [Single True] -> sendDueCourseFollowUpReminders env
        `finally` void (runSqlConn (rawSql "SELECT pg_advisory_unlock(8401320250714)" [] :: SqlPersistT IO [Single Bool]) backend)
      _ -> pure ()

sendDueCourseFollowUpReminders :: Env -> IO ()
sendDueCourseFollowUpReminders Env{envPool} = do
  now <- getCurrentTime
  let oldestDue = addUTCTime (-(2 * 24 * 60 * 60)) now
  -- Only reminders that can still be delivered take a batch slot: delivered,
  -- authorless and cancelled-registration rows are excluded before the limit,
  -- so a busy two-day window cannot starve later reminders.
  rows <- runSqlPool
    (rawSql
      "SELECT ?? FROM course_registration_follow_up \
      \JOIN course_registration ON course_registration.id = course_registration_follow_up.registration_id \
      \WHERE course_registration_follow_up.next_follow_up_at <= ? \
      \AND course_registration_follow_up.next_follow_up_at >= ? \
      \AND course_registration_follow_up.created_by IS NOT NULL \
      \AND lower(course_registration.status) <> 'cancelled' \
      \AND NOT EXISTS (SELECT 1 FROM course_follow_up_reminder_delivery d \
      \WHERE d.follow_up_id = course_registration_follow_up.id \
      \AND d.due_at = course_registration_follow_up.next_follow_up_at \
      \AND d.recipient_party_id = CAST(course_registration_follow_up.created_by AS text)) \
      \ORDER BY course_registration_follow_up.next_follow_up_at ASC, course_registration_follow_up.id ASC \
      \LIMIT 500"
      [toPersistValue now, toPersistValue oldestDue]
      :: SqlPersistT IO [Entity ME.CourseRegistrationFollowUp])
    envPool
  for_ rows $ \(Entity followUpKey followUp) ->
    case (ME.courseRegistrationFollowUpNextFollowUpAt followUp, ME.courseRegistrationFollowUpCreatedBy followUp) of
      -- The claim and its notification commit together: a failed notification
      -- rolls the claim back, so the next run retries the reminder.
      (Just dueAt, Just recipient) -> flip runSqlPool envPool $ do
        mReg <- get (ME.courseRegistrationFollowUpRegistrationId followUp)
        for_ mReg $ \reg ->
          when (T.toLower (ME.courseRegistrationStatus reg) /= "cancelled") $ do
            claim <- insertUnique ME.CourseFollowUpReminderDelivery
              { ME.courseFollowUpReminderDeliveryFollowUpId = followUpKey
              , ME.courseFollowUpReminderDeliveryDueAt = dueAt
              , ME.courseFollowUpReminderDeliveryRecipientPartyId = T.pack (show (fromSqlKey recipient))
              , ME.courseFollowUpReminderDeliveryDeliveredAt = now
              }
            for_ claim $ \_ -> insert_ Notification
              { notificationRecipientPartyId = recipient
              , notificationNotifType = "course_follow_up_reminder"
              , notificationTitle = "Recordatorio de seguimiento · " <> courseFollowUpReminderName reg
              , notificationBody = courseFollowUpReminderBody followUp
              , notificationTargetType = Just "course_registration"
              , notificationTargetId = Just (fromIntegral (fromSqlKey (ME.courseRegistrationFollowUpRegistrationId followUp)))
              , notificationTargetKey = Just (ME.courseRegistrationCourseSlug reg)
              , notificationIsRead = False
              , notificationCreatedAt = now
              }
      _ -> pure ()

courseFollowUpReminderName :: ME.CourseRegistration -> Text
courseFollowUpReminderName reg =
  fromMaybe "Inscripción" $
    listToMaybe (filter (not . T.null) (map T.strip (catMaybes [ME.courseRegistrationFullName reg, ME.courseRegistrationEmail reg])))

-- | Subject first, then the note, trimmed to a bell-sized line.
courseFollowUpReminderBody :: ME.CourseRegistrationFollowUp -> Text
courseFollowUpReminderBody followUp =
  let subject = T.strip (fromMaybe "" (ME.courseRegistrationFollowUpSubject followUp))
      notes = T.strip (ME.courseRegistrationFollowUpNotes followUp)
      combined = T.intercalate " · " (filter (not . T.null) [subject, notes])
      body = if T.null combined then "Es momento de retomar esta inscripción." else combined
  in if T.length body > 280 then T.take 279 body <> "…" else body

-- | Compute the next 09:00 in UTC, based on the server's local timezone.
nextNineAMUtc :: IO UTCTime
nextNineAMUtc = nextLocalTimeUtc (TimeOfDay 9 0 0)

-- (removed)
nextLocalTimeUtc :: TimeOfDay -> IO UTCTime
nextLocalTimeUtc targetTime = do
  now <- getZonedTime
  let ZonedTime (LocalTime day tod) tz = now
      targetDay = if tod < targetTime then day else addDays 1 day
      targetZoned = ZonedTime (LocalTime targetDay targetTime) tz
  pure (zonedTimeToUTC targetZoned)

waitUntil :: UTCTime -> IO ()
waitUntil targetUtc = do
  now <- getCurrentTime
  let diffSeconds = diffUTCTime targetUtc now
      waitMicros = max 0 (ceiling (realToFrac diffSeconds * (1e6 :: Double)) :: Int)
  when (waitMicros > 0) (threadDelay waitMicros)

-- | Run the safe artist inventory/enrichment audit once per local day. Every
-- replica starts the scheduler; a session advisory lock and deterministic run
-- key ensure one execution per day and safe recovery after restarts.
startArtistEnrichmentJob :: Env -> IO ()
startArtistEnrichmentJob env@Env{envConfig}
  | not (artistEnrichmentEnabled envConfig) =
      LogBuf.addLog LogBuf.LogInfo "[Cron][ArtistEnrichment] Disabled by configuration."
  | otherwise = do
      void (forkIO (artistEnrichmentLoop env))
      LogBuf.addLog LogBuf.LogInfo
        ("[Cron][ArtistEnrichment] Scheduled daily at local hour "
          <> T.pack (show (artistEnrichmentHourLocal envConfig)) <> ".")

artistEnrichmentLoop :: Env -> IO ()
artistEnrichmentLoop env@Env{envConfig} = forever $ do
  target <- nextLocalTimeUtc (TimeOfDay (artistEnrichmentHourLocal envConfig) 0 0)
  waitUntil target
  result <- tryNonAsync (runArtistEnrichmentWithLeaderLock env)
  case result of
    Left err -> LogBuf.addLog LogBuf.LogError
      ("[Cron][ArtistEnrichment] Daily run failed: " <> T.pack (displayException err))
    Right () -> pure ()

runArtistEnrichmentWithLeaderLock :: Env -> IO ()
runArtistEnrichmentWithLeaderLock Env{envPool, envConfig} =
  withResource envPool $ \backend -> do
    lockRows <- runSqlConn
      (rawSql "SELECT pg_try_advisory_lock(8401320260805)" [] :: SqlPersistT IO [Single Bool])
      backend
    case lockRows of
      [Single True] -> do
        now <- getCurrentTime
        let mode = if artistEnrichmentAutoPublish envConfig then "production" else "dry_run"
            runKey = "daily:" <> T.pack (formatTime defaultTimeLocale "%F" now)
            request = ArtistEnrichmentRunRequest
              { aerrMode = mode
              , aerrArtistId = Nothing
              , aerrBatchSize = Just (artistEnrichmentBatchSize envConfig)
              , aerrStaleDays = Just (artistEnrichmentStaleDays envConfig)
              , aerrResumeRunKey = Just runKey
              }
        outcome <- tryNonAsync
          (runSqlConn (runArtistEnrichmentWithKey "daily-enrichment" runKey request) backend)
          `finally` void
            (runSqlConn
              (rawSql "SELECT pg_advisory_unlock(8401320260805)" [] :: SqlPersistT IO [Single Bool])
              backend)
        case outcome of
          Left err -> throwIO err
          Right _ -> LogBuf.addLog LogBuf.LogInfo
            ("[Cron][ArtistEnrichment] Completed " <> runKey <> " in " <> mode <> " mode.")
      _ -> LogBuf.addLog LogBuf.LogInfo
        "[Cron][ArtistEnrichment] Another API replica owns this run; skipping."

-- | Hour of the local day at which the artist similarity is recomputed.
artistSimilarityHourLocal :: Int
artistSimilarityHourLocal = 3

-- | Store the multi-signal artist similarity once at start and then once per
-- local day (COMMUNITY-ARTIST-SIMILARITY-001). Every replica starts the
-- scheduler; a session advisory lock lets one of them run.
startArtistSimilarityJob :: Env -> IO ()
startArtistSimilarityJob env@Env{envConfig}
  | not (fanMultiSignalRecommendationsEnabled envConfig) =
      LogBuf.addLog LogBuf.LogInfo "[Cron][ArtistSimilarity] Disabled by configuration."
  | otherwise = do
      void (forkIO (artistSimilarityLoop env))
      LogBuf.addLog LogBuf.LogInfo
        ("[Cron][ArtistSimilarity] Scheduled at start and daily at local hour "
          <> T.pack (show artistSimilarityHourLocal) <> ".")

artistSimilarityLoop :: Env -> IO ()
artistSimilarityLoop env = do
  runOnce
  forever $ do
    target <- nextLocalTimeUtc (TimeOfDay artistSimilarityHourLocal 0 0)
    waitUntil target
    runOnce
  where
    runOnce = do
      result <- tryNonAsync (runArtistSimilarityWithLeaderLock env)
      case result of
        Left err -> LogBuf.addLog LogBuf.LogError
          ("[Cron][ArtistSimilarity] Run failed; the previous generation stays in use: "
            <> T.pack (displayException err))
        Right () -> pure ()

-- | One generation in one REPEATABLE READ transaction: all signal reads see a
-- single snapshot and the generation becomes visible complete or not at all.
runArtistSimilarityWithLeaderLock :: Env -> IO ()
runArtistSimilarityWithLeaderLock Env{envPool} =
  withResource envPool $ \backend -> do
    lockRows <- runSqlConn
      (rawSql "SELECT pg_try_advisory_lock(8401320261121)" [] :: SqlPersistT IO [Single Bool])
      backend
    case lockRows of
      [Single True] -> do
        outcome <- tryNonAsync
          (runSqlConnWithIsolation runSimilarityGeneration backend RepeatableRead)
          `finally` void
            (runSqlConn
              (rawSql "SELECT pg_advisory_unlock(8401320261121)" [] :: SqlPersistT IO [Single Bool])
              backend)
        case outcome of
          Left err -> throwIO err
          Right summary -> LogBuf.addLog LogBuf.LogInfo
            ("[Cron][ArtistSimilarity] Stored generation "
              <> T.pack (show (gsGeneration summary)) <> ": "
              <> T.pack (show (gsArtists summary)) <> " artists, "
              <> T.pack (show (gsPairs summary)) <> " similar pairs.")
      _ -> LogBuf.addLog LogBuf.LogInfo
        "[Cron][ArtistSimilarity] Another API replica owns this run; skipping."

-- | Import external events for cities with active subscriptions. Every API
-- replica starts the loop, while a PostgreSQL advisory lock and per-source
-- slot ledger ensure that only one replica performs each daily run.
startEventDiscoveryJob :: Env -> IO ()
startEventDiscoveryJob env@Env{envConfig}
  | not (eventDiscoveryEnabled envConfig) =
      LogBuf.addLog LogBuf.LogInfo "[Cron][EventDiscovery] Disabled by configuration."
  | otherwise = do
      void (forkIO (eventDiscoveryLoop env))
      LogBuf.addLog
        LogBuf.LogInfo
        ("[Cron][EventDiscovery] Scheduled daily at " <> T.pack (show (eventDiscoveryHourLocal envConfig))
          <> ":00 America/Guayaquil (UTC-05:00); Sunday full reconciliation.")

eventDiscoveryLoop :: Env -> IO ()
eventDiscoveryLoop env@Env{envConfig} = do
  threadDelay (30 * 1000000)
  forever $ do
    runResult <- tryNonAsync (runEventDiscoveryWithLeaderLock env)
    case runResult of
      Left err -> do
        let message =
              "[Cron][EventDiscovery] Job failed: "
                <> T.pack (displayException err)
        hPutStrLn stderr (T.unpack message)
        LogBuf.addLog LogBuf.LogError message
      Right () -> pure ()
    now <- getCurrentTime
    waitUntil (addUTCTime discoverySlotSeconds (eventDiscoveryDailySlot (eventDiscoveryHourLocal envConfig) now))

discoverySlotSeconds :: NominalDiffTime
discoverySlotSeconds = 24 * 60 * 60

runEventDiscoveryWithLeaderLock :: Env -> IO ()
runEventDiscoveryWithLeaderLock env@Env{envPool} = do
  lockResult <- withEventDiscoveryLeaderLock envPool (runEventDiscoveryOnce env)
  case lockResult of
    Nothing ->
      LogBuf.addLog
        LogBuf.LogInfo
        "[Cron][EventDiscovery] Another API replica owns this run; skipping."
    Just () -> pure ()

-- | Recheck upcoming event travel at the 24-hour and 2-hour operational gates.
-- A database advisory lock and per-activity checkpoint rows keep this safe when
-- multiple API replicas are running.
startEventLogisticsRecheckJob :: Env -> IO ()
startEventLogisticsRecheckJob env@Env{envConfig}
  | not (eventLogisticsRecheckEnabled envConfig) =
      LogBuf.addLog LogBuf.LogInfo "[Cron][EventLogistics] Disabled by configuration."
  | otherwise = case googleRoutesApiKey envConfig of
      Nothing -> LogBuf.addLog LogBuf.LogWarning "[Cron][EventLogistics] GOOGLE_ROUTES_API_KEY is missing; job is idle."
      Just apiKey -> do
        void (forkIO (eventLogisticsLoop env apiKey))
        LogBuf.addLog LogBuf.LogInfo "[Cron][EventLogistics] Scheduled route checks every 15 minutes."

eventLogisticsLoop :: Env -> Text -> IO ()
eventLogisticsLoop env apiKey = do
  threadDelay (45 * 1000000)
  forever $ do
    result <- tryNonAsync (runEventLogisticsWithLeaderLock env apiKey)
    case result of
      Left err -> LogBuf.addLog LogBuf.LogError ("[Cron][EventLogistics] Recheck failed: " <> T.pack (displayException err))
      Right () -> pure ()
    threadDelay (15 * 60 * 1000000)

runEventLogisticsWithLeaderLock :: Env -> Text -> IO ()
runEventLogisticsWithLeaderLock env@Env{envPool} apiKey =
  withResource envPool $ \backend -> do
    lockRows <- runSqlConn (rawSql "SELECT pg_try_advisory_lock(8401320250713)" [] :: SqlPersistT IO [Single Bool]) backend
    case lockRows of
      [Single True] -> runEventLogisticsRechecks env apiKey
        `finally` void (runSqlConn (rawSql "SELECT pg_advisory_unlock(8401320250713)" [] :: SqlPersistT IO [Single Bool]) backend)
      _ -> LogBuf.addLog LogBuf.LogInfo "[Cron][EventLogistics] Another API replica owns this tick; skipping."

runEventLogisticsRechecks :: Env -> Text -> IO ()
runEventLogisticsRechecks env@Env{envPool} apiKey = do
  now <- getCurrentTime
  rows <- runSqlPool
    (selectList
      [ Social.EventLogisticsActivityActivityType ==. "travel"
      , Social.EventLogisticsActivityStatus !=. "completed"
      , Social.EventLogisticsActivityStatus !=. "cancelled"
      , Social.EventLogisticsActivityStartTime >=. now
      ]
      [Asc Social.EventLogisticsActivityStartTime, LimitTo 500])
    envPool
  for_ rows $ \row@(Entity activityKey activity) ->
    for_ (logisticsCheckpoint now (Social.eventLogisticsActivityStartTime activity)) $ \checkpoint -> do
      alreadyChecked <- runSqlPool
        (selectFirst
          [ Social.EventRouteVerificationActivityId ==. activityKey
          , Social.EventRouteVerificationActivityVersion ==. Social.eventLogisticsActivityVersion activity
          , Social.EventRouteVerificationCheckpoint ==. Just checkpoint
          ] [])
        envPool
      when (isNothing alreadyChecked) $ recheckLogisticsActivity env apiKey checkpoint row

logisticsCheckpoint :: UTCTime -> UTCTime -> Maybe Text
logisticsCheckpoint now departure
  | secondsUntil < 0 = Nothing
  | secondsUntil <= 2 * 60 * 60 + 15 * 60 = Just "2h"
  | secondsUntil <= 24 * 60 * 60 + 15 * 60 = Just "24h"
  | otherwise = Nothing
  where
    secondsUntil = realToFrac (diffUTCTime departure now) :: Double

recheckLogisticsActivity :: Env -> Text -> Text -> Entity Social.EventLogisticsActivity -> IO ()
recheckLogisticsActivity Env{envPool, envConfig} apiKey checkpoint (Entity activityKey activity) = do
  now <- getCurrentTime
  previous <- runSqlPool
    (selectFirst [Social.EventRouteVerificationActivityId ==. activityKey] [Desc Social.EventRouteVerificationVerifiedAt])
    envPool
  routeResult <- case (Social.eventLogisticsActivityOriginPlaceId activity, Social.eventLogisticsActivityDestinationPlaceId activity, Social.eventLogisticsActivityEndTime activity) of
    (Just originKey, Just destinationKey, Just endTime) -> do
      mOrigin <- runSqlPool (get originKey) envPool
      mDestination <- runSqlPool (get destinationKey) envPool
      case (mOrigin, mDestination) of
        (Just origin, Just destination) -> do
          let mode = fromMaybe "drive" (Social.eventLogisticsActivityTravelMode activity)
              input = RouteEstimateInput
                { reiOriginLatitude = Social.eventLogisticsPlaceLatitude origin
                , reiOriginLongitude = Social.eventLogisticsPlaceLongitude origin
                , reiDestinationLatitude = Social.eventLogisticsPlaceLatitude destination
                , reiDestinationLongitude = Social.eventLogisticsPlaceLongitude destination
                , reiTravelMode = mode
                , reiDepartureTime = Social.eventLogisticsActivityStartTime activity
                }
          result <- computeGoogleRoute apiKey (googleRoutesApiBase envConfig) (defaultLocale envConfig) input
          pure (mode, endTime, result)
        _ -> pure ("drive", endTime, Left "El origen o destino ya no existe.")
    _ -> pure ("drive", Social.eventLogisticsActivityStartTime activity, Left "El traslado está incompleto.")
  let (mode, endTime, estimate) = routeResult
      allocatedSeconds = max 0 (floor (diffUTCTime endTime (Social.eventLogisticsActivityStartTime activity)))
      (durationValue, staticValue, distanceValue, bufferSeconds, verdict, polyline, errorMessage) =
        cronRouteVerificationValues activity allocatedSeconds estimate
  _ <- runSqlPool (insert Social.EventRouteVerification
    { Social.eventRouteVerificationActivityId = activityKey
    , Social.eventRouteVerificationActivityVersion = Social.eventLogisticsActivityVersion activity
    , Social.eventRouteVerificationProvider = "google_routes"
    , Social.eventRouteVerificationTravelMode = mode
    , Social.eventRouteVerificationDepartureTime = Social.eventLogisticsActivityStartTime activity
    , Social.eventRouteVerificationDurationSeconds = durationValue
    , Social.eventRouteVerificationStaticDurationSeconds = staticValue
    , Social.eventRouteVerificationDistanceMeters = distanceValue
    , Social.eventRouteVerificationBufferSeconds = bufferSeconds
    , Social.eventRouteVerificationAllocatedSeconds = allocatedSeconds
    , Social.eventRouteVerificationVerdict = verdict
    , Social.eventRouteVerificationEncodedPolyline = polyline
    , Social.eventRouteVerificationErrorMessage = errorMessage
    , Social.eventRouteVerificationCheckpoint = Just checkpoint
    , Social.eventRouteVerificationVerifiedAt = now
    }) envPool
  let previousDuration = previous >>= Social.eventRouteVerificationDurationSeconds . entityVal
      materiallyIncreased = case (previousDuration, durationValue) of
        (Just old, Just new) -> new - old >= max 600 (ceiling (fromIntegral old * (0.15 :: Double)))
        _ -> False
      shouldAlert = verdict `elem` ["tight", "infeasible", "unavailable"] || materiallyIncreased
  when shouldAlert $ notifyLogisticsRouteRecipients Env{envPool, envConfig} checkpoint activityKey activity verdict durationValue bufferSeconds

cronRouteVerificationValues :: Social.EventLogisticsActivity -> Int -> Either Text RouteEstimateResult -> (Maybe Int, Maybe Int, Maybe Int, Int, Text, Maybe Text, Maybe Text)
cronRouteVerificationValues activity allocated result = case result of
  Left message -> (Nothing, Nothing, Nothing, maybe 900 (* 60) (Social.eventLogisticsActivityBufferMinutes activity), "unavailable", Nothing, Just message)
  Right RouteEstimateResult{..} ->
    let automaticBuffer = max 900 (ceiling (fromIntegral rerDurationSeconds * (0.2 :: Double)))
        bufferSeconds = maybe automaticBuffer (* 60) (Social.eventLogisticsActivityBufferMinutes activity)
        verdict
          | allocated < rerDurationSeconds = "infeasible"
          | allocated < rerDurationSeconds + bufferSeconds = "tight"
          | otherwise = "feasible"
     in (Just rerDurationSeconds, rerStaticDurationSeconds, Just rerDistanceMeters, bufferSeconds, verdict, rerEncodedPolyline, Nothing)

notifyLogisticsRouteRecipients :: Env -> Text -> Social.EventLogisticsActivityId -> Social.EventLogisticsActivity -> Text -> Maybe Int -> Int -> IO ()
notifyLogisticsRouteRecipients Env{envPool, envConfig} checkpoint activityKey activity verdict durationValue bufferSeconds = do
  now <- getCurrentTime
  mEvent <- runSqlPool (get (Social.eventLogisticsActivityEventId activity)) envPool
  members <- runSqlPool
    (selectList
      [ Social.EventLogisticsMemberEventId ==. Social.eventLogisticsActivityEventId activity
      , Social.EventLogisticsMemberMemberRole ==. "editor"
      ] []) envPool
  assignments <- runSqlPool (selectList [Social.EventLogisticsAssignmentActivityId ==. activityKey] []) envPool
  let organizer = mEvent >>= Social.socialEventOrganizerPartyId
      memberIds = map (Social.eventLogisticsMemberPartyId . entityVal) members
      assigneeIds = catMaybes (map (Social.eventLogisticsAssignmentPartyId . entityVal) assignments)
      recipientTexts = nub (catMaybes [organizer] <> memberIds <> assigneeIds)
      recipientKeys = catMaybes (map (fromPathPiece :: Text -> Maybe PartyId) recipientTexts)
      eventTitle = maybe "Evento" Social.socialEventTitle mEvent
      title = "Alerta de ruta · " <> eventTitle
      estimateLabel = maybe "sin estimación" (\seconds -> T.pack (show (ceiling (fromIntegral seconds / (60 :: Double)) :: Int)) <> " min") durationValue
      body = Social.eventLogisticsActivityTitle activity <> ": " <> verdict <> ", estimado " <> estimateLabel <> ", holgura " <> T.pack (show (ceiling (fromIntegral bufferSeconds / (60 :: Double)) :: Int)) <> " min."
      emailSvc = EmailSvc.mkEmailService envConfig
      targetId = fromIntegral (fromSqlKey (Social.eventLogisticsActivityEventId activity))
      logisticsUrl = fmap (\base -> T.dropWhileEnd (== '/') base <> "/social/eventos/" <> T.pack (show (fromSqlKey (Social.eventLogisticsActivityEventId activity))) <> "/logistica?activity=" <> toPathPiece activityKey) (EmailSvc.esAppBase emailSvc)
  for_ recipientKeys $ \partyKey -> do
    inAppClaim <- runSqlPool (insertUnique Social.EventLogisticsAlertDelivery
      { Social.eventLogisticsAlertDeliveryActivityId = activityKey
      , Social.eventLogisticsAlertDeliveryActivityVersion = Social.eventLogisticsActivityVersion activity
      , Social.eventLogisticsAlertDeliveryCheckpoint = checkpoint
      , Social.eventLogisticsAlertDeliveryRecipientPartyId = T.pack (show (fromSqlKey partyKey))
      , Social.eventLogisticsAlertDeliveryChannel = "in_app"
      , Social.eventLogisticsAlertDeliveryDeliveredAt = now
      }) envPool
    for_ inAppClaim $ \_ -> runSqlPool (insert_ Notification
      { notificationRecipientPartyId = partyKey
      , notificationNotifType = "event_logistics_route"
      , notificationTitle = title
      , notificationBody = body
      , notificationTargetType = Just "event_logistics"
      , notificationTargetId = Just targetId
      , notificationTargetKey = Just (toPathPiece activityKey)
      , notificationIsRead = False
      , notificationCreatedAt = now
      }) envPool
    mParty <- runSqlPool (get partyKey) envPool
    case (EmailSvc.esConfig emailSvc, mParty >>= partyPrimaryEmail) of
      (Just _, Just emailAddress) -> do
        emailClaim <- runSqlPool (insertUnique Social.EventLogisticsAlertDelivery
          { Social.eventLogisticsAlertDeliveryActivityId = activityKey
          , Social.eventLogisticsAlertDeliveryActivityVersion = Social.eventLogisticsActivityVersion activity
          , Social.eventLogisticsAlertDeliveryCheckpoint = checkpoint
          , Social.eventLogisticsAlertDeliveryRecipientPartyId = T.pack (show (fromSqlKey partyKey))
          , Social.eventLogisticsAlertDeliveryChannel = "email"
          , Social.eventLogisticsAlertDeliveryDeliveredAt = now
          }) envPool
        for_ emailClaim $ \deliveryKey -> do
          sendResult <- try (EmailSvc.sendTestEmail emailSvc (maybe "Equipo" partyDisplayName mParty) emailAddress title [body, "Revisa el cronograma antes de confirmar el traslado."] logisticsUrl) :: IO (Either SomeException ())
          case sendResult of
            Left err -> do
              runSqlPool (delete deliveryKey) envPool
              LogBuf.addLog LogBuf.LogError ("[Cron][EventLogistics] Email failed: " <> T.pack (displayException err))
            Right () -> pure ()
      _ -> pure ()

withEventDiscoveryLeaderLock :: ConnectionPool -> IO a -> IO (Maybe a)
withEventDiscoveryLeaderLock pool action =
  withResource pool $ \backend -> bracket
    (runSqlConn (rawSql "SELECT pg_try_advisory_lock(8401320250712)" [] :: SqlPersistT IO [Single Bool]) backend)
    (\locked -> when (locked == [Single True]) $ void $
      runSqlConn (rawSql "SELECT pg_advisory_unlock(8401320250712)" [] :: SqlPersistT IO [Single Bool]) backend)
    (\locked -> if locked == [Single True] then Just <$> action else pure Nothing)

runEventDiscoveryOnce :: Env -> IO ()
runEventDiscoveryOnce Env{..} = do
  now <- getCurrentTime
  ensureDefaultEventDiscoverySources now
  let slot = eventDiscoveryDailySlot (eventDiscoveryHourLocal envConfig) now
  LogBuf.addLog LogBuf.LogInfo
    ("[Cron][EventDiscovery] " <> (if eventDiscoveryFullReconciliation slot then "Sunday full" else "Daily")
      <> " source refresh for " <> T.pack (show slot))
  ecuadorCities <- loadRegistryDiscoveryCities envPool
  followedCities <- loadSubscribedDiscoveryCities envPool
  let allCities = nub (ecuadorCities ++ followedCities)
      cities = selectEventDiscoveryCities slot allCities
  lifecycleChanges <- reconcileImportedEvents envPool now allCities
  when (lifecycleChanges > 0) $
    LogBuf.addLog
      LogBuf.LogInfo
      ( "[Cron][EventDiscovery] Reconciled "
          <> showCount lifecycleChanges
          <> " completed or out-of-scope events."
      )
  sources <-
    runSqlPool
      ( selectList
          [Social.EventDiscoverySourceEnabled ==. True]
          [Asc Social.EventDiscoverySourcePriority]
      )
      envPool
  if null cities
    then
      LogBuf.addLog
        LogBuf.LogInfo
        "[Cron][EventDiscovery] City registry is empty; coverage is unavailable."
    else forM_ sources $ \sourceEntity@(Entity _ source) ->
      if sourceCircuitOpen now source
        then
          LogBuf.addLog
            LogBuf.LogWarning
            ( "[Cron][EventDiscovery]["
                <> Social.eventDiscoverySourceSourceKey source
                <> "] Circuit open after repeated failures; retry deferred."
            )
        else runDiscoverySource now slot cities sourceEntity
  where
    sourceCircuitOpen now source =
      Social.eventDiscoverySourceConsecutiveFailures source >= 3
        && diffUTCTime now (Social.eventDiscoverySourceUpdatedAt source)
          < 24 * 60 * 60

    runDiscoverySource now slot cities (Entity sourceKey source) = do
      let provider = Social.eventDiscoverySourceSourceKey source
      runHandle <- beginEventDiscoveryRun envPool provider slot now
      case runHandle of
        Nothing ->
          LogBuf.addLog
            LogBuf.LogInfo
            ("[Cron][EventDiscovery][" <> provider <> "] Slot already claimed; skipping.")
        Just handle -> do
          outcome <- tryNonAsync $ do
            fetched <- fetchAndSyncSource now cities source
            case fetched of
              Left errText -> pure (Left errText)
              Right (processedCities, inventory, totals) -> do
                completedAt <- getCurrentTime
                completeEventDiscoverySourceRun envPool sourceKey handle completedAt
                  provider processedCities inventory totals
                pure (Right totals)
          finishedAt <- getCurrentTime
          case outcome of
            Left err -> do
              let errText = T.pack (displayException err)
              failEventDiscoveryRun envPool handle finishedAt errText
              markSourceFailure sourceKey finishedAt errText
              LogBuf.addLog
                LogBuf.LogError
                ("[Cron][EventDiscovery][" <> provider <> "] " <> errText)
            Right (Left errText) -> do
              failEventDiscoveryRun envPool handle finishedAt errText
              markSourceFailure sourceKey finishedAt errText
              LogBuf.addLog
                LogBuf.LogError
                ("[Cron][EventDiscovery][" <> provider <> "] " <> errText)
            Right (Right totals) -> do
              LogBuf.addLog
                LogBuf.LogInfo
                ( "[Cron][EventDiscovery]["
                    <> provider
                    <> "] Finished: seen "
                    <> showCount (discoveryEventsSeen totals)
                    <> ", created "
                    <> showCount (discoveryEventsCreated totals)
                    <> ", updated "
                    <> showCount (discoveryEventsUpdated totals)
                    <> "."
                )

    fetchAndSyncSource now cities source = do
      fetched <-
        case T.toCaseFold (Social.eventDiscoverySourceSourceType source) of
          "ticketmaster" ->
            case ticketmasterApiKey envConfig of
              Nothing -> pure (Left "TICKETMASTER_API_KEY is not configured")
              Just apiKey -> targeted (fetchTicketmasterCities apiKey cities)
          "buenplan" -> do
            result <- fetchBuenPlanEvents envConfig cities now
            pure $
              case result of
                Left err -> Left err
                Right (events, sales) ->
                  Right (filter ((== "EC") . eventDiscoveryCityCountryCode) cities, events, sales)
          "ical" -> targeted (fetchConfiguredFeed "ical")
          "json" -> targeted (fetchConfiguredFeed "json")
          "jsonld" -> targeted (fetchLinkedDataSource)
          _ -> pure (Left "Unsupported event discovery source type")
      case fetched of
        Left err -> pure (Left err)
        Right (processedCities, events, sales) -> do
          totals <- foldM (syncOne now) zeroDiscoverySyncStats events
          let inventory = DiscoveryInventory (map discoveredEventExternalId events) sales
          pure (Right (processedCities, inventory, totals))
      where
        targeted = fmap (fmap (\(targets, events) -> (targets, events, Nothing)))

        fetchTicketmasterCities apiKey requestedCities = do
          (processedCities, events, errors) <-
            foldM
              ( \(successfulCities, collected, failures) city -> do
                fetched <- fetchTicketmasterEventsForCity envConfig apiKey city now
                case fetched of
                  Left err -> do
                    LogBuf.addLog
                      LogBuf.LogError
                      ( "[Cron][EventDiscovery][ticketmaster]["
                          <> eventDiscoveryCityCountryCode city
                          <> ":"
                          <> eventDiscoveryCityName city
                          <> "] "
                          <> err
                      )
                    pure (successfulCities, collected, err : failures)
                  Right cityEvents ->
                    pure (city : successfulCities, collected ++ cityEvents, failures)
              )
              ([], [], [])
              requestedCities
          pure $
            if not (null errors)
              then Left (T.intercalate "; " (take 3 (reverse errors)))
              else Right (reverse processedCities, events)

        fetchConfiguredFeed sourceType =
          case
              ( Social.eventDiscoverySourceFeedUrl source
              , Social.eventDiscoverySourceCityId source
              ) of
            (Just feedUrl, Just cityKey) -> do
              cityRow <- runSqlPool (get cityKey) envPool
              case cityRow of
                Nothing -> pure (Left "Configured venue feed city does not exist")
                Just city ->
                  let target =
                        EventDiscoveryCity
                          { eventDiscoveryCityName = Social.eventCityName city
                          , eventDiscoveryCityCountryCode =
                              Social.eventCityCountryCode city
                          , eventDiscoveryCityTimeZone =
                              Social.eventCityTimeZone city
                          }
                   in if target `elem` cities
                        then
                          fmap
                            ( \result ->
                                case result of
                                  Left err -> Left err
                                  Right events -> Right ([target], events)
                            )
                            ( fetchStructuredFeedEvents
                                envConfig
                                (Social.eventDiscoverySourceSourceKey source)
                                (Social.eventDiscoverySourceName source)
                                sourceType
                                feedUrl
                                target
                                now
                            )
                        else pure (Right ([], []))
            _ -> pure (Left "Venue feed requires both feed URL and city")

        -- A linked-data source bound to a city covers one venue; without a
        -- city it is a platform whose events must name a discovery city.
        fetchLinkedDataSource =
          case Social.eventDiscoverySourceFeedUrl source of
            Nothing -> pure (Left "Linked-data source requires an index URL")
            Just indexUrl -> do
              boundCity <-
                case Social.eventDiscoverySourceCityId source of
                  Nothing -> pure (Right Nothing)
                  Just cityKey -> do
                    cityRow <- runSqlPool (get cityKey) envPool
                    pure $
                      case cityRow of
                        Nothing -> Left "Configured linked-data source city does not exist"
                        Just city ->
                          Right
                            ( Just
                                EventDiscoveryCity
                                  { eventDiscoveryCityName = Social.eventCityName city
                                  , eventDiscoveryCityCountryCode =
                                      Social.eventCityCountryCode city
                                  , eventDiscoveryCityTimeZone =
                                      Social.eventCityTimeZone city
                                  }
                            )
              case boundCity of
                Left err -> pure (Left err)
                Right (Just target) | target `notElem` cities -> pure (Right ([], []))
                Right fixedCity -> do
                  let sourceKey = Social.eventDiscoverySourceSourceKey source
                  fetched <-
                    fetchLinkedDataEvents
                      envConfig
                      sourceKey
                      indexUrl
                      (Social.eventDiscoverySourceConfiguration source)
                      fixedCity
                      cities
                      now
                  identified <- traverse (keepSharedPageIdentities envPool sourceKey) fetched
                  pure (fmap (\events -> (maybe cities pure fixedCity, events)) identified)

    syncOne now totals event = do
      let autoPublish = eventDiscoveryAutoPublish envConfig
      withinPilotLimit <- discoveredEventFitsPilotLimit
        envPool (eventDiscoveryPilotLimit envConfig) event
      if not withinPilotLimit
        then do
          LogBuf.addLog
            LogBuf.LogInfo
            ( "[Cron][EventDiscovery] Pilot limit reached; deferred new event "
                <> discoveredEventProvider event
                <> ":"
                <> discoveredEventExternalId event
                <> "."
            )
          pure totals { discoveryEventsSeen = discoveryEventsSeen totals + 1 }
        else do
          let syncAction =
                if autoPublish
                  then syncDiscoveredEvent envPool now event
                  else syncDiscoveredEventDraft envPool now event
          synced <- tryNonAsync syncAction
          case synced of
            Left err -> do
              LogBuf.addLog
                LogBuf.LogError
                ( "[Cron][EventDiscovery] Failed to persist an event for "
                    <> discoveredVenueCity (discoveredEventVenue event)
                    <> ": "
                    <> T.pack (displayException err)
                )
              -- Reconciling a partially persisted response could hide events
              -- and falsely mark success, so fail the entire source run.
              throwIO err
            Right stats -> pure (addDiscoveryStats totals stats)

    markSourceFailure sourceKey finishedAt errText =
      runSqlPool
        ( update
            sourceKey
            [ Social.EventDiscoverySourceConsecutiveFailures +=. 1
            , Social.EventDiscoverySourceLastError =. Just (T.take 2000 errText)
            , Social.EventDiscoverySourceUpdatedAt =. finishedAt
            ]
        )
        envPool

    showCount = T.pack . show

    ensureDefaultEventDiscoverySources now =
      runSqlPool
        (forM_ defaultSources $ \(sourceKey, sourceName, sourceType, priority) -> do
          _ <-
            insertUnique
              Social.EventDiscoverySource
                { Social.eventDiscoverySourceSourceKey = sourceKey
                , Social.eventDiscoverySourceName = sourceName
                , Social.eventDiscoverySourceSourceType = sourceType
                , Social.eventDiscoverySourceFeedUrl = Nothing
                , Social.eventDiscoverySourceCityId = Nothing
                , Social.eventDiscoverySourceEnabled = True
                , Social.eventDiscoverySourcePriority = priority
                , Social.eventDiscoverySourceConfiguration = Nothing
                , Social.eventDiscoverySourceEtag = Nothing
                , Social.eventDiscoverySourceLastModified = Nothing
                , Social.eventDiscoverySourceConsecutiveFailures = 0
                , Social.eventDiscoverySourceLastSuccessAt = Nothing
                , Social.eventDiscoverySourceLastError = Nothing
                , Social.eventDiscoverySourceCreatedAt = now
                , Social.eventDiscoverySourceUpdatedAt = now
                }
          pure ())
        envPool
      where
        defaultSources =
          [ ("ticketmaster", "Ticketmaster", "ticketmaster", 300)
          , ("buenplan", "Buen Plan", "buenplan", 200)
          ]

maxEventDiscoveryCitiesPerRun :: Int
maxEventDiscoveryCitiesPerRun = 500

selectEventDiscoveryCities :: UTCTime -> [a] -> [a]
selectEventDiscoveryCities _ [] = []
selectEventDiscoveryCities _ cities | length cities <= maxEventDiscoveryCitiesPerRun = cities
selectEventDiscoveryCities slot cities =
  take maxEventDiscoveryCitiesPerRun rotated
  where
    cityCount = length cities
    offset =
      fromIntegral
        ( ((toModifiedJulianDay (utctDay slot))
              * fromIntegral maxEventDiscoveryCitiesPerRun)
            `mod` fromIntegral cityCount
        )
    rotated = drop offset cities ++ take offset cities

tryNonAsync :: IO a -> IO (Either SomeException a)
tryNonAsync action = do
  result <- try action
  case result of
    Left err ->
      case fromException err :: Maybe SomeAsyncException of
        Just asyncError -> throwIO asyncError
        Nothing -> pure (Left err)
    Right value -> pure (Right value)

zeroDiscoverySyncStats :: DiscoverySyncStats
zeroDiscoverySyncStats = DiscoverySyncStats 0 0 0 0 0

addDiscoveryStats :: DiscoverySyncStats -> DiscoverySyncStats -> DiscoverySyncStats
addDiscoveryStats left right =
  DiscoverySyncStats
    { discoveryEventsSeen = discoveryEventsSeen left + discoveryEventsSeen right
    , discoveryEventsCreated = discoveryEventsCreated left + discoveryEventsCreated right
    , discoveryEventsUpdated = discoveryEventsUpdated left + discoveryEventsUpdated right
    , discoveryVenuesCreated = discoveryVenuesCreated left + discoveryVenuesCreated right
    , discoveryArtistsCreated = discoveryArtistsCreated left + discoveryArtistsCreated right
    }

sendCoursePaymentReminders :: Env -> IO ()
sendCoursePaymentReminders Env{..} = do
  let slugVal = normalizeSlug (productionCourseSlug envConfig)
      emailSvc = EmailSvc.mkEmailService envConfig
      landingUrl = buildLandingUrl envConfig
  waEnv <- loadWhatsAppEnv
  metaFromDb <- runSqlPool
    (do
      mCourse <- getBy (Trials.UniqueCourseSlug slugVal)
      case mCourse of
        Nothing -> pure Nothing
        Just (Entity cid course) -> do
          sessions <- selectList
            [Trials.CourseSessionModelCourseId ==. cid]
            [Asc Trials.CourseSessionModelOrder, Asc Trials.CourseSessionModelDate]
          syllabus <- selectList
            [Trials.CourseSyllabusItemCourseId ==. cid]
            [Asc Trials.CourseSyllabusItemOrder, Asc Trials.CourseSyllabusItemId]
          regsCount <- count
            [ ME.CourseRegistrationCourseSlug ==. slugVal
            , ME.CourseRegistrationStatus !=. "cancelled"
            ]
          let meta = toCourseMetadata envConfig waEnv course sessions syllabus
              remainingSeats = max 0 (Trials.courseCapacity course - regsCount)
          pure (Just meta{ remaining = remainingSeats })
    )
    envPool
  let meta = metaFromDb <|> courseMetadataFor envConfig Nothing slugVal
      courseTitle = maybe "Curso de Producción Musical" title meta
      coursePrice = maybe productionCoursePrice price meta
      courseCurrency = maybe (defaultCurrency envConfig) currency meta
      capacityVal = maybe productionCourseCapacity capacity meta
  totalCount <- runSqlPool
    (count [ ME.CourseRegistrationCourseSlug ==. slugVal
           , ME.CourseRegistrationStatus !=. "cancelled"
           ]) envPool
  pendingRegs <- runSqlPool
    (selectList
      [ ME.CourseRegistrationCourseSlug ==. slugVal
      , ME.CourseRegistrationStatus ==. "pending_payment"
      , ME.CourseRegistrationEmail !=. Nothing
      ]
      [Desc ME.CourseRegistrationCreatedAt])
    envPool
  let recipients = dedupeByEmail pendingRegs
      remainingSeatsRaw = capacityVal - totalCount
      remainingSeats = max 1 remainingSeatsRaw
      introMsg = T.concat
        [ "[Cron][CoursePayment] Pending with email: "
        , T.pack (show (length recipients))
        , "; seats left: "
        , T.pack (show remainingSeats)
        , "."
        ]
  LogBuf.addLog LogBuf.LogInfo introMsg
  case EmailSvc.esConfig emailSvc of
    Nothing -> do
      let msg = "[Cron][CoursePayment] SMTP not configured; skipped sending reminders."
      hPutStrLn stderr (T.unpack msg)
      LogBuf.addLog LogBuf.LogWarning msg
      for_ recipients $ \(regKey, nameTxt, emailTxt) ->
        recordCourseEmailEventIO
          envPool
          slugVal
          (Just regKey)
          emailTxt
          (Just nameTxt)
          "payment_reminder"
          "skipped"
          (Just msg)
    Just _ ->
      for_ recipients $ \(regKey, nameTxt, emailTxt) -> do
        alreadySent <- courseEmailSentWithinLast24HoursIO envPool emailTxt
        if alreadySent
          then do
            let msg = "[Cron][CoursePayment] Skipped reminder for " <> emailTxt <> ": daily email cap reached (max 1 every 24h)."
            LogBuf.addLog LogBuf.LogWarning msg
            recordCourseEmailEventIO
              envPool
              slugVal
              (Just regKey)
              emailTxt
              (Just nameTxt)
              "payment_reminder"
              "skipped"
              (Just msg)
          else do
            sendResult <- try
              (EmailSvc.sendCoursePaymentReminder
                emailSvc
                nameTxt
                emailTxt
                courseTitle
                coursePrice
                courseCurrency
                (defaultLocale envConfig)
                remainingSeats
                landingUrl)
              :: IO (Either SomeException ())
            case sendResult of
              Left err -> do
                let errorMsg = T.pack (displayException err)
                    msg = "[Cron][CoursePayment] Failed to email " <> emailTxt <> ": " <> errorMsg
                hPutStrLn stderr (T.unpack msg)
                LogBuf.addLog LogBuf.LogError msg
                recordCourseEmailEventIO
                  envPool
                  slugVal
                  (Just regKey)
                  emailTxt
                  (Just nameTxt)
                  "payment_reminder"
                  "failed"
                  (Just errorMsg)
              Right () -> do
                LogBuf.addLog LogBuf.LogInfo ("[Cron][CoursePayment] Reminder sent to " <> emailTxt)
                recordCourseEmailEventIO
                  envPool
                  slugVal
                  (Just regKey)
                  emailTxt
                  (Just nameTxt)
                  "payment_reminder"
                  "sent"
                  Nothing

-- | Keep only the latest registration per email (case-insensitive).
dedupeByEmail :: [Entity ME.CourseRegistration] -> [(ME.CourseRegistrationId, Text, Text)]
dedupeByEmail =
  Map.elems . foldl' go Map.empty
  where
    go acc (Entity regKey reg) =
      case ME.courseRegistrationEmail reg >>= nonEmpty of
        Nothing       -> acc
        Just rawEmail ->
          let key = T.toLower rawEmail
              entry = (regKey, fromMaybe "" (ME.courseRegistrationFullName reg), rawEmail)
          in Map.insertWith (\_ old -> old) key entry acc
    nonEmpty txt =
      let trimmed = T.strip txt
      in if T.null trimmed then Nothing else Just trimmed

courseEmailSentWithinLast24HoursIO :: ConnectionPool -> Text -> IO Bool
courseEmailSentWithinLast24HoursIO pool rawRecipientEmail = do
  let recipientEmail = T.toLower (T.strip rawRecipientEmail)
  if T.null recipientEmail
    then pure False
    else do
      now <- getCurrentTime
      let cutoff = addUTCTime (negate 86400) now
      mRecent <- runSqlPool
        (selectFirst
          [ ME.CourseEmailEventRecipientEmail ==. recipientEmail
          , ME.CourseEmailEventStatus ==. "sent"
          , ME.CourseEmailEventCreatedAt >=. cutoff
          ]
          [Desc ME.CourseEmailEventCreatedAt])
        pool
      pure (isJust mRecent)

recordCourseEmailEventIO
  :: ConnectionPool
  -> Text
  -> Maybe ME.CourseRegistrationId
  -> Text
  -> Maybe Text
  -> Text
  -> Text
  -> Maybe Text
  -> IO ()
recordCourseEmailEventIO pool rawSlug mRegId rawEmail mName rawEventType rawStatus mMessage = do
  let recipientEmail = T.toLower (T.strip rawEmail)
      recipientName = mName >>= nonEmptyLocal
      eventType = T.toLower (T.strip rawEventType)
      statusVal = T.toLower (T.strip rawStatus)
      messageVal = mMessage >>= nonEmptyLocal
  when (not (T.null recipientEmail)) $ do
    now <- getCurrentTime
    runSqlPool
      (insert_ ME.CourseEmailEvent
        { ME.courseEmailEventCourseSlug = normalizeSlug rawSlug
        , ME.courseEmailEventRegistrationId = mRegId
        , ME.courseEmailEventRecipientEmail = recipientEmail
        , ME.courseEmailEventRecipientName = recipientName
        , ME.courseEmailEventEventType = eventType
        , ME.courseEmailEventStatus = statusVal
        , ME.courseEmailEventMessage = messageVal
        , ME.courseEmailEventCreatedAt = now
        })
      pool
  where
    nonEmptyLocal txt =
      let trimmed = T.strip txt
      in if T.null trimmed then Nothing else Just trimmed

-- | Launch a background thread that sends auto replies for social inbox messages.
-- Runs every 60s (near real-time), rather than once per day.
startSocialAutoReplyJob :: Env -> IO ()
startSocialAutoReplyJob env = do
  void (forkIO (socialReplyLoop env))
  LogBuf.addLog LogBuf.LogInfo "[Cron][SocialAutoReply] Scheduled replies every 60s."

socialReplyLoop :: Env -> IO ()
socialReplyLoop env = forever $ do
  result <- try (sendSocialAutoReplies env) :: IO (Either SomeException ())
  case result of
    Left err -> do
      let msg = "[Cron][SocialAutoReply] Job failed: " <> T.pack (show err)
      hPutStrLn stderr (T.unpack msg)
      LogBuf.addLog LogBuf.LogError msg
    Right () ->
      LogBuf.addLog LogBuf.LogInfo "[Cron][SocialAutoReply] Reply tick finished."
  threadDelay (60 * 1000000)

sendSocialAutoReplies :: Env -> IO ()
sendSocialAutoReplies env@Env{envPool, envConfig} = do
  refreshAttempt <- try (ensureRagIndex envConfig envPool) :: IO (Either SomeException (Either Text Bool))
  case refreshAttempt of
    Left err ->
      LogBuf.addLog LogBuf.LogWarning ("[Cron][SocialAutoReply] RAG refresh crashed: " <> T.pack (show err))
    Right (Left err) ->
      LogBuf.addLog LogBuf.LogWarning ("[Cron][SocialAutoReply] RAG refresh failed: " <> err)
    Right (Right True) ->
      LogBuf.addLog LogBuf.LogInfo "[Cron][SocialAutoReply] RAG index refreshed."
    Right (Right False) ->
      pure ()
  igCount <- processInstagramReplies env
  fbCount <- processFacebookReplies env
  waCount <- processWhatsAppReplies env
  LogBuf.addLog LogBuf.LogInfo
    ("[Cron][SocialAutoReply] Instagram replies: " <> T.pack (show igCount)
      <> " | Facebook replies: " <> T.pack (show fbCount)
      <> " | WhatsApp replies: " <> T.pack (show waCount))

data AdContext = AdContext
  { acAdId :: Maybe ME.AdCreativeId
  , acAdName :: Maybe Text
  , acCampaignName :: Maybe Text
  } deriving (Show)

resolveAdContext
  :: Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> SqlPersistT IO AdContext
resolveAdContext mAdExternal mAdName mCampaignName = do
  mAd <- resolveAd mAdExternal mAdName
  mCampaign <- case mAd >>= (ME.adCreativeCampaignId . entityVal) of
    Nothing -> resolveCampaignByName mCampaignName
    Just cid -> fmap (Entity cid) <$> get cid
  let acAdId = fmap entityKey mAd
      acAdName = fmap (ME.adCreativeName . entityVal) mAd <|> mAdName
      acCampaignName = fmap (ME.campaignName . entityVal) mCampaign <|> mCampaignName
  pure AdContext{..}
  where
    resolveAd Nothing Nothing = pure Nothing
    resolveAd (Just extId) _ = selectFirst [ME.AdCreativeExternalId ==. Just extId] []
    resolveAd Nothing (Just nameTxt) = do
      rows <- selectList [] [Desc ME.AdCreativeUpdatedAt, LimitTo 200]
      pure $ find (\(Entity _ a) -> T.toCaseFold (ME.adCreativeName a) == T.toCaseFold nameTxt) rows

    resolveCampaignByName Nothing = pure Nothing
    resolveCampaignByName (Just nameTxt) = do
      rows <- selectList [] [Desc ME.CampaignUpdatedAt, LimitTo 200]
      pure $ find (\(Entity _ c) -> T.toCaseFold (ME.campaignName c) == T.toCaseFold nameTxt) rows

buildChannelNote :: Text -> Maybe Text -> Maybe Text -> Text
buildChannelNote channel mAd mCampaign =
  T.intercalate " · " (catMaybes
    [ Just channel
    , ("ad=" <>) <$> mAd
    , ("campaña=" <>) <$> mCampaign
    ])

processInstagramReplies :: Env -> IO Int
processInstagramReplies Env{envPool, envConfig} = do
  -- Conversation-aware: reply once per senderId (latest pending).
  pending <- runSqlPool
    (selectList
      [ InstagramMessageDirection ==. "incoming"
      , InstagramMessageRepliedAt ==. Nothing
      , InstagramMessageReplyStatus ==. "pending"
      , InstagramMessageDeletedAt ==. Nothing
      ]
      [Desc InstagramMessageCreatedAt, LimitTo 200])
    envPool
  let senderIds = uniq (map (instagramMessageSenderId . entityVal) pending)
  foldM (replyInstagramConversation envConfig envPool) 0 senderIds

processFacebookReplies :: Env -> IO Int
processFacebookReplies Env{envPool, envConfig} = do
  pending <- runSqlPool
    (selectList
      [ ME.FacebookMessageDirection ==. "incoming"
      , ME.FacebookMessageRepliedAt ==. Nothing
      , ME.FacebookMessageReplyStatus ==. "pending"
      , ME.FacebookMessageDeletedAt ==. Nothing
      ]
      [Desc ME.FacebookMessageCreatedAt, LimitTo 200])
    envPool
  let senderIds = uniq (map (ME.facebookMessageSenderId . entityVal) pending)
  foldM (replyFacebookConversation envConfig envPool) 0 senderIds

processWhatsAppReplies :: Env -> IO Int
processWhatsAppReplies Env{envPool, envConfig} = do
  waEnv <- loadWhatsAppEnv
  pending <- runSqlPool
    (selectList
      [ ME.WhatsAppMessageDirection ==. "incoming"
      , ME.WhatsAppMessageRepliedAt ==. Nothing
      , ME.WhatsAppMessageReplyStatus ==. "pending"
      ]
      [Desc ME.WhatsAppMessageCreatedAt, LimitTo 200])
    envPool
  let senderIds = uniq (map (ME.whatsAppMessageSenderId . entityVal) pending)
  foldM (replyWhatsAppConversation envConfig envPool waEnv) 0 senderIds

sendWhatsAppAutoReply :: WhatsAppEnv -> Text -> Text -> IO (Either Text SendTextResult)
sendWhatsAppAutoReply = sendWhatsAppTextIO

-- | Instagram sync: schedule one fetch per handle per day at a random time.
startInstagramSyncJob :: Env -> IO ()
startInstagramSyncJob env = do
  void (forkIO (instagramCronLoop env))
  LogBuf.addLog LogBuf.LogInfo "[Cron][IGSync] Scheduled daily Instagram sync per handle (randomized)."

instagramCronLoop :: Env -> IO ()
instagramCronLoop env = forever $ do
  accounts <- ensureInstagramAccounts env
  for_ accounts (scheduleSync env)
  threadDelay (24 * 60 * 60 * 1000000) -- wait a day before scheduling again

ensureInstagramAccounts :: Env -> IO [Entity SocialSyncAccount]
ensureInstagramAccounts Env{..} = runSqlPool action envPool
  where
    action = do
      now <- liftIO getCurrentTime
      parties <- selectList [PartyInstagram !=. Nothing] []
      catMaybes <$> mapM (ensureAccount now) parties

    ensureAccount now (Entity pid party) =
      case nonEmptyText (partyInstagram party) of
        Nothing -> pure Nothing
        Just rawHandle -> do
          let handleTxt = normalizeHandle rawHandle
          existing <- getBy (UniqueSocialSyncAccount "instagram" handleTxt)
          case existing of
            Just ent -> pure (Just ent)
            Nothing -> do
              ent <- insertEntity SocialSyncAccount
                { socialSyncAccountPartyId = Just pid
                , socialSyncAccountArtistProfileId = Nothing
                , socialSyncAccountPlatform = "instagram"
                , socialSyncAccountExternalUserId = handleTxt
                , socialSyncAccountHandle = Just handleTxt
                , socialSyncAccountAccessToken = nonEmptyText (instagramAppToken envConfig)
                , socialSyncAccountTokenExpiresAt = Nothing
                , socialSyncAccountStatus = "pending"
                , socialSyncAccountLastSyncedAt = Nothing
                , socialSyncAccountCreatedAt = now
                , socialSyncAccountUpdatedAt = Nothing
                , socialSyncAccountDeliveryDesignated = False
                , socialSyncAccountConnectedByPartyId = Nothing
                , socialSyncAccountDesignatedByPartyId = Nothing
                , socialSyncAccountDesignatedAt = Nothing
                }
              pure (Just ent)

scheduleSync :: Env -> Entity SocialSyncAccount -> IO ()
scheduleSync env ent@(Entity _ acc) = do
  delaySeconds <- randomRIO (0, 24 * 60 * 60 - 1)
  let labelTxt = displayHandle acc
  LogBuf.addLog LogBuf.LogInfo ("[Cron][IGSync] " <> labelTxt <> " scheduled in " <> T.pack (show delaySeconds) <> "s")
  void $ forkIO $ do
    threadDelay (delaySeconds * 1000000)
    syncInstagramAccount env ent

syncInstagramAccount :: Env -> Entity SocialSyncAccount -> IO ()
syncInstagramAccount Env{..} (Entity accId acc) = do
  now <- getCurrentTime
  let labelTxt = displayHandle acc
      token =
        selectInstagramSyncAccessToken
          (socialSyncAccountAccessToken acc)
          (instagramAppToken envConfig)
  case token of
    Nothing -> LogBuf.addLog LogBuf.LogWarning ("[Cron][IGSync] Skipping " <> labelTxt <> " (no access token configured).")
    Just tok -> do
      mediaResult <- fetchUserMedia envConfig tok (socialSyncAccountExternalUserId acc)
      case mediaResult of
        Left errTxt -> do
          LogBuf.addLog LogBuf.LogError ("[Cron][IGSync] Failed for " <> labelTxt <> ": " <> errTxt)
          void $ runSqlPool
            (insert SocialSyncRun
              { socialSyncRunPlatform = "instagram"
              , socialSyncRunIngestSource = "cron"
              , socialSyncRunStartedAt = now
              , socialSyncRunEndedAt = Just now
              , socialSyncRunStatus = "error"
              , socialSyncRunNewPosts = 0
              , socialSyncRunUpdatedPosts = 0
              , socialSyncRunErrorMessage = Just errTxt
              }) envPool
        Right mediaList -> do
          let recentMedia = filter (isNewSince acc) mediaList
          (inserted, updated) <- runSqlPool (upsertMedia now accId acc recentMedia) envPool
          void $ runSqlPool
            (update accId
              [ SocialSyncAccountLastSyncedAt =. Just now
              , SocialSyncAccountUpdatedAt =. Just now
              , SocialSyncAccountStatus =. "connected"
              ]) envPool
          void $ runSqlPool
            (insert SocialSyncRun
              { socialSyncRunPlatform = "instagram"
              , socialSyncRunIngestSource = "cron"
              , socialSyncRunStartedAt = now
              , socialSyncRunEndedAt = Just now
              , socialSyncRunStatus = "ok"
              , socialSyncRunNewPosts = inserted
              , socialSyncRunUpdatedPosts = updated
              , socialSyncRunErrorMessage = Nothing
              }) envPool
          LogBuf.addLog LogBuf.LogInfo ("[Cron][IGSync] Synced " <> labelTxt <> " (+" <> T.pack (show inserted) <> ", updated " <> T.pack (show updated) <> ").")

upsertMedia
  :: UTCTime
  -> SocialSyncAccountId
  -> SocialSyncAccount
  -> [InstagramMedia]
  -> SqlPersistT IO (Int, Int)
upsertMedia now accId acc medias = foldM go (0, 0) (sortOn imId medias)
  where
    go :: (Int, Int) -> InstagramMedia -> SqlPersistT IO (Int, Int)
    go (ins, upd) media = do
      inserted <- insertSocialPostIdentity now "instagram" (imId media) "cron"
      let mediaTxt = nonEmptyText (imMediaUrl media)
          tagsTxt = nonEmptyText (Just (T.intercalate "," (classifyTags (imCaption media))))
          summaryTxt = buildSummary (imCaption media)
          baseFields = catMaybes
            [ (\v -> SocialSyncPostCaption =. Just v) <$> imCaption media
            , (\v -> SocialSyncPostPermalink =. Just v) <$> imPermalink media
            , (\v -> SocialSyncPostMediaUrls =. Just v) <$> mediaTxt
            , (\v -> SocialSyncPostPostedAt =. Just v) <$> imTimestamp media
            , Just (SocialSyncPostFetchedAt =. now)
            , Just (SocialSyncPostUpdatedAt =. now)
            , Just (SocialSyncPostIngestSource =. "cron")
            , (\v -> SocialSyncPostTags =. Just v) <$> tagsTxt
            , (\v -> SocialSyncPostSummary =. Just v) <$> summaryTxt
            ]
          artistFields = catMaybes
            [ (\v -> SocialSyncPostArtistPartyId =. Just v) <$> socialSyncAccountPartyId acc
            , (\v -> SocialSyncPostArtistProfileId =. Just v) <$> socialSyncAccountArtistProfileId acc
            ]
      let accountFields = [SocialSyncPostAccountId =. Just accId | inserted]
      -- The private polling account cannot refresh or change a publicly attested snapshot.
      affected <- updateWhereCount [SocialSyncPostPlatform ==. "instagram", SocialSyncPostExternalPostId ==. imId media,
                   SocialSyncPostSourcePublic ==. False]
        (accountFields <> baseFields <> artistFields)
      pure $ if inserted then (ins + 1, upd) else (ins, upd + fromIntegral affected)

nonEmptyText :: Maybe Text -> Maybe Text
nonEmptyText Nothing = Nothing
nonEmptyText (Just txt) =
  let trimmed = T.strip txt
  in if T.null trimmed then Nothing else Just trimmed

selectInstagramSyncAccessToken :: Maybe Text -> Maybe Text -> Maybe Text
selectInstagramSyncAccessToken accountToken configuredToken =
  nonEmptyText accountToken <|> nonEmptyText configuredToken

classifyTags :: Maybe Text -> [Text]
classifyTags mCaption =
  let base = T.toLower (fromMaybe "" mCaption)
      matches xs = any (`T.isInfixOf` base) xs
      tags = catMaybes
        [ if matches ["show", "gig", "live", "tour", "set time", "festival"] then Just "show" else Nothing
        , if matches ["release", "single", "album", "ep", "out now", "streaming"] then Just "release" else Nothing
        , if matches ["merch", "shirt", "hoodie", "drop", "store", "shop"] then Just "merch" else Nothing
        , if matches ["press", "interview", "review", "feature", "coverage"] then Just "press" else Nothing
        ]
  in if null tags then ["general"] else tags

buildSummary :: Maybe Text -> Maybe Text
buildSummary Nothing = Nothing
buildSummary (Just txt) =
  let trimmed = T.strip txt
  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)

normalizeHandle :: Text -> Text
normalizeHandle = T.dropWhile (== '@') . T.strip

displayHandle :: SocialSyncAccount -> Text
displayHandle acc = "@" <> fromMaybe (socialSyncAccountExternalUserId acc) (socialSyncAccountHandle acc)

isNewSince :: SocialSyncAccount -> InstagramMedia -> Bool
isNewSince acc media =
  case socialSyncAccountLastSyncedAt acc of
    Nothing -> True
    Just lastTs ->
      case imTimestamp media of
        Nothing    -> True
        Just postedTs -> postedTs > lastTs

-- Conversation-aware reply helpers -----------------------------------------

conversationLimit :: Int
conversationLimit = 12

renderConversation :: (Text, Text) -> Text
renderConversation (roleTag, msg) = roleTag <> ": " <> msg

mkConversationPrompt :: Text -> [Text] -> Text
mkConversationPrompt latestUserMsg historyLines =
  T.intercalate "\n"
    ( [ "Historial (más reciente al final):" ]
      ++ historyLines
      ++ [ "\nMensaje actual:" ]
      ++ [ latestUserMsg ]
    )

replyInstagramConversation :: AppConfig -> ConnectionPool -> Int -> Text -> IO Int
replyInstagramConversation cfg pool acc senderId = do
  now <- getCurrentTime
  mLatestPending <- runSqlPool
    (selectFirst
      [ InstagramMessageSenderId ==. senderId
      , InstagramMessageDirection ==. "incoming"
      , InstagramMessageRepliedAt ==. Nothing
      , InstagramMessageReplyStatus ==. "pending"
      , InstagramMessageDeletedAt ==. Nothing
      ]
      [Desc InstagramMessageCreatedAt])
    pool
  case mLatestPending of
    Nothing -> pure acc
    Just (Entity key msg) -> do
      -- Fetch recent conversation
      recent <- runSqlPool
        (selectList
          [ InstagramMessageSenderId ==. senderId
          , InstagramMessageDeletedAt ==. Nothing
          ]
          [Desc InstagramMessageCreatedAt, LimitTo conversationLimit])
        pool
      let history = reverse recent
          toLine (Entity _ m) =
            let txt = fromMaybe "" (instagramMessageText m)
                roleTag = if instagramMessageDirection m == "outgoing" then "assistant" else "user"
            in renderConversation (roleTag, T.strip txt)
          historyLines = map toLine history
          latestText = fromMaybe "" (instagramMessageText msg)
          userPrompt = mkConversationPrompt (T.strip latestText) historyLines
      -- attempt bookkeeping
      runSqlPool
        (update key
          [ InstagramMessageLastAttemptAt =. Just now
          , InstagramMessageAttemptCount =. instagramMessageAttemptCount msg + 1
          ])
        pool
      adContext <- runSqlPool
        (resolveAdContext (instagramMessageAdExternalId msg) (instagramMessageAdName msg) (instagramMessageCampaignName msg))
        pool
      let channelNote = buildChannelNote "instagram" (acAdName adContext) (acCampaignName adContext)
      examples <- runSqlPool
        (loadAdExamples (isJust (acAdId adContext)) (maybe [] pure (acAdId adContext)))
        pool
      kb <- retrieveRagContext cfg pool userPrompt
      replyRes <- runRagChatWithStatus cfg kb examples userPrompt (Just channelNote)
      case replyRes of
        Left err -> do
          runSqlPool
            (update key
              [ InstagramMessageReplyStatus =. "error"
              , InstagramMessageReplyError =. Just err
              , InstagramMessageAdName =. acAdName adContext
              , InstagramMessageCampaignName =. acCampaignName adContext
              ])
            pool
          pure acc
        Right replyRaw -> do
          let raw = T.strip replyRaw
          case parseDirective raw of
            Left parseErr -> do
              runSqlPool
                (update key
                  [ InstagramMessageReplyStatus =. "error"
                  , InstagramMessageReplyError =. Just parseErr
                  , InstagramMessageAdName =. acAdName adContext
                  , InstagramMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Hold reason needTxt) -> do
              runSqlPool
                (update key
                  [ InstagramMessageReplyStatus =. "hold"
                  , InstagramMessageHoldReason =. Just reason
                  , InstagramMessageHoldRequiredFields =. needTxt
                  , InstagramMessageReplyError =. Nothing
                  , InstagramMessageAdName =. acAdName adContext
                  , InstagramMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Send reply) -> do
              sendResult <- sendInstagramText cfg senderId reply
              case sendResult of
                Left err -> do
                  runSqlPool
                    (update key
                      [ InstagramMessageReplyStatus =. "error"
                      , InstagramMessageReplyError =. Just err
                      , InstagramMessageAdName =. acAdName adContext
                      , InstagramMessageCampaignName =. acCampaignName adContext
                      ])
                    pool
                  pure acc
                Right _ -> do
                  runSqlPool
                    (do
                      update key
                        [ InstagramMessageReplyStatus =. "sent"
                        , InstagramMessageRepliedAt =. Just now
                        , InstagramMessageReplyText =. Just reply
                        , InstagramMessageReplyError =. Nothing
                        , InstagramMessageAdName =. acAdName adContext
                        , InstagramMessageCampaignName =. acCampaignName adContext
                        ]
                      insert_ (InstagramMessage (instagramMessageExternalId msg <> "-out-" <> T.pack (show now))
                                senderId
                                (instagramMessageSenderName msg)
                                (Just reply)
                                "outgoing"
                                (instagramMessageAdExternalId msg)
                                (acAdName adContext)
                                (instagramMessageCampaignExternalId msg)
                                (acCampaignName adContext)
                                Nothing
                                "sent"
                                Nothing
                                Nothing
                                (Just now)
                                1
                                Nothing
                                Nothing
                                Nothing
                                Nothing
                                now)
                    )
                    pool
                  pure (acc + 1)

replyFacebookConversation :: AppConfig -> ConnectionPool -> Int -> Text -> IO Int
replyFacebookConversation cfg pool acc senderId = do
  now <- getCurrentTime
  mLatestPending <- runSqlPool
    (selectFirst
      [ ME.FacebookMessageSenderId ==. senderId
      , ME.FacebookMessageDirection ==. "incoming"
      , ME.FacebookMessageRepliedAt ==. Nothing
      , ME.FacebookMessageReplyStatus ==. "pending"
      , ME.FacebookMessageDeletedAt ==. Nothing
      ]
      [Desc ME.FacebookMessageCreatedAt])
    pool
  case mLatestPending of
    Nothing -> pure acc
    Just (Entity key msg) -> do
      recent <- runSqlPool
        (selectList
          [ ME.FacebookMessageSenderId ==. senderId
          , ME.FacebookMessageDeletedAt ==. Nothing
          ]
          [Desc ME.FacebookMessageCreatedAt, LimitTo conversationLimit])
        pool
      let history = reverse recent
          toLine (Entity _ m) =
            let txt = fromMaybe "" (ME.facebookMessageText m)
                roleTag = if ME.facebookMessageDirection m == "outgoing" then "assistant" else "user"
            in renderConversation (roleTag, T.strip txt)
          historyLines = map toLine history
          latestText = fromMaybe "" (ME.facebookMessageText msg)
          userPrompt = mkConversationPrompt (T.strip latestText) historyLines
      runSqlPool
        (update key
          [ ME.FacebookMessageLastAttemptAt =. Just now
          , ME.FacebookMessageAttemptCount =. ME.facebookMessageAttemptCount msg + 1
          ])
        pool
      adContext <- runSqlPool
        (resolveAdContext (ME.facebookMessageAdExternalId msg) (ME.facebookMessageAdName msg) (ME.facebookMessageCampaignName msg))
        pool
      let channelNote = buildChannelNote "facebook" (acAdName adContext) (acCampaignName adContext)
      examples <- runSqlPool
        (loadAdExamples (isJust (acAdId adContext)) (maybe [] pure (acAdId adContext)))
        pool
      kb <- retrieveRagContext cfg pool userPrompt
      replyRes <- runRagChatWithStatus cfg kb examples userPrompt (Just channelNote)
      case replyRes of
        Left err -> do
          runSqlPool
            (update key
              [ ME.FacebookMessageReplyStatus =. "error"
              , ME.FacebookMessageReplyError =. Just err
              , ME.FacebookMessageAdName =. acAdName adContext
              , ME.FacebookMessageCampaignName =. acCampaignName adContext
              ])
            pool
          pure acc
        Right replyRaw -> do
          let raw = T.strip replyRaw
          case parseDirective raw of
            Left parseErr -> do
              runSqlPool
                (update key
                  [ ME.FacebookMessageReplyStatus =. "error"
                  , ME.FacebookMessageReplyError =. Just parseErr
                  , ME.FacebookMessageAdName =. acAdName adContext
                  , ME.FacebookMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Hold reason needTxt) -> do
              runSqlPool
                (update key
                  [ ME.FacebookMessageReplyStatus =. "hold"
                  , ME.FacebookMessageHoldReason =. Just reason
                  , ME.FacebookMessageHoldRequiredFields =. needTxt
                  , ME.FacebookMessageReplyError =. Nothing
                  , ME.FacebookMessageAdName =. acAdName adContext
                  , ME.FacebookMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Send reply) -> do
              sendResult <- sendFacebookText cfg senderId reply
              case sendResult of
                Left err -> do
                  runSqlPool
                    (update key
                      [ ME.FacebookMessageReplyStatus =. "error"
                      , ME.FacebookMessageReplyError =. Just err
                      , ME.FacebookMessageAdName =. acAdName adContext
                      , ME.FacebookMessageCampaignName =. acCampaignName adContext
                      ])
                    pool
                  pure acc
                Right _ -> do
                  runSqlPool
                    (do
                      update key
                        [ ME.FacebookMessageReplyStatus =. "sent"
                        , ME.FacebookMessageRepliedAt =. Just now
                        , ME.FacebookMessageReplyText =. Just reply
                        , ME.FacebookMessageReplyError =. Nothing
                        , ME.FacebookMessageAdName =. acAdName adContext
                        , ME.FacebookMessageCampaignName =. acCampaignName adContext
                        ]
                      insert_ (ME.FacebookMessage (ME.facebookMessageExternalId msg <> "-out-" <> T.pack (show now))
                                senderId
                                (ME.facebookMessageSenderName msg)
                                (Just reply)
                                "outgoing"
                                (ME.facebookMessageAdExternalId msg)
                                (acAdName adContext)
                                (ME.facebookMessageCampaignExternalId msg)
                                (acCampaignName adContext)
                                Nothing
                                "sent"
                                Nothing
                                Nothing
                                (Just now)
                                1
                                Nothing
                                Nothing
                                Nothing
                                Nothing
                                now)
                    )
                    pool
                  pure (acc + 1)

replyWhatsAppConversation :: AppConfig -> ConnectionPool -> WhatsAppEnv -> Int -> Text -> IO Int
replyWhatsAppConversation cfg pool waEnv acc senderId = do
  now <- getCurrentTime
  mLatestPending <- runSqlPool
    (selectFirst
      [ ME.WhatsAppMessageSenderId ==. senderId
      , ME.WhatsAppMessageDirection ==. "incoming"
      , ME.WhatsAppMessageRepliedAt ==. Nothing
      , ME.WhatsAppMessageReplyStatus ==. "pending"
      ]
      [Desc ME.WhatsAppMessageCreatedAt])
    pool
  withdrawn <- runSqlPool (CampaignAutomation.whatsAppRecipientConsentWithdrawn senderId) pool
  case mLatestPending of
    Nothing -> pure acc
    -- No automated reply to a contact who withdrew consent, including the
    -- STOP message itself (MSG-STAFF-OUTBOUND-001).
    Just (Entity key _) | withdrawn -> do
      runSqlPool
        (update key
          [ ME.WhatsAppMessageReplyStatus =. "error"
          , ME.WhatsAppMessageReplyError =. Just "Contact withdrew WhatsApp consent; no automatic reply"
          , ME.WhatsAppMessageLastAttemptAt =. Just now
          ])
        pool
      pure acc
    Just (Entity key msg) -> do
      recent <- runSqlPool
        (selectList
          [ ME.WhatsAppMessageSenderId ==. senderId ]
          [Desc ME.WhatsAppMessageCreatedAt, LimitTo conversationLimit])
        pool
      let history = reverse recent
          toLine (Entity _ m) =
            let txt = fromMaybe "" (ME.whatsAppMessageText m)
                roleTag = if ME.whatsAppMessageDirection m == "outgoing" then "assistant" else "user"
            in renderConversation (roleTag, T.strip txt)
          historyLines = map toLine history
          latestText = fromMaybe "" (ME.whatsAppMessageText msg)
          userPrompt = mkConversationPrompt (T.strip latestText) historyLines
      runSqlPool
        (update key
          [ ME.WhatsAppMessageLastAttemptAt =. Just now
          , ME.WhatsAppMessageAttemptCount =. ME.whatsAppMessageAttemptCount msg + 1
          ])
        pool
      adContext <- runSqlPool
        (resolveAdContext (ME.whatsAppMessageAdExternalId msg) (ME.whatsAppMessageAdName msg) (ME.whatsAppMessageCampaignName msg))
        pool
      let channelNote = buildChannelNote "whatsapp" (acAdName adContext) (acCampaignName adContext)
      examples <- runSqlPool
        (loadAdExamples (isJust (acAdId adContext)) (maybe [] pure (acAdId adContext)))
        pool
      kb <- retrieveRagContext cfg pool userPrompt
      replyRes <- runRagChatWithStatus cfg kb examples userPrompt (Just channelNote)
      case replyRes of
        Left err -> do
          runSqlPool
            (update key
              [ ME.WhatsAppMessageReplyStatus =. "error"
              , ME.WhatsAppMessageReplyError =. Just err
              , ME.WhatsAppMessageAdName =. acAdName adContext
              , ME.WhatsAppMessageCampaignName =. acCampaignName adContext
              ])
            pool
          pure acc
        Right replyRaw -> do
          let raw = T.strip replyRaw
          case parseDirective raw of
            Left parseErr -> do
              runSqlPool
                (update key
                  [ ME.WhatsAppMessageReplyStatus =. "error"
                  , ME.WhatsAppMessageReplyError =. Just parseErr
                  , ME.WhatsAppMessageAdName =. acAdName adContext
                  , ME.WhatsAppMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Hold reason needTxt) -> do
              runSqlPool
                (update key
                  [ ME.WhatsAppMessageReplyStatus =. "hold"
                  , ME.WhatsAppMessageHoldReason =. Just reason
                  , ME.WhatsAppMessageHoldRequiredFields =. needTxt
                  , ME.WhatsAppMessageReplyError =. Nothing
                  , ME.WhatsAppMessageAdName =. acAdName adContext
                  , ME.WhatsAppMessageCampaignName =. acCampaignName adContext
                  ])
                pool
              pure acc
            Right (Send reply) -> do
              sendResult <- sendWhatsAppAutoReply waEnv senderId reply
              runSqlPool
                (do
                  _ <- recordOutgoingWhatsAppMessage now OutgoingWhatsAppRecord
                    { owrRecipientPhone = senderId
                    , owrRecipientPartyId = ME.whatsAppMessagePartyId msg
                    , owrRecipientName = ME.whatsAppMessageSenderName msg
                    , owrRecipientEmail = ME.whatsAppMessageContactEmail msg
                    , owrActorPartyId = Nothing
                    , owrBody = reply
                    , owrSource = Just "cron_auto_reply"
                    , owrReplyToMessageId = Just key
                    , owrReplyToExternalId = Just (ME.whatsAppMessageExternalId msg)
                    , owrResendOfMessageId = Nothing
                    , owrMetadata = Nothing
                    }
                    sendResult
                  update key
                    [ ME.WhatsAppMessageAdName =. acAdName adContext
                    , ME.WhatsAppMessageCampaignName =. acCampaignName adContext
                    ]
                )
                pool
              case sendResult of
                Left _ -> pure acc
                Right _ -> pure (acc + 1)

-- Claims a provider post identity; True when this call created the row.
insertSocialPostIdentity :: UTCTime -> Text -> Text -> Text -> SqlPersistT IO Bool
insertSocialPostIdentity now platform postId source = do
  rows <- rawSql
    "INSERT INTO social_sync_post (platform, external_post_id, ingest_source, created_at, updated_at, fetched_at) VALUES (?,?,?,?,?,?) ON CONFLICT (platform, external_post_id) DO NOTHING RETURNING id"
    [toPersistValue platform, toPersistValue postId, toPersistValue source,
     toPersistValue now, toPersistValue now, toPersistValue now]
  pure (not (null (rows :: [Single Int64])))
