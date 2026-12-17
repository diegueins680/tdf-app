{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

-- | EVT-SERIES-001: an event that repeats.
--
-- The event's manager gives the later dates and the server copies the event to
-- each one in a single transaction. Every date is an ordinary event with its own
-- page, tickets and RSVPs; the series only records that they belong together.
-- A copy carries the event's details, lineup, collaborators and delegated
-- administrators, and starts in the initial lifecycle state like any new event.
-- Ticket tiers and sale approval stay per date.
module TDF.Server.EventSeries (
    EventSeriesDeps (..),
    eventSeriesServer,
    maxRepeatDates,
    validateRepeatStarts,
) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM, forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.UUID (UUID)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime, nominalDay)
import Database.Persist
import Database.Persist.Sql
import Servant

import TDF.API.SocialEventsAPI (EventSeriesRoutes)
import TDF.Config (AppConfig)
import TDF.DB (Env (..))
import TDF.DTO.SocialEventsDTO (EventRepeatDTO (..), EventSeriesDTO (..), EventSeriesDateDTO (..))
import qualified TDF.LogBuffer as LogBuf
import TDF.Models.SocialEventsModels
import TDF.Server.EventAdminDelegation (delegatedEventAdminExists, eventNotOrganizerError, eventWithoutOrganizerError)
import qualified TDF.SocialEventLifecycle as EventLifecycle

type AppM = ReaderT Env Handler

-- | What the series needs from the event handlers.
data EventSeriesDeps = EventSeriesDeps
    { parseVisibleEventKey :: T.Text -> AppM SocialEventId
    , lockSocialEventForMutation :: SocialEventId -> SqlPersistT IO (Maybe (Entity SocialEvent))
    , copyEventArt :: AppConfig -> SocialEventId -> SocialEventId -> Maybe T.Text -> IO (Maybe (Maybe T.Text))
    -- ^ Gives a copy its own file of the source's uploaded art, because deleting
    -- an event removes its asset folder. Answers the copy's new metadata, or
    -- Nothing when the art is not an upload of the source.
    }

-- | A year of weekly dates.
maxRepeatDates :: Int
maxRepeatDates = 52

maxRepeatSpan :: NominalDiffTime
maxRepeatSpan = 400 * nominalDay

-- | The later dates must be after the original, increasing, at most
-- 'maxRepeatDates' and within about a year of it.
validateRepeatStarts :: UTCTime -> [UTCTime] -> Either T.Text [UTCTime]
validateRepeatStarts original starts =
    case starts of
        [] -> Left "Give at least one more date"
        first : rest
            | length starts > maxRepeatDates ->
                Left ("Give at most " <> T.pack (show maxRepeatDates) <> " more dates")
            | or (zipWith (>=) starts rest) -> Left "Give the dates in increasing order, without repeats"
            | first <= original -> Left "Every new date must be after the event"
            | any (> addUTCTime maxRepeatSpan original) starts ->
                Left "Every new date must be within 400 days of the event"
            | otherwise -> Right starts

eventSeriesServer :: T.Text -> EventSeriesDeps -> ServerT EventSeriesRoutes AppM
eventSeriesServer currentPartyId EventSeriesDeps{..} = repeatEvent
  where
    repeatEvent :: T.Text -> EventRepeatDTO -> AppM EventSeriesDTO
    repeatEvent rawId EventRepeatDTO{..} = do
        Env{..} <- ask
        eventKey <- parseVisibleEventKey rawId
        now <- liftIO getCurrentTime
        initialState <- liftIO (runSqlPool EventLifecycle.resolveInitialSocialEventStateId envPool)
        outcome <- liftIO $ flip runSqlPool envPool $ do
            locked <- lockSocialEventForMutation eventKey
            case locked of
                Nothing -> pure (Left err404{errBody = "Event not found"})
                Just (Entity _ source) -> do
                    delegated <- delegatedEventAdminExists eventKey currentPartyId
                    imported <- not . null <$> selectList [ExternalEventRefEventId ==. eventKey] [LimitTo 1]
                    alreadyRepeats <- isJust <$> getBy (UniqueSocialEventSeriesMember eventKey)
                    case decide source delegated imported alreadyRepeats of
                        Left refusal -> pure (Left refusal)
                        Right (owner, starts) -> do
                            (seriesKey, copies) <- copyToDates now initialState owner eventKey source starts
                            pure (Right (seriesKey, source, copies))
        (seriesKey, source, copies) <- either throwError pure outcome
        -- Art is copied once the dates exist. A copy whose art could not be
        -- copied keeps the source's address, which still shows the art.
        forM_ copies $ \(copyKey, _) -> do
            copied <- liftIO (try (copyEventArt envConfig eventKey copyKey (socialEventMetadata source)))
            case copied of
                Right (Just metadata) ->
                    liftIO (runSqlPool (update copyKey [SocialEventMetadata =. metadata]) envPool)
                Right Nothing -> pure ()
                Left err ->
                    liftIO $ LogBuf.addLog LogBuf.LogWarning $
                        "[EventSeries] Art copy failed for event " <> keyText copyKey <> ": "
                            <> T.pack (displayException (err :: SomeException))
        pure
            EventSeriesDTO
                { esSeriesId = keyText seriesKey
                , esDates =
                    [ EventSeriesDateDTO (keyText key) (socialEventStartTime row)
                    | (key, row) <- (eventKey, source) : copies
                    ]
                }
      where
        decide source delegated imported alreadyRepeats =
            case cleanOrganizer source of
                Nothing -> Left eventWithoutOrganizerError
                Just owner
                    | owner /= currentPartyId && not delegated -> Left eventNotOrganizerError
                    | imported -> Left (conflict "Imported events cannot repeat")
                    | alreadyRepeats -> Left (conflict "This event already repeats")
                    | otherwise ->
                        case validateRepeatStarts (socialEventStartTime source) erStarts of
                            Left problem -> Left err422{errBody = BLC.pack (T.unpack problem)}
                            Right starts -> Right (owner, starts)

    copyToDates ::
        UTCTime -> UUID -> T.Text -> SocialEventId -> SocialEvent -> [UTCTime] ->
        SqlPersistT IO (SocialEventSeriesId, [(SocialEventId, SocialEvent)])
    copyToDates now initialState owner eventKey source starts = do
        seriesKey <- insert (SocialEventSeries owner now)
        insert_ (SocialEventSeriesMember seriesKey eventKey)
        artists <- map entityVal <$> selectList [EventArtistEventId ==. eventKey] []
        collaborators <- map entityVal <$> selectList [EventLogisticsMemberEventId ==. eventKey] []
        administrators <- map entityVal <$> selectList [EventAdminMemberEventId ==. eventKey] []
        copies <- forM starts $ \start -> do
            let shift = diffUTCTime start (socialEventStartTime source)
                copy =
                    source
                        { socialEventStartTime = start
                        , socialEventEndTime = addUTCTime shift <$> socialEventEndTime source
                        , socialEventWorkflowStateId = Just initialState
                        , socialEventCreatedAt = now
                        , socialEventUpdatedAt = now
                        }
            copyKey <- insert copy
            insert_ (SocialEventSeriesMember seriesKey copyKey)
            forM_ artists $ \artist -> insert_ artist{eventArtistEventId = copyKey}
            forM_ collaborators $ \collaborator ->
                insert_ collaborator
                    { eventLogisticsMemberEventId = copyKey
                    , eventLogisticsMemberCreatedAt = now
                    , eventLogisticsMemberUpdatedAt = now
                    }
            forM_ administrators $ \administrator ->
                insert_ administrator{eventAdminMemberEventId = copyKey, eventAdminMemberCreatedAt = now}
            pure (copyKey, copy)
        pure (seriesKey, copies)

    cleanOrganizer :: SocialEvent -> Maybe T.Text
    cleanOrganizer row = case T.strip <$> socialEventOrganizerPartyId row of
        Just owner | not (T.null owner) -> Just owner
        _ -> Nothing

    conflict :: String -> ServerError
    conflict message = err409{errBody = BLC.pack message}

    keyText :: (ToBackendKey SqlBackend record) => Key record -> T.Text
    keyText = T.pack . show . fromSqlKey
