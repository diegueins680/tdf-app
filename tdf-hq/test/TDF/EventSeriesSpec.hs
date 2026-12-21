{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
module TDF.EventSeriesSpec (spec) where

import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Trans.Reader (ReaderT, runReaderT)
import qualified Data.ByteString.Char8 as BS
import Data.Int (Int64)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian, nominalDay, secondsToDiffTime)
import Data.UUID (UUID)
import Database.Persist (PersistValue (..))
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, Single (..), rawExecute, rawSql, runSqlPool, toSqlKey)
import Servant (Handler, ServerError (errHTTPCode), (:<|>) (..))
import Servant.Server.Internal.Handler (runHandler)
import System.Environment (lookupEnv)
import Test.Hspec

import TDF.Auth (AuthedUser (..), modulesForRoles)
import TDF.Config (loadConfig)
import TDF.DB (Env (..))
import TDF.DTO.SocialEventsDTO (EventRepeatDTO (..), EventSeriesDTO (..), EventSeriesDateDTO (..))
import TDF.Models (RoleEnum (..))
import TDF.Server.EventSeries (maxRepeatDates, validateRepeatStarts)
import TDF.Server.SocialEventsHandlers (socialEventsServer)
import qualified TDF.SocialEventLifecycle as EventLifecycle

-- EVT-SERIES-001: the event's manager copies an event to later dates in one
-- transaction. The copies run against PostgreSQL because the single series per
-- event rests on the event row lock and the membership's unique constraint.
spec :: Spec
spec = do
  describe "event-series-dates" $ do
    let original = UTCTime (fromGregorian 2026 12 17) (secondsToDiffTime 72000)
        weeks n = addUTCTime (fromIntegral (n :: Int) * 7 * nominalDay) original
    it "accepts later dates in increasing order" $
      validateRepeatStarts original [weeks 1, weeks 2] `shouldBe` Right [weeks 1, weeks 2]
    it "refuses no dates, a date at or before the event, and repeated or unordered dates" $ do
      validateRepeatStarts original [] `shouldSatisfy` isLeft
      validateRepeatStarts original [original] `shouldSatisfy` isLeft
      validateRepeatStarts original [addUTCTime (-60) original] `shouldSatisfy` isLeft
      validateRepeatStarts original [weeks 2, weeks 1] `shouldSatisfy` isLeft
      validateRepeatStarts original [weeks 1, weeks 1] `shouldSatisfy` isLeft
    it "refuses more than a year of weekly dates or a date beyond 400 days" $ do
      validateRepeatStarts original (map weeks [1 .. maxRepeatDates]) `shouldSatisfy` isRight
      validateRepeatStarts original (map weeks [1 .. maxRepeatDates + 1]) `shouldSatisfy` isLeft
      validateRepeatStarts original [addUTCTime (401 * nominalDay) original] `shouldSatisfy` isLeft

  describe "event-series-postgresql" $ do
    configured <- runIO (lookupEnv "TDF_EVENT_SERIES_DATABASE_URL")
    routingOverrides <- runIO (traverse lookupEnv ["PGHOSTADDR", "PGSERVICE", "PGSERVICEFILE"])
    case configured of
      Nothing -> it "requires the isolated fully migrated integration runner" $
        pendingWith "Run scripts/test-event-series.sh"
      Just _ | any (maybe False (not . null)) routingOverrides ->
        it "refuses inherited libpq routing overrides" $
          expectationFailure "Unset PGHOSTADDR, PGSERVICE and PGSERVICEFILE for the isolated runner"
      Just connection | not (safeConnection connection) ->
        it "refuses a non-disposable database" $
          expectationFailure "Use the isolated integration runner"
      Just connection -> beforeAll (runNoLoggingT (createPostgresqlPool (BS.pack connection) 10)) $
        afterAll (\pool -> removeFixtures pool >> destroyAllResources pool) $ do
          it "copies the event, its lineup, collaborators and administrators to every date" $ \pool -> do
            (eventId, start) <- newEvent pool
            let dates = [addUTCTime (7 * nominalDay) start, addUTCTime (14 * nominalDay) start]
            status <$> run pool (repeatAs stranger eventId dates) `shouldReturn` Just 403
            series <- expectRight =<< run pool (repeatAs organizer eventId dates)
            map esdStart (esDates series) `shouldBe` (start : dates)
            let copies = map (readId . esdEventId) (drop 1 (esDates series))
            map esdEventId (take 1 (esDates series)) `shouldBe` [textId eventId]
            members pool eventId `shouldReturn` (eventId : copies)
            initial <- runSqlPool EventLifecycle.resolveInitialSocialEventStateId pool
            mapM_ (\copy -> do
              copied pool copy `shouldReturn` (fixtureTitle, Just (3 * 3600), Just "7501", Just initial)
              lineup pool copy `shouldReturn` 1
              people pool "event_logistics_member" copy `shouldReturn` ["7503"]
              people pool "event_admin_member" copy `shouldReturn` ["7504"]) copies

          it "repeats an event only once and never from one of its copies" $ \pool -> do
            (eventId, start) <- newEvent pool
            series <- expectRight =<< run pool (repeatAs organizer eventId [addUTCTime (7 * nominalDay) start])
            status <$> run pool (repeatAs organizer eventId [addUTCTime (14 * nominalDay) start]) `shouldReturn` Just 409
            let copy = lastDate series
            status <$> run pool (repeatAs organizer copy [addUTCTime (21 * nominalDay) start]) `shouldReturn` Just 409
            members pool eventId `shouldReturn` [eventId, copy]

          it "lets a delegated administrator repeat the event" $ \pool -> do
            (eventId, start) <- newEvent pool
            series <- expectRight =<< run pool (repeatAs delegate eventId [addUTCTime (7 * nominalDay) start])
            length (esDates series) `shouldBe` 2

          it "creates nothing for refused dates or an imported event" $ \pool -> do
            (eventId, start) <- newEvent pool
            status <$> run pool (repeatAs organizer eventId [start]) `shouldReturn` Just 422
            status <$> run pool (repeatAs organizer eventId []) `shouldReturn` Just 422
            members pool eventId `shouldReturn` []
            runSqlPool (rawExecute
              "INSERT INTO external_event_ref(provider,external_id,event_id,city,last_seen_at)\
              \ VALUES ('fixture', ?, ?, 'Quito', now())"
              [PersistText (textId eventId), PersistInt64 eventId]) pool
            status <$> run pool (repeatAs organizer eventId [addUTCTime (7 * nominalDay) start]) `shouldReturn` Just 409
            members pool eventId `shouldReturn` []

          it "keeps the other dates when one date is deleted" $ \pool -> do
            (eventId, start) <- newEvent pool
            series <- expectRight =<< run pool (repeatAs organizer eventId [addUTCTime (7 * nominalDay) start])
            let copy = lastDate series
            runSqlPool (rawExecute "DELETE FROM event_artist WHERE event_id = ?" [PersistInt64 copy]) pool
            runSqlPool (rawExecute "DELETE FROM event_logistics_member WHERE event_id = ?" [PersistInt64 copy]) pool
            runSqlPool (rawExecute "DELETE FROM social_event WHERE id = ?" [PersistInt64 copy]) pool
            members pool eventId `shouldReturn` [eventId]

type App = ReaderT Env Handler

repeatAs :: AuthedUser -> Int64 -> [UTCTime] -> App EventSeriesDTO
repeatAs actor eventId dates =
  case socialEventsServer actor of
    _events :<|> _cities :<|> _sources :<|> _research :<|> _venues :<|> _artists :<|> _rsvps
      :<|> _invitations :<|> _moments :<|> _live :<|> _tickets :<|> _budget :<|> _finance
      :<|> _logistics :<|> _admins :<|> _claims :<|> _memory :<|> _workspace :<|> _sale :<|> repeatH ->
        repeatH (textId eventId) (EventRepeatDTO dates)

run :: ConnectionPool -> App a -> IO (Either ServerError a)
run pool action = do
  cfg <- loadConfig
  runHandler (runReaderT action (Env pool cfg))

status :: Either ServerError a -> Maybe Int
status = either (Just . errHTTPCode) (const Nothing)

expectRight :: Either ServerError a -> IO a
expectRight = either (\err -> fail ("unexpected refusal: " <> show err)) pure

isLeft, isRight :: Either a b -> Bool
isLeft = either (const True) (const False)
isRight = not . isLeft

userWith :: [RoleEnum] -> Int64 -> AuthedUser
userWith roles party = AuthedUser
  { auPartyId = toSqlKey party
  , auRoles = roles
  , auModules = modulesForRoles roles
  , auApiTokenId = Nothing
  , auSessionWitness = Nothing
  }

organizer, stranger, delegate :: AuthedUser
organizer = userWith [Fan] 7501
stranger = userWith [Fan] 7502
delegate = userWith [Fan] 7504

textId :: Int64 -> Text
textId = T.pack . show

lastDate :: EventSeriesDTO -> Int64
lastDate series = case reverse (esDates series) of
  date : _ -> readId (esdEventId date)
  [] -> error "a series has dates"

readId :: Text -> Int64
readId = read . T.unpack

fixtureTitle :: Text
fixtureTitle = "Event series fixture"

-- An organized three-hour event a month ahead, with one named artist, one
-- collaborator (7503) and one delegated administrator (7504).
newEvent :: ConnectionPool -> IO (Int64, UTCTime)
newEvent pool = do
  events <- runSqlPool (rawSql
    "INSERT INTO social_event(organizer_party_id,title,start_time,end_time,workflow_state_id,event_type_id,created_at,updated_at)\
    \ SELECT '7501', ?, date_trunc('second', now())+interval '30 days', date_trunc('second', now())+interval '30 days 3 hours',\
    \ '00000000-0000-4000-8000-000000000231', (SELECT id FROM event_type ORDER BY id LIMIT 1), now(), now()\
    \ RETURNING id, start_time" [PersistText fixtureTitle]) pool
  (eventId, start) <- case events of
    [(Single key, Single at)] -> pure (key :: Int64, at :: UTCTime)
    _ -> fail "Expected one event"
  runSqlPool (mapM_ (\statement -> rawExecute statement [PersistInt64 eventId])
    [ "WITH artist AS (INSERT INTO social_artist_profile(name,created_at,updated_at)\
      \ VALUES ('Event series fixture artist', now(), now()) RETURNING id)\
      \ INSERT INTO event_artist(event_id,artist_id) SELECT ?, id FROM artist"
    , "INSERT INTO event_logistics_member(event_id,party_id,member_role,created_at,updated_at)\
      \ VALUES (?, '7503', 'editor', now(), now())"
    , "INSERT INTO event_admin_member(event_id,party_id,granted_by,created_at) VALUES (?, '7504', '7501', now())"
    ]) pool
  pure (eventId, start)

-- The events of the series the given event belongs to, in date order.
members :: ConnectionPool -> Int64 -> IO [Int64]
members pool eventId = do
  rows <- runSqlPool (rawSql
    "SELECT event.id FROM social_event_series_member member\
    \ JOIN social_event_series_member mine ON mine.series_id = member.series_id\
    \ JOIN social_event event ON event.id = member.event_id\
    \ WHERE mine.event_id = ? ORDER BY event.start_time" [PersistInt64 eventId]) pool
  pure [key | Single key <- rows]

copied :: ConnectionPool -> Int64 -> IO (Text, Maybe NominalDiffTime, Maybe Text, Maybe UUID)
copied pool eventId = do
  rows <- runSqlPool (rawSql
    "SELECT title, EXTRACT(EPOCH FROM end_time - start_time)::bigint, organizer_party_id, workflow_state_id\
    \ FROM social_event WHERE id = ?" [PersistInt64 eventId]) pool
  case rows of
    [(Single title, Single seconds, Single owner, Single state)] ->
      pure (title, fromIntegral <$> (seconds :: Maybe Int64), owner, state)
    _ -> fail "Expected one copy"

lineup :: ConnectionPool -> Int64 -> IO Int
lineup pool eventId = do
  rows <- runSqlPool (rawSql "SELECT count(*)::int FROM event_artist WHERE event_id = ?" [PersistInt64 eventId]) pool
  pure (sum [count | Single count <- rows])

people :: ConnectionPool -> Text -> Int64 -> IO [Text]
people pool table eventId = do
  rows <- runSqlPool (rawSql ("SELECT party_id FROM " <> table <> " WHERE event_id = ? ORDER BY party_id")
    [PersistInt64 eventId]) pool
  pure [party | Single party <- rows]

removeFixtures :: ConnectionPool -> IO ()
removeFixtures = runSqlPool (mapM_ (\statement -> rawExecute statement [PersistText fixtureTitle])
  [ "DELETE FROM external_event_ref WHERE event_id IN (SELECT id FROM social_event WHERE title = ?)"
  , "DELETE FROM event_artist WHERE event_id IN (SELECT id FROM social_event WHERE title = ?)"
  , "DELETE FROM event_logistics_member WHERE event_id IN (SELECT id FROM social_event WHERE title = ?)"
  , "DELETE FROM social_event_series WHERE id IN (SELECT member.series_id FROM social_event_series_member member\
    \ JOIN social_event event ON event.id = member.event_id WHERE event.title = ?)"
  , "DELETE FROM social_event WHERE title = ?"
  , "DELETE FROM social_artist_profile WHERE name = ? || ' artist'"
  ])

safeConnection :: String -> Bool
safeConnection value = not (any (`elem` value) ['?', '#'])
  && "_test" `isSuffixOf` value && any (`isPrefixOf` value)
  ["postgresql://127.0.0.1/", "postgresql://127.0.0.1:", "postgresql://localhost/",
   "postgresql://localhost:", "postgresql://postgres@127.0.0.1:", "postgresql://postgres:postgres@postgres:5432/"]
