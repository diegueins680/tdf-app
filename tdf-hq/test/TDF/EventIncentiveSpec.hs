{-# LANGUAGE OverloadedStrings #-}
module TDF.EventIncentiveSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import qualified Data.ByteString.Char8 as BS
import Data.Int (Int64)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist (PersistValue (..))
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, Single (..), SqlPersistT, rawExecute, rawSql, runSqlPool)
import Servant (ServerError (errHTTPCode))
import System.Environment (lookupEnv)
import Test.Hspec

import TDF.Routes.EventIncentive
import TDF.Server.EventIncentive

-- EVT-INCENTIVE-001: an account earns one voucher for each action of an
-- event's campaign, once, and the event's team redeems it once inside the
-- campaign's window. The stored examples run against PostgreSQL because
-- "once" rests on the voucher's unique constraint and row lock.

opens, doors, closes :: UTCTime
opens = UTCTime (fromGregorian 2026 12 22) (secondsToDiffTime 0)
doors = UTCTime (fromGregorian 2026 12 27) (secondsToDiffTime 0)
closes = UTCTime (fromGregorian 2026 12 27) (secondsToDiffTime 25200)

plus :: NominalDiffTime -> UTCTime -> UTCTime
plus = addUTCTime

campaign :: Campaign
campaign = Campaign
  { cId = 1
  , cIncentiveText = "Un trago gratis"
  , cStartsAt = opens
  , cValidFrom = doors
  , cValidUntil = closes
  , cAccountAction = True
  , cFollowAction = True
  , cMomentAction = True
  , cFollowPartyId = Just 2
  , cFollowName = Just "Label"
  }

facts :: AccountFacts
facts = AccountFacts
  { afCreatedAt = plus 60 opens
  , afEmail = Just "fan@example.test"
  , afDisplayName = "Fan"
  , afVerified = True
  , afFollows = False
  , afMoment = False
  }

spec :: Spec
spec = do
  describe "event-incentive-rule" $ do
    it "earns a voucher for each completed action of the campaign" $ do
      earnedActions doors campaign facts `shouldBe` [AccountAction]
      earnedActions doors campaign facts{afFollows = True, afMoment = True}
        `shouldBe` [AccountAction, FollowAction, MomentAction]
      earnedActions doors campaign{cMomentAction = False} facts{afFollows = True, afMoment = True}
        `shouldBe` [AccountAction, FollowAction]
    it "never counts the account action for an account older than the campaign" $
      earnedActions doors campaign facts{afCreatedAt = plus (-60) opens, afFollows = True}
        `shouldBe` [FollowAction]
    it "earns nothing without a verified email, before the campaign or once it closed" $ do
      earnedActions doors campaign facts{afVerified = False, afFollows = True} `shouldBe` []
      earnedActions (plus (-1) opens) campaign facts{afCreatedAt = plus (-1) opens} `shouldBe` []
      earnedActions closes campaign facts `shouldBe` []
    it "redeems only an unused voucher from the doors until the close" $ do
      fmap errHTTPCode (redemptionRefusal doors campaign Nothing) `shouldBe` Nothing
      fmap errHTTPCode (redemptionRefusal (plus (-1) closes) campaign Nothing) `shouldBe` Nothing
      fmap errHTTPCode (redemptionRefusal (plus (-1) doors) campaign Nothing) `shouldBe` Just 409
      fmap errHTTPCode (redemptionRefusal closes campaign Nothing) `shouldBe` Just 409
      fmap errHTTPCode (redemptionRefusal doors campaign (Just doors)) `shouldBe` Just 409
    it "reads a voucher code as printed and refuses anything else" $ do
      code <- newVoucherCode
      normalizeVoucherCode (" " <> T.toLower code <> "\n") `shouldBe` Just code
      normalizeVoucherCode "TDF-0123456789ABCDEF0123456789ABCDEF" `shouldBe` Nothing
      normalizeVoucherCode "TDFV-0123" `shouldBe` Nothing
      normalizeVoucherCode (T.replace "A" "G" "TDFV-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA") `shouldBe` Nothing
    it "binds an email code to its account" $
      emailCodeDigest 1 "123456" `shouldNotBe` emailCodeDigest 2 "123456"

  describe "event-incentive-postgresql" $ do
    configured <- runIO (lookupEnv "TDF_EVENT_INCENTIVE_DATABASE_URL")
    routingOverrides <- runIO (traverse lookupEnv ["PGHOSTADDR", "PGSERVICE", "PGSERVICEFILE"])
    case configured of
      Nothing -> it "requires the isolated fully migrated integration runner" $
        pendingWith "Run scripts/test-event-incentive.sh"
      Just _ | any (maybe False (not . null)) routingOverrides ->
        it "refuses inherited libpq routing overrides" $
          expectationFailure "Unset PGHOSTADDR, PGSERVICE and PGSERVICEFILE for the isolated runner"
      Just connection | not (safeConnection connection) ->
        it "refuses a non-disposable database" $
          expectationFailure "Use the isolated integration runner"
      Just connection -> beforeAll (runNoLoggingT (createPostgresqlPool (BS.pack connection) 10)) $
        afterAll (\pool -> removeFixtures pool >> destroyAllResources pool) $ do
          it "issues one voucher per completed action and never a second one" $ \pool -> do
            (eventId, label) <- newCampaign pool
            fan <- newParty pool "fan" (plus 60 opens) True
            first <- expectRight =<< run pool (claimTx doors fan eventId)
            miVerified first `shouldBe` True
            issued first `shouldBe` ["account"]
            follow pool fan label
            moment pool eventId fan
            second <- expectRight =<< run pool (claimTx doors fan eventId)
            sort (issued second) `shouldBe` ["account", "follow", "moment"]
            run pool (rawExecute "DELETE FROM fan_follow WHERE fan_party_id = ?" [PersistInt64 fan])
            follow pool fan label
            moment pool eventId fan
            third <- expectRight =<< run pool (claimTx doors fan eventId)
            codes third `shouldBe` codes second
            vouchers pool eventId `shouldReturn` 3

          it "gives an older account only the other actions, and an unverified account nothing" $ \pool -> do
            (eventId, label) <- newCampaign pool
            older <- newParty pool "older" (plus (-86400) opens) True
            follow pool older label
            state <- expectRight =<< run pool (claimTx doors older eventId)
            issued state `shouldBe` ["follow"]
            [ iaAvailable action | action <- miActions state, iaAction action == "account" ] `shouldBe` [False]
            unverified <- newParty pool "unverified" (plus 60 opens) False
            follow pool unverified label
            blocked <- expectRight =<< run pool (claimTx doors unverified eventId)
            miVerified blocked `shouldBe` False
            issued blocked `shouldBe` []
            late <- expectRight =<< run pool (claimTx closes unverified eventId)
            miOpen late `shouldBe` False

          it "verifies an email with the code sent to it and then issues" $ \pool -> do
            (eventId, _) <- newCampaign pool
            fan <- newParty pool "code" (plus 60 opens) False
            _ <- expectRight =<< run pool (storeEmailCodeTx doors fan eventId "123456")
            status <$> run pool (storeEmailCodeTx (plus 30 doors) fan eventId "654321") `shouldReturn` Just 429
            status <$> run pool (confirmEmailCodeTx (plus 40 doors) fan "000000") `shouldReturn` Just 409
            attempts pool fan `shouldReturn` [1]
            status <$> run pool (confirmEmailCodeTx (plus (emailCodeLifetime + 1) doors) fan "123456")
              `shouldReturn` Just 409
            expectRight =<< run pool (confirmEmailCodeTx (plus 50 doors) fan " 123456 ")
            attempts pool fan `shouldReturn` []
            state <- expectRight =<< run pool (claimTx (plus 60 doors) fan eventId)
            issued state `shouldBe` ["account"]
            status <$> run pool (storeEmailCodeTx (plus 600 doors) fan eventId "111111") `shouldReturn` Just 409

          it "stores one code when two requests for it arrive together" $ \pool -> do
            (eventId, _) <- newCampaign pool
            fan <- newParty pool "race" (plus 60 opens) False
            -- The first request has stored its code but not committed, so the
            -- second finds no row to lock and waits where the code is stored.
            stored <- newEmptyMVar
            commit <- newEmptyMVar
            withAsync (run pool (storeEmailCodeTx doors fan eventId "123456" <* liftIO (putMVar stored () >> takeMVar commit))) $ \first -> do
              takeMVar stored
              withAsync (run pool (storeEmailCodeTx doors fan eventId "654321")) $ \second -> do
                threadDelay 500000
                putMVar commit ()
                _ <- expectRight =<< wait first
                status <$> wait second `shouldReturn` Just 429
            status <$> run pool (confirmEmailCodeTx (plus 10 doors) fan "654321") `shouldReturn` Just 409
            expectRight =<< run pool (confirmEmailCodeTx (plus 20 doors) fan "123456")

          it "redeems a voucher once, inside the window, for its own event" $ \pool -> do
            (eventId, _) <- newCampaign pool
            (otherEvent, _) <- newCampaign pool
            fan <- newParty pool "holder" (plus 60 opens) True
            staff <- newParty pool "staff" (plus (-86400) opens) True
            state <- expectRight =<< run pool (claimTx (plus 3600 opens) fan eventId)
            code <- case codes state of
              [only] -> pure only
              other -> fail ("expected one voucher, got " <> show other)
            status <$> run pool (redeemTx (plus 3600 opens) staff eventId code) `shouldReturn` Just 409
            status <$> run pool (redeemTx doors staff otherEvent code) `shouldReturn` Just 404
            status <$> run pool (redeemTx doors staff eventId "TDFV-00000000000000000000000000000000")
              `shouldReturn` Just 404
            status <$> run pool (redeemTx doors staff eventId "not a code") `shouldReturn` Just 404
            redeemed <- expectRight =<< run pool (redeemTx doors staff eventId (T.toLower code))
            irAction redeemed `shouldBe` "account"
            irIncentiveText redeemed `shouldBe` "Un trago gratis"
            status <$> run pool (redeemTx (plus 60 doors) staff eventId code) `shouldReturn` Just 409
            summary <- expectRight =<< run pool (summaryTx eventId)
            isActions summary `shouldBe`
              [ IncentiveActionCountDTO "account" 1 1
              , IncentiveActionCountDTO "follow" 0 0
              , IncentiveActionCountDTO "moment" 0 0
              ]
            finalState <- expectRight =<< run pool (claimTx (plus 120 doors) fan eventId)
            [ isJust (ivRedeemedAt voucher) | voucher <- mapMaybe iaVoucher (miActions finalState) ] `shouldBe` [True]

          it "answers not found for an event without a campaign" $ \pool -> do
            eventId <- newEvent pool
            fan <- newParty pool "nobody" (plus 60 opens) True
            status <$> run pool (claimTx doors fan eventId) `shouldReturn` Just 404
            status <$> run pool (summaryTx eventId) `shouldReturn` Just 404
            loaded <- run pool (loadCampaign eventId)
            isNothing loaded `shouldBe` True

run :: ConnectionPool -> SqlPersistT IO a -> IO a
run pool action = runSqlPool action pool

status :: Either ServerError a -> Maybe Int
status = either (Just . errHTTPCode) (const Nothing)

expectRight :: Either ServerError a -> IO a
expectRight = either (\err -> fail ("unexpected refusal: " <> show err)) pure

issued :: MyIncentiveDTO -> [Text]
issued state = [iaAction action | action <- miActions state, isJust (iaVoucher action)]

codes :: MyIncentiveDTO -> [Text]
codes state = sort (map ivCode (mapMaybe iaVoucher (miActions state)))

fixtureName :: Text
fixtureName = "Event incentive fixture"

newParty :: ConnectionPool -> Text -> UTCTime -> Bool -> IO Int64
newParty pool label createdAt verified = do
  rows <- run pool (rawSql
    "INSERT INTO party(display_name, is_org, primary_email, created_at)\
    \ VALUES (?, false, ?, ?) RETURNING id"
    [PersistText (fixtureName <> " " <> label), PersistText (label <> "@incentive.example.test"), PersistUTCTime createdAt])
  party <- case rows of
    [Single key] -> pure (key :: Int64)
    _ -> fail "Expected one party"
  if verified
    then run pool (rawExecute "INSERT INTO party_email_verification(party_id) VALUES (?)" [PersistInt64 party])
    else pure ()
  pure party

newEvent :: ConnectionPool -> IO Int64
newEvent pool = do
  rows <- run pool (rawSql
    "INSERT INTO social_event(title,start_time,end_time,workflow_state_id,event_type_id,created_at,updated_at)\
    \ SELECT ?, ?, ?, '00000000-0000-4000-8000-000000000231', (SELECT id FROM event_type ORDER BY id LIMIT 1), now(), now()\
    \ RETURNING id"
    [PersistText fixtureName, PersistUTCTime doors, PersistUTCTime closes])
  case rows of
    [Single key] -> pure key
    _ -> fail "Expected one event"

-- An event whose campaign enables the three actions, and the label to follow.
newCampaign :: ConnectionPool -> IO (Int64, Int64)
newCampaign pool = do
  eventId <- newEvent pool
  label <- newParty pool "label" (plus (-86400) opens) True
  run pool (rawExecute
    "INSERT INTO event_incentive_campaign(event_id, incentive_text, starts_at, valid_from, valid_until,\
    \ account_action, follow_action, moment_action, follow_party_id)\
    \ VALUES (?, 'Un trago gratis', ?, ?, ?, true, true, true, ?)"
    [PersistInt64 eventId, PersistUTCTime opens, PersistUTCTime doors, PersistUTCTime closes, PersistInt64 label])
  pure (eventId, label)

follow :: ConnectionPool -> Int64 -> Int64 -> IO ()
follow pool fan label = run pool (rawExecute
  "INSERT INTO fan_follow(fan_party_id, artist_party_id, created_at) VALUES (?, ?, now())"
  [PersistInt64 fan, PersistInt64 label])

moment :: ConnectionPool -> Int64 -> Int64 -> IO ()
moment pool eventId fan = run pool (rawExecute
  "INSERT INTO event_moment(event_id, author_party_id, author_name, caption, media_url, media_type, created_at, updated_at)\
  \ VALUES (?, ?::text, 'Fan', 'Estuve ahí', '', 'text', ?, ?)"
  [PersistInt64 eventId, PersistInt64 fan, PersistUTCTime (plus 3600 opens), PersistUTCTime (plus 3600 opens)])

vouchers :: ConnectionPool -> Int64 -> IO Int
vouchers pool eventId = do
  rows <- run pool (rawSql
    "SELECT count(*)::int FROM event_incentive_voucher v\
    \ JOIN event_incentive_campaign c ON c.id = v.campaign_id WHERE c.event_id = ?" [PersistInt64 eventId])
  pure (sum [count | Single count <- rows])

attempts :: ConnectionPool -> Int64 -> IO [Int]
attempts pool party = do
  rows <- run pool (rawSql "SELECT attempts FROM event_incentive_email_code WHERE party_id = ?" [PersistInt64 party])
  pure [count | Single count <- rows]

removeFixtures :: ConnectionPool -> IO ()
removeFixtures pool = run pool (mapM_ (\statement -> rawExecute statement [PersistText fixtureName])
  [ "DELETE FROM event_moment WHERE event_id IN (SELECT id FROM social_event WHERE title = ?)"
  , "DELETE FROM social_event WHERE title = ?"
  , "DELETE FROM fan_follow WHERE fan_party_id IN (SELECT id FROM party WHERE display_name LIKE ? || ' %')"
  , "DELETE FROM party WHERE display_name LIKE ? || ' %'"
  ])

safeConnection :: String -> Bool
safeConnection value = not (any (`elem` value) ['?', '#'])
  && "_test" `isSuffixOf` value && any (`isPrefixOf` value)
  ["postgresql://127.0.0.1/", "postgresql://127.0.0.1:", "postgresql://localhost/",
   "postgresql://localhost:", "postgresql://postgres@127.0.0.1:", "postgresql://postgres:postgres@postgres:5432/"]
