{-# LANGUAGE OverloadedStrings #-}
module TDF.EventTournamentSpec (spec) where

import Control.Monad (forM_)
import Control.Monad.Logger (runNoLoggingT)
import Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Int (Int64)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist (Filter, entityKey, selectList, (==.))
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, SqlPersistT, rawExecute, runMigrationSilent, runSqlPool, toSqlKey)
import Database.Persist.Sqlite (createSqlitePool)
import Servant (ServerError (..))
import System.Environment (lookupEnv)
import Test.Hspec

import TDF.Events.TournamentBracket (BracketPlan (..), planBracket)
import TDF.Models.EventTournament
import TDF.Models.SocialEventsModels (SocialEventId)
import TDF.Routes.EventTournament
import TDF.Server.EventTournament

now :: UTCTime
now = UTCTime (fromGregorian 2026 11 28) (secondsToDiffTime 43200)

deadline :: UTCTime
deadline = UTCTime (fromGregorian 2026 12 2) (secondsToDiffTime 17999)

event :: SocialEventId
event = toSqlKey 220

config :: TournamentConfigRequest
config = TournamentConfigRequest
  { tcEnabled = True
  , tcTitle = "Torneo de 40"
  , tcRegistrationDeadline = Just deadline
  , tcFeeMinor = 2000
  , tcCurrency = "USD"
  , tcMaxPairs = Nothing
  , tcChicasToWin = 2
  , tcRulesText = Nothing
  , tcPrizeText = Just "Premios para los ganadores"
  , tcThirdPlace = False
  }

-- | A database holding an empty tournament schema. SQLite by default. With
-- TDF_EVENT_TOURNAMENT_DATABASE_URL naming a disposable, migrated PostgreSQL
-- database the same examples run under its row lock, unique indexes and check
-- constraints; the three tournament tables are emptied before each example.
newPool :: IO ConnectionPool
newPool = do
  configured <- lookupEnv "TDF_EVENT_TOURNAMENT_DATABASE_URL"
  case configured of
    Nothing -> do
      pool <- runNoLoggingT (createSqlitePool ":memory:" 1)
      _ <- runSqlPool (runMigrationSilent migrateEventTournament) pool
      pure pool
    Just connection
      | not (disposable connection) ->
          fail "TDF_EVENT_TOURNAMENT_DATABASE_URL must name a loopback database whose name ends in _test"
      | otherwise -> do
          pool <- runNoLoggingT (createPostgresqlPool (BS8.pack connection) 1)
          run pool $ do
            rawExecute "TRUNCATE event_tournament_match, event_tournament_pair, event_tournament RESTART IDENTITY" []
            rawExecute "INSERT INTO social_event (id, title, start_time) VALUES (220, 'Synthetic tournament event', now()) ON CONFLICT (id) DO NOTHING" []
          pure pool
  where
    disposable value = not (any (`elem` value) ['?', '#'])
      && "_test" `isSuffixOf` value
      && any (`isPrefixOf` value)
        ["postgresql://127.0.0.1:", "postgresql://localhost:", "postgresql://postgres@127.0.0.1:"]

run :: ConnectionPool -> SqlPersistT IO a -> IO a
run pool action = runSqlPool action pool

pairInput :: Int -> PairInput
pairInput n = PairInput
  { piPairName = Nothing
  , piPlayer1 = "Jugadora " <> T.pack (show n)
  , piPlayer2 = "Jugador " <> T.pack (show n)
  , piPhone = "09912345" <> T.justifyRight 2 '0' (T.pack (show n))
  , piEmail = Just ("pareja" <> T.pack (show n) <> "@example.com")
  }

code :: Int -> Text
code n = "T-" <> T.justifyRight 8 '0' (T.pack (show n))

signUp :: ConnectionPool -> UTCTime -> Int -> IO (Either ServerError (EventTournament, EventTournamentPair))
signUp pool at n = run pool (registerPairTx at (code n) True False event (pairInput n))

refusedWith :: Int -> String -> Either ServerError a -> Expectation
refusedWith status prefix result = case result of
  Left refused -> do
    errHTTPCode refused `shouldBe` status
    BL8.unpack (errBody refused) `shouldSatisfy` isPrefixOfBody
  Right _ -> expectationFailure ("expected a refusal starting with " <> prefix)
  where
    isPrefixOfBody body = take (length prefix) body == prefix

accepted :: Either ServerError a -> IO a
accepted = either (\refused -> expectationFailure (show refused) >> fail "refused") pure

adminView :: ConnectionPool -> IO AdminTournamentDTO
adminView pool = run pool (adminTournamentView event) >>= maybe (fail "no tournament") pure

publicView :: ConnectionPool -> UTCTime -> IO PublicTournamentDTO
publicView pool at = run pool (publicTournamentView at event) >>= maybe (fail "no public tournament") pure

-- | A tournament with @count@ paid pairs, drawn with a fixed seed.
drawn :: Bool -> Int -> IO (ConnectionPool, AdminTournamentDTO)
drawn thirdPlace count = do
  pool <- newPool
  accepted =<< run pool (saveConfigTx now event config)
  forM_ [1 .. count] $ \n ->
    accepted =<< run pool (registerPairTx now (code n) False True event (pairInput n))
  accepted =<< run pool (drawTx now 2026 event (TournamentDrawRequest False thirdPlace))
  view <- adminView pool
  pure (pool, view)

matchAt :: AdminTournamentDTO -> Int -> Int -> TournamentMatchDTO
matchAt view roundNumber position =
  case [m | m <- atMatches view, tmRound m == roundNumber, tmPosition m == position] of
    match : _ -> match
    [] -> error ("no match at " <> show (roundNumber, position))

result :: Int -> Int -> TournamentMatchUpdateRequest
result a b = TournamentMatchUpdateRequest "result" (Just a) (Just b) Nothing Nothing Nothing

play :: ConnectionPool -> TournamentMatchDTO -> Int -> Int -> IO (Either ServerError ())
play pool match a b = run pool (matchUpdateTx now event (toSqlKey (tmMatchId match)) (result a b))

clear :: ConnectionPool -> TournamentMatchDTO -> IO (Either ServerError ())
clear pool match = run pool
  (matchUpdateTx now event (toSqlKey (tmMatchId match))
    (TournamentMatchUpdateRequest "clear_result" Nothing Nothing Nothing Nothing Nothing))

pairIds :: TournamentMatchDTO -> [Int64]
pairIds match = map tplPairId (catMaybes [tmPairA match, tmPairB match])

-- EVT-TOURNAMENT-001: sign-up, organizer tools and bracket transactions. They
-- run on SQLite unless TDF_EVENT_TOURNAMENT_DATABASE_URL names a disposable
-- PostgreSQL database (see newPool). Each example uses one connection, so
-- neither mode exercises two requests racing for the row lock.
spec :: Spec
spec = describe "event-tournament (EVT-TOURNAMENT-001)" $ do
  describe "configuration" $ do
    it "bounds and normalises what the organizer saves" $ do
      let valid = validateTournamentConfig config { tcTitle = "  Torneo   de 40 ", tcCurrency = " usd ", tcRulesText = Just "  " }
      fmap tcTitle valid `shouldBeRight` "Torneo de 40"
      fmap tcCurrency valid `shouldBeRight` "USD"
      fmap tcRulesText valid `shouldBeRight` Nothing
      forM_
        [ config { tcTitle = " " }
        , config { tcFeeMinor = -1 }
        , config { tcFeeMinor = 1000001 }
        , config { tcCurrency = "US" }
        , config { tcCurrency = "US1" }
        , config { tcMaxPairs = Just 1 }
        , config { tcMaxPairs = Just 257 }
        , config { tcChicasToWin = 0 }
        , config { tcChicasToWin = 6 }
        , config { tcRulesText = Just (T.replicate 4001 "x") }
        ] $ \bad -> refusedWith 400 "tournament_invalid_input" (validateTournamentConfig bad)

    it "shows nothing to the public until the tournament exists and is enabled" $ do
      pool <- newPool
      run pool (publicTournamentView now event) >>= (`shouldBe` Nothing)
      run pool (adminTournamentView event) >>= (`shouldBe` Nothing)
      accepted =<< run pool (saveConfigTx now event config { tcEnabled = False })
      run pool (publicTournamentView now event) >>= (`shouldBe` Nothing)
      refusedWith 409 "tournament_registration_closed" =<< signUp pool now 1
      accepted =<< run pool (saveConfigTx now event config)
      view <- publicView pool now
      (ptRegistrationOpen view, ptFeeMinor view, ptCurrency view, ptPairsRegistered view)
        `shouldBe` (True, 2000, "USD", 0)

    it "keeps one tournament per event when the configuration is saved again" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      accepted =<< run pool (saveConfigTx now event config { tcFeeMinor = 2500, tcMaxPairs = Just 16 })
      rows <- run pool (selectList [EventTournamentEventId ==. event] [])
      length rows `shouldBe` 1
      view <- adminView pool
      (atFeeMinor view, atMaxPairs view) `shouldBe` (2500, Just 16)

    it "answers not found for an event without a tournament" $ do
      pool <- newPool
      refusedWith 404 "tournament_not_found" =<< signUp pool now 1
      refusedWith 404 "tournament_not_found"
        =<< run pool (drawTx now 1 event (TournamentDrawRequest True False))

  describe "public sign-up" $ do
    it "stores a pending pair and counts it" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config { tcMaxPairs = Just 8 })
      (_, pair) <- accepted =<< signUp pool now 1
      (eventTournamentPairPaymentStatus pair, eventTournamentPairSource pair, eventTournamentPairStatus pair)
        `shouldBe` ("pending", "public", "registered")
      eventTournamentPairTermsAcceptedAt pair `shouldBe` Just now
      view <- publicView pool now
      (ptPairsRegistered view, ptPlacesLeft view) `shouldBe` (1, Just 7)

    it "never shows a phone, an email or a code to the public" $ do
      (pool, _) <- drawn True 5
      view <- publicView pool now
      let body = BL8.unpack (encode view)
      forM_ ["0991234501", "pareja1@example.com", "T-00000001", "contactPhone", "contactEmail"] $ \secret ->
        (secret `isInfixOf` body) `shouldBe` False
      ("Jugadora 1 / Jugador 1" `isInfixOf` body) `shouldBe` True

    it "refuses the same pair again whatever the order or phone spelling" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      _ <- accepted =<< signUp pool now 1
      let again = (pairInput 1) { piPlayer1 = "JUGADOR 1", piPlayer2 = "jugadora  1", piPhone = "+593991234501" }
      refusedWith 409 "tournament_duplicate_pair"
        =<< run pool (registerPairTx now (code 2) True False event again)
      refusedWith 409 "tournament_duplicate_pair"
        =<< run pool (registerPairTx now (code 3) False False event again)

    it "closes at the deadline, when full and at the draw" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config { tcMaxPairs = Just 2 })
      _ <- accepted =<< signUp pool deadline 1
      refusedWith 409 "tournament_registration_closed" =<< signUp pool (addUTCTime 1 deadline) 2
      _ <- accepted =<< signUp pool now 2
      refusedWith 409 "tournament_full" =<< signUp pool now 3
      full <- publicView pool now
      (ptRegistrationOpen full, ptClosedReason full, ptPlacesLeft full) `shouldBe` (False, Just "full", Just 0)
      late <- publicView pool (addUTCTime 1 deadline)
      ptClosedReason late `shouldBe` Just "deadline"
      accepted =<< run pool (saveConfigTx now event config)
      accepted =<< run pool (drawTx now 5 event (TournamentDrawRequest True False))
      refusedWith 409 "tournament_registration_closed" =<< signUp pool now 3
      afterDraw <- publicView pool now
      (ptRegistrationOpen afterDraw, ptClosedReason afterDraw) `shouldBe` (False, Just "drawn")

    it "limits sign-ups per phone and per event" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      let samePhone n = (pairInput n) { piPhone = "0990000000" }
      forM_ [1 .. publicSignupsPerPhonePerDay] $ \n ->
        accepted =<< run pool (registerPairTx now (code n) True False event (samePhone n))
      refusedWith 429 "tournament_rate_limited"
        =<< run pool (registerPairTx now (code 90) True False event (samePhone 90))
      -- The organizer is not limited, and the limit lapses after a day.
      _ <- accepted =<< run pool (registerPairTx now (code 91) False False event (samePhone 91))
      _ <- accepted =<< run pool (registerPairTx (addUTCTime 86401 now) (code 92) True False event (samePhone 92))
      other <- newPool
      accepted =<< run other (saveConfigTx now event config)
      forM_ [1 .. publicSignupsPerHour] $ \n -> accepted =<< signUp other now n
      refusedWith 429 "tournament_rate_limited" =<< signUp other now 98
      _ <- accepted =<< signUp other (addUTCTime 3601 now) 98
      pure ()

    it "validates what the pair typed" $ do
      validatePairInput (Just " Los  Compadres ") " Ana  Pérez " "Luis Mora" " 099 123-4567 " (Just " ANA@x.ec ")
        `shouldBeRight` PairInput (Just "Los Compadres") "Ana Pérez" "Luis Mora" "0991234567" (Just "ana@x.ec")
      refusedWith 400 "tournament_invalid_input" (validatePairInput Nothing "Ana Pérez" "ana  pérez" "0991234567" Nothing)
      refusedWith 400 "tournament_invalid_input" (validatePairInput Nothing "A" "Luis Mora" "0991234567" Nothing)
      refusedWith 400 "tournament_invalid_input" (validatePairInput Nothing "Ana Pérez" "Luis Mora" "123" Nothing)
      refusedWith 400 "tournament_invalid_input" (validatePairInput Nothing "Ana Pérez" "Luis Mora" "0991234567" (Just "nope"))

  describe "organizer tools before the draw" $ do
    it "adds a walk-in after the deadline and lists contact data" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      (_, pair) <- accepted =<< run pool
        (registerPairTx (addUTCTime 86400 deadline) (code 1) False True event (pairInput 1))
      (eventTournamentPairSource pair, eventTournamentPairPaymentStatus pair) `shouldBe` ("organizer", "paid")
      view <- adminView pool
      map (\p -> (atpContactPhone p, atpContactEmail p, atpCode p)) (atPairs view)
        `shouldBe` [("0991234501", Just "pareja1@example.com", code 1)]

    it "marks paid and unpaid, withdraws and restores" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config { tcMaxPairs = Just 2 })
      _ <- accepted =<< signUp pool now 1
      _ <- accepted =<< signUp pool now 2
      [first, second] <- map atpPairId . atPairs <$> adminView pool
      let act pair action = run pool (pairActionTx now event (toSqlKey pair) action)
          statusOf pair = (\p -> (atpPaymentStatus p, isJust (atpPaidAt p), atpStatus p))
            . head . filter ((== pair) . atpPairId) . atPairs <$> adminView pool
      accepted =<< act first "mark_paid"
      statusOf first >>= (`shouldBe` ("paid", True, "registered"))
      accepted =<< act first "mark_unpaid"
      statusOf first >>= (`shouldBe` ("pending", False, "registered"))
      accepted =<< act second "withdraw"
      statusOf second >>= (`shouldBe` ("pending", False, "withdrawn"))
      refusedWith 409 "tournament_state_conflict" =<< act second "mark_paid"
      -- The withdrawn place is free again, for the same pair or another one.
      _ <- accepted =<< run pool (registerPairTx now (code 3) True False event (pairInput 2))
      refusedWith 409 "tournament_full" =<< act second "restore"
      accepted =<< run pool (saveConfigTx now event config { tcMaxPairs = Just 3 })
      refusedWith 409 "tournament_duplicate_pair" =<< act second "restore"
      refusedWith 400 "tournament_invalid_input" =<< act first "delete"
      refusedWith 404 "tournament_pair_not_found" =<< run pool (pairActionTx now event (toSqlKey 999) "mark_paid")

  describe "draw" $ do
    it "draws only paid pairs unless pending ones are included" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      forM_ [1 .. 3] $ \n -> accepted =<< signUp pool now n
      [first, _, _] <- map atpPairId . atPairs <$> adminView pool
      accepted =<< run pool (pairActionTx now event (toSqlKey first) "mark_paid")
      refusedWith 409 "tournament_state_conflict"
        =<< run pool (drawTx now 9 event (TournamentDrawRequest False False))
      accepted =<< run pool (drawTx now 9 event (TournamentDrawRequest True False))
      view <- adminView pool
      (atStatus view, atDrawSeed view, atRounds view) `shouldBe` ("drawn", Just "9", 2)
      sort (catMaybes (map atpSeedPosition (atPairs view))) `shouldBe` [1, 2, 3]
      refusedWith 409 "tournament_state_conflict"
        =<< run pool (drawTx now 9 event (TournamentDrawRequest True False))

    it "leaves pending pairs out of a paid-only bracket" $ do
      pool <- newPool
      accepted =<< run pool (saveConfigTx now event config)
      forM_ [1 .. 2] $ \n -> accepted =<< run pool (registerPairTx now (code n) False True event (pairInput n))
      _ <- accepted =<< signUp pool now 3
      accepted =<< run pool (drawTx now 4 event (TournamentDrawRequest False False))
      view <- adminView pool
      map (isJust . atpSeedPosition) (atPairs view) `shouldBe` [True, True, False]
      length (atMatches view) `shouldBe` 1

    it "stores exactly the bracket the seed and the pairs determine" $ do
      (pool, view) <- drawn True 6
      keys <- map entityKey <$> run pool (selectList ([] :: [Filter EventTournamentPair]) [])
      let Right plan = planBracket True 2026 (sort keys)
      length (atMatches view) `shouldBe` length (bpMatches plan)
      atThirdPlace view `shouldBe` True
      sort [(seed, toSqlKey (atpPairId p)) | p <- atPairs view, Just seed <- [atpSeedPosition p]]
        `shouldBe` sort (bpSeeds plan)
      -- Six pairs in a bracket of eight: two byes, already waiting in round 2.
      let byes = filter tmBye (atMatches view)
      length byes `shouldBe` 2
      forM_ byes $ \bye -> do
        tmWinnerPairId bye `shouldBe` (tplPairId <$> tmPairA bye)
        tmPairB bye `shouldBe` Nothing
        refusedWith 409 "tournament_state_conflict" =<< play pool bye 2 0
      length (concatMap pairIds [matchAt view 2 0, matchAt view 2 1]) `shouldBe` 2

    it "refuses withdrawing, restoring and adding pairs after the draw" $ do
      (pool, view) <- drawn False 4
      let first = toSqlKey (minimum (map atpPairId (atPairs view)))
      refusedWith 409 "tournament_state_conflict" =<< run pool (pairActionTx now event first "withdraw")
      refusedWith 409 "tournament_state_conflict" =<< run pool (pairActionTx now event first "restore")
      refusedWith 409 "tournament_state_conflict"
        =<< run pool (registerPairTx now (code 50) False True event (pairInput 50))
      refusedWith 409 "tournament_state_conflict"
        =<< run pool (saveConfigTx now event config { tcChicasToWin = 3 })
      refusedWith 409 "tournament_state_conflict"
        =<< run pool (saveConfigTx now event config { tcThirdPlace = True })
      accepted =<< run pool (saveConfigTx now event config { tcPrizeText = Just "Trofeo" })

    it "resets the draw only while no match was played" $ do
      (pool, view) <- drawn False 4
      accepted =<< play pool (matchAt view 1 0) 2 1
      refusedWith 409 "tournament_state_conflict" =<< run pool (resetDrawTx now event)
      accepted =<< clear pool (matchAt view 1 0)
      accepted =<< run pool (resetDrawTx now event)
      reset <- adminView pool
      (atStatus reset, atDrawSeed reset, atMatches reset, atPodium reset) `shouldBe` ("registration", Nothing, [], Nothing)
      map atpSeedPosition (atPairs reset) `shouldBe` replicate 4 Nothing
      refusedWith 409 "tournament_state_conflict" =<< run pool (resetDrawTx now event)

  describe "results" $ do
    it "advances winners, feeds the third-place match and finishes" $ do
      (pool, view) <- drawn True 4
      let semi0 = matchAt view 1 0
          semi1 = matchAt view 1 1
          [a0, b0] = pairIds semi0
          [a1, b1] = pairIds semi1
      accepted =<< play pool semi0 2 0
      accepted =<< play pool semi1 1 2
      afterSemis <- adminView pool
      pairIds (matchAt afterSemis 2 0) `shouldBe` [a0, b1]
      pairIds (matchAt afterSemis 2 1) `shouldBe` [b0, a1]
      tmThirdPlace (matchAt afterSemis 2 1) `shouldBe` True
      atStatus afterSemis `shouldBe` "drawn"
      accepted =<< play pool (matchAt afterSemis 2 0) 0 2
      (atStatus <$> adminView pool) >>= (`shouldBe` "drawn")
      accepted =<< play pool (matchAt afterSemis 2 1) 2 1
      finished <- adminView pool
      atStatus finished `shouldBe` "finished"
      let Just podium = atPodium finished
      (tplPairId <$> tpdChampion podium, tplPairId <$> tpdRunnerUp podium) `shouldBe` (Just b1, Just a0)
      (tplPairId <$> tpdThird podium, tplPairId <$> tpdFourth podium) `shouldBe` (Just b0, Just a1)
      map tplPairId (tpdSemifinalists podium) `shouldBe` [b0, a1]
      public <- publicView pool now
      (ptStatus public, fmap (fmap tplLabel . tpdChampion) (ptPodium public))
        `shouldBe` ("finished", Just (tplLabel <$> tmPairB semi1))

    it "corrects a result until the next match is played" $ do
      (pool, view) <- drawn False 4
      let semi0 = matchAt view 1 0
          [a0, b0] = pairIds semi0
      accepted =<< play pool semi0 2 0
      (pairIds . (\v -> matchAt v 2 0) <$> adminView pool) >>= (`shouldBe` [a0])
      accepted =<< play pool semi0 1 2
      (pairIds . (\v -> matchAt v 2 0) <$> adminView pool) >>= (`shouldBe` [b0])
      accepted =<< play pool (matchAt view 1 1) 2 0
      final <- (\v -> matchAt v 2 0) <$> adminView pool
      accepted =<< play pool final 2 1
      refusedWith 409 "tournament_state_conflict" =<< play pool semi0 2 0
      refusedWith 409 "tournament_state_conflict" =<< clear pool semi0
      -- The final feeds nothing, so it can still be corrected or cleared.
      accepted =<< play pool final 0 2
      (atStatus <$> adminView pool) >>= (`shouldBe` "finished")
      accepted =<< clear pool final
      (atStatus <$> adminView pool) >>= (`shouldBe` "drawn")
      accepted =<< clear pool semi0
      (pairIds . (\v -> matchAt v 2 0) <$> adminView pool) >>= (`shouldBe` take 1 (pairIds (matchAt view 1 1)))

    it "refuses invalid scores and matches whose pairs are not known" $ do
      (pool, view) <- drawn False 4
      refusedWith 400 "tournament_invalid_input" =<< play pool (matchAt view 1 0) 2 2
      refusedWith 400 "tournament_invalid_input" =<< play pool (matchAt view 1 0) 1 0
      refusedWith 400 "tournament_invalid_input" =<< play pool (matchAt view 1 0) 3 0
      refusedWith 400 "tournament_invalid_input" =<< run pool
        (matchUpdateTx now event (toSqlKey (tmMatchId (matchAt view 1 0)))
          (TournamentMatchUpdateRequest "result" (Just 2) Nothing Nothing Nothing Nothing))
      refusedWith 409 "tournament_state_conflict" =<< play pool (matchAt view 2 0) 2 0
      refusedWith 404 "tournament_match_not_found"
        =<< run pool (matchUpdateTx now event (toSqlKey 9999) (result 2 0))
      refusedWith 400 "tournament_invalid_input" =<< run pool
        (matchUpdateTx now event (toSqlKey (tmMatchId (matchAt view 1 0)))
          (TournamentMatchUpdateRequest "forfeit" Nothing Nothing Nothing Nothing Nothing))

    it "records optional points and assigns tables" $ do
      (pool, view) <- drawn False 2
      let final = matchAt view 1 0
          table number = run pool
            (matchUpdateTx now event (toSqlKey (tmMatchId final))
              (TournamentMatchUpdateRequest "table" Nothing Nothing Nothing Nothing number))
      accepted =<< table (Just 7)
      refusedWith 400 "tournament_invalid_input" =<< table (Just 0)
      refusedWith 400 "tournament_invalid_input" =<< table (Just 1000)
      accepted =<< run pool
        (matchUpdateTx now event (toSqlKey (tmMatchId final))
          (TournamentMatchUpdateRequest "result" (Just 2) (Just 1) (Just 118) (Just 96) Nothing))
      played <- (\v -> matchAt v 1 0) <$> adminView pool
      (tmTableNumber played, tmChicasA played, tmChicasB played, tmPointsA played, tmPointsB played)
        `shouldBe` (Just 7, Just 2, Just 1, Just 118, Just 96)
      (atStatus <$> adminView pool) >>= (`shouldBe` "finished")
      accepted =<< table Nothing
      (tmTableNumber . (\v -> matchAt v 1 0) <$> adminView pool) >>= (`shouldBe` Nothing)
  where
    shouldBeRight actual expected = either (expectationFailure . show) (`shouldBe` expected) actual
