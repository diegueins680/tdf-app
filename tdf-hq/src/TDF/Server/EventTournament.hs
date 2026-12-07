{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | EVT-TOURNAMENT-001 (formal/system/event-pairs-tournament.md): public
-- sign-up and read-only view of an event's pairs tournament, and the
-- organizer's tools: pairs, payments, draw, tables and results.
--
-- Every write runs in one transaction that first locks the tournament row, so
-- sign-ups, the draw and results of one tournament are serialised. No payment
-- is taken here: a pair is stored as @pending@ and the organizer marks it paid.
module TDF.Server.EventTournament
  ( publicEventTournamentServer
  , eventTournamentAdminServer
  , PairInput (..)
  , validatePairInput
  , validateTournamentConfig
  , registrationState
  , publicTournamentView
  , adminTournamentView
  , registerPairTx
  , saveConfigTx
  , pairActionTx
  , drawTx
  , resetDrawTx
  , matchUpdateTx
  , publicSignupsPerHour
  , publicSignupsPerPhonePerDay
  ) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDV4
import Data.Word (Word64)
import Database.Persist
import Database.Persist.Sql
  ( Single (..), SqlPersistT, fromSqlKey, rawSql, runSqlPool, toSqlKey
  , transactionUndo )
import Database.Persist.SqlBackend (getRDBMS)
import Database.PostgreSQL.Simple (SqlError (..))
import Servant

import TDF.Auth (AuthedUser (..), hasStrictAdminAccess)
import TDF.DB (Env (..))
import TDF.Events.TournamentBracket
import TDF.Models.EventTournament
import TDF.Models.SocialEventsModels (SocialEvent, SocialEventId, externalEventRefSuppressedStatus)
import TDF.Routes.EventTournament
import qualified TDF.Server.EventAdminDelegation as EventAdmin

type AppM = ReaderT Env Handler

type Tx a = SqlPersistT IO (Either ServerError a)

-- | Anonymous sign-ups one event accepts per hour, and per contact phone per
-- day. Both count stored rows, so a refused request never consumes quota.
publicSignupsPerHour :: Int
publicSignupsPerHour = 60

publicSignupsPerPhonePerDay :: Int
publicSignupsPerPhonePerDay = 5

-- ---------------------------------------------------------------------------
-- Refusals. The body starts with a stable code the web client maps to Spanish.

refusal :: ServerError -> Text -> Text -> ServerError
refusal status code message =
  status { errBody = BL.fromStrict (TE.encodeUtf8 (code <> ": " <> message)) }

invalidInput :: Text -> ServerError
invalidInput = refusal err400 "tournament_invalid_input"

stateConflict :: Text -> ServerError
stateConflict = refusal err409 "tournament_state_conflict"

tournamentNotFound :: ServerError
tournamentNotFound = refusal err404 "tournament_not_found" "This event has no tournament"

-- ---------------------------------------------------------------------------
-- Servers

publicEventTournamentServer :: ServerT PublicEventTournamentAPI AppM
publicEventTournamentServer = getPublicTournament :<|> signUpPair

eventTournamentAdminServer :: AuthedUser -> ServerT EventTournamentAdminAPI AppM
eventTournamentAdminServer user rawEventId =
       getAdminTournament
  :<|> saveConfig
  :<|> addPair
  :<|> pairAction
  :<|> draw
  :<|> resetDraw
  :<|> updateMatch
  where
    managed :: AppM SocialEventId
    managed = requireTournamentManager user rawEventId

    answer :: SocialEventId -> AppM AdminTournamentDTO
    answer eventKey =
      runDB (adminTournamentView eventKey) >>= maybe (throwError tournamentNotFound) pure

    getAdminTournament = do
      eventKey <- managed
      AdminTournamentEnvelopeDTO <$> runDB (adminTournamentView eventKey)

    saveConfig request = do
      eventKey <- managed
      config <- either throwError pure (validateTournamentConfig request)
      now <- liftIO getCurrentTime
      runTx (saveConfigTx now eventKey config)
      answer eventKey

    addPair request = do
      eventKey <- managed
      input <- either throwError pure $ validatePairInput
        (tmpPairName request) (tmpPlayer1Name request) (tmpPlayer2Name request)
        (tmpContactPhone request) (tmpContactEmail request)
      now <- liftIO getCurrentTime
      code <- liftIO newRegistrationCode
      void (runTx (registerPairTx now code False (tmpPaid request) eventKey input))
      answer eventKey

    pairAction rawPairId request = do
      eventKey <- managed
      now <- liftIO getCurrentTime
      runTx (pairActionTx now eventKey (toSqlKey rawPairId) (tpaAction request))
      answer eventKey

    draw request = do
      eventKey <- managed
      now <- liftIO getCurrentTime
      seed <- liftIO newDrawSeed
      runTx (drawTx now seed eventKey request)
      answer eventKey

    resetDraw = do
      eventKey <- managed
      now <- liftIO getCurrentTime
      runTx (resetDrawTx now eventKey)
      answer eventKey

    updateMatch rawMatchId request = do
      eventKey <- managed
      now <- liftIO getCurrentTime
      runTx (matchUpdateTx now eventKey (toSqlKey rawMatchId) request)
      answer eventKey

getPublicTournament :: Int64 -> AppM PublicTournamentEnvelopeDTO
getPublicTournament rawEventId = do
  eventKey <- requirePublicEvent rawEventId
  now <- liftIO getCurrentTime
  PublicTournamentEnvelopeDTO <$> runDB (publicTournamentView now eventKey)

signUpPair :: Int64 -> TournamentSignupRequest -> AppM TournamentSignupResponse
signUpPair rawEventId request = do
  eventKey <- requirePublicEvent rawEventId
  unless (tsrTermsAccepted request) $
    throwError (refusal err400 "tournament_terms_required" "The tournament terms must be accepted")
  input <- either throwError pure $ validatePairInput
    (tsrPairName request) (tsrPlayer1Name request) (tsrPlayer2Name request)
    (tsrContactPhone request) (tsrContactEmail request)
  now <- liftIO getCurrentTime
  code <- liftIO newRegistrationCode
  (tournament, pair) <- runTx (registerPairTx now code True False eventKey input)
  pure TournamentSignupResponse
    { tsoCode = eventTournamentPairCode pair
    , tsoLabel = labelOf pair
    , tsoTitle = eventTournamentTitle tournament
    , tsoPaymentStatus = eventTournamentPairPaymentStatus pair
    , tsoFeeMinor = eventTournamentFeeMinor tournament
    , tsoCurrency = eventTournamentCurrency tournament
    }

-- ---------------------------------------------------------------------------
-- Access

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  env <- ask
  liftIO (runSqlPool action (envPool env))

-- | Runs a write in one transaction and undoes it when it refuses. A unique
-- violation means a concurrent request won: answer a conflict, not a 500.
runTx :: Tx a -> AppM a
runTx action = do
  env <- ask
  outcome <- liftIO (try (runSqlPool guarded (envPool env)))
  case outcome of
    Right (Right value) -> pure value
    Right (Left refused) -> throwError refused
    Left exception -> case fromException exception of
      Just sqlError | sqlState sqlError == "23505" ->
        throwError (refusal err409 "tournament_duplicate_pair"
          "The tournament changed at the same time; reload and try again")
      _ -> liftIO (throwIO (exception :: SomeException))
  where
    guarded = action >>= either (\refused -> transactionUndo >> pure (Left refused)) (pure . Right)

isPostgres :: SqlPersistT IO Bool
isPostgres = T.isInfixOf "postgres" . T.toCaseFold <$> getRDBMS

validEventKey :: Int64 -> AppM SocialEventId
validEventKey rawEventId
  | rawEventId <= 0 = throwError (invalidInput "eventId must be positive")
  | otherwise = pure (toSqlKey rawEventId)

-- | The rule of the public event page, minus cancelled events: the event is in
-- the public projection, is not cancelled and its import was not suppressed.
-- Other databases (tests) have no projection, so the stored row decides.
requirePublicEvent :: Int64 -> AppM SocialEventId
requirePublicEvent rawEventId = do
  eventKey <- validEventKey rawEventId
  visible <- runDB $ do
    postgres <- isPostgres
    if postgres
      then do
        rows <- rawSql
          "SELECT public_event.id FROM directory_public_rsvp_event public_event\
          \ WHERE public_event.id = ? AND public_event.workflow_state_code <> 'cancelled'\
          \ AND NOT EXISTS (\
          \SELECT 1 FROM external_event_ref event_ref\
          \ WHERE event_ref.event_id = public_event.id\
          \ AND lower(trim(event_ref.source_status)) = ?)"
          [toPersistValue eventKey, PersistText externalEventRefSuppressedStatus]
        pure (not (null (rows :: [Single Int64])))
      else isJust <$> (get eventKey :: SqlPersistT IO (Maybe SocialEvent))
  unless visible $ throwError err404 { errBody = "Event not found" }
  pure eventKey

-- | The stored organizer, an administrator the organizer delegated this event
-- to, or a strict administrator.
requireTournamentManager :: AuthedUser -> Int64 -> AppM SocialEventId
requireTournamentManager user rawEventId = do
  eventKey <- validEventKey rawEventId
  eventRow <- runDB (get eventKey) >>= maybe (throwError err404 { errBody = "Event not found" }) pure
  unless (hasStrictAdminAccess user) $ do
    let currentParty = T.pack (show (fromSqlKey (auPartyId user)))
    managerParty <- EventAdmin.eventManagerPartyFor currentParty eventKey eventRow
    void (EventAdmin.requireEventManager managerParty eventRow)
  pure eventKey

-- Crockford-style alphabet without the easily confused I, L, O and U.
codeAlphabet :: String
codeAlphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

-- | Forty random bits as eight characters, for example @T-7KQ2M9PX@. The
-- first and last words of a version 4 UUID carry no fixed bits.
newRegistrationCode :: IO Text
newRegistrationCode = do
  (first, _, _, last') <- UUID.toWords <$> UUIDV4.nextRandom
  let digits word = [ codeAlphabet !! fromIntegral ((word `div` (32 ^ index)) `mod` 32) | index <- [0 .. 3 :: Int] ]
  pure (T.pack ("T-" <> digits first <> digits last'))

newDrawSeed :: IO Word64
newDrawSeed = do
  (first, _, _, last') <- UUID.toWords <$> UUIDV4.nextRandom
  pure (fromIntegral first * 4294967296 + fromIntegral last')

-- ---------------------------------------------------------------------------
-- Validation

data PairInput = PairInput
  { piPairName :: Maybe Text
  , piPlayer1 :: Text
  , piPlayer2 :: Text
  , piPhone :: Text
  , piEmail :: Maybe Text
  }
  deriving (Eq, Show)

validatePairInput :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> Either ServerError PairInput
validatePairInput rawPairName rawPlayer1 rawPlayer2 rawPhone rawEmail = do
  pairName <- lift400 (normalizePairName rawPairName)
  player1 <- lift400 (normalizePersonName "player1Name" rawPlayer1)
  player2 <- lift400 (normalizePersonName "player2Name" rawPlayer2)
  when (T.toCaseFold player1 == T.toCaseFold player2) $
    Left (invalidInput "A pair needs two different players")
  phone <- lift400 (normalizeContactPhone rawPhone)
  email <- lift400 (normalizeContactEmail rawEmail)
  pure (PairInput pairName player1 player2 phone email)
  where
    lift400 = either (Left . invalidInput) Right

cleanOptional :: Int -> Text -> Maybe Text -> Either ServerError (Maybe Text)
cleanOptional limit label raw = case T.strip <$> raw of
  Nothing -> Right Nothing
  Just "" -> Right Nothing
  Just clean
    | T.length clean > limit ->
        Left (invalidInput (label <> " must be " <> T.pack (show limit) <> " characters or fewer"))
    | otherwise -> Right (Just clean)

-- | Trims and bounds a configuration. Limits: title 1 to 80 characters, fee 0
-- to 1,000,000 minor units, a three-letter currency, 2 to 256 pairs, 1 to 5
-- chicas, rules up to 4000 characters and prizes up to 1000.
validateTournamentConfig :: TournamentConfigRequest -> Either ServerError TournamentConfigRequest
validateTournamentConfig request = do
  let title = T.unwords (T.words (tcTitle request))
      currency = T.toUpper (T.strip (tcCurrency request))
  when (T.null title || T.length title > 80) $
    Left (invalidInput "title must have 1 to 80 characters")
  when (tcFeeMinor request < 0 || tcFeeMinor request > 1000000) $
    Left (invalidInput "feeMinor must be between 0 and 1000000")
  unless (T.length currency == 3 && T.all (`elem` ['A' .. 'Z']) currency) $
    Left (invalidInput "currency must be a three-letter code")
  forM_ (tcMaxPairs request) $ \limit ->
    when (limit < minDrawPairs || limit > maxDrawPairs) $
      Left (invalidInput "maxPairs must be between 2 and 256")
  when (tcChicasToWin request < 1 || tcChicasToWin request > 5) $
    Left (invalidInput "chicasToWin must be between 1 and 5")
  rules <- cleanOptional 4000 "rulesText" (tcRulesText request)
  prizes <- cleanOptional 1000 "prizeText" (tcPrizeText request)
  pure request
    { tcTitle = title
    , tcCurrency = currency
    , tcRulesText = rules
    , tcPrizeText = prizes
    }

-- | Whether the public may sign up now, and why not: @drawn@, @disabled@,
-- @deadline@ or @full@.
registrationState :: UTCTime -> EventTournament -> Int -> (Bool, Maybe Text)
registrationState now tournament registered
  | eventTournamentStatus tournament /= statusRegistration = (False, Just "drawn")
  | not (eventTournamentEnabled tournament) = (False, Just "disabled")
  | maybe False (now >) (eventTournamentRegistrationDeadline tournament) = (False, Just "deadline")
  | tournamentFull tournament registered = (False, Just "full")
  | otherwise = (True, Nothing)

tournamentFull :: EventTournament -> Int -> Bool
tournamentFull tournament registered =
  maybe False (registered >=) (eventTournamentMaxPairs tournament)

statusRegistration, statusDrawn, statusFinished :: Text
statusRegistration = "registration"
statusDrawn = "drawn"
statusFinished = "finished"

pairRegistered, pairWithdrawn, paymentPending, paymentPaid :: Text
pairRegistered = "registered"
pairWithdrawn = "withdrawn"
paymentPending = "pending"
paymentPaid = "paid"

isRegistered :: Entity EventTournamentPair -> Bool
isRegistered = (== pairRegistered) . eventTournamentPairStatus . entityVal

-- ---------------------------------------------------------------------------
-- Reads

lockTournament :: SocialEventId -> SqlPersistT IO (Maybe (Entity EventTournament))
lockTournament eventKey = do
  postgres <- isPostgres
  if postgres
    then listToMaybe <$> rawSql
      "SELECT ?? FROM event_tournament WHERE event_id = ? FOR UPDATE"
      [toPersistValue eventKey]
    else getBy (UniqueEventTournamentEvent eventKey)

withTournament :: SocialEventId -> (Entity EventTournament -> Tx a) -> Tx a
withTournament eventKey continue =
  lockTournament eventKey >>= maybe (pure (Left tournamentNotFound)) continue

loadPairs :: EventTournamentId -> SqlPersistT IO [Entity EventTournamentPair]
loadPairs tournamentKey =
  selectList [EventTournamentPairTournamentId ==. tournamentKey] [Asc EventTournamentPairId]

loadMatches :: EventTournamentId -> SqlPersistT IO [Entity EventTournamentMatch]
loadMatches tournamentKey =
  selectList
    [EventTournamentMatchTournamentId ==. tournamentKey]
    [Asc EventTournamentMatchRound, Asc EventTournamentMatchPosition]

labelOf :: EventTournamentPair -> Text
labelOf pair =
  pairLabel (eventTournamentPairPairName pair)
    (eventTournamentPairPlayer1Name pair) (eventTournamentPairPlayer2Name pair)

roundsOf :: [Entity EventTournamentMatch] -> Int
roundsOf matches = maximum (0 : map (eventTournamentMatchRound . entityVal) matches)

outcomeOf :: Entity EventTournamentMatch -> MatchOutcome EventTournamentPairId
outcomeOf (Entity _ match) = MatchOutcome
  { moRound = eventTournamentMatchRound match
  , moPosition = eventTournamentMatchPosition match
  , moThirdPlace = eventTournamentMatchThirdPlace match
  , moBye = eventTournamentMatchIsBye match
  , moPairA = eventTournamentMatchPairAId match
  , moPairB = eventTournamentMatchPairBId match
  , moWinner = eventTournamentMatchWinnerPairId match
  }

type Labels = Map.Map EventTournamentPairId Text

labelsOf :: [Entity EventTournamentPair] -> Labels
labelsOf pairs = Map.fromList [ (key, labelOf pair) | Entity key pair <- pairs ]

labelDTO :: Labels -> EventTournamentPairId -> Maybe TournamentPairLabelDTO
labelDTO labels key = TournamentPairLabelDTO (fromSqlKey key) <$> Map.lookup key labels

matchDTO :: Labels -> Entity EventTournamentMatch -> TournamentMatchDTO
matchDTO labels (Entity key match) = TournamentMatchDTO
  { tmMatchId = fromSqlKey key
  , tmRound = eventTournamentMatchRound match
  , tmPosition = eventTournamentMatchPosition match
  , tmThirdPlace = eventTournamentMatchThirdPlace match
  , tmBye = eventTournamentMatchIsBye match
  , tmTableNumber = eventTournamentMatchTableNumber match
  , tmPairA = eventTournamentMatchPairAId match >>= labelDTO labels
  , tmPairB = eventTournamentMatchPairBId match >>= labelDTO labels
  , tmChicasA = eventTournamentMatchChicasA match
  , tmChicasB = eventTournamentMatchChicasB match
  , tmPointsA = eventTournamentMatchPointsA match
  , tmPointsB = eventTournamentMatchPointsB match
  , tmWinnerPairId = fromSqlKey <$> eventTournamentMatchWinnerPairId match
  , tmPlayedAt = eventTournamentMatchPlayedAt match
  }

podiumDTO :: Labels -> [Entity EventTournamentMatch] -> Maybe TournamentPodiumDTO
podiumDTO labels matches
  | null matches = Nothing
  | otherwise = Just TournamentPodiumDTO
      { tpdChampion = podiumChampion podium >>= labelDTO labels
      , tpdRunnerUp = podiumRunnerUp podium >>= labelDTO labels
      , tpdThird = podiumThird podium >>= labelDTO labels
      , tpdFourth = podiumFourth podium >>= labelDTO labels
      , tpdSemifinalists = [ dto | key <- podiumSemifinalists podium, Just dto <- [labelDTO labels key] ]
      }
  where
    podium = podiumFrom (roundsOf matches) (map outcomeOf matches)

-- | What anyone may see. Absent when the event has no tournament or the
-- organizer has not enabled it. Carries labels only: no phone, email or code.
publicTournamentView :: UTCTime -> SocialEventId -> SqlPersistT IO (Maybe PublicTournamentDTO)
publicTournamentView now eventKey = do
  found <- getBy (UniqueEventTournamentEvent eventKey)
  case found of
    Just (Entity tournamentKey tournament) | eventTournamentEnabled tournament -> do
      pairs <- loadPairs tournamentKey
      matches <- loadMatches tournamentKey
      let registered = length (filter isRegistered pairs)
          (open, reason) = registrationState now tournament registered
          labels = labelsOf pairs
      pure $ Just PublicTournamentDTO
        { ptEventId = fromSqlKey eventKey
        , ptTitle = eventTournamentTitle tournament
        , ptStatus = eventTournamentStatus tournament
        , ptRegistrationOpen = open
        , ptClosedReason = reason
        , ptRegistrationDeadline = eventTournamentRegistrationDeadline tournament
        , ptFeeMinor = eventTournamentFeeMinor tournament
        , ptCurrency = eventTournamentCurrency tournament
        , ptMaxPairs = eventTournamentMaxPairs tournament
        , ptPairsRegistered = registered
        , ptPlacesLeft = (\limit -> max 0 (limit - registered)) <$> eventTournamentMaxPairs tournament
        , ptChicasToWin = eventTournamentChicasToWin tournament
        , ptRulesText = eventTournamentRulesText tournament
        , ptPrizeText = eventTournamentPrizeText tournament
        , ptThirdPlace = eventTournamentThirdPlace tournament
        , ptRounds = roundsOf matches
        , ptMatches = map (matchDTO labels) matches
        , ptPodium = podiumDTO labels matches
        }
    _ -> pure Nothing

adminTournamentView :: SocialEventId -> SqlPersistT IO (Maybe AdminTournamentDTO)
adminTournamentView eventKey = do
  found <- getBy (UniqueEventTournamentEvent eventKey)
  case found of
    Nothing -> pure Nothing
    Just (Entity tournamentKey tournament) -> do
      pairs <- loadPairs tournamentKey
      matches <- loadMatches tournamentKey
      let labels = labelsOf pairs
      pure $ Just AdminTournamentDTO
        { atEventId = fromSqlKey eventKey
        , atEnabled = eventTournamentEnabled tournament
        , atTitle = eventTournamentTitle tournament
        , atRegistrationDeadline = eventTournamentRegistrationDeadline tournament
        , atFeeMinor = eventTournamentFeeMinor tournament
        , atCurrency = eventTournamentCurrency tournament
        , atMaxPairs = eventTournamentMaxPairs tournament
        , atChicasToWin = eventTournamentChicasToWin tournament
        , atRulesText = eventTournamentRulesText tournament
        , atPrizeText = eventTournamentPrizeText tournament
        , atStatus = eventTournamentStatus tournament
        , atThirdPlace = eventTournamentThirdPlace tournament
        , atDrawSeed = T.pack . show . (fromIntegral :: Int64 -> Word64) <$> eventTournamentDrawSeed tournament
        , atDrawnAt = eventTournamentDrawnAt tournament
        , atRounds = roundsOf matches
        , atPairs = map pairDTO pairs
        , atMatches = map (matchDTO labels) matches
        , atPodium = podiumDTO labels matches
        }
  where
    pairDTO (Entity key pair) = AdminTournamentPairDTO
      { atpPairId = fromSqlKey key
      , atpCode = eventTournamentPairCode pair
      , atpLabel = labelOf pair
      , atpPairName = eventTournamentPairPairName pair
      , atpPlayer1Name = eventTournamentPairPlayer1Name pair
      , atpPlayer2Name = eventTournamentPairPlayer2Name pair
      , atpContactPhone = eventTournamentPairContactPhone pair
      , atpContactEmail = eventTournamentPairContactEmail pair
      , atpPaymentStatus = eventTournamentPairPaymentStatus pair
      , atpPaidAt = eventTournamentPairPaidAt pair
      , atpStatus = eventTournamentPairStatus pair
      , atpSource = eventTournamentPairSource pair
      , atpSeedPosition = eventTournamentPairSeedPosition pair
      , atpCreatedAt = eventTournamentPairCreatedAt pair
      }

-- ---------------------------------------------------------------------------
-- Writes

-- | Stores a pair. A public sign-up needs open registration and is rate
-- limited; the organizer may add a pair until the draw, whatever the deadline.
registerPairTx
  :: UTCTime -> Text -> Bool -> Bool -> SocialEventId -> PairInput
  -> Tx (EventTournament, EventTournamentPair)
registerPairTx now code public paid eventKey input =
  withTournament eventKey $ \(Entity tournamentKey tournament) -> do
    pairs <- loadPairs tournamentKey
    let registered = filter isRegistered pairs
        registeredCount = length registered
        dedupeKey = pairDedupeKey (piPhone input) (piPlayer1 input) (piPlayer2 input)
        phoneDigits = phoneDedupeDigits (piPhone input)
        publicSince seconds =
          [ stored
          | Entity _ stored <- pairs
          , eventTournamentPairSource stored == "public"
          , eventTournamentPairCreatedAt stored > addUTCTime (negate seconds) now
          ]
        samePhone other = phoneDedupeDigits (eventTournamentPairContactPhone other) == phoneDigits
        rateLimited =
          length (publicSince 3600) >= publicSignupsPerHour
            || length (filter samePhone (publicSince 86400)) >= publicSignupsPerPhonePerDay
        closed = case registrationState now tournament registeredCount of
          (True, _) -> Nothing
          (False, Just "full") ->
            Just (refusal err409 "tournament_full" "The tournament has no places left")
          (False, reason) ->
            Just (refusal err409 "tournament_registration_closed"
              ("Registration is closed" <> maybe "" (": " <>) reason))
        organizerRefusal
          | eventTournamentStatus tournament /= statusRegistration =
              Just (stateConflict "Pairs cannot be added after the draw; reset the draw first")
          | tournamentFull tournament registeredCount =
              Just (refusal err409 "tournament_full" "The tournament has no places left; raise the limit first")
          | otherwise = Nothing
        duplicate = any ((== dedupeKey) . eventTournamentPairDedupeKey . entityVal) registered
        pair = EventTournamentPair
          { eventTournamentPairTournamentId = tournamentKey
          , eventTournamentPairCode = code
          , eventTournamentPairPairName = piPairName input
          , eventTournamentPairPlayer1Name = piPlayer1 input
          , eventTournamentPairPlayer2Name = piPlayer2 input
          , eventTournamentPairContactPhone = piPhone input
          , eventTournamentPairContactEmail = piEmail input
          , eventTournamentPairDedupeKey = dedupeKey
          , eventTournamentPairPaymentStatus = if paid then paymentPaid else paymentPending
          , eventTournamentPairPaidAt = if paid then Just now else Nothing
          , eventTournamentPairStatus = pairRegistered
          , eventTournamentPairSource = if public then "public" else "organizer"
          , eventTournamentPairTermsAcceptedAt = if public then Just now else Nothing
          , eventTournamentPairSeedPosition = Nothing
          , eventTournamentPairCreatedAt = now
          , eventTournamentPairUpdatedAt = now
          }
    case if public then closed else organizerRefusal of
      Just refused -> pure (Left refused)
      Nothing
        | duplicate ->
            pure (Left (refusal err409 "tournament_duplicate_pair" "This pair is already registered"))
        | public && rateLimited ->
            pure (Left (refusal err429 "tournament_rate_limited"
              "Too many sign-ups right now; try again later"))
        | otherwise -> do
            insert_ pair
            pure (Right (tournament, pair))

-- | Creates the tournament of an event or replaces its configuration. The
-- chicas needed to win and the third-place choice are fixed by the draw.
saveConfigTx :: UTCTime -> SocialEventId -> TournamentConfigRequest -> Tx ()
saveConfigTx now eventKey config = do
  locked <- lockTournament eventKey
  case locked of
    Nothing -> do
      insert_ EventTournament
        { eventTournamentEventId = eventKey
        , eventTournamentEnabled = tcEnabled config
        , eventTournamentTitle = tcTitle config
        , eventTournamentRegistrationDeadline = tcRegistrationDeadline config
        , eventTournamentFeeMinor = tcFeeMinor config
        , eventTournamentCurrency = tcCurrency config
        , eventTournamentMaxPairs = tcMaxPairs config
        , eventTournamentChicasToWin = tcChicasToWin config
        , eventTournamentRulesText = tcRulesText config
        , eventTournamentPrizeText = tcPrizeText config
        , eventTournamentStatus = statusRegistration
        , eventTournamentThirdPlace = tcThirdPlace config
        , eventTournamentDrawSeed = Nothing
        , eventTournamentDrawnAt = Nothing
        , eventTournamentCreatedAt = now
        , eventTournamentUpdatedAt = now
        }
      pure (Right ())
    Just (Entity tournamentKey tournament)
      | drawn && tcChicasToWin config /= eventTournamentChicasToWin tournament ->
          pure (Left (stateConflict "The chicas needed to win cannot change after the draw"))
      | drawn && tcThirdPlace config /= eventTournamentThirdPlace tournament ->
          pure (Left (stateConflict "The third-place match is fixed by the draw"))
      | otherwise -> do
          update tournamentKey
            [ EventTournamentEnabled =. tcEnabled config
            , EventTournamentTitle =. tcTitle config
            , EventTournamentRegistrationDeadline =. tcRegistrationDeadline config
            , EventTournamentFeeMinor =. tcFeeMinor config
            , EventTournamentCurrency =. tcCurrency config
            , EventTournamentMaxPairs =. tcMaxPairs config
            , EventTournamentChicasToWin =. tcChicasToWin config
            , EventTournamentRulesText =. tcRulesText config
            , EventTournamentPrizeText =. tcPrizeText config
            , EventTournamentThirdPlace =. tcThirdPlace config
            , EventTournamentUpdatedAt =. now
            ]
          pure (Right ())
      where
        drawn = eventTournamentStatus tournament /= statusRegistration

-- | @mark_paid@, @mark_unpaid@, @withdraw@ or @restore@ on one pair of this
-- event's tournament. Withdrawing and restoring stop at the draw.
pairActionTx :: UTCTime -> SocialEventId -> EventTournamentPairId -> Text -> Tx ()
pairActionTx now eventKey pairKey action =
  withTournament eventKey $ \(Entity tournamentKey tournament) -> do
    found <- get pairKey
    case found of
      Just pair | eventTournamentPairTournamentId pair == tournamentKey -> do
        pairs <- loadPairs tournamentKey
        let registered = filter isRegistered pairs
            beforeDraw = eventTournamentStatus tournament == statusRegistration
            active = eventTournamentPairStatus pair == pairRegistered
            set changes = update pairKey ((EventTournamentPairUpdatedAt =. now) : changes) >> pure (Right ())
        case action of
          "mark_paid"
            | not active -> pure (Left (stateConflict "A withdrawn pair cannot be marked paid"))
            | otherwise -> set
                [ EventTournamentPairPaymentStatus =. paymentPaid
                , EventTournamentPairPaidAt =. Just now ]
          "mark_unpaid" -> set
            [ EventTournamentPairPaymentStatus =. paymentPending
            , EventTournamentPairPaidAt =. Nothing ]
          "withdraw"
            | not beforeDraw ->
                pure (Left (stateConflict
                  "A pair cannot be withdrawn after the draw; record the result or reset the draw"))
            | otherwise -> set [EventTournamentPairStatus =. pairWithdrawn]
          "restore"
            | not beforeDraw ->
                pure (Left (stateConflict "A pair cannot be restored after the draw"))
            | active -> pure (Right ())
            | tournamentFull tournament (length registered) ->
                pure (Left (refusal err409 "tournament_full" "The tournament has no places left; raise the limit first"))
            | any ((== eventTournamentPairDedupeKey pair) . eventTournamentPairDedupeKey . entityVal) registered ->
                pure (Left (refusal err409 "tournament_duplicate_pair" "This pair is already registered"))
            | otherwise -> set [EventTournamentPairStatus =. pairRegistered]
          _ -> pure (Left (invalidInput "action must be mark_paid, mark_unpaid, withdraw or restore"))
      _ -> pure (Left (refusal err404 "tournament_pair_not_found" "Pair not found in this tournament"))

-- | Draws the bracket among the registered pairs that paid (or all registered
-- pairs when the organizer includes pending ones) and stores the seed.
drawTx :: UTCTime -> Word64 -> SocialEventId -> TournamentDrawRequest -> Tx ()
drawTx now seed eventKey request =
  withTournament eventKey $ \(Entity tournamentKey tournament) ->
    if eventTournamentStatus tournament /= statusRegistration
      then pure (Left (stateConflict "The draw already exists; reset it first"))
      else do
        pairs <- loadPairs tournamentKey
        let eligible =
              [ key
              | entity@(Entity key pair) <- pairs
              , isRegistered entity
              , tdrIncludePending request || eventTournamentPairPaymentStatus pair == paymentPaid
              ]
        case planBracket (tdrThirdPlace request) seed eligible of
          Left message -> pure (Left (stateConflict message))
          Right plan -> do
            updateWhere [EventTournamentPairTournamentId ==. tournamentKey]
              [EventTournamentPairSeedPosition =. Nothing]
            forM_ (bpSeeds plan) $ \(seedNumber, pairKey) ->
              update pairKey [EventTournamentPairSeedPosition =. Just seedNumber]
            forM_ (bpMatches plan) $ \planned ->
              insert_ EventTournamentMatch
                { eventTournamentMatchTournamentId = tournamentKey
                , eventTournamentMatchRound = pmRound planned
                , eventTournamentMatchPosition = pmPosition planned
                , eventTournamentMatchThirdPlace = pmThirdPlace planned
                , eventTournamentMatchPairAId = pmPairA planned
                , eventTournamentMatchPairBId = pmPairB planned
                , eventTournamentMatchIsBye = pmBye planned
                , eventTournamentMatchChicasA = Nothing
                , eventTournamentMatchChicasB = Nothing
                , eventTournamentMatchPointsA = Nothing
                , eventTournamentMatchPointsB = Nothing
                , eventTournamentMatchWinnerPairId = pmWinner planned
                , eventTournamentMatchTableNumber = Nothing
                , eventTournamentMatchPlayedAt = Nothing
                , eventTournamentMatchCreatedAt = now
                , eventTournamentMatchUpdatedAt = now
                }
            update tournamentKey
              [ EventTournamentStatus =. statusDrawn
              , EventTournamentThirdPlace =. bpThirdPlace plan
              , EventTournamentDrawSeed =. Just (fromIntegral seed)
              , EventTournamentDrawnAt =. Just now
              , EventTournamentUpdatedAt =. now
              ]
            pure (Right ())

-- | Removes the draw while no match has been played.
resetDrawTx :: UTCTime -> SocialEventId -> Tx ()
resetDrawTx now eventKey =
  withTournament eventKey $ \(Entity tournamentKey tournament) -> do
    matches <- loadMatches tournamentKey
    let played (Entity _ match) =
          not (eventTournamentMatchIsBye match) && isJust (eventTournamentMatchWinnerPairId match)
    if eventTournamentStatus tournament == statusRegistration
      then pure (Left (stateConflict "There is no draw to reset"))
      else if any played matches
        then pure (Left (stateConflict "The draw has results; clear them before resetting it"))
        else do
          deleteWhere [EventTournamentMatchTournamentId ==. tournamentKey]
          updateWhere [EventTournamentPairTournamentId ==. tournamentKey]
            [EventTournamentPairSeedPosition =. Nothing]
          update tournamentKey
            [ EventTournamentStatus =. statusRegistration
            , EventTournamentDrawSeed =. Nothing
            , EventTournamentDrawnAt =. Nothing
            , EventTournamentUpdatedAt =. now
            ]
          pure (Right ())

sideField :: Side -> EntityField EventTournamentMatch (Maybe EventTournamentPairId)
sideField SideA = EventTournamentMatchPairAId
sideField SideB = EventTournamentMatchPairBId

-- | Assigns a table, records or corrects a result, or clears one. A result
-- moves the winner to the next match (and a semi-final loser to the
-- third-place match); it can change only while those matches are unplayed.
matchUpdateTx :: UTCTime -> SocialEventId -> EventTournamentMatchId -> TournamentMatchUpdateRequest -> Tx ()
matchUpdateTx now eventKey matchKey request =
  withTournament eventKey $ \(Entity tournamentKey tournament) -> do
    found <- get matchKey
    matches <- loadMatches tournamentKey
    let rounds = roundsOf matches
        slot roundNumber position =
          listToMaybe
            [ entity
            | entity@(Entity _ candidate) <- matches
            , eventTournamentMatchRound candidate == roundNumber
            , eventTournamentMatchPosition candidate == position
            ]
    case found of
      Just match | eventTournamentMatchTournamentId match == tournamentKey ->
        let roundNumber = eventTournamentMatchRound match
            position = eventTournamentMatchPosition match
            isThird = eventTournamentMatchThirdPlace match
            targetOf target = do
              (targetRound, targetPosition, side) <- target
              entity <- slot targetRound targetPosition
              pure (entity, side)
            winnerNext = if isThird then Nothing else targetOf (winnerTarget rounds roundNumber position)
            loserNext =
              if isThird
                then Nothing
                else targetOf (loserTarget (eventTournamentThirdPlace tournament) rounds roundNumber position)
            downstreamPlayed =
              any (isJust . eventTournamentMatchWinnerPairId . entityVal . fst)
                ([target | Just target <- [winnerNext, loserNext]])
            place target value = forM_ target $ \(Entity targetKey _, side) ->
              update targetKey [sideField side =. value, EventTournamentMatchUpdatedAt =. now]
            refreshStatus = do
              current <- loadMatches tournamentKey
              update tournamentKey
                [ EventTournamentStatus =.
                    (if bracketFinished (map outcomeOf current) rounds then statusFinished else statusDrawn)
                , EventTournamentUpdatedAt =. now
                ]
        in case tmuAction request of
          "table" -> case tmuTableNumber request of
            Just number | number < 1 || number > 999 ->
              pure (Left (invalidInput "tableNumber must be between 1 and 999"))
            number -> do
              update matchKey
                [EventTournamentMatchTableNumber =. number, EventTournamentMatchUpdatedAt =. now]
              pure (Right ())
          "result"
            | eventTournamentMatchIsBye match ->
                pure (Left (stateConflict "A bye has no result"))
            | downstreamPlayed ->
                pure (Left (stateConflict "The next match was already played; clear it first"))
            | otherwise ->
                case (eventTournamentMatchPairAId match, eventTournamentMatchPairBId match, tmuChicasA request, tmuChicasB request) of
                  (Just pairA, Just pairB, Just chicasA, Just chicasB) ->
                    let score = MatchScore chicasA chicasB (tmuPointsA request) (tmuPointsB request)
                    in case validateMatchScore (eventTournamentChicasToWin tournament) score of
                      Left message -> pure (Left (invalidInput message))
                      Right side -> do
                        let (winner, loser) = if side == SideA then (pairA, pairB) else (pairB, pairA)
                        update matchKey
                          [ EventTournamentMatchChicasA =. Just chicasA
                          , EventTournamentMatchChicasB =. Just chicasB
                          , EventTournamentMatchPointsA =. tmuPointsA request
                          , EventTournamentMatchPointsB =. tmuPointsB request
                          , EventTournamentMatchWinnerPairId =. Just winner
                          , EventTournamentMatchPlayedAt =. Just now
                          , EventTournamentMatchUpdatedAt =. now
                          ]
                        place winnerNext (Just winner)
                        place loserNext (Just loser)
                        refreshStatus
                        pure (Right ())
                  (Just _, Just _, _, _) ->
                    pure (Left (invalidInput "chicasA and chicasB are required"))
                  _ -> pure (Left (stateConflict "Both pairs of this match are not known yet"))
          "clear_result"
            | eventTournamentMatchIsBye match ->
                pure (Left (stateConflict "A bye has no result"))
            | isNothing (eventTournamentMatchWinnerPairId match) -> pure (Right ())
            | downstreamPlayed ->
                pure (Left (stateConflict "The next match was already played; clear it first"))
            | otherwise -> do
                update matchKey
                  [ EventTournamentMatchChicasA =. Nothing
                  , EventTournamentMatchChicasB =. Nothing
                  , EventTournamentMatchPointsA =. Nothing
                  , EventTournamentMatchPointsB =. Nothing
                  , EventTournamentMatchWinnerPairId =. Nothing
                  , EventTournamentMatchPlayedAt =. Nothing
                  , EventTournamentMatchUpdatedAt =. now
                  ]
                place winnerNext Nothing
                place loserNext Nothing
                refreshStatus
                pure (Right ())
          _ -> pure (Left (invalidInput "action must be result, clear_result or table"))
      _ -> pure (Left (refusal err404 "tournament_match_not_found" "Match not found in this tournament"))
