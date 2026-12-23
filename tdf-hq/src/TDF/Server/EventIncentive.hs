{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | EVT-INCENTIVE-001 (formal/system/event-incentive-vouchers.md): an event's
-- incentive vouchers.
--
-- A campaign belongs to one event. It names the actions that earn a voucher,
-- what a voucher is worth and when it can be redeemed. Nothing here hooks into
-- sign-up, following or moments: the signed-in account asks for its vouchers
-- and the server reads what the account has already done. Each action counts
-- once per account, which the table's unique constraint enforces, so undoing
-- and repeating an action earns nothing more.
--
-- Vouchers go only to an account that proved its email address: it signed in
-- with Google or Apple, completed a password reset, or confirmed the code this
-- module sends. Redeeming is for the event's manager or a strict administrator
-- and marks the voucher used under a row lock.
module TDF.Server.EventIncentive
  ( eventIncentiveServer
  , IncentiveAction (..)
  , Campaign (..)
  , AccountFacts (..)
  , actionCode
  , campaignActions
  , earnedActions
  , redemptionRefusal
  , normalizeVoucherCode
  , newVoucherCode
  , emailCodeDigest
  , emailCodeLifetime
  , emailCodeResendAfter
  , maxEmailCodeAttempts
  , loadCampaign
  , claimTx
  , storeEmailCodeTx
  , confirmEmailCodeTx
  , redeemTx
  , summaryTx
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import qualified Crypto.Hash as CryptoHash
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAscii, isDigit, isHexDigit)
import Data.Int (Int64)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDV4
import Database.Persist (PersistValue (..), get)
import Database.Persist.Sql
  ( Single (..), SqlPersistT, fromSqlKey, rawExecute, rawExecuteCount, rawSql, runSqlPool, toSqlKey
  , transactionUndo )
import Servant

import TDF.Auth (AuthedUser (..), hasStrictAdminAccess)
import TDF.Auth.EmailVerification (recordVerifiedEmail)
import TDF.Config (AppConfig (..))
import TDF.DB (Env (..))
import qualified TDF.Email as Email
import TDF.Models.SocialEventsModels (SocialEventId, externalEventRefSuppressedStatus)
import TDF.Routes.EventIncentive
import qualified TDF.Server.EventAdminDelegation as EventAdmin

type AppM = ReaderT Env Handler

type Tx a = SqlPersistT IO (Either ServerError a)

-- ---------------------------------------------------------------------------
-- The rule, without the database

data IncentiveAction = AccountAction | FollowAction | MomentAction
  deriving (Eq, Show, Enum, Bounded)

-- | The value stored in @event_incentive_voucher.action@.
actionCode :: IncentiveAction -> Text
actionCode AccountAction = "account"
actionCode FollowAction = "follow"
actionCode MomentAction = "moment"

data Campaign = Campaign
  { cId :: Int64
  , cIncentiveText :: Text
  , cStartsAt :: UTCTime
  , cValidFrom :: UTCTime
  , cValidUntil :: UTCTime
  , cAccountAction :: Bool
  , cFollowAction :: Bool
  , cMomentAction :: Bool
  , cFollowPartyId :: Maybe Int64
  , cFollowName :: Maybe Text
  } deriving (Eq, Show)

-- | What the account has done, read in one statement.
data AccountFacts = AccountFacts
  { afCreatedAt :: UTCTime
  , afEmail :: Maybe Text
  , afDisplayName :: Text
  , afVerified :: Bool
  , afFollows :: Bool
  , afMoment :: Bool
  } deriving (Eq, Show)

campaignActions :: Campaign -> [IncentiveAction]
campaignActions campaign =
  [ action
  | action <- [minBound .. maxBound]
  , case action of
      AccountAction -> cAccountAction campaign
      FollowAction -> cFollowAction campaign
      MomentAction -> cMomentAction campaign
  ]

-- | An account created before the campaign can never earn the account action.
actionAvailable :: Campaign -> AccountFacts -> IncentiveAction -> Bool
actionAvailable campaign facts AccountAction = afCreatedAt facts >= cStartsAt campaign
actionAvailable _ _ _ = True

actionCompleted :: Campaign -> AccountFacts -> IncentiveAction -> Bool
actionCompleted campaign facts AccountAction = actionAvailable campaign facts AccountAction
actionCompleted _ facts FollowAction = afFollows facts
actionCompleted _ facts MomentAction = afMoment facts

campaignOpen :: UTCTime -> Campaign -> Bool
campaignOpen now campaign = now >= cStartsAt campaign && now < cValidUntil campaign

-- | The actions that earn a voucher now: none for an unverified account or
-- outside the campaign, otherwise every enabled action the account completed.
earnedActions :: UTCTime -> Campaign -> AccountFacts -> [IncentiveAction]
earnedActions now campaign facts
  | not (afVerified facts) || not (campaignOpen now campaign) = []
  | otherwise = filter (actionCompleted campaign facts) (campaignActions campaign)

-- | Why a voucher cannot be redeemed now, given when it was redeemed before.
redemptionRefusal :: UTCTime -> Campaign -> Maybe UTCTime -> Maybe ServerError
redemptionRefusal now campaign redeemedAt
  | isJust redeemedAt = Just (refusal err409 "incentive_voucher_used" "This voucher was already redeemed")
  | now < cValidFrom campaign = Just (refusal err409 "incentive_voucher_early" "This voucher is not valid yet")
  | now >= cValidUntil campaign = Just (refusal err409 "incentive_voucher_expired" "This voucher has expired")
  | otherwise = Nothing

-- | @TDFV-@ and 32 hexadecimal characters, as printed in the QR code.
normalizeVoucherCode :: Text -> Maybe Text
normalizeVoucherCode raw = do
  suffix <- T.stripPrefix "TDFV-" normalized
  if T.length suffix == 32 && T.all (\c -> isAscii c && isHexDigit c) suffix
    then Just normalized
    else Nothing
  where
    normalized = T.toUpper (T.strip raw)

-- | 122 random bits. The code is a random key looked up in the database.
newVoucherCode :: IO Text
newVoucherCode = ("TDFV-" <>) . T.toUpper . T.replace "-" "" . UUID.toText <$> UUIDV4.nextRandom

emailCodeLifetime, emailCodeResendAfter :: NominalDiffTime
emailCodeLifetime = 15 * 60
emailCodeResendAfter = 60

maxEmailCodeAttempts :: Int
maxEmailCodeAttempts = 5

-- | Six digits from the random bits of a version 4 UUID.
newEmailCode :: IO Text
newEmailCode = do
  (first, _, _, _) <- UUID.toWords <$> UUIDV4.nextRandom
  pure (T.justifyRight 6 '0' (T.pack (show (first `mod` 1000000))))

-- | The stored form of an email code: bound to the party, so one account's
-- code proves nothing for another.
emailCodeDigest :: Int64 -> Text -> Text
emailCodeDigest party code =
  T.pack (show (CryptoHash.hash (TE.encodeUtf8 (T.pack (show party) <> ":" <> code)) :: CryptoHash.Digest CryptoHash.SHA256))

-- ---------------------------------------------------------------------------
-- Refusals. The body starts with a stable code the web client maps to Spanish.

refusal :: ServerError -> Text -> Text -> ServerError
refusal status code message =
  status { errBody = BL.fromStrict (TE.encodeUtf8 (code <> ": " <> message)) }

campaignNotFound :: ServerError
campaignNotFound = refusal err404 "incentive_not_found" "This event has no incentive"

voucherNotFound :: ServerError
voucherNotFound = refusal err404 "incentive_voucher_unknown" "No voucher of this event has that code"

-- ---------------------------------------------------------------------------
-- Servers

eventIncentiveServer :: ServerT EventIncentiveAPI AppM
eventIncentiveServer = getPublicCampaign :<|> memberServer

getPublicCampaign :: Int64 -> AppM IncentiveCampaignEnvelopeDTO
getPublicCampaign rawEventId = do
  eventKey <- requirePublicEvent rawEventId
  IncentiveCampaignEnvelopeDTO . fmap campaignDTO <$> runDB (loadCampaign (fromSqlKey eventKey))

memberServer :: AuthedUser -> Int64 -> ServerT MemberRoutes AppM
memberServer user rawEventId =
       claim
  :<|> sendEmailCode
  :<|> confirmEmailCode
  :<|> redeem
  :<|> summary
  where
    party :: Int64
    party = fromSqlKey (auPartyId user)

    claim = do
      eventKey <- requirePublicEvent rawEventId
      now <- liftIO getCurrentTime
      runTx (claimTx now party (fromSqlKey eventKey))

    sendEmailCode = do
      eventKey <- requirePublicEvent rawEventId
      env <- ask
      mailer <- maybe
        (throwError (refusal err503 "incentive_email_unavailable" "Email is not configured"))
        pure
        (emailConfig (envConfig env))
      now <- liftIO getCurrentTime
      code <- liftIO newEmailCode
      (name, address) <- runTx (storeEmailCodeTx now party (fromSqlKey eventKey) code)
      sent <- liftIO . try $ Email.sendTransactionalEmail mailer name address
        "Tu código de verificación de TDF"
        "Confirma tu correo para recibir tu voucher."
        [ "Tu código es: " <> code
        , "Vence en 15 minutos. Escríbelo en la página del evento para recibir tu voucher."
        , "Si no lo pediste, ignora este correo."
        ]
        Nothing
      case sent of
        Right () -> pure NoContent
        Left failure -> do
          -- The code never left, so the account may ask again at once.
          runDB (rawExecute "DELETE FROM event_incentive_email_code WHERE party_id = ?" [PersistInt64 party])
          let _ = failure :: SomeException
          throwError (refusal err502 "incentive_email_failed" "The email could not be sent")

    confirmEmailCode request = do
      eventKey <- requirePublicEvent rawEventId
      now <- liftIO getCurrentTime
      -- A wrong code is counted, so this refusal keeps its write.
      runDB (confirmEmailCodeTx now party (icrCode request)) >>= either throwError pure
      runTx (claimTx now party (fromSqlKey eventKey))

    redeem request = do
      eventKey <- requireIncentiveManager user rawEventId
      now <- liftIO getCurrentTime
      runTx (redeemTx now party (fromSqlKey eventKey) (icrCode request))

    summary = do
      eventKey <- requireIncentiveManager user rawEventId
      runTx (summaryTx (fromSqlKey eventKey))

-- The routes below the event of 'MemberEventIncentiveAPI'.
type MemberRoutes =
       "claim" :> Post '[JSON] MyIncentiveDTO
  :<|> "email-code" :> PostNoContent
  :<|> "email-code" :> "confirm" :> ReqBody '[JSON] IncentiveCodeRequest :> Post '[JSON] MyIncentiveDTO
  :<|> "redeem" :> ReqBody '[JSON] IncentiveCodeRequest :> Post '[JSON] IncentiveRedemptionDTO
  :<|> "summary" :> Get '[JSON] IncentiveSummaryDTO

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  env <- ask
  liftIO (runSqlPool action (envPool env))

-- | Runs a write in one transaction and undoes it when it refuses.
runTx :: Tx a -> AppM a
runTx action = do
  env <- ask
  outcome <- liftIO (runSqlPool guarded (envPool env))
  either throwError pure outcome
  where
    guarded = action >>= either (\refused -> transactionUndo >> pure (Left refused)) (pure . Right)

validEventKey :: Int64 -> AppM SocialEventId
validEventKey rawEventId
  | rawEventId <= 0 = throwError (refusal err400 "incentive_invalid_input" "eventId must be positive")
  | otherwise = pure (toSqlKey rawEventId)

-- | The rule of the public event page: the event is in the public projection
-- and its import was not suppressed.
requirePublicEvent :: Int64 -> AppM SocialEventId
requirePublicEvent rawEventId = do
  eventKey <- validEventKey rawEventId
  rows <- runDB $ rawSql
    "SELECT public_event.id FROM directory_public_rsvp_event public_event\
    \ WHERE public_event.id = ?\
    \ AND NOT EXISTS (\
    \SELECT 1 FROM external_event_ref event_ref\
    \ WHERE event_ref.event_id = public_event.id\
    \ AND lower(trim(event_ref.source_status)) = ?)"
    [PersistInt64 rawEventId, PersistText externalEventRefSuppressedStatus]
  when (null (rows :: [Single Int64])) $ throwError err404 { errBody = "Event not found" }
  pure eventKey

-- | The stored organizer, an administrator the organizer delegated this event
-- to, or a strict administrator.
requireIncentiveManager :: AuthedUser -> Int64 -> AppM SocialEventId
requireIncentiveManager user rawEventId = do
  eventKey <- validEventKey rawEventId
  eventRow <- runDB (get eventKey) >>= maybe (throwError err404 { errBody = "Event not found" }) pure
  unless (hasStrictAdminAccess user) $ do
    let currentParty = T.pack (show (fromSqlKey (auPartyId user)))
    managerParty <- EventAdmin.eventManagerPartyFor currentParty eventKey eventRow
    void (EventAdmin.requireEventManager managerParty eventRow)
  pure eventKey

-- ---------------------------------------------------------------------------
-- Reads

campaignDTO :: Campaign -> IncentiveCampaignDTO
campaignDTO campaign = IncentiveCampaignDTO
  { icIncentiveText = cIncentiveText campaign
  , icStartsAt = cStartsAt campaign
  , icValidFrom = cValidFrom campaign
  , icValidUntil = cValidUntil campaign
  , icAccountAction = cAccountAction campaign
  , icFollowAction = cFollowAction campaign
  , icMomentAction = cMomentAction campaign
  , icFollowPartyId = if cFollowAction campaign then cFollowPartyId campaign else Nothing
  , icFollowName = if cFollowAction campaign then cFollowName campaign else Nothing
  }

loadCampaign :: Int64 -> SqlPersistT IO (Maybe Campaign)
loadCampaign eventId = do
  rows <- rawSql
    "SELECT c.id, c.incentive_text, c.starts_at, c.valid_from, c.valid_until,\
    \ c.account_action, c.follow_action, c.moment_action, c.follow_party_id, followed.display_name\
    \ FROM event_incentive_campaign c\
    \ LEFT JOIN party followed ON followed.id = c.follow_party_id\
    \ WHERE c.event_id = ?"
    [PersistInt64 eventId]
  pure $ listToMaybe
    [ Campaign key text startsAt validFrom validUntil account follow moment followParty followName
    | ( (Single key, Single text, Single startsAt, Single validFrom, Single validUntil)
      , (Single account, Single follow, Single moment, Single followParty, Single followName)
      ) <- rows
    ]

loadFacts :: Int64 -> Int64 -> Campaign -> SqlPersistT IO (Maybe AccountFacts)
loadFacts party eventId campaign = do
  rows <- rawSql
    "SELECT p.created_at, p.primary_email, p.display_name,\
    \ (EXISTS (SELECT 1 FROM party_email_verification v WHERE v.party_id = p.id)\
    \  OR EXISTS (SELECT 1 FROM auth_provider_identity i\
    \             JOIN user_credential c ON c.id = i.credential_id WHERE c.party_id = p.id)),\
    \ EXISTS (SELECT 1 FROM fan_follow f WHERE f.fan_party_id = p.id AND f.artist_party_id = ?),\
    \ EXISTS (SELECT 1 FROM event_moment m\
    \         WHERE m.event_id = ? AND m.author_party_id = p.id::text AND m.created_at >= ?)\
    \ FROM party p WHERE p.id = ?"
    [ maybe PersistNull PersistInt64 (cFollowPartyId campaign)
    , PersistInt64 eventId
    , PersistUTCTime (cStartsAt campaign)
    , PersistInt64 party
    ]
  pure $ listToMaybe
    [ AccountFacts createdAt (clean email) name verified follows moment
    | (Single createdAt, Single email, Single name, Single verified, Single follows, Single moment) <- rows
    ]
  where
    clean value = case T.strip <$> value of
      Just address | not (T.null address) -> Just address
      _ -> Nothing

loadVouchers :: Int64 -> Int64 -> SqlPersistT IO [(Text, IncentiveVoucherDTO)]
loadVouchers campaignId party = do
  rows <- rawSql
    "SELECT action, code, issued_at, redeemed_at FROM event_incentive_voucher\
    \ WHERE campaign_id = ? AND party_id = ?"
    [PersistInt64 campaignId, PersistInt64 party]
  pure
    [ (action, IncentiveVoucherDTO code issuedAt redeemedAt)
    | (Single action, Single code, Single issuedAt, Single redeemedAt) <- rows
    ]

-- ---------------------------------------------------------------------------
-- Writes

-- | Issues every voucher the account has earned and not received, and answers
-- the account's state. Repeating it issues nothing more.
claimTx :: UTCTime -> Int64 -> Int64 -> Tx MyIncentiveDTO
claimTx now party eventId = do
  found <- loadCampaign eventId
  case found of
    Nothing -> pure (Left campaignNotFound)
    Just campaign -> do
      known <- loadFacts party eventId campaign
      case known of
        Nothing -> pure (Left err401)
        Just facts -> do
          forM_ (earnedActions now campaign facts) $ \action -> do
            code <- liftIO newVoucherCode
            rawExecute
              "INSERT INTO event_incentive_voucher(campaign_id, party_id, action, code, issued_at)\
              \ VALUES (?, ?, ?, ?, ?)\
              \ ON CONFLICT (campaign_id, party_id, action) DO NOTHING"
              [ PersistInt64 (cId campaign), PersistInt64 party, PersistText (actionCode action)
              , PersistText code, PersistUTCTime now ]
          vouchers <- loadVouchers (cId campaign) party
          pure $ Right MyIncentiveDTO
            { miVerified = afVerified facts
            , miHasEmail = isJust (afEmail facts)
            , miOpen = campaignOpen now campaign
            , miActions =
                [ IncentiveActionDTO
                    { iaAction = actionCode action
                    , iaAvailable = actionAvailable campaign facts action
                    , iaCompleted = isJust voucher || actionCompleted campaign facts action
                    , iaVoucher = voucher
                    }
                | action <- campaignActions campaign
                , let voucher = lookup (actionCode action) vouchers
                ]
            }

-- | Stores a new email code for an unverified account and answers the name
-- and address to send it to.
storeEmailCodeTx :: UTCTime -> Int64 -> Int64 -> Text -> Tx (Text, Text)
storeEmailCodeTx now party eventId code = do
  found <- loadCampaign eventId
  case found of
    Nothing -> pure (Left campaignNotFound)
    Just campaign -> do
      known <- loadFacts party eventId campaign
      recent <- rawSql
        "SELECT sent_at FROM event_incentive_email_code WHERE party_id = ? FOR UPDATE"
        [PersistInt64 party]
      case known of
        Nothing -> pure (Left err401)
        Just facts
          | afVerified facts ->
              pure (Left (refusal err409 "incentive_email_verified" "This account's email is already verified"))
          | any (\(Single sentAt) -> addUTCTime emailCodeResendAfter sentAt > now) recent ->
              pure (Left (refusal err429 "incentive_email_wait" "Wait a minute before asking for another code"))
          | otherwise -> case afEmail facts of
              Nothing ->
                pure (Left (refusal err409 "incentive_email_missing" "This account has no email address"))
              Just address -> do
                -- Two requests at once both find no row to lock above, so the
                -- resend window is enforced again where the code is stored:
                -- the second waits for the first and then changes nothing.
                stored <- rawExecuteCount
                  "INSERT INTO event_incentive_email_code(party_id, code_sha256, sent_at, expires_at, attempts)\
                  \ VALUES (?, ?, ?, ?, 0)\
                  \ ON CONFLICT (party_id) DO UPDATE SET code_sha256 = EXCLUDED.code_sha256,\
                  \ sent_at = EXCLUDED.sent_at, expires_at = EXCLUDED.expires_at, attempts = 0\
                  \ WHERE event_incentive_email_code.sent_at <= ?"
                  [ PersistInt64 party, PersistText (emailCodeDigest party code)
                  , PersistUTCTime now, PersistUTCTime (addUTCTime emailCodeLifetime now)
                  , PersistUTCTime (addUTCTime (negate emailCodeResendAfter) now) ]
                pure $ if stored == 0
                  then Left (refusal err429 "incentive_email_wait" "Wait a minute before asking for another code")
                  else Right (afDisplayName facts, address)

-- | Checks the code the account typed. A wrong code is counted and kept, so
-- the caller must not undo the transaction on refusal.
confirmEmailCodeTx :: UTCTime -> Int64 -> Text -> Tx ()
confirmEmailCodeTx now party typed = do
  rows <- rawSql
    "SELECT code_sha256, expires_at, attempts FROM event_incentive_email_code\
    \ WHERE party_id = ? FOR UPDATE"
    [PersistInt64 party]
  case rows of
    [(Single stored, Single expiresAt, Single attempts)]
      | expiresAt <= now -> pure (Left expired)
      | (attempts :: Int) >= maxEmailCodeAttempts -> pure (Left expired)
      | not (validShape code) || emailCodeDigest party code /= stored -> do
          rawExecute
            "UPDATE event_incentive_email_code SET attempts = attempts + 1 WHERE party_id = ?"
            [PersistInt64 party]
          pure (Left (refusal err409 "incentive_code_wrong" "That code is not correct"))
      | otherwise -> do
          recordVerifiedEmail party
          rawExecute "DELETE FROM event_incentive_email_code WHERE party_id = ?" [PersistInt64 party]
          pure (Right ())
    _ -> pure (Left expired)
  where
    code = T.strip typed
    validShape value = T.length value == 6 && T.all isDigit value
    expired = refusal err409 "incentive_code_expired" "Ask for a new code"

-- | Marks the voucher used. The row lock makes two scans of one voucher
-- answer one redemption and one refusal.
redeemTx :: UTCTime -> Int64 -> Int64 -> Text -> Tx IncentiveRedemptionDTO
redeemTx now actor eventId rawCode = do
  found <- loadCampaign eventId
  case (found, normalizeVoucherCode rawCode) of
    (Nothing, _) -> pure (Left campaignNotFound)
    (_, Nothing) -> pure (Left voucherNotFound)
    (Just campaign, Just code) -> do
      rows <- rawSql
        "SELECT v.id, v.action, v.redeemed_at, holder.display_name\
        \ FROM event_incentive_voucher v JOIN party holder ON holder.id = v.party_id\
        \ WHERE v.code = ? AND v.campaign_id = ? FOR UPDATE OF v"
        [PersistText code, PersistInt64 (cId campaign)]
      case rows of
        [(Single voucherId, Single action, Single redeemedAt, Single holder)] ->
          case redemptionRefusal now campaign redeemedAt of
            Just refused -> pure (Left refused)
            Nothing -> do
              rawExecute
                "UPDATE event_incentive_voucher SET redeemed_at = ?, redeemed_by_party_id = ?\
                \ WHERE id = ? AND redeemed_at IS NULL"
                [PersistUTCTime now, PersistInt64 actor, PersistInt64 (voucherId :: Int64)]
              pure $ Right IncentiveRedemptionDTO
                { irAction = action
                , irIncentiveText = cIncentiveText campaign
                , irHolderName = holder
                , irRedeemedAt = now
                }
        _ -> pure (Left voucherNotFound)

-- | Vouchers issued and redeemed for each action of the campaign.
summaryTx :: Int64 -> Tx IncentiveSummaryDTO
summaryTx eventId = do
  found <- loadCampaign eventId
  case found of
    Nothing -> pure (Left campaignNotFound)
    Just campaign -> do
      rows <- rawSql
        "SELECT action, count(*)::int, count(redeemed_at)::int FROM event_incentive_voucher\
        \ WHERE campaign_id = ? GROUP BY action"
        [PersistInt64 (cId campaign)]
      let counts = [(action, (issued, redeemed)) | (Single action, Single issued, Single redeemed) <- rows]
      pure $ Right IncentiveSummaryDTO
        { isActions =
            [ IncentiveActionCountDTO code issued redeemed
            | action <- campaignActions campaign
            , let code = actionCode action
            , let (issued, redeemed) = maybe (0, 0) id (lookup code counts)
            ]
        }
