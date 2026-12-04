{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module TDF.Social.Profiles (profileList, profileGet, photoWall, validateProfileIds) where

import Control.Applicative ((<|>))
import Control.Exception (try)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks)
import Data.Aeson (Value, decodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.Persist (PersistValue(..))
import Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, toSqlKey, rawSql, runSqlPool)
import Database.Persist.SqlBackend (getRDBMS)
import Database.PostgreSQL.Simple (SqlError(..))
import Servant
import qualified Data.UUID as UUID
import TDF.API.SocialProfiles (PhotoWallAPI, PhotoPostInput(..))
import TDF.Config (resolveConfiguredAssetsBase)
import TDF.Auth (AuthedUser(..))
import TDF.DB (Env(..))
import TDF.DTO (SocialPartyProfileDTO(..))
import TDF.Social.Session (SessionAccess(..), withCurrentSession, withSocialSession)

type ProfileM = ReaderT Env Handler

profileList :: AuthedUser -> ([Int64] -> ProfileM [SocialPartyProfileDTO])
  -> [Int64] -> ProfileM [SocialPartyProfileDTO]
profileList user legacy ids = do
  checked <- either throwError pure (validateProfileIds ids)
  choose (legacy checked) (readProfiles user checked)

profileGet :: AuthedUser -> (Int64 -> ProfileM SocialPartyProfileDTO)
  -> Int64 -> ProfileM SocialPartyProfileDTO
profileGet user legacy target = do
  when (target <= 0) $ throwError err400 {errBody="Invalid party id"}
  choose (legacy target) $ do
    profiles <- readProfiles user [target]
    case profiles of
      [profile] -> pure profile
      _ -> throwError err404

-- No foundation: preserve legacy installations. Partial foundation: fail closed;
-- choosing legacy on an empty pair table races the first committed block.
choose :: ProfileM a -> ProfileM a -> ProfileM a
choose legacy repaired = do
  pool <- asks envPool
  available <- liftIO $ runSqlPool availability pool
  case available of
    Just True -> repaired
    Just False -> legacy
    Nothing -> throwError err503 {errBody="Perfiles temporalmente no disponibles."}

availability :: SqlPersistT IO (Maybe Bool)
availability = do
  backend <- T.toCaseFold <$> getRDBMS
  if backend /= "postgresql" then pure (Just False) else do
    [Single present] <- rawSql
      "SELECT to_regprocedure('social_v2_profiles(bigint,bigint[])') IS NOT NULL AND to_regprocedure('social_v2_profile_eligible(bigint,bigint[])') IS NOT NULL" []
    if present then pure (Just True) else do
      [Single foundation] <- rawSql "SELECT to_regclass('social_v2_runtime') IS NOT NULL" []
      pure $ if foundation then Nothing else Just False

type ProfileRow = (Single Int64,Single Text,Single (Maybe Text),
                   Single (Maybe Text),Single (Maybe Text),Single (Maybe Text))

readProfiles :: AuthedUser -> [Int64] -> ProfileM [SocialPartyProfileDTO]
readProfiles user ids = do
  pool <- asks envPool
  outcome <- liftIO $ try $ runSqlPool (withCurrentSession ReadSession user $
    rawSql
      "SELECT * FROM social_v2_profiles(?, ARRAY(SELECT value::bigint FROM jsonb_array_elements_text(?::jsonb)))"
      [PersistInt64 (fromSqlKey (auPartyId user)),
       PersistText (TE.decodeUtf8 (BL.toStrict (encode ids)))] :: SqlPersistT IO (Either ServerError [ProfileRow])) pool
  case outcome of
    Left (err :: SqlError)
      | sqlState err `elem` ["40001","40P01"] -> throwError err503 {errHeaders=[("Retry-After","1")]}
      | otherwise -> throwError err500
    Right result -> map toProfile <$> either throwError pure result
  where
    -- Match the legacy Unicode trimming and fallback exactly, without changing
    -- avatar, bio or city values. SQL has already authorized every returned row.
    clean = (>>= (\t -> let trimmed=T.strip t in if T.null trimmed then Nothing else Just trimmed))
    toProfile (Single ident,Single name,Single preferred,Single avatar,Single bio,Single city) =
      SocialPartyProfileDTO ident (fromMaybe name (clean preferred <|> clean (Just name))) avatar bio city

validateProfileIds :: [Int64] -> Either ServerError [Int64]
validateProfileIds ids
  | any (<=0) ids = Left err400 {errBody="partyId query must contain only positive integers"}
  | length ids > 100 = Left err400 {errBody="partyId query supports at most 100 ids"}
  | length ids /= length (nub ids) = Left err400 {errBody="partyId query must not contain duplicate ids"}
  | otherwise = Right ids

photoWall :: AuthedUser -> ServerT PhotoWallAPI ProfileM
photoWall user target = listPosts :<|> createPost :<|> removePost
  where
    actor = PersistInt64 (fromSqlKey (auPartyId user))
    wall = PersistInt64 target
    run :: SessionAccess -> SqlPersistT IO a -> ProfileM a
    run access action = do
      when (target <= 0) (throwError err400)
      pool <- asks envPool
      result <- liftIO $ runSqlPool (withSocialSession access user action) pool
      either throwError pure result
    write = WriteSession (Just (toSqlKey target))
    listPosts :: Maybe Int64 -> ProfileM [Value]
    listPosts before = do
      base <- asks (T.dropWhileEnd (== '/') . resolveConfiguredAssetsBase . envConfig)
      rows <- run ReadSession $ rawSql
        "SELECT item::text FROM profile_photo_wall(?,?,?,?) item"
        [actor,wall,maybe PersistNull PersistInt64 before,PersistText base]
      traverse (\(Single row) -> maybe (throwError err500) pure (decodeStrict' (TE.encodeUtf8 row))) rows
    createPost :: PhotoPostInput -> ProfileM Int64
    createPost input = do
      when (length (fileIds input) > 12 || T.length (caption input) > 1000) (throwError err400)
      rows <- run write $ rawSql
        "SELECT profile_photo_post_create(?,?,?::uuid,?,ARRAY(SELECT value::uuid FROM jsonb_array_elements_text(?::jsonb)))"
        [actor,wall,PersistText (UUID.toText (requestId input)),PersistText (caption input),
         PersistText (TE.decodeUtf8 (BL.toStrict (encode (fileIds input))))]
      case rows of
        [Single (-1)] -> throwError err404
        [Single (-2)] -> throwError err400
        [Single (-3)] -> throwError err409
        [Single postId] | postId > 0 -> pure postId
        _ -> throwError err500
    removePost :: Int64 -> ProfileM NoContent
    removePost postId = do
      rows <- run write $ rawSql
        "UPDATE profile_photo_post SET removed=true WHERE profile_id=? AND id=? AND ? IN (author_id,profile_id) RETURNING id"
        [wall,PersistInt64 postId,actor]
      case rows :: [Single Int64] of
        [_] -> pure NoContent
        _ -> throwError err404
