{-# LANGUAGE OverloadedStrings #-}
module TDF.Server.ProfilePhotoWall (photoWall) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks)
import Data.Aeson (Value, decodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.Persist (PersistValue(..))
import Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, toSqlKey, rawSql, runSqlPool)
import Servant
import qualified Data.UUID as UUID
import TDF.API.SocialProfiles (PhotoWallAPI, PhotoPostInput(..))
import TDF.Config (resolveConfiguredAssetsBase)
import TDF.Auth (AuthedUser(..))
import TDF.DB (Env(..))
import TDF.Social.Session (SessionAccess(..), withSocialSession)

type ProfileM = ReaderT Env Handler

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
