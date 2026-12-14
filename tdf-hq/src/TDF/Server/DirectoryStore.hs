{-# LANGUAGE OverloadedStrings #-}

module TDF.Server.DirectoryStore
  ( AppM, runDB, jsonRows, jsonOne, optionalText
  , valueUuid, valueText, valueInt, valueInt64, marketplaceFeatureEnabled
  ) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks)
import Data.Aeson (Value(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Database.Persist (PersistValue(..))
import Database.Persist.Sql (Single(..), SqlPersistT, rawSql, runSqlPool)
import Servant (Handler, ServerError, throwError)
import System.Environment (lookupEnv)

import qualified TDF.CMS.Models as CMS
import TDF.DB (Env(..))

type AppM = ReaderT Env Handler

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

jsonRows :: Text -> [PersistValue] -> AppM [Value]
jsonRows statement params = do
  rows <- runDB (rawSql statement params :: SqlPersistT IO [Single CMS.AesonValue])
  pure [CMS.unAesonValue value | Single value <- rows]

jsonOne :: ServerError -> Text -> [PersistValue] -> AppM Value
jsonOne missing statement params = do
  rows <- jsonRows statement params
  maybe (throwError missing) pure (listToMaybe rows)

optionalText :: Maybe Text -> PersistValue
optionalText = maybe PersistNull PersistText

valueUuid :: Text -> Value -> Maybe UUID
valueUuid key (Object value) = case KeyMap.lookup (Key.fromText key) value of
  Just (String identifier) -> UUID.fromText identifier
  _ -> Nothing
valueUuid _ _ = Nothing

valueText :: Text -> Value -> Maybe Text
valueText key (Object values) = case KeyMap.lookup (Key.fromText key) values of
  Just (String value) -> Just value
  _ -> Nothing
valueText _ _ = Nothing

valueInt :: Text -> Value -> Maybe Int
valueInt key (Object values) = case KeyMap.lookup (Key.fromText key) values of
  Just (Number value) -> toBoundedInteger value
  _ -> Nothing
valueInt _ _ = Nothing

valueInt64 :: Text -> Value -> Maybe Int64
valueInt64 key (Object values) = case KeyMap.lookup (Key.fromText key) values of
  Just (Number value) -> toBoundedInteger value
  _ -> Nothing
valueInt64 _ _ = Nothing

-- ADR 0134: the marketplace offer flow (amounts, counters, slot accounting)
-- ships behind the `marketplace.offers` runtime flag, read from the same
-- revenue_feature_flag table as the other commerce gates. Merging code never
-- enables it.
marketplaceFeatureEnvironment :: IO Text
marketplaceFeatureEnvironment = do
  raw <- lookupEnv "APP_ENV"
  pure $ case fmap (T.toLower . T.strip . T.pack) raw of
    Just "production" -> "production"
    Just "prod" -> "production"
    Just "staging" -> "staging"
    _ -> "sandbox"

marketplaceFeatureEnabled :: Text -> AppM Bool
marketplaceFeatureEnabled flag = do
  environment <- liftIO marketplaceFeatureEnvironment
  rows <- runDB (rawSql
    "SELECT enabled FROM revenue_feature_flag WHERE flag_key=? AND environment=?"
    [PersistText flag, PersistText environment] :: SqlPersistT IO [Single Bool])
  pure (rows == [Single True])
