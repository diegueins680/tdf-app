{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
module TDF.MusicContest (MusicContestAPI, musicContestServer) where

import Control.Exception (try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks)
import Data.Aeson (Value, decodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Database.Persist (PersistValue(..))
import Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, rawSql, runSqlPool)
import Database.PostgreSQL.Simple (SqlError(..))
import Servant
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import TDF.Auth (AuthedUser(..), hasStrictAdminAccess, withCurrentAuthSession, withCurrentAuthorization)
import TDF.DB (Env(..))

type PrivateDesk = Headers '[Header "Cache-Control" Text] Value

type MusicContestAPI = "contests" :> Capture "edition" Text :>
  (Get '[JSON] Value :<|> AuthProtect "bearer-token" :>
   ("desk" :> Get '[JSON] PrivateDesk :<|> Capture "action" Text :> ReqBody '[JSON] Value :> Post '[JSON] Value))

type AppM = ReaderT Env Handler
type Records = [Single (Maybe Text)]

musicContestServer :: ServerT MusicContestAPI AppM
musicContestServer slug = page :<|> account
  where
    key = PersistText slug
    page = runQuery Nothing "SELECT music_contest_page(?)::text" [key]
    account user = desk :<|> change
      where
        actor = fromSqlKey (auPartyId user)
        principal = [key, PersistInt64 actor, PersistBool (hasStrictAdminAccess user)]
        director = do
          configured <- liftIO (lookupEnv "TDF_EVENT_APPROVER_PARTY_ID")
          pure (PersistBool (Just actor == (configured >>= readMaybe)))
        desk = do
          direction <- director
          let sql = "WITH studio AS MATERIALIZED (SELECT event_production_desk(?,?,?,?) AS data) SELECT (music_contest_desk(?,?,? OR coalesce((data->>'production')::boolean,false)) || jsonb_build_object('studio',data))::text FROM studio"
          addHeader ("private, no-store" :: Text) <$> runQuery (Just user) sql (principal ++ [direction] ++ principal)
        change action body = do
          direction <- director
          let sql | action == "studio-import" = "SELECT event_production_import_kit(?,?,?,?,?::jsonb)::text"
                  | "studio-" `T.isPrefixOf` action = "SELECT event_production_act(?,?,?,?,?,?::jsonb)::text"
                  | otherwise = "SELECT event_production_contest_act(?,?,?,?,?,?::jsonb)::text"
          let args = principal ++ [direction] ++ [PersistText action | action /= "studio-import"]
          runQuery (Just user) sql (args ++ [PersistText (TE.decodeUtf8 (BL.toStrict (encode body)))])

runQuery :: Maybe AuthedUser -> Text -> [PersistValue] -> AppM Value
runQuery identity statement args = do
  pool <- asks envPool
  let query = rawSql statement args :: SqlPersistT IO Records
      transaction = case identity of
        Nothing -> Just <$> query
        Just user | hasStrictAdminAccess user -> do
          result <- withCurrentAuthorization (\u -> if hasStrictAdminAccess u then Right () else Left err403) user query
          pure (either (const Nothing) Just result)
        Just user -> withCurrentAuthSession user query
  outcome <- liftIO (try (runSqlPool transaction pool))
  case outcome of
    Left (err :: SqlError)
      | sqlState err == "P0001" -> throwError err409 { errBody = BL.fromStrict (sqlErrorMsg err) }
      | sqlState err == "23505" -> throwError err409 { errBody = "Ya existe un registro para esta solicitud." }
      | sqlState err `elem` ["23514","23503","23502","22P02","22001","22007","22008","22003","22023"] ->
          throwError err400 { errBody = "Revisa los datos del formulario." }
      | otherwise -> throwError err503
    Right Nothing -> throwError err401
    Right (Just [Single (Just raw)]) -> maybe (throwError err500) pure (decodeStrict' (TE.encodeUtf8 raw))
    Right _ -> throwError err404
