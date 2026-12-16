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
        principal = [key, PersistInt64 (fromSqlKey (auPartyId user)), PersistBool (hasStrictAdminAccess user)]
        desk = addHeader ("private, no-store" :: Text) <$> runQuery (Just user) "SELECT music_contest_desk(?,?,?)::text" principal
        change action body = runQuery (Just user) "SELECT music_contest_act(?,?,?,?,?::jsonb)::text"
          (principal ++ [PersistText action, PersistText (TE.decodeUtf8 (BL.toStrict (encode body)))])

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
