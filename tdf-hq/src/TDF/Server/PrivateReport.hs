{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module TDF.Server.PrivateReport (currentPrivateReport) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict', withObject, (.:))
import qualified Data.ByteString as StrictBytes
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Database.Persist (get)
import Database.Persist.Sql (fromSqlKey, runSqlPool)
import Servant
import System.IO.Error (tryIOError)
import TDF.Auth (AuthedUser (..), isInteractiveSessionLabel, withCurrentAuthSession)
import TDF.Auth.SessionUser (requireSessionUser)
import TDF.DB (Env (..))
import TDF.Models (apiTokenLabel)

-- Provisioned on the private uploads volume, outside the static assets root.
-- Both reader IDs and the report travel together when the operator updates it.
data PrivateAccountReport = PrivateAccountReport (Int64, Int64) Value

instance FromJSON PrivateAccountReport where
  parseJSON = withObject "PrivateAccountReport" $ \doc ->
    PrivateAccountReport <$> doc .: "readers" <*> doc .: "report"

currentPrivateReport
  :: Maybe Text -> Maybe Text -> ReaderT Env Handler (Headers '[Header "Cache-Control" Text] Value)
currentPrivateReport authorization cookie = do
  Env pool cfg <- ask
  user <- requireSessionUser cfg pool authorization cookie
  let noStore err = err { errHeaders = [("Cache-Control", "private, no-store")] }
      unavailable = noStore err503
      readReport = do
        loaded <- tryIOError (StrictBytes.readFile "uploads/private-reports/esteban-munoz.json")
        pure $ case loaded of
          Right bytes | Right (PrivateAccountReport (first, second) payload) <- eitherDecodeStrict' bytes
            , first > 0 && second > 0 && first /= second ->
                if fromSqlKey (auPartyId user) `elem` [first, second]
                  then Right payload else Left (noStore err404)
          _ -> Left unavailable
  result <- liftIO $ flip runSqlPool pool $ withCurrentAuthSession user $ do
    token <- maybe (pure Nothing) get (auApiTokenId user)
    if maybe False (isInteractiveSessionLabel . apiTokenLabel) token
      then liftIO readReport
      else pure (Left (noStore err404))
  either throwError (pure . addHeader ("private, no-store" :: Text))
    (fromMaybe (Left (noStore err401)) result)
