{-# LANGUAGE OverloadedStrings #-}

module TDF.Auth.SessionUser (requireSessionUser) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Database.Persist.Sql (runSqlPool)
import Servant
import TDF.Auth (AuthedUser, extractTokenFromHeaders, loadAuthedUser)
import TDF.Config (AppConfig)
import TDF.DB (ConnectionPool, Env)

requireSessionUser
  :: AppConfig
  -> ConnectionPool
  -> Maybe Text
  -> Maybe Text
  -> ReaderT Env Handler AuthedUser
requireSessionUser cfg pool mAuthorizationHeader mCookieHeader = do
  token <-
    either
      (\message -> throwError err401 { errBody = BL.fromStrict (TE.encodeUtf8 message) })
      pure
      (extractTokenFromHeaders cfg mAuthorizationHeader mCookieHeader)
  mUser <- liftIO $ flip runSqlPool pool (loadAuthedUser token)
  maybe (throwError err401 { errBody = "Invalid or inactive session token" }) pure mUser
