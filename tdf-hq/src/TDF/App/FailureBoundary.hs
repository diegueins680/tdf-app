{-# LANGUAGE OverloadedStrings #-}
module TDF.App.FailureBoundary
  ( requestExceptionBoundary, reportUnhandledException, internalErrorResponse
  , bestEffortActivity, fixedFailure, bestEffortHandler, optionalHandler
  ) where

import Control.Exception (SomeException, SomeAsyncException, displayException, fromException, throwIO)
import qualified Control.Exception.Safe as Safe
import Control.Monad (void, when)
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.IORef (newIORef, readIORef, atomicModifyIORef')
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types (mkStatus, status500)
import Network.Wai (Middleware, Response, responseLBS)
import Servant.Server (Handler, ServerError (..), runHandler)

internalErrorResponse :: Response
internalErrorResponse = responseLBS status500
  [("Content-Type", "text/plain; charset=utf-8")] "Internal server error"

-- Never render an exception or request: these can contain SQL values, bearer
-- credentials or private URLs. Logging failure must not replace the response.
reportUnhandledException :: (Text -> IO ()) -> SomeException -> IO ()
reportUnhandledException logger exception =
  case fromException exception :: Maybe SomeAsyncException of
    Just _ -> pure ()
    Nothing -> void $ Safe.tryAny (logger "[HTTP] Unhandled request failure")

requestExceptionBoundary :: (Text -> IO ()) -> Middleware
requestExceptionBoundary logger next request send = do
  responseStarted <- newIORef False
  let sendOnce response = do
        alreadyStarted <- atomicModifyIORef' responseStarted (\started -> (True, started))
        when alreadyStarted (throwIO (userError "Response delivery already started"))
        send response
      failed exception = do
        started <- readIORef responseStarted
        if started then throwIO exception else
          case fromException exception :: Maybe ServerError of
            -- servant-server 0.20's runHandler does not catch a ServerError
            -- thrown with throwIO (only throwError), so a refusal raised
            -- inside IO would otherwise collapse into the generic 500. The
            -- error is the handler's own response, never arbitrary text.
            Just serverErr -> sendOnce (serverErrorResponse serverErr)
            Nothing -> do
              reportUnhandledException logger exception
              sendOnce internalErrorResponse
  Safe.handleAny failed (next request sendOnce)

-- | The response servant itself would send for a ServerError raised with
-- throwError: the authored status, headers and body.
serverErrorResponse :: ServerError -> Response
serverErrorResponse err =
  responseLBS (mkStatus (errHTTPCode err) (errReasonPhrase' err)) (errHeaders err) (errBody err)
  where errReasonPhrase' = encodeReason . errReasonPhrase
        encodeReason = TE.encodeUtf8 . T.pack

bestEffortActivity :: (Text -> IO ()) -> IO () -> IO ()
bestEffortActivity logger action = Safe.handleAny
  (\_ -> void $ Safe.tryAny (logger "[Auth][Activity] Audit persistence failed")) action

-- Labels are static identifiers selected by the caller, never exception text.
fixedFailure :: Text -> IO a -> IO (Either Text a)
fixedFailure label action = either (const (Left label)) Right <$> Safe.tryAny action

-- | Run work whose caller has already committed its outcome, so it must never
-- fail that caller. A ServerError (by HTTP code) or a synchronous exception
-- (as text) is passed to the reporter and dropped; asynchronous exceptions
-- propagate. Servant's catchError alone would miss what runSqlPool throws.
bestEffortHandler :: (String -> IO ()) -> env -> ReaderT env Handler () -> IO ()
bestEffortHandler report env action = do
  outcome <- Safe.tryAny (runHandler (runReaderT action env))
  case outcome of
    Right (Right ()) -> pure ()
    Right (Left serverError) -> report (show (errHTTPCode serverError))
    Left exception -> report (displayException exception)

-- | An optional lookup inside such work: any ServerError or synchronous
-- exception yields Nothing; asynchronous exceptions propagate.
optionalHandler :: env -> ReaderT env Handler (Maybe a) -> IO (Maybe a)
optionalHandler env action =
  either (const Nothing) (either (const Nothing) id) <$> Safe.tryAny (runHandler (runReaderT action env))
