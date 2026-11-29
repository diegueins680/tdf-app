{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module TDF.Commerce.ProviderEventWorker
  ( ProviderEventWorkerStats(..)
  , providerEventWorkerTick
  , providerEventWorkerIterationWith
  , startProviderEventWorker
  , validateStoredPaypalEvent
  ) where

import           Control.Concurrent (forkIO, threadDelay)
import           Control.Exception.Safe (tryAny)
import           Control.Monad (foldM, forever, void, when)
import           Data.Foldable (for_)
import qualified Data.ByteString.Lazy as BL
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (UTCTime, getCurrentTime)
import           Database.Persist.Sql
  ( ConnectionPool, Single(..), SqlPersistT, rawSql, runSqlPool )
import           System.Environment (lookupEnv)
import           System.IO (hPutStrLn, stderr)

import qualified TDF.Commerce.CheckoutStore as Checkout
import qualified TDF.Commerce.ProviderEventStore as ProviderEvent
import qualified TDF.Commerce.ProviderExecutionStore as Execution
import qualified TDF.Commerce.ProviderReconciliation as Reconciliation
import           TDF.DB (Env(..))
import           TDF.Commerce.PaypalWebhook
  ( PaypalEventProcessResult(..)
  , PaypalWebhookEnvelope(..)
  , parsePaypalWebhookEnvelope
  , paypalWebhookResourceId
  , processPaypalWebhookEventIO
  )

data ProviderEventWorkerStats = ProviderEventWorkerStats
  { pewClaimed      :: Int
  , pewProcessed    :: Int
  , pewIgnored      :: Int
  , pewRetried      :: Int
  , pewDeadLettered :: Int
  } deriving (Eq, Show)

emptyStats :: ProviderEventWorkerStats
emptyStats = ProviderEventWorkerStats 0 0 0 0 0

startProviderEventWorker :: Env -> IO ()
startProviderEventWorker env = do
  rawKey <- lookupEnv "COMMERCE_EVENT_ENCRYPTION_KEY"
  case validateEncryptionKey (T.pack <$> rawKey) of
    Left _ -> void $ tryAny $ hPutStrLn stderr
      ("{\"component\":\"provider-event-worker\",\"level\":\"warning\","
        <> "\"message\":\"worker disabled: COMMERCE_EVENT_ENCRYPTION_KEY is missing or invalid\"}")
    Right encryptionKey -> void (forkIO (workerLoop env encryptionKey))

workerLoop :: Env -> Text -> IO ()
workerLoop env encryptionKey = forever $ do
  providerEventWorkerIterationWith (providerEventWorkerTick env encryptionKey)
    (hPutStrLn stderr) putStrLn
  threadDelay (5 * 1000000)

-- The loop and tests share this single-iteration exception/logging boundary.
providerEventWorkerIterationWith
  :: IO ProviderEventWorkerStats -> (String -> IO ()) -> (String -> IO ()) -> IO ()
providerEventWorkerIterationWith tick logError logInfo = do
  result <- tryAny tick
  case result of
    -- Exception text can contain credentials, SQL parameters or provider payloads.
    -- Diagnostics must neither render it nor repeat a tick when its sink fails.
    Left _ -> void $ tryAny $ logError
      ("{\"component\":\"provider-event-worker\",\"level\":\"error\","
        <> "\"message\":\"tick failed\"}")
    Right stats
      | stats /= emptyStats ->
          void $ tryAny $ logInfo
            ("{\"component\":\"provider-event-worker\",\"level\":\"info\",\"claimed\":"
              <> show (pewClaimed stats)
              <> ",\"processed\":" <> show (pewProcessed stats)
              <> ",\"ignored\":" <> show (pewIgnored stats)
              <> ",\"retried\":" <> show (pewRetried stats)
              <> ",\"deadLettered\":" <> show (pewDeadLettered stats) <> "}")
      | otherwise -> pure ()

providerEventWorkerTick :: Env -> Text -> IO ProviderEventWorkerStats
providerEventWorkerTick env@Env{envPool} encryptionKey = do
  installed <- runSqlPool providerEventInboxInstalled envPool
  if not installed
    then pure emptyStats
    else do
      now <- getCurrentTime
      references <- runSqlPool
        (ProviderEvent.listDueProviderEventReferences now 50) envPool
      foldM (processReference env encryptionKey) emptyStats references

processReference
  :: Env
  -> Text
  -> ProviderEventWorkerStats
  -> ProviderEvent.ProviderEventReference
  -> IO ProviderEventWorkerStats
processReference env@Env{envPool} encryptionKey stats eventRef = do
  now <- getCurrentTime
  claim <- runSqlPool (ProviderEvent.claimProviderEvent eventRef now) envPool
  case claim of
    ProviderEvent.ProviderEventAlreadyHandled _ -> pure stats
    ProviderEvent.ProviderEventBusy -> pure stats
    ProviderEvent.ProviderEventClaimed attemptCount -> do
      let claimedStats = stats { pewClaimed = pewClaimed stats + 1 }
      loaded <- tryAny $ runSqlPool
        (ProviderEvent.loadProviderEventPayload eventRef encryptionKey) envPool
      case loaded of
        Left _ -> markRetry envPool eventRef attemptCount
          "Provider event payload decryption failed" Nothing now claimedStats
        Right (Left summary) -> do
          runSqlPool
            (ProviderEvent.markProviderEventDeadLetter
              eventRef attemptCount Nothing Nothing Nothing summary now) envPool
          pure claimedStats
            { pewDeadLettered = pewDeadLettered claimedStats + 1 }
        Right (Right payload) -> case ProviderEvent.pepProvider payload of
          "paypal" -> processPaypalPayload env envPool eventRef attemptCount
            now claimedStats payload
          "placetopay" -> processHostedPayload env envPool eventRef attemptCount
            now claimedStats payload
          "payphone" -> processHostedPayload env envPool eventRef attemptCount
            now claimedStats payload
          _ -> do
            runSqlPool
              (ProviderEvent.markProviderEventDeadLetter eventRef attemptCount Nothing Nothing Nothing
                "Unsupported provider event" now) envPool
            pure claimedStats
              { pewDeadLettered = pewDeadLettered claimedStats + 1 }

processPaypalPayload
  :: Env
  -> ConnectionPool
  -> ProviderEvent.ProviderEventReference
  -> Int
  -> UTCTime
  -> ProviderEventWorkerStats
  -> ProviderEvent.ProviderEventPayload
  -> IO ProviderEventWorkerStats
processPaypalPayload env envPool eventRef attemptCount now stats payload =
  case validateStoredPaypalEvent payload of
    Left summary -> do
      runSqlPool
        (ProviderEvent.markProviderEventDeadLetter
          eventRef attemptCount Nothing Nothing Nothing summary now) envPool
      pure stats { pewDeadLettered = pewDeadLettered stats + 1 }
    Right (environment, envelope) -> do
      processed <- tryAny $ processPaypalWebhookEventIO
        env environment (ProviderEvent.pepMerchantRef payload) envelope now
      case processed of
        Left _ -> markRetry envPool eventRef attemptCount
          "Provider event processing failed" Nothing now stats
        Right outcome ->
          applyOutcome envPool eventRef attemptCount now stats outcome

processHostedPayload
  :: Env
  -> ConnectionPool
  -> ProviderEvent.ProviderEventReference
  -> Int
  -> UTCTime
  -> ProviderEventWorkerStats
  -> ProviderEvent.ProviderEventPayload
  -> IO ProviderEventWorkerStats
processHostedPayload env envPool eventRef attemptCount now stats payload = do
  processed <- tryAny (Reconciliation.processProviderEventIO env payload now)
  case processed of
    Left _ -> markRetry envPool eventRef attemptCount
      "Hosted provider reconciliation failed" Nothing now stats
    Right Reconciliation.ProviderReconciliationResult{..} ->
      case prrDisposition of
        Reconciliation.ReconciliationProcessed -> do
          runSqlPool
            (ProviderEvent.markProviderEventProcessed eventRef attemptCount
              prrCheckoutId prrAttemptId Nothing now) envPool
          pure stats { pewProcessed = pewProcessed stats + 1 }
        Reconciliation.ReconciliationRetry
          -- Waiting for the shared query budget is rescheduled one window
          -- ahead. At the attempt limit it takes the ordinary path, which
          -- ends the event and records its review.
          | prrBudgetDeferred && attemptCount < ProviderEvent.maxProviderEventAttempts -> do
              runSqlPool
                (ProviderEvent.markProviderEventDeferred eventRef attemptCount prrSummary now)
                envPool
              pure stats { pewRetried = pewRetried stats + 1 }
          | otherwise ->
              markRetry envPool eventRef attemptCount prrSummary prrReview now stats
        Reconciliation.ReconciliationDeadLetter -> do
          runSqlPool
            (do
              ProviderEvent.markProviderEventDeadLetter eventRef attemptCount
                prrCheckoutId prrAttemptId Nothing prrSummary now
              for_ prrReview $ \payment ->
                Reconciliation.recordDeadLetterReview eventRef attemptCount payment now)
            envPool
          pure stats { pewDeadLettered = pewDeadLettered stats + 1 }

applyOutcome
  :: ConnectionPool
  -> ProviderEvent.ProviderEventReference
  -> Int
  -> UTCTime
  -> ProviderEventWorkerStats
  -> PaypalEventProcessResult
  -> IO ProviderEventWorkerStats
applyOutcome envPool eventRef attemptCount now stats outcome =
  case outcome of
    PaypalEventProcessed checkoutId attemptId refundId -> do
      runSqlPool
        (ProviderEvent.markProviderEventProcessed
          eventRef attemptCount checkoutId attemptId refundId now) envPool
      pure stats { pewProcessed = pewProcessed stats + 1 }
    PaypalEventIgnored -> do
      runSqlPool
        (ProviderEvent.markProviderEventIgnored
          eventRef attemptCount Nothing Nothing Nothing now) envPool
      pure stats { pewIgnored = pewIgnored stats + 1 }
    PaypalEventPermanentFailure summary checkoutId attemptId refundId -> do
      runSqlPool
        (ProviderEvent.markProviderEventDeadLetter
          eventRef attemptCount checkoutId attemptId refundId summary now) envPool
      pure stats { pewDeadLettered = pewDeadLettered stats + 1 }
    PaypalEventRetry summary ->
      markRetry envPool eventRef attemptCount summary Nothing now stats

markRetry
  :: ConnectionPool
  -> ProviderEvent.ProviderEventReference
  -> Int
  -> Text
  -> Maybe Execution.BoundProviderPayment
  -> UTCTime
  -> ProviderEventWorkerStats
  -> IO ProviderEventWorkerStats
markRetry envPool eventRef attemptCount summary review now stats = do
  -- The last retry turns the event into a dead letter; a bound payment then
  -- gets its reconciliation exception in the same transaction.
  exhausted <- runSqlPool
    (do
      exhausted <- ProviderEvent.markProviderEventRetry eventRef attemptCount summary now
      when exhausted $
        for_ review $ \payment ->
          Reconciliation.recordDeadLetterReview eventRef attemptCount payment now
      pure exhausted)
    envPool
  pure $ if exhausted
    then stats { pewDeadLettered = pewDeadLettered stats + 1 }
    else stats { pewRetried = pewRetried stats + 1 }

validateStoredPaypalEvent
  :: ProviderEvent.ProviderEventPayload
  -> Either Text (Checkout.CheckoutEnvironment, PaypalWebhookEnvelope)
validateStoredPaypalEvent ProviderEvent.ProviderEventPayload{..} = do
  if pepProvider == "paypal"
    then pure ()
    else Left "Unsupported provider event was routed to the PayPal worker"
  if pepEvidenceType == "signature_verified" && pepSignatureVerified
    then pure ()
    else Left "Stored PayPal event lacks verified signature evidence"
  environment <- case pepEnvironment of
    "sandbox" -> Right Checkout.CheckoutSandbox
    "production" -> Right Checkout.CheckoutProduction
    _ -> Left "Stored provider event environment is invalid"
  envelope <- parsePaypalWebhookEnvelope (BL.fromStrict pepRawPayload)
  if pweEventId envelope == pepProviderEventId
      && pweEventType envelope == pepEventType
      && Just (pweCreatedAt envelope) == pepProviderCreatedAt
      && paypalWebhookResourceId envelope == pepProviderResourceId
    then Right (environment, envelope)
    else Left "Stored provider event metadata does not match its immutable payload"

providerEventInboxInstalled :: SqlPersistT IO Bool
providerEventInboxInstalled = do
  rows <- rawSql
    "SELECT to_regclass('commerce_provider_event_inbox') IS NOT NULL" []
      :: SqlPersistT IO [Single Bool]
  pure (rows == [Single True])

validateEncryptionKey :: Maybe Text -> Either Text Text
validateEncryptionKey mRawKey = do
  key <- maybe (Left "worker disabled: COMMERCE_EVENT_ENCRYPTION_KEY is not configured")
    (Right . T.strip) mRawKey
  if T.length key >= 32 && T.length key <= 256
      && T.all (\character -> character >= '!' && character <= '~') key
    then Right key
    else Left "worker disabled: COMMERCE_EVENT_ENCRYPTION_KEY is invalid"
