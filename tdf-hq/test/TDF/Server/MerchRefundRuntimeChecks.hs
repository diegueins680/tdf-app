{-# LANGUAGE OverloadedStrings #-}

-- | MKT-MERCH-FEE-001, MKT-MERCH-REFUND-EXEC-001 on PostgreSQL, with PayPal
-- answered by canned bytes on the wire: no provider is contacted and no funds
-- move. Run by "TDF.Server.MerchRuntimeSpec" inside its disposable database,
-- on store orders that spec paid through the real settlement path.
module TDF.Server.MerchRefundRuntimeChecks (runRefundAndFeeChecks) where

import qualified Codec.Picture as Picture
import           Control.Concurrent (forkIO, threadDelay)
import           Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import           Control.Exception (SomeException, bracket, bracket_, try)
import           Control.Monad (forM_, unless, void)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (runReaderT)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as BS
import           Data.IORef (atomicModifyIORef', newIORef, readIORef)
import           Data.Int (Int64)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (getCurrentTime)
import           Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (ConnectionPool, Single(..), SqlPersistT, rawExecute, rawSql, runSqlPool)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Types as HTTPTypes
import           Servant (ServerError(..), (:<|>)(..))
import           Servant.Multipart (FileData(..))
import           Servant.Server (runHandler)
import           System.Directory (doesDirectoryExist, listDirectory)
import           System.Environment (getEnvironment, lookupEnv, setEnv, unsetEnv)
import           System.FilePath ((</>))
import           System.IO.Temp (withSystemTempDirectory)

import           TDF.API.Merch (MerchPaypalCaptureRequest(..), MerchProcessorFeeRequest(..), MerchRefundEvidenceForm(..), MerchRefundProviderReferenceRequest(..))
import           TDF.Auth (AuthedUser, loadAuthedUser)
import           TDF.Config (AppConfig)
import qualified TDF.Commerce.CheckoutStore as Checkout
import qualified TDF.Commerce.PaypalWebhook as PaypalWebhook
import qualified TDF.Commerce.ProviderAdapter.Http as Http
import qualified TDF.Commerce.RefundStore as Refund
import           TDF.DB (Env(..))
import           TDF.Internationalization (formatMinorUnitsDecimal)
import           TDF.Server.MerchProviderPayments (capturePaypalOrderWith)
import           TDF.Server.MerchRefundExecution (merchRefundExecutionServerWithManager)

merchant :: Text
merchant = "runtime-paypal-merchant"

check :: Bool -> String -> IO ()
check condition message = unless condition (fail ("Refund and processor cost checks: " <> message))

-- | One HTTP 200 JSON answer as PayPal would put it on the wire.
wire :: Text -> BS.ByteString
wire value = let body = BS.pack (T.unpack value) in
  "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
    <> BS.pack (show (BS.length body)) <> "\r\n\r\n" <> body

tokenAnswer, serverError :: BS.ByteString
tokenAnswer = wire "{\"access_token\":\"synthetic-token\",\"token_type\":\"Bearer\"}"
serverError = "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 2\r\n\r\n{}"

-- | An HTTP manager whose every connection answers with the given bytes, in
-- order, and records what was written to it. Nothing leaves the process.
withWire :: [BS.ByteString] -> (HC.Manager -> IO Text -> IO a) -> IO a
withWire chunks action = do
  remaining <- newIORef chunks
  writes <- newIORef ([] :: [BS.ByteString])
  let reader = atomicModifyIORef' remaining $ \current -> case current of
        [] -> ([], BS.empty)
        part : rest -> (rest, part)
      connect _ _ _ = HC.makeConnection reader
        (\bytes -> atomicModifyIORef' writes (\old -> (bytes : old, ()))) (pure ())
      settings = HC.managerSetProxy HC.noProxy Http.providerManagerSettings
        { HC.managerTlsConnection = pure connect, HC.managerRawConnection = pure connect }
  bracket (HC.newManager settings) HC.closeManager $ \manager ->
    action manager (T.pack . BS.unpack . BS.concat . reverse <$> readIORef writes)

withPaypalConfig :: IO a -> IO a
withPaypalConfig action = do
  prior <- getEnvironment
  let settings =
        [ ("PAYPAL_ENV", "sandbox"), ("PAYPAL_MERCHANT_ID", T.unpack merchant)
        , ("PAYPAL_CLIENT_ID", "synthetic-client"), ("PAYPAL_CLIENT_SECRET", "synthetic-secret")
        , ("PAYPAL_REFUND_RECONCILIATION_ENABLED", "true") ]
      restore (key, _) = maybe (unsetEnv key) (setEnv key) (lookup key prior)
  bracket_ (mapM_ (uncurry setEnv) settings) (mapM_ restore settings) action

sendRefunds, readRefunds :: Text -> Int
sendRefunds = T.count "/refund HTTP"
readRefunds = T.count "GET /v2/payments/refunds/"

uuid :: Text -> UUID.UUID
uuid value = maybe (error "Invalid synthetic UUID") id (UUID.fromText value)

textAt :: Text -> Aeson.Value -> Maybe Text
textAt key (Aeson.Object value) = case KeyMap.lookup (AesonKey.fromText key) value of
  Just (Aeson.String result) -> Just result
  _ -> Nothing
textAt _ _ = Nothing

boolAt :: Text -> Aeson.Value -> Maybe Bool
boolAt key (Aeson.Object value) = case KeyMap.lookup (AesonKey.fromText key) value of
  Just (Aeson.Bool result) -> Just result
  _ -> Nothing
boolAt _ _ = Nothing

-- | The checks. @paypalOrder@ and @datafastOrder@ are paid store orders;
-- @awaitingOrder@ waits for payment and holds the bound PayPal order
-- @awaitingPaypalOrder@. @port@ serves the real API.
runRefundAndFeeChecks :: ConnectionPool -> AppConfig -> Int -> Text -> Text -> Text -> Text -> IO ()
runRefundAndFeeChecks pool config port paypalOrder datafastOrder awaitingOrder awaitingPaypalOrder = do
  let env = Env pool config
      sql :: SqlPersistT IO a -> IO a
      sql action = runSqlPool action pool
      one :: Text -> [PersistValue] -> IO Text
      one statement params = do
        rows <- sql (rawSql statement params :: SqlPersistT IO [Single Text])
        case rows of
          [Single value] -> pure value
          _ -> fail ("Refund and processor cost checks: expected one row from: " <> T.unpack statement)
      feeState order = one
        "SELECT processor_fee_status||':'||processor_fee_minor||':'||seller_net_minor||':'||\
        \ (SELECT count(*) FROM merch_order_processor_fee entry WHERE entry.order_id=placed.id)\
        \ FROM merch_order placed WHERE id=?::uuid" [PersistText order]
      netBeforeFee order = one
        "SELECT (product_subtotal_minor-discount_minor+shipping_minor+tax_minor-tdf_commission_minor)::text\
        \ FROM merch_order WHERE id=?::uuid" [PersistText order]
      status result = either errHTTPCode (const 200) result
      -- The statement fails in the database (a guard trigger or a constraint).
      refusedByDatabase :: Text -> [PersistValue] -> IO Bool
      refusedByDatabase statement params = do
        outcome <- try (sql (rawExecute statement params)) :: IO (Either SomeException ())
        pure (either (const True) (const False) outcome)
  requester <- sql (loadAuthedUser "runtime-admin-token") >>= maybe (fail "Synthetic requester is missing") pure
  reviewer <- sql (loadAuthedUser "runtime-independent-admin-token") >>= maybe (fail "Synthetic reviewer is missing") pure
  http <- HC.newManager HC.defaultManagerSettings
  let api :: BS.ByteString -> BS.ByteString -> String -> [HTTPTypes.Header] -> Aeson.Value -> IO (Int, Aeson.Value)
      api method token path headers body = do
        base <- HC.parseRequest ("http://127.0.0.1:" <> show port <> path)
        response <- HC.httpLbs base
          { HC.method = method
          , HC.requestHeaders = [("Accept", "application/json"), ("Content-Type", "application/json")
              , ("Authorization", "Bearer " <> token)] <> headers
          , HC.requestBody = HC.RequestBodyLBS (Aeson.encode body)
          , HC.checkResponse = \_ _ -> pure ()
          } http
        pure ( HTTPTypes.statusCode (HC.responseStatus response)
             , either (const Aeson.Null) id (Aeson.eitherDecode (HC.responseBody response) :: Either String Aeson.Value) )
      execution manager user refund =
        let fee :<|> execute :<|> reconcile :<|> reference :<|> _evidence = merchRefundExecutionServerWithManager manager user
        in ( \order request -> runHandler (runReaderT (fee (uuid order) request) env)
           , runHandler (runReaderT (execute (uuid refund)) env)
           , runHandler (runReaderT (reconcile (uuid refund)) env)
           , \providerRefund -> runHandler (runReaderT (reference (uuid refund) (MerchRefundProviderReferenceRequest providerRefund)) env) )
      executeAs manager user refund = let (_, run, _, _) = execution manager user refund in run
      receiptAs user refund key form = withWire [] $ \manager _ ->
        let _ :<|> _ :<|> _ :<|> _ :<|> evidence = merchRefundExecutionServerWithManager manager user
        in runHandler (runReaderT (evidence (uuid refund) (Just key) form) env)
      -- What an administrator loses while a request of theirs is in flight:
      -- the session, or the role. Both are put back afterwards.
      whileSessionRevoked token = bracket_
        (sql (rawExecute "UPDATE api_token SET active=FALSE WHERE token=?" [PersistText token]))
        (sql (rawExecute "UPDATE api_token SET active=TRUE WHERE token=?" [PersistText token]))
      whileRoleRevoked party = bracket_
        (sql (rawExecute "UPDATE party_security_role SET active=FALSE WHERE party_id=?" [PersistInt64 party]))
        (sql (rawExecute "UPDATE party_security_role SET active=TRUE WHERE party_id=?" [PersistInt64 party]))
      reconcileAs manager user refund = let (_, _, run, _) = execution manager user refund in run
      referenceAs manager user refund providerRefund = let (_, _, _, run) = execution manager user refund in run providerRefund
      recordFeeAs :: AuthedUser -> Text -> Int64 -> Text -> IO Int
      recordFeeAs user order amount evidence = withWire [] $ \manager _ ->
        let (run, _, _, _) = execution manager user "00000000-0000-4000-8000-000000000000"
        in status <$> run order (MerchProcessorFeeRequest amount evidence Nothing)

  -- -------------------------------------------------------------------------
  -- The processor's cost
  -- -------------------------------------------------------------------------
  -- Both orders were paid without their provider saying what it charged.
  paypalNet <- netBeforeFee paypalOrder
  feeState paypalOrder >>= \state -> check (state == "unknown:0:" <> paypalNet <> ":0")
    ("an order paid without a reported cost is not unknown: " <> T.unpack state)

  -- PayPal's answer to the capture carries its fee: it is recorded as reported.
  [(Single awaitingTotal, Single tokenHash)] <- sql (rawSql
    "SELECT total_minor,lookup_token_hash FROM merch_order WHERE id=?::uuid" [PersistText awaitingOrder]
    :: SqlPersistT IO [(Single Int64, Single Text)])
  awaitingNet <- netBeforeFee awaitingOrder
  let captured = wire (T.concat
        [ "{\"id\":\"", awaitingPaypalOrder, "\",\"status\":\"COMPLETED\",\"purchase_units\":[{\"custom_id\":\"", awaitingOrder
        , "\",\"payee\":{\"merchant_id\":\"", merchant, "\"},\"payments\":{\"captures\":[{\"id\":\"RUNTIME-FEE-CAPTURE-1\",\"status\":\"COMPLETED\","
        , "\"amount\":{\"currency_code\":\"USD\",\"value\":\"", formatMinorUnitsDecimal "USD" (fromIntegral awaitingTotal), "\"},"
        , "\"seller_receivable_breakdown\":{\"paypal_fee\":{\"currency_code\":\"USD\",\"value\":\"2.17\"}}}]}}]}" ])
      capture manager = runHandler (runReaderT
        (capturePaypalOrderWith manager (uuid awaitingOrder) tokenHash (MerchPaypalCaptureRequest awaitingPaypalOrder)) env)
  withPaypalConfig $ withWire [tokenAnswer, captured] $ \manager _ -> do
    result <- capture manager
    check (status result == 200) ("the PayPal capture was refused with HTTP " <> show (status result))
  let reportedState = "provider_reported:217:" <> T.pack (show ((read (T.unpack awaitingNet) :: Int64) - 217)) <> ":1"
  feeState awaitingOrder >>= \state -> check (state == reportedState)
    ("the fee PayPal reported on capture was not recorded once: " <> T.unpack state)
  one "SELECT provider||':'||provider_reference FROM merch_order_processor_fee WHERE order_id=?::uuid" [PersistText awaitingOrder]
    >>= \source -> check (source == "paypal:RUNTIME-FEE-CAPTURE-1") "the reported fee does not name its capture"
  -- Asking again for a paid order contacts nobody and records nothing more.
  withPaypalConfig $ withWire [] $ \manager written -> do
    result <- capture manager
    requests <- written
    check (status result == 200 && T.null requests) "confirming a paid order again contacted PayPal"
  feeState awaitingOrder >>= \state -> check (state == reportedState) "a repeated confirmation changed the recorded fee"
  -- A cost the payment method reported is not edited by hand.
  recordFeeAs requester awaitingOrder 100 "STATEMENT-2026-12" >>= \code ->
    check (code == 409) ("a provider-reported cost was edited by hand: HTTP " <> show code)

  -- Staff record the cost of the Datafast order from the statement, and can
  -- correct it until the order enters a settlement.
  datafastNet <- (\value -> read (T.unpack value) :: Int64) <$> netBeforeFee datafastOrder
  recordFeeAs requester datafastOrder (-1) "STATEMENT-2026-12" >>= \code -> check (code == 400) "a negative cost was accepted"
  recordFeeAs requester datafastOrder 100 "x" >>= \code -> check (code == 400) "a cost without its evidence reference was accepted"
  recordFeeAs requester datafastOrder (datafastNet + 1) "STATEMENT-2026-12" >>= \code ->
    check (code == 409) "a cost above what the seller is owed was accepted"
  recordFeeAs requester datafastOrder 150 "STATEMENT-2026-12" >>= \code -> check (code == 200) "staff could not record the cost"
  recordFeeAs requester datafastOrder 150 "STATEMENT-2026-12" >>= \code -> check (code == 200) "recording the same cost again failed"
  feeState datafastOrder >>= \state -> check (state == "staff_recorded:150:" <> T.pack (show (datafastNet - 150)) <> ":1")
    ("the recorded cost is not one ledger row and a lower seller net: " <> T.unpack state)
  recordFeeAs reviewer datafastOrder 120 "STATEMENT-2026-12-CORRECTED" >>= \code -> check (code == 200) "staff could not correct the cost"
  feeState datafastOrder >>= \state -> check (state == "staff_recorded:120:" <> T.pack (show (datafastNet - 120)) <> ":2")
    ("the corrected cost did not add a ledger row: " <> T.unpack state)
  one "SELECT previous_status||':'||previous_amount_minor FROM merch_order_processor_fee WHERE order_id=?::uuid ORDER BY seq DESC LIMIT 1"
    [PersistText datafastOrder] >>= \previous -> check (previous == "staff_recorded:150") "the correction does not say what it replaced"
  -- Nothing but the ledger changes an order's cost, and the ledger is append-only.
  forM_
    [ ("UPDATE merch_order SET processor_fee_minor=1 WHERE id=?::uuid", [PersistText datafastOrder])
    , ("UPDATE merch_order SET processor_fee_status='no_fee',processor_fee_minor=0 WHERE id=?::uuid", [PersistText paypalOrder])
    , ("UPDATE merch_order_processor_fee SET amount_minor=1 WHERE order_id=?::uuid", [PersistText datafastOrder])
    , ("DELETE FROM merch_order_processor_fee WHERE order_id=?::uuid", [PersistText datafastOrder])
    ] $ \(statement, params) -> do
      refused <- refusedByDatabase statement params
      check refused ("the database accepted: " <> T.unpack statement)

  -- -------------------------------------------------------------------------
  -- Executing approved refunds of the PayPal order
  -- -------------------------------------------------------------------------
  sql $ do
    rawExecute
      "INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason)\
      \ SELECT key,true,'sandbox','Synthetic refund execution checks' FROM unnest(ARRAY['checkout.paypal.refund_reconciliation']) AS key\
      \ ON CONFLICT(flag_key,environment) DO UPDATE SET enabled=true" []
    rawExecute
      "INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason) VALUES('checkout.paypal.refunds',false,'sandbox','Synthetic refund execution checks')\
      \ ON CONFLICT(flag_key,environment) DO UPDATE SET enabled=false" []
  capture1 <- one
    "SELECT binding.provider_resource_id FROM commerce_provider_binding binding JOIN commerce_payment_attempt attempt ON attempt.id=binding.payment_attempt_id\
    \ JOIN merch_order placed ON placed.checkout_id=attempt.checkout_id WHERE placed.id=?::uuid AND binding.resource_type='capture' AND attempt.status='succeeded'"
    [PersistText paypalOrder]
  paid <- (\value -> read (T.unpack value) :: Int64) <$> one "SELECT total_minor::text FROM merch_order WHERE id=?::uuid" [PersistText paypalOrder]
  let resetQueryBudget = sql (rawExecute "DELETE FROM commerce_provider_query_budget WHERE provider='paypal' AND environment='sandbox'" [])
      money amount = formatMinorUnitsDecimal "USD" (fromIntegral (amount :: Int64))
      sent providerRefund amount = wire (T.concat
        [ "{\"id\":\"", providerRefund, "\",\"status\":\"COMPLETED\",\"amount\":{\"value\":\"", money amount, "\",\"currency_code\":\"USD\"}}" ])
      record providerRefund providerStatus amount extra = wire (T.concat
        [ "{\"id\":\"", providerRefund, "\",\"status\":\"", providerStatus, "\",\"amount\":{\"value\":\"", money amount, "\",\"currency_code\":\"USD\"},"
        , extra
        , "\"links\":[{\"rel\":\"self\",\"method\":\"GET\",\"href\":\"https://api-m.sandbox.paypal.com/v2/payments/refunds/", providerRefund, "\"},"
        , "{\"rel\":\"up\",\"method\":\"GET\",\"href\":\"https://api-m.sandbox.paypal.com/v2/payments/captures/", capture1, "\"}]}" ])
      requestRefund :: Int -> Text -> Maybe Int64 -> IO (Int, Aeson.Value)
      requestRefund number order amount = do
        issue <- one
          "INSERT INTO merch_order_issue(order_id,opened_by_type,issue_type,status,public_message,idempotency_key,request_sha256)\
          \ VALUES(?::uuid,'buyer','refund','staff_review','Synthetic refund case for the execution checks.',?,encode(digest(?,'sha256'),'hex'))\
          \ ON CONFLICT DO NOTHING RETURNING id::text"
          [PersistText order, PersistText ("runtime-refund-exec-issue-" <> T.pack (show number)), PersistText ("runtime-refund-exec-" <> T.pack (show number))]
        api "POST" "runtime-admin-token" ("/merch/admin/orders/" <> T.unpack order <> "/refunds")
          [("Idempotency-Key", BS.pack ("runtime-refund-exec-key-" <> show number))]
          (Aeson.object [ "issueId" Aeson..= issue, "amountMinor" Aeson..= amount
                        , "reasonCode" Aeson..= ("customer_request" :: Text)
                        , "note" Aeson..= ("Synthetic refund for the execution checks." :: Text) ])
      approve token refund = fst <$> api "PATCH" token ("/merch/admin/refunds/" <> T.unpack refund <> "/status") []
        (Aeson.object [ "decision" Aeson..= ("approve" :: Text), "reviewNote" Aeson..= ("Synthetic independent approval." :: Text) ])
      requested number order amount = do
        (code, body) <- requestRefund number order amount
        check (code == 201) ("refund request " <> show number <> " was refused with HTTP " <> show code <> ": " <> show body)
        maybe (fail "Refund request omitted its id") pure (textAt "id" body)
      refundState refund = one
        "SELECT refund.status||':'||coalesce(execution.state,'-')||':'||coalesce(refund.provider_refund_id,'-')||':'||coalesce(refund.failure_code,'-')\
        \ FROM commerce_refund refund LEFT JOIN merch_refund_execution execution ON execution.refund_id=refund.id WHERE refund.id=?::uuid"
        [PersistText refund]
      orderMoney = one
        "SELECT checkout.refunded_minor||':'||placed.refunded_minor||':'||placed.refund_status||':'||placed.payment_status\
        \ FROM merch_order placed JOIN commerce_checkout_session checkout ON checkout.id=placed.checkout_id WHERE placed.id=?::uuid"
        [PersistText paypalOrder]

  -- 1. Nothing is sent before a different person approves, by the requester,
  --    or while PayPal refunds are switched off.
  first <- requested 1 paypalOrder (Just 1000)
  withPaypalConfig $ withWire [tokenAnswer, sent "RUNTIME-REFUND-1" 1000] $ \manager written -> do
    unapproved <- executeAs manager reviewer first
    check (status unapproved == 409) "a refund nobody approved was executed"
    selfApproved <- approve "runtime-admin-token" first
    check (selfApproved == 409) "the requester approved their own refund"
    approved <- approve "runtime-independent-admin-token" first
    check (approved == 200) "an independent person could not approve the refund"
    byRequester <- executeAs manager requester first
    check (status byRequester == 409) "the requester executed their own refund"
    switchedOff <- executeAs manager reviewer first
    check (status switchedOff == 503) ("PayPal refunds were executed while switched off: HTTP " <> show (status switchedOff))
    requests <- written
    check (sendRefunds requests == 0) "a refund was sent to PayPal before it was allowed"
  refundState first >>= \state -> check (state == "approved:-:-:-") ("a refused execution changed the refund: " <> T.unpack state)
  sql (rawExecute "UPDATE revenue_feature_flag SET enabled=true WHERE flag_key='checkout.paypal.refunds' AND environment='sandbox'" [])

  -- An administrator whose session or role was revoked after the request was
  -- admitted (here: before PayPal's token came back) claims nothing and sends
  -- nothing. `reviewer` holds the grants captured when it was loaded.
  forM_ [ (whileSessionRevoked "runtime-independent-admin-token", 401, "session")
        , (whileRoleRevoked 900008, 403, "administrator role") ] $ \(revoked, expected, what) ->
    withPaypalConfig $ withWire [tokenAnswer, sent "RUNTIME-REFUND-1" 1000, tokenAnswer, record "RUNTIME-REFUND-1" "COMPLETED" 1000 ""]
        $ \manager written -> do
      refusedRevoked <- revoked (executeAs manager reviewer first)
      check (status refusedRevoked == (expected :: Int))
        ("a refund was executed by an administrator whose " <> what <> " was revoked meanwhile: HTTP " <> show (status refusedRevoked))
      requests <- written
      check (sendRefunds requests == 0) ("a refund was sent to PayPal after the " <> what <> " was revoked")
      refundState first >>= \state -> check (state == "approved:-:-:-")
        ("a revoked " <> what <> " still claimed the refund: " <> T.unpack state)

  -- 2. The approved refund is sent once, read back, and completes. Repeating
  --    the request sends nothing.
  resetQueryBudget
  withPaypalConfig $ withWire
      [ tokenAnswer, sent "RUNTIME-REFUND-1" 1000, tokenAnswer
      , record "RUNTIME-REFUND-1" "COMPLETED" 1000 "\"seller_payable_breakdown\":{\"paypal_fee\":{\"currency_code\":\"USD\",\"value\":\"0.34\"}}," ]
      $ \manager written -> do
    executed <- executeAs manager reviewer first
    check (fmap (textAt "status") executed == Right (Just "succeeded")
        && fmap (textAt "executionState") executed == Right (Just "succeeded"))
      ("the approved refund did not complete: " <> either (show . errBody) (show . Aeson.encode) executed)
    forM_ [1 .. 3 :: Int] $ \_ -> do
      again <- executeAs manager reviewer first
      check (status again == 200) "repeating the execution of a completed refund failed"
    byRequester <- executeAs manager requester first
    check (status byRequester == 200) "reading a completed refund was refused"
    requests <- written
    check (sendRefunds requests == 1 && readRefunds requests == 1)
      ("a completed refund was not sent and read exactly once: " <> show (sendRefunds requests, readRefunds requests))
    check (T.isInfixOf ("PayPal-Request-Id: " <> first) requests) "the refund request does not carry its idempotency key"
  refundState first >>= \state -> check (state == "succeeded:succeeded:RUNTIME-REFUND-1:-") ("unexpected completed refund: " <> T.unpack state)
  orderMoney >>= \state -> check (state == "1000:1000:partial:partially_refunded") ("the partial refund is not on the order: " <> T.unpack state)
  one "SELECT provider_fee_refunded_minor::text||':'||provider_status FROM merch_refund_execution WHERE refund_id=?::uuid" [PersistText first]
    >>= \reported -> check (reported == "34:COMPLETED") "the fee PayPal reported giving back was not recorded as reported"
  feeState paypalOrder >>= \state -> check (state == "unknown:0:" <> paypalNet <> ":0") "a refund changed the order's processor cost"
  -- PayPal's signed notice of a refund. One that staff executed from TDF is
  -- matched with the refund ledger and opens no case; one made outside TDF is
  -- an external refund for staff (checked at the end, on an order with no
  -- further refunds to request).
  let refundNotice eventId providerRefund value occurredAt = PaypalWebhook.PaypalWebhookEnvelope
        { PaypalWebhook.pweEventId = eventId
        , PaypalWebhook.pweEventType = "PAYMENT.CAPTURE.REFUNDED"
        , PaypalWebhook.pweCreatedAt = occurredAt
        , PaypalWebhook.pweResource = Aeson.object
            [ "id" Aeson..= (providerRefund :: Text)
            , "status" Aeson..= ("COMPLETED" :: Text)
            , "amount" Aeson..= Aeson.object
                [ "currency_code" Aeson..= ("USD" :: Text), "value" Aeson..= (value :: Text) ]
            , "links" Aeson..=
                [ Aeson.object
                    [ "rel" Aeson..= ("up" :: Text), "method" Aeson..= ("GET" :: Text)
                    , "href" Aeson..= ("https://api.sandbox.paypal.com/v2/payments/captures/" <> capture1) ] ]
            ]
        }
      notifyRefund eventId providerRefund value = do
        now <- getCurrentTime
        PaypalWebhook.processPaypalWebhookEventIO env Checkout.CheckoutSandbox merchant
          (refundNotice eventId providerRefund value now) now
      externalRefundCases = one
        "SELECT count(*)::text FROM commerce_reconciliation_exception WHERE exception_type='external_refund_detected'\
        \ AND provider_reference=?" [PersistText capture1]
  notifyRefund "WH-RUNTIME-REFUND-NOTICE-1" "RUNTIME-REFUND-1" "10.00" >>= \outcome ->
    check (case outcome of
        PaypalWebhook.PaypalEventProcessed (Just _) (Just _) (Just ref) -> ref == first
        _ -> False)
      ("PayPal's notice of a refund executed from TDF was not matched with it: " <> show outcome)
  externalRefundCases >>= \cases -> check (cases == "0") "a refund executed from TDF was reported as an external refund"
  one "SELECT count(*)::text FROM commerce_ledger_entry entry JOIN commerce_ledger_transaction posted ON posted.id=entry.transaction_id\
      \ WHERE posted.source_id=? AND entry.account_code='revenue.merch_order'" [PersistText first]
    >>= \entries -> check (entries == "1") ("the refund was not posted against store order revenue: " <> T.unpack entries)
  one "SELECT count(*)::text FROM merch_audit_event WHERE entity_id=? AND action IN ('refund.execution_started','refund.provider_answered','refund.succeeded')"
    [PersistText first] >>= \events -> check (events == "3") ("the execution is not fully audited: " <> T.unpack events)
  -- A completed execution never changes.
  refusedByDatabase "UPDATE merch_refund_execution SET state='executing',completed_at=NULL WHERE refund_id=?::uuid" [PersistText first]
    >>= \refused -> check refused "a completed execution was reopened"
  refusedByDatabase "UPDATE merch_refund_execution SET provider_fee_refunded_minor=0 WHERE refund_id=?::uuid" [PersistText first]
    >>= \refused -> check refused "the fee a provider reported giving back was rewritten"

  -- 3. The server stops after taking the permit: nobody knows whether PayPal
  --    was asked. A retry sends nothing. Staff find the refund in PayPal,
  --    record its ID, and PayPal's own record completes it.
  second <- requested 2 paypalOrder (Just 2000)
  approve "runtime-independent-admin-token" second >>= \code -> check (code == 200) "the second refund was not approved"
  now <- getCurrentTime
  sql $ do
    permit <- Refund.approveRefundForProcessing (Refund.RefundReference second) 900008 now
    case permit of
      Right (_, True) -> pure ()
      _ -> fail "The permit of the second refund was not taken"
    rawExecute
      "INSERT INTO merch_refund_execution(refund_id,order_id,rail,state,provider_capture_id,claimed_by,claimed_at)\
      \ VALUES(?::uuid,?::uuid,'paypal','executing',?,900008,now())"
      [PersistText second, PersistText paypalOrder, PersistText capture1]
  withPaypalConfig $ withWire [tokenAnswer, sent "RUNTIME-REFUND-2" 2000] $ \manager written -> do
    forM_ [1 .. 3 :: Int] $ \_ -> do
      retried <- executeAs manager reviewer second
      check (fmap (boolAt "providerReferenceNeeded") retried == Right (Just True)
          && fmap (boolAt "executionAvailable") retried == Right (Just False))
        "a retry after a crash did not ask staff for the PayPal refund ID"
    unknown <- reconcileAs manager reviewer second
    check (status unknown == 409) "a refund PayPal never named was read back"
    requests <- written
    check (T.null requests) "a retry after a crash contacted PayPal"
  refundState second >>= \state -> check (state == "processing:executing:-:-") ("a retry after a crash changed the refund: " <> T.unpack state)
  -- The amount stays reserved: the balance cannot be refunded twice.
  requestRefund 90 paypalOrder (Just (paid - 3000 + 1)) >>= \(code, _) ->
    check (code == 409) "a refund above the unreserved balance was accepted"
  withPaypalConfig $ withWire [] $ \manager _ -> do
    referenceAs manager requester second "RUNTIME-REFUND-2" >>= \result ->
      check (status result == 409) "the requester recorded the provider reference"
    referenceAs manager reviewer second "not a refund id" >>= \result ->
      check (status result == 400) "a malformed provider reference was accepted"
    referenceAs manager reviewer second "RUNTIME-REFUND-1" >>= \result ->
      check (status result == 409) "a provider refund already used by another refund was accepted"
    referenceAs manager reviewer second "RUNTIME-REFUND-2" >>= \result ->
      check (status result == 200) ("the provider reference was refused: HTTP " <> show (status result))
    referenceAs manager reviewer second "RUNTIME-REFUND-OTHER" >>= \result ->
      check (status result == 409) "a recorded provider reference was replaced"
  refundState second >>= \state -> check (state == "processing:awaiting_readback:RUNTIME-REFUND-2:-")
    ("the provider reference was not recorded: " <> T.unpack state)
  -- PayPal's record must match exactly, and must be completed.
  resetQueryBudget
  withPaypalConfig $ withWire [tokenAnswer, record "RUNTIME-REFUND-2" "COMPLETED" 1999 ""] $ \manager _ ->
    reconcileAs manager reviewer second >>= \result ->
      check (status result == 409) "a PayPal record for another amount completed the refund"
  resetQueryBudget
  withPaypalConfig $ withWire [tokenAnswer, record "RUNTIME-REFUND-2" "PENDING" 2000 ""] $ \manager _ ->
    reconcileAs manager reviewer second >>= \result ->
      check (fmap (textAt "status") result == Right (Just "processing")) "a refund PayPal still holds was completed"
  resetQueryBudget
  withPaypalConfig $ withWire [tokenAnswer, record "RUNTIME-REFUND-2" "COMPLETED" 2000 ""] $ \manager written -> do
    completed <- reconcileAs manager reviewer second
    check (fmap (textAt "status") completed == Right (Just "succeeded")) "PayPal's matching record did not complete the refund"
    again <- executeAs manager reviewer second
    check (status again == 200) "repeating a completed refund failed"
    requests <- written
    check (sendRefunds requests == 0 && readRefunds requests == 1) "completing from PayPal's record sent a refund"
  refundState second >>= \state -> check (state == "succeeded:succeeded:RUNTIME-REFUND-2:-") ("unexpected reconciled refund: " <> T.unpack state)
  orderMoney >>= \state -> check (state == "3000:3000:partial:partially_refunded") ("two partial refunds do not add up: " <> T.unpack state)
  one "SELECT coalesce(provider_fee_refunded_minor::text,'not reported') FROM merch_refund_execution WHERE refund_id=?::uuid" [PersistText second]
    >>= \reported -> check (reported == "not reported") "a fee refund PayPal never reported was assumed"

  -- 4. PayPal's answer is lost. The refund stays reserved with an open
  --    reconciliation case, and is never sent again.
  third <- requested 3 paypalOrder (Just 500)
  approve "runtime-independent-admin-token" third >>= \code -> check (code == 200) "the third refund was not approved"
  withPaypalConfig $ withWire [tokenAnswer, serverError] $ \manager written -> do
    lost <- executeAs manager reviewer third
    check (status lost == 502) ("a lost answer was not reported: HTTP " <> show (status lost))
    forM_ [1 .. 3 :: Int] $ \_ -> do
      retried <- executeAs manager reviewer third
      check (fmap (textAt "executionState") retried == Right (Just "outcome_unknown")
          && fmap (boolAt "providerReferenceNeeded") retried == Right (Just True))
        "a retry after a lost answer did not stay under reconciliation"
    requests <- written
    check (sendRefunds requests == 1) ("a refund with a lost answer was sent " <> show (sendRefunds requests) <> " times")
  refundState third >>= \state -> check (state == "processing:outcome_unknown:-:merch_refund_outcome_unknown")
    ("a lost answer did not leave the refund reserved: " <> T.unpack state)
  one "SELECT count(*)::text FROM commerce_reconciliation_exception WHERE internal_reference=? AND exception_type='merch_refund_outcome_unknown' AND status='open'"
    [PersistText third] >>= \cases -> check (cases == "1") "a lost answer opened no reconciliation case"
  api "PATCH" "runtime-independent-admin-token" ("/merch/admin/refunds/" <> T.unpack third <> "/status") []
    (Aeson.object [ "decision" Aeson..= ("cancel" :: Text), "reviewNote" Aeson..= ("Synthetic cancellation attempt." :: Text) ])
    >>= \(code, _) -> check (code == 409) "a refund that may have reached PayPal was cancelled"
  orderMoney >>= \state -> check (state == "3000:3000:processing:partially_refunded") ("a lost answer moved money on the order: " <> T.unpack state)
  requestRefund 91 paypalOrder (Just (paid - 3500 + 1)) >>= \(code, _) ->
    check (code == 409) "the reserved amount of an unknown refund was offered again"
  -- PayPal answers with a refund that is not the one asked for: also unknown.
  fourth <- requested 4 paypalOrder (Just 100)
  approve "runtime-independent-admin-token" fourth >>= \code -> check (code == 200) "the fourth refund was not approved"
  resetQueryBudget
  withPaypalConfig $ withWire [tokenAnswer, sent "RUNTIME-REFUND-4" 101, tokenAnswer, record "RUNTIME-REFUND-4" "COMPLETED" 101 ""] $ \manager written -> do
    mismatched <- executeAs manager reviewer fourth
    check (fmap (textAt "executionState") mismatched == Right (Just "outcome_unknown")) "an answer for another amount was trusted"
    afterAnswer <- written
    check (sendRefunds afterAnswer == 1 && readRefunds afterAnswer == 0) "a mismatched answer was read back as if it were the refund"
    -- PayPal named a refund, so a retry only reads that record. It is for
    -- another amount: it completes nothing, and nothing is sent again.
    retried <- executeAs manager reviewer fourth
    check (fmap (textAt "status") retried == Right (Just "processing")
        && fmap (textAt "executionState") retried == Right (Just "outcome_unknown"))
      "PayPal's record for another amount completed the refund"
    requests <- written
    check (sendRefunds requests == 1 && readRefunds requests == 1)
      ("a mismatched answer was sent again: " <> show (sendRefunds requests, readRefunds requests))
  refundState fourth >>= \state -> check (state == "processing:outcome_unknown:RUNTIME-REFUND-4:merch_refund_response_mismatch")
    ("a mismatched answer did not leave the refund reserved: " <> T.unpack state)
  one "SELECT count(*)::text FROM commerce_reconciliation_exception WHERE internal_reference=? AND exception_type='merch_refund_response_mismatch'"
    [PersistText fourth] >>= \cases -> check (cases == "1") "a mismatched answer opened no reconciliation case"

  -- 5. A payment this system cannot refund at its provider is never sent.
  manual <- requested 5 datafastOrder Nothing
  approve "runtime-independent-admin-token" manual >>= \code -> check (code == 200) "the Datafast refund was not approved"
  withPaypalConfig $ withWire [tokenAnswer] $ \manager written -> do
    refusedManual <- executeAs manager reviewer manual
    check (status refusedManual == 409) "a Datafast refund was executed at a provider"
    requests <- written
    check (T.null requests) "a Datafast refund contacted a provider"
  refundState manual >>= \state -> check (state == "approved:-:-:-") "a refused manual execution changed the refund"
  (listCode, listed) <- api "GET" "runtime-admin-token" "/merch/admin/refunds?status=approved" [] Aeson.Null
  let rows = case listed of Aeson.Array values -> foldr (:) [] values; _ -> []
  check (listCode == 200 && any (\row -> textAt "id" row == Just manual && boolAt "receiptRequired" row == Just True
      && boolAt "executionAvailable" row == Just False && textAt "rail" row == Just "manual") rows)
    "the Datafast refund does not ask staff for a receipt"
  -- The database refuses an execution or a receipt that skips the two-person rule.
  refusedByDatabase
    "INSERT INTO merch_refund_execution(refund_id,order_id,rail,state,claimed_by) VALUES(?::uuid,?::uuid,'manual','executing',900008)"
    [PersistText manual, PersistText datafastOrder] >>= \refused -> check refused "an execution started without the provider permit"

  -- The receipt of a refund made outside TDF is not recorded for an
  -- administrator whose session or role was revoked while the image was
  -- being read and stored: no receipt, no refund, no stored image.
  priorEvidenceDir <- lookupEnv "MERCH_SETTLEMENT_EVIDENCE_DIR"
  withSystemTempDirectory "merch-refund-receipt-checks" $ \scratch -> bracket_
    (setEnv "MERCH_SETTLEMENT_EVIDENCE_DIR" (scratch </> "evidence"))
    (maybe (unsetEnv "MERCH_SETTLEMENT_EVIDENCE_DIR") (setEnv "MERCH_SETTLEMENT_EVIDENCE_DIR") priorEvidenceDir) $ do
    let source = scratch </> "receipt.png"
        stored = scratch </> "evidence" </> "refunds" </> T.unpack manual
    Picture.writePng source (Picture.generateImage (\_ _ -> Picture.PixelRGB8 40 80 120) 4 4)
    refundedAt <- T.pack . iso8601Show <$> getCurrentTime
    let form = MerchRefundEvidenceForm (FileData "file" "receipt.png" "image/png" source) refundedAt "RUNTIME-MANUAL-RECEIPT-1" Nothing
    forM_ [ (whileSessionRevoked "runtime-independent-admin-token", 401, "session")
          , (whileRoleRevoked 900008, 403, "administrator role") ] $ \(revoked, expected, what) -> do
      refusedRevoked <- revoked (receiptAs reviewer manual "runtime-manual-receipt-key-1" form)
      check (status refusedRevoked == (expected :: Int))
        ("a refund receipt was recorded by an administrator whose " <> what <> " was revoked meanwhile: HTTP " <> show (status refusedRevoked))
      refundState manual >>= \state -> check (state == "approved:-:-:-")
        ("a revoked " <> what <> " still completed the refund: " <> T.unpack state)
      one "SELECT count(*)::text FROM merch_refund_manual_evidence WHERE refund_id=?::uuid" [PersistText manual]
        >>= \receipts -> check (receipts == "0") ("a receipt was stored after the " <> what <> " was revoked")
      kept <- doesDirectoryExist stored >>= \present -> if present then listDirectory stored else pure []
      check (null kept) ("the image of a refused receipt was kept after the " <> what <> " was revoked")

    -- Refunds are switched off while a receipt is on its way in (here: the
    -- handler has passed its first check of the switch and waits on a table
    -- this transaction holds; the same commit that lets it go turns the
    -- switch off). The receipt and the refund are not recorded.
    late <- newEmptyMVar
    sql $ do
      rawExecute "LOCK TABLE merch_refund_manual_evidence IN ACCESS EXCLUSIVE MODE" []
      void (liftIO (forkIO (receiptAs reviewer manual "runtime-manual-receipt-key-2" form >>= putMVar late)))
      let untilWaiting attempts = do
            waiting <- rawSql
              "SELECT count(*)::text FROM pg_locks WHERE NOT granted AND relation='merch_refund_manual_evidence'::regclass" []
              :: SqlPersistT IO [Single Text]
            case waiting of
              [Single "0"] | attempts > (0 :: Int) -> liftIO (threadDelay 50000) >> untilWaiting (attempts - 1)
              [Single "0"] -> fail "Refund and processor cost checks: the receipt never reached the held table"
              _ -> pure ()
      untilWaiting 400
      rawExecute "UPDATE revenue_feature_flag SET enabled=false WHERE flag_key='merch.refunds' AND environment='sandbox'" []
    switchedOffMeanwhile <- takeMVar late
    sql (rawExecute "UPDATE revenue_feature_flag SET enabled=true WHERE flag_key='merch.refunds' AND environment='sandbox'" [])
    check (status switchedOffMeanwhile == 503)
      ("a refund receipt was recorded after refunds were switched off meanwhile: HTTP " <> show (status switchedOffMeanwhile))
    refundState manual >>= \state -> check (state == "approved:-:-:-")
      ("refunds switched off meanwhile still completed the refund: " <> T.unpack state)
    one "SELECT count(*)::text FROM merch_refund_manual_evidence WHERE refund_id=?::uuid" [PersistText manual]
      >>= \receipts -> check (receipts == "0") "a receipt was stored after refunds were switched off"
    keptAfterSwitch <- doesDirectoryExist stored >>= \present -> if present then listDirectory stored else pure []
    check (null keptAfterSwitch) "the image of a receipt refused by the switch was kept"
    notifyRefund "WH-RUNTIME-REFUND-NOTICE-2" "RUNTIME-REFUND-OUTSIDE" "7.00" >>= \outcome ->
      check (case outcome of
          PaypalWebhook.PaypalEventProcessed (Just _) (Just _) Nothing -> True
          _ -> False)
        ("PayPal's notice of a refund made outside TDF was not processed: " <> show outcome)
    externalRefundCases >>= \cases -> check (cases == "1") "a refund made outside TDF did not open one case for staff"
