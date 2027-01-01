{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | MKT-MERCH-TRANSFER-001. Paying a store order by bank transfer: the buyer
-- chooses and reports the transfer, and a strict administrator confirms or
-- refuses it with the decision shared with event tickets
-- ("TDF.Server.TicketManualPayments"). "TDF.Server.Merch" mounts these and
-- checks the caller (order lookup token, administrator access).
module TDF.Server.MerchBankTransfer
  ( selectTransfer
  , reportTransfer
  , listTransfers
  , reviewTransfer
  ) where

import           Control.Monad (forM_, unless, void, when)
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader (ReaderT, asks)
import           Crypto.Hash (Digest, SHA256, hash)
import           Data.Aeson (Value, object, (.=))
import qualified Data.ByteString.Lazy as BL
import           Data.Int (Int64)
import           Data.Maybe (listToMaybe)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import           Data.UUID (UUID)
import qualified Data.UUID as UUID
import           Database.Persist (PersistValue(..))
import           Database.Persist.Sql (Single(..), SqlPersistT, fromSqlKey, rawExecute, rawSql, runSqlPool)
import           Servant

import           TDF.API.Merch (MerchBankTransferEvidenceRequest(..), MerchBankTransferReviewRequest(..))
import           TDF.Auth (AuthedUser(..), hasStrictAdminAccess)
import qualified TDF.CMS.Models as CMS
import qualified TDF.Commerce.CheckoutStore as Checkout
import           TDF.Commerce.MerchProcessorFee (recordNoProcessorFee)
import qualified TDF.Commerce.PaymentRuntimeStore as PaymentRuntime
import qualified TDF.Commerce.ProviderExecutionStore as ProviderExecutionStore
import           TDF.DB (Env(..))
import qualified TDF.Server.PaymentAvailability as PaymentAvailability
import qualified TDF.Server.TicketManualPayments as ManualPayments

type AppM = ReaderT Env Handler

runDB :: SqlPersistT IO a -> AppM a
runDB action = do
  pool <- asks envPool
  liftIO (runSqlPool action pool)

jsonRows :: Text -> [PersistValue] -> AppM [Value]
jsonRows statement params = do
  rows <- runDB (rawSql statement params :: SqlPersistT IO [Single CMS.AesonValue])
  pure [CMS.unAesonValue value | Single value <- rows]

hashText :: Text -> Text
hashText input = T.pack (show (hash (TE.encodeUtf8 input) :: Digest SHA256))

badRequest, conflict :: Text -> ServerError
badRequest message = err400 { errBody = BL.fromStrict (TE.encodeUtf8 message) }
conflict message = err409 { errBody = BL.fromStrict (TE.encodeUtf8 message) }

-- MKT-MERCH-TRANSFER-001. How long an order that chose a bank transfer keeps
-- its stock: first while the buyer makes and reports the transfer, then, once
-- it is reported, while staff find the money in the bank account.
merchTransferReportWindow, merchTransferReviewWindow :: NominalDiffTime
merchTransferReportWindow = 2 * 60 * 60
merchTransferReviewWindow = 48 * 60 * 60

merchTransferCorrelation :: UUID -> Text -> Text
merchTransferCorrelation orderId step = "merch-order:" <> UUID.toText orderId <> ":bank_transfer:" <> step

-- | MKT-MERCH-TRANSFER-001. The buyer chooses to pay the order by bank
-- transfer. The shared payment runtime records the attempt and the evidence
-- row that staff review later; the order then keeps its stock for the report
-- window and shows the transfer instructions. Choosing again changes nothing.
selectTransfer :: UUID -> Text -> AppM ()
selectTransfer orderId tokenHash = do
  now <- liftIO getCurrentTime
  found <- runDB (rawSql
    "SELECT checkout.id::text,checkout.environment,checkout.total_minor,checkout.currency,placed.customer_name,placed.customer_email\
    \ FROM merch_order placed JOIN commerce_checkout_session checkout\
    \   ON checkout.id=placed.checkout_id AND checkout.domain_type='merch_order' AND checkout.domain_order_id=placed.id::text\
    \ WHERE placed.id=?::uuid AND placed.lookup_token_hash=?"
    [PersistText (UUID.toText orderId),PersistText tokenHash]
    :: SqlPersistT IO [(Single Text,Single Text,Single Int64,Single Text,Single Text,Single Text)])
  (checkoutId,environmentText,totalMinor,currency,buyerName,buyerEmail) <- case found of
    [(Single a,Single b,Single c,Single d,Single e,Single f)] -> pure (a,b,c,d,e,f)
    _ -> throwError err404
  environment <- either (const (throwError err500 { errBody = "Order checkout environment is invalid" })) pure
    (Checkout.resolveCheckoutEnvironment (Just (T.unpack environmentText)))
  methods <- PaymentAvailability.availableImplementedPaymentMethods
    environment PaymentAvailability.FlowMerchandise totalMinor currency True
  providerEnabled <- runDB (Checkout.providerEnabledForEnvironment environment Checkout.ProviderBankTransfer)
  unless (providerEnabled && "bank_transfer" `elem` methods) $
    throwError err503 { errBody = "Bank transfer is not configured in this environment" }
  let checkout = Checkout.CheckoutReference checkoutId
  attempt <- runDB (PaymentRuntime.beginPaymentAttemptGuarded
    (ProviderExecutionStore.merchOrderBankTransferRefusal checkoutId)
    Checkout.PaymentAttemptCreation
      { Checkout.pacCheckout = checkout
      , Checkout.pacProvider = Checkout.ProviderBankTransfer
      , Checkout.pacEnvironment = environment
      , Checkout.pacOperation = Checkout.OperationManualVerify
      , Checkout.pacAmountMinor = totalMinor
      , Checkout.pacCurrency = currency
      , Checkout.pacMerchantRef = merchManualSettlementRef
      , Checkout.pacIdempotencyKey = hashText ("merch-order-payment:" <> UUID.toText orderId <> ":bank_transfer:manual-verify")
      , Checkout.pacCreatedAt = now
      , Checkout.pacCorrelationId = merchTransferCorrelation orderId "manual-select"
      }) >>= either (throwError . conflict) pure
  runDB $ do
    -- The checkout row comes first, as in the staff decision and the buyer's
    -- report, so a repeated selection and a decision queue behind each other
    -- instead of each holding a row the other needs.
    _ <- (rawSql "SELECT 1 FROM commerce_checkout_session WHERE id=?::uuid FOR UPDATE" [PersistText checkoutId]
      :: SqlPersistT IO [Single Int])
    -- The order row serialises two requests that choose the transfer at once.
    _ <- (rawSql "SELECT 1 FROM merch_order WHERE id=?::uuid FOR UPDATE" [PersistText (UUID.toText orderId)]
      :: SqlPersistT IO [Single Int])
    chosen <- (rawSql "SELECT TRUE FROM merch_order_bank_transfer WHERE order_id=?::uuid" [PersistText (UUID.toText orderId)]
      :: SqlPersistT IO [Single Bool])
    -- A repeated selection changes nothing. Staff may have refused the transfer
    -- since the attempt was admitted, and recording the selection again would
    -- reopen a failed attempt and checkout whose stock was already released.
    when (null chosen) $ do
      Checkout.recordManualPaymentSelection checkout attempt Checkout.ProviderBankTransfer
        (merchTransferCorrelation orderId "manual-select") now
      -- A buyer has no account. As for tickets, the transfer is reported by a
      -- new, unverified contact record, never matched to an account by email,
      -- so the person who confirms the money is always someone else.
      submitter <- (rawSql
        "INSERT INTO party(display_name,is_org,primary_email,notes,created_at) VALUES(?,FALSE,?,?,?) RETURNING id"
        [ PersistText buyerName, PersistText buyerEmail
        , PersistText "Unverified guest store buyer; supplied contact details do not establish account identity."
        , PersistUTCTime now ]
        :: SqlPersistT IO [Single Int64])
      forM_ submitter $ \(Single submitterId) -> rawExecute
        "INSERT INTO merch_order_bank_transfer(order_id,checkout_id,submitter_party_id,selected_at,hold_expires_at) VALUES(?::uuid,?::uuid,?,?,?)"
        [ PersistText (UUID.toText orderId), PersistText checkoutId, PersistInt64 submitterId
        , PersistUTCTime now, PersistUTCTime (addUTCTime merchTransferReportWindow now) ]

merchManualSettlementRef :: Text
merchManualSettlementRef = "tdf-manual-settlement"

-- | MKT-MERCH-TRANSFER-001. The buyer reports the transfer they made. A
-- reference is a claim for staff to check, never a payment: the order stays
-- unpaid, and keeps its stock for the review window.
reportTransfer :: UUID -> Text -> MerchBankTransferEvidenceRequest -> AppM ()
reportTransfer orderId tokenHash MerchBankTransferEvidenceRequest{..} = do
  reference <- either (throwError . badRequest) pure (ManualPayments.validateTransferReference mbeCustomerReference)
  now <- liftIO getCurrentTime
  outcome <- runDB $ do
    rows <- (rawSql
      "SELECT evidence.id::text,evidence.status,evidence.customer_reference,evidence.submitted_by,attempt.id::text,\
      \ transfer.submitter_party_id,transfer.hold_expires_at>now(),checkout.id::text,checkout.status,checkout.total_minor,checkout.currency\
      \ FROM merch_order placed\
      \ JOIN merch_order_bank_transfer transfer ON transfer.order_id=placed.id\
      \ JOIN commerce_checkout_session checkout ON checkout.id=transfer.checkout_id\
      \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id AND attempt.provider='bank_transfer' AND attempt.operation='manual_verify'\
      \ JOIN commerce_manual_payment_evidence evidence ON evidence.payment_attempt_id=attempt.id AND evidence.checkout_id=checkout.id\
      \ WHERE placed.id=?::uuid AND placed.lookup_token_hash=?\
      \ FOR UPDATE OF checkout,attempt,evidence,transfer"
      [PersistText (UUID.toText orderId),PersistText tokenHash]
      :: SqlPersistT IO
        [( Single Text,Single Text,Single (Maybe Text),Single (Maybe Int64),Single Text
         , Single Int64,Single Bool,Single Text,Single Text,Single Int64,Single Text )])
    case rows of
      [( Single evidenceId,Single status,Single existingReference,Single existingSubmitter,Single attemptId
       , Single submitterId,Single holdOpen,Single checkoutId,Single checkoutStatus,Single totalMinor,Single currency )]
        | status `elem` ["submitted","under_review"] && existingReference == Just reference
            && existingSubmitter == Just submitterId -> pure (Right ())
        | status == "approved" -> pure (Right ())
        | status `elem` ["submitted","under_review"] ->
            pure (Left "A different transfer reference is already under review")
        | status == "rejected" ->
            pure (Left "This transfer was not accepted and the order was closed. Start a new order or report a problem")
        | status /= "awaiting_evidence" -> pure (Left "The transfer cannot be reported in its current state")
        | not holdOpen || checkoutStatus /= "awaiting_payment" ->
            pure (Left "This order expired before the transfer was reported. Report a problem so we can help you")
        | otherwise -> do
            rawExecute
              "UPDATE commerce_manual_payment_evidence SET customer_reference=?,submitted_amount_minor=?,currency=?,\
              \ submitted_at=?,submitted_by=?,status='submitted',reviewed_by=NULL,reviewed_at=NULL,review_notes=NULL\
              \ WHERE id=?::uuid"
              [ PersistText reference, PersistInt64 totalMinor, PersistText currency
              , PersistUTCTime now, PersistInt64 submitterId, PersistText evidenceId ]
            rawExecute
              "INSERT INTO commerce_checkout_audit_event(checkout_id,event_type,actor_type,actor_id,correlation_id,metadata)\
              \ VALUES(?::uuid,'manual_payment_evidence_submitted','customer',?,?,jsonb_build_object('attempt_id',?))"
              [ PersistText checkoutId, PersistText (T.pack (show submitterId))
              , PersistText (merchTransferCorrelation orderId "manual-evidence"), PersistText attemptId ]
            -- Keep the stock while staff look for a transfer reported in time.
            rawExecute
              "UPDATE merch_order_bank_transfer SET hold_expires_at=GREATEST(hold_expires_at,?) WHERE order_id=?::uuid"
              [PersistUTCTime (addUTCTime merchTransferReviewWindow now), PersistText (UUID.toText orderId)]
            pure (Right ())
      [] -> do
        known <- (rawSql "SELECT TRUE FROM merch_order WHERE id=?::uuid AND lookup_token_hash=?"
          [PersistText (UUID.toText orderId),PersistText tokenHash] :: SqlPersistT IO [Single Bool])
        pure (Left (if null known then "not_found" else "Choose bank transfer before reporting it"))
      _ -> pure (Left "The transfer record of this order is ambiguous")
  case outcome of
    Left "not_found" -> throwError err404
    Left problem -> throwError (conflict problem)
    Right () -> pure ()

merchTransferStatuses :: [Text]
merchTransferStatuses = ["awaiting_evidence","submitted","under_review","approved","rejected"]

merchTransferSelectSql :: Text
merchTransferSelectSql =
  "SELECT jsonb_strip_nulls(jsonb_build_object('orderId',placed.id,'orderNumber',placed.order_number,'storeId',placed.store_id,\
  \ 'storeName',store.display_name,'buyerName',placed.customer_name,'buyerEmail',placed.customer_email,\
  \ 'amountMinor',checkout.total_minor,'currency',checkout.currency,'evidenceStatus',evidence.status,\
  \ 'customerReference',evidence.customer_reference,'submittedAt',evidence.submitted_at,'reviewedAt',evidence.reviewed_at,\
  \ 'reviewNotes',evidence.review_notes,'checkoutStatus',checkout.status,'paymentStatus',placed.payment_status,\
  \ 'selectedAt',transfer.selected_at,'holdExpiresAt',transfer.hold_expires_at))\
  \ FROM merch_order_bank_transfer transfer\
  \ JOIN merch_order placed ON placed.id=transfer.order_id\
  \ JOIN merch_store store ON store.id=placed.store_id\
  \ JOIN commerce_checkout_session checkout ON checkout.id=transfer.checkout_id\
  \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id AND attempt.provider='bank_transfer' AND attempt.operation='manual_verify'\
  \ JOIN commerce_manual_payment_evidence evidence ON evidence.payment_attempt_id=attempt.id AND evidence.checkout_id=checkout.id"

-- | MKT-MERCH-TRANSFER-001. Transfers reported for store orders, those waiting
-- for a decision first. Among those, orders whose stock is still held come
-- first, the hold that ends soonest at the top, so reports on orders that
-- already expired can never push a live one out of the 200 shown. The money arrives in TDF's account, so TDF staff
-- confirm it, not the seller.
listTransfers :: Maybe Text -> AppM [Value]
listTransfers rawStatus = do
  status <- case fmap (T.toLower . T.strip) rawStatus of
    Nothing -> pure Nothing
    Just value | value `elem` merchTransferStatuses -> pure (Just value)
    Just _ -> throwError (badRequest "Unsupported bank transfer status")
  jsonRows
    (merchTransferSelectSql <> " WHERE (?::text IS NULL OR evidence.status=?::text)\
     \ ORDER BY (evidence.status IN ('submitted','under_review') AND transfer.hold_expires_at>now()) DESC,\
     \ (evidence.status IN ('submitted','under_review')) DESC,\
     \ CASE WHEN evidence.status IN ('submitted','under_review') AND transfer.hold_expires_at>now() THEN transfer.hold_expires_at END,\
     \ evidence.submitted_at NULLS LAST,transfer.selected_at,placed.id LIMIT 200")
    [maybe PersistNull PersistText status,maybe PersistNull PersistText status]

-- | MKT-MERCH-TRANSFER-001. A strict administrator who is not the buyer
-- confirms or refuses the transfer with the decision every TDF product uses.
-- Approval marks the order paid through the canonical checkout and consumes
-- its stock; refusal fails the order and releases the stock.
--
-- 'recordDecision' writes the store's own audit entry (store id, action,
-- order id, detail) inside the decision's transaction, once per decision.
reviewTransfer
  :: AuthedUser
  -> (Maybe UUID -> Text -> Text -> Value -> SqlPersistT IO ())
  -> UUID -> MerchBankTransferReviewRequest -> AppM Value
reviewTransfer user recordDecision orderId MerchBankTransferReviewRequest{..} = do
  action <- either (throwError . badRequest) pure (ManualPayments.parseManualReviewAction mbrAction)
  notes <- either (throwError . badRequest) pure (ManualPayments.validateManualReviewNotes mbrNotes)
  now <- liftIO getCurrentTime
  let reviewerId = fromSqlKey (auPartyId user)
      orderReference = UUID.toText orderId
  result <- runDB $ do
    rows <- (rawSql
      "SELECT checkout.id::text,checkout.status,checkout.environment,transfer.hold_expires_at,attempt.id::text,\
      \ attempt.merchant_account_ref,attempt.status,evidence.id::text,evidence.status,evidence.submitted_by,evidence.reviewed_by,\
      \ checkout.total_minor,checkout.currency,placed.customer_email,reviewer.primary_email,placed.store_id::text,\
      \ NOT EXISTS(SELECT 1 FROM merch_inventory_reservation reservation WHERE reservation.checkout_id=checkout.id AND reservation.status<>'active')\
      \ FROM merch_order placed\
      \ JOIN merch_order_bank_transfer transfer ON transfer.order_id=placed.id\
      \ JOIN commerce_checkout_session checkout ON checkout.id=transfer.checkout_id\
      \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id AND attempt.provider='bank_transfer' AND attempt.operation='manual_verify'\
      \ JOIN commerce_manual_payment_evidence evidence ON evidence.payment_attempt_id=attempt.id AND evidence.checkout_id=checkout.id\
      \ LEFT JOIN party reviewer ON reviewer.id=?\
      \ WHERE placed.id=?::uuid AND checkout.domain_type='merch_order' AND checkout.domain_order_id=placed.id::text\
      \ FOR UPDATE OF checkout,attempt,evidence"
      [PersistInt64 reviewerId,PersistText orderReference]
      :: SqlPersistT IO
        [( Single Text,Single Text,Single Text,Single UTCTime,Single Text,Single Text,Single Text,Single Text
         , Single Text,Single (Maybe Int64),Single (Maybe Int64),Single Int64,Single Text,Single Text
         , Single (Maybe Text),Single Text,Single Bool )])
    admissionTime <- ManualPayments.manualReviewAdmissionTime now
    -- The statement above does not lock the transfer row, so a report that was
    -- extending the hold while it waited is read again now that the checkout
    -- lock is held: the decision must see the buyer's 48-hour extension.
    currentHold <- (rawSql "SELECT hold_expires_at FROM merch_order_bank_transfer WHERE order_id=?::uuid"
      [PersistText orderReference] :: SqlPersistT IO [Single UTCTime])
    case rows of
      [] -> pure (Left "No bank transfer exists for this order")
      (_:_:_) -> pure (Left "Bank transfer evidence is ambiguous and requires reconciliation")
      [( Single checkoutId,Single checkoutStatus,Single environmentText,Single lockedHoldExpiresAt,Single attemptId
       , Single merchantRef,Single attemptStatus,Single evidenceId,Single evidenceStatus,Single submittedBy
       , Single reviewedBy,Single amountMinor,Single currency,Single buyerEmail,Single reviewerEmail
       , Single storeId,Single stockHeld )] ->
        case Checkout.resolveCheckoutEnvironment (Just (T.unpack environmentText)) of
          Left problem -> pure (Left problem)
          Right environment -> do
            let holdExpiresAt = case currentHold of
                  [Single refreshed] -> refreshed
                  _ -> lockedHoldExpiresAt
            decided <- ManualPayments.decideManualPayment Checkout.ProviderBankTransfer
              ManualPayments.ManualReviewer { ManualPayments.mrPartyId = reviewerId, ManualPayments.mrStrictAdmin = True }
              action notes now admissionTime
              ManualPayments.ManualPaymentSubject
                { ManualPayments.mpsAuthorized = hasStrictAdminAccess user
                , ManualPayments.mpsUnauthorizedMessage = "Only an administrator may review this payment"
                , ManualPayments.mpsOrderReference = orderReference
                , ManualPayments.mpsCorrelation = merchTransferCorrelation orderId "manual-review"
                , ManualPayments.mpsRejectedMessage = "This transfer was refused and the order was closed; the buyer starts a new order"
                , ManualPayments.mpsAlreadyPaidMessage = "This store order is already paid by another payment attempt"
                , ManualPayments.mpsHoldExpiredCode = "manual_payment_after_merch_hold_expiry"
                , ManualPayments.mpsHoldExpiredMessage = "The stock hold ended; the transfer requires reconciliation or refund and the order was not paid"
                , ManualPayments.mpsClosedMessage = "This store order no longer accepts manual payment approval"
                }
              ManualPayments.ManualPaymentDecision
                { ManualPayments.dCheckout = Checkout.CheckoutReference checkoutId
                , ManualPayments.dCheckoutStatus = checkoutStatus
                , ManualPayments.dEnvironment = environment
                  -- Stock that was already released ended the hold, whatever
                  -- the clock says: approving would sell items nobody holds.
                , ManualPayments.dHoldExpiresAt =
                    if stockHeld || checkoutStatus == "paid" then holdExpiresAt else min holdExpiresAt admissionTime
                , ManualPayments.dAttempt = attemptId
                , ManualPayments.dMerchantRef = merchantRef
                , ManualPayments.dAttemptStatus = attemptStatus
                , ManualPayments.dEvidence = evidenceId
                , ManualPayments.dEvidenceStatus = evidenceStatus
                , ManualPayments.dSubmittedBy = submittedBy
                , ManualPayments.dReviewedBy = reviewedBy
                , ManualPayments.dAmountMinor = amountMinor
                , ManualPayments.dCurrency = currency
                , ManualPayments.dBuyerEmail = Just buyerEmail
                , ManualPayments.dReviewerEmail = reviewerEmail
                }
            -- A repeated identical decision changes nothing and is not recorded twice.
            let firstDecision = evidenceStatus `elem` ["submitted","under_review"]
            case decided of
              Right paid | firstDecision -> do
                when paid $ rawExecute
                  "INSERT INTO merch_fulfillment_event(order_id,event_type,actor_party_id,public_note) VALUES(?::uuid,'payment_confirmed',?,'Bank transfer confirmed')"
                  [PersistText orderReference,PersistInt64 reviewerId]
                -- MKT-MERCH-FEE-001: a transfer to TDF's own account has no processor.
                when paid $ void (recordNoProcessorFee orderReference "bank_transfer")
                recordDecision (UUID.fromText storeId)
                  (if paid then "order.bank_transfer_approved" else "order.bank_transfer_rejected")
                  orderReference (object ["evidenceId" .= evidenceId])
              _ -> pure ()
            pure (() <$ decided)
  either (throwError . conflict) pure result
  jsonRows (merchTransferSelectSql <> " WHERE placed.id=?::uuid") [PersistText orderReference]
    >>= maybe (throwError err500) pure . listToMaybe
