{-# LANGUAGE OverloadedStrings #-}

-- | Per-ticket projection around the existing canonical financial refund store.
-- Call each operation in ONE transaction, before any provider HTTP request.
-- SQL failures intentionally escape: no partial financial/ticket commit is safe.
module TDF.Ticketing.Refund
  ( requestTicketRefund, completeTicketRefund, cancelTicketRefund, ticketRefundAmounts
  , requestTicketRefundForOrder, loadTicketRefundReference, withOrder, cancelTicketRefundAs, capturedTicketRevenue
  , TicketReversal(..), TicketReversalOutcome(..), recordTicketReversal
  , ReversalSnapshot(..), ReversalRefundView(..), ReversalPlan(..)
  , planTicketReversal, providerReversalReference, verifiedReversalOpen ) where

import Control.Monad (forM, forM_, unless, when)
import Data.Int (Int64)
import Data.List (find, nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Database.Persist
import Database.Persist.Sql
import qualified TDF.Models.SocialEventsModels as M
import TDF.Auth (AuthedUser(..), hasStrictAdminAccess)
import qualified TDF.Commerce.RefundStore as R
import qualified TDF.Commerce.CheckoutStore as C

-- Stable ticket-id order assigns the remainder cents once. Integer arithmetic
-- avoids overflow; splitting a refund cannot create or lose a cent.
ticketRefundAmounts :: Int64 -> [Int64] -> Either Text [(Int64,Int64)]
ticketRefundAmounts total keys
  | null keys || length keys > 100 || any (<= 0) keys || length (nub keys) /= length keys =
      Left "Ticket identities must be unique, positive and bounded"
  | total < fromIntegral (length keys) = Left "Ticket total must fund every ticket"
  | otherwise = Right $ zipWith (\index key ->
      (key, fromInteger (base + if index < remainder then 1 else 0))) [0..] (sort keys)
  where (base,remainder) = toInteger total `divMod` toInteger (length keys)

-- Event -> order -> tickets is the same lock order as admission and transfer.
withOrder :: M.EventTicketOrderId
  -> (M.SocialEvent -> M.EventTicketOrder -> [Entity M.EventTicket] -> SqlPersistT IO a)
  -> SqlPersistT IO a
withOrder key action = do
  initial <- get key >>= maybe (fail "Ticket order not found") pure
  events <- rawSql "SELECT ?? FROM social_event WHERE id=? FOR UPDATE"
    [toPersistValue (M.eventTicketOrderEventId initial)]
  orders <- rawSql "SELECT ?? FROM event_ticket_order WHERE id=? FOR UPDATE" [toPersistValue key]
  tickets <- rawSql "SELECT ?? FROM event_ticket WHERE order_ref_id=? ORDER BY id FOR UPDATE"
    [toPersistValue key]
  case (events,orders) of
    ([Entity eventKey event],[Entity _ order])
      | M.eventTicketOrderEventId order == eventKey
      , length tickets == M.eventTicketOrderQuantity order
      , all (\(Entity _ ticket) -> M.eventTicketEventId ticket == eventKey &&
          M.eventTicketTierRefId ticket == M.eventTicketOrderTierId order) tickets ->
          action event order tickets
    _ -> fail "Ticket refund order relationships are inconsistent"

orderForRefund :: R.RefundReference -> SqlPersistT IO M.EventTicketOrderId
orderForRefund ref = do
  rows <- rawSql
    "SELECT runtime.order_id FROM event_ticket_checkout_runtime runtime\
    \ JOIN commerce_refund refund ON refund.checkout_id=runtime.checkout_id\
    \ WHERE refund.id=?::uuid" [PersistText (R.refundReferenceId ref)]
  case rows of
    [Single key] -> pure key
    _ -> fail "Refund must bind exactly one canonical ticket order"

loadRecord :: R.RefundReference -> SqlPersistT IO R.RefundRecord
loadRecord ref = R.loadRefund ref >>= maybe (fail "Refund not found") pure

allocationRows :: R.RefundReference -> SqlPersistT IO [(Single M.EventTicketId,Single Int64,Single Text)]
allocationRows ref = rawSql
  "SELECT ticket_id,amount_minor,state FROM event_ticket_refund_allocation\
  \ WHERE refund_id=?::uuid ORDER BY ticket_id FOR UPDATE"
  [PersistText (R.refundReferenceId ref)]

-- Acquire admission locks BEFORE the canonical checkout/refund locks. The
-- canonical request and ticket reservation must never be separate transactions.
requestTicketRefund :: Text -> M.SocialEventId -> M.EventTicketOrderId
  -> R.RefundCreation -> [M.EventTicketId] -> SqlPersistT IO (Either Text R.RefundRecord)
requestTicketRefund actor eventKey orderKey creation requested = withOrder orderKey $ \_ _ _ -> do
  result <- R.requestSingleLineRefund creation
  case result of
    Left problem -> pure (Left problem)
    Right record -> do
      reserveTicketRefund actor eventKey orderKey (R.rrReference record) requested (R.rcCreatedAt creation)
      pure (Right record)

-- The authenticated requester must own the order or manage the event. A
-- transferred ticket cannot be reclaimed by its former buyer. Manager-initiated
-- refunds still require a different approver in RefundStore.
reserveTicketRefund :: Text -> M.SocialEventId -> M.EventTicketOrderId
  -> R.RefundReference -> [M.EventTicketId] -> UTCTime -> SqlPersistT IO ()
reserveTicketRefund actor eventKey orderKey ref requested now = withOrder orderKey $
  \event order tickets -> do
    record <- loadRecord ref
    unless (not (T.null actor) && R.rrRequestedBy record > 0 &&
        actor == T.pack (show (R.rrRequestedBy record)) &&
        M.eventTicketOrderEventId order == eventKey &&
        (M.socialEventOrganizerPartyId event == Just actor ||
          M.eventTicketOrderBuyerPartyId order == Just actor)) $
      fail "Ticket refund requester is not authorized"
    boundOrder <- orderForRefund ref
    unless (boundOrder == orderKey) $ fail "Refund belongs to a different ticket order"
    totals <- rawSql
      "SELECT checkout_total_minor FROM event_ticket_checkout_runtime WHERE order_id=?\
      \ AND checkout_id=?::uuid AND event_id=? AND currency=?"
      [toPersistValue orderKey, PersistText (C.checkoutReferenceId (R.rrCheckout record)),
       toPersistValue eventKey, PersistText (R.rrCurrency record)]
    total <- case totals of
      [Single value] -> pure value
      _ -> fail "Refund checkout snapshot is inconsistent"
    unless (M.eventTicketOrderCurrency order == R.rrCurrency record &&
        toInteger (M.eventTicketOrderAmountCents order) == toInteger total) $
      fail "Legacy ticket amount differs from the immutable checkout"
    amounts <- either (fail . T.unpack) pure $
      ticketRefundAmounts total (map (fromSqlKey . entityKey) tickets)
    let selected = filter (\(key,_) -> toSqlKey key `elem` requested) amounts
    unless (not (null requested) && length requested == length (nub requested) &&
        length selected == length requested &&
        sum (map (toInteger . snd) selected) == toInteger (R.rrAmountMinor record)) $
      fail "Refund amount must exactly match the selected whole tickets"
    existing <- allocationRows ref
    if not (null existing) then
      unless (map (\(Single key,Single amount,_) -> (fromSqlKey key,amount)) existing == selected) $
        fail "Refund replay changed the ticket selection"
    else do
      unless (R.rrStatus record == "requested" && M.eventTicketOrderStatus order == "paid") $
        fail "Only a newly requested paid ticket refund may reserve tickets"
      -- Staff may already have cancelled the tickets of a charge PayPhone
      -- reversed; the reversal's open review lets the refund reserve them.
      reversed <- verifiedReversalOpen orderKey
      forM_ tickets $ \(Entity key ticket) -> when (key `elem` requested) $ do
        unless (reservable reversed ticket && M.eventTicketCheckedInAt ticket == Nothing &&
            M.eventTicketCurrentHolderPartyId ticket == M.eventTicketOriginalHolderPartyId ticket) $
          fail "Used, transferred or unavailable ticket cannot be refunded"
        pending <- selectFirst [M.TicketTransferTicketId ==. key,M.TicketTransferStatus ==. "pending"] []
        unless (maybe True (const False) pending) $ fail "Cancel the pending transfer before requesting a refund"
      forM_ selected $ \(key,amount) -> do
        rawExecute
          "INSERT INTO event_ticket_refund_allocation(refund_id,ticket_id,order_id,amount_minor,created_at,updated_at)\
          \ VALUES (?::uuid,?,?,?,?,?)"
          [PersistText (R.refundReferenceId ref),PersistInt64 key,toPersistValue orderKey,
           PersistInt64 amount,PersistUTCTime now,PersistUTCTime now]
        update (toSqlKey key) [M.EventTicketStatus =. "refund_pending",M.EventTicketUpdatedAt =. now]

-- Financial verification and all ticket/inventory projections commit together.
-- This accepts ONLY an already allocated refund, never infers tickets from an
-- unallocated external refund. Such events retain the admission review fence.
completeTicketRefund :: R.VerifiedRefund -> SqlPersistT IO Bool
completeTicketRefund verified = do
  let ref = R.vrRefund verified
      now = R.vrOccurredAt verified
  key <- orderForRefund ref
  withOrder key $ \_ order tickets -> do
    rows <- allocationRows ref
    record <- loadRecord ref
    unless (not (null rows) && sum [toInteger amount | (_,Single amount,_) <- rows] ==
        toInteger (R.rrAmountMinor record)) $ fail "Refund allocation is incomplete"
    let allocated = [ticketKey | (Single ticketKey,_,_) <- rows]
        selected = filter (\(Entity ticketKey _) -> ticketKey `elem` allocated) tickets
    unless (length selected == length rows) $ fail "Refund ticket allocation changed orders"
    if R.rrStatus record == "succeeded" then do
      unless (all (\(_,_,Single state) -> state == "completed") rows &&
          all (\(Entity _ ticket) -> M.eventTicketStatus ticket == "refunded") selected) $
        fail "Succeeded refund requires ticket reconciliation"
      either (fail . T.unpack) pure =<< R.recordVerifiedRefund verified
    else do
      unless (all (\(_,_,Single state) -> state == "reserved") rows &&
          all (\(Entity _ ticket) -> M.eventTicketStatus ticket == "refund_pending" &&
            M.eventTicketCheckedInAt ticket == Nothing) selected) $
        fail "Refund tickets are not safely reserved"
      changed <- either (fail . T.unpack) pure =<< R.recordVerifiedRefund verified
      unless changed $ fail "Refund completion was not singular"
      forM_ allocated $ \ticketKey -> update ticketKey
        [M.EventTicketStatus =. "refunded",M.EventTicketUpdatedAt =. now]
      released <- rawSql
        "UPDATE event_ticket_tier SET quantity_sold=quantity_sold-?,updated_at=?\
        \ WHERE id=? AND event_id=? AND quantity_sold>=? RETURNING id"
        [PersistInt64 (fromIntegral (length rows)),PersistUTCTime now,
         toPersistValue (M.eventTicketOrderTierId order),toPersistValue (M.eventTicketOrderEventId order),
         PersistInt64 (fromIntegral (length rows))] :: SqlPersistT IO [Single Int64]
      unless (length released == 1) $ fail "Refund inventory release would underflow"
      let allRefunded = all (\(Entity ticketKey ticket) -> ticketKey `elem` allocated ||
            M.eventTicketStatus ticket == "refunded") tickets
      update key [M.EventTicketOrderStatus =. (if allRefunded then "refunded" else "paid"),
        M.EventTicketOrderUpdatedAt =. now]
      when allRefunded $ retireRuntimeFulfillment key now
      rawExecute
        "UPDATE event_ticket_refund_allocation SET state='completed',updated_at=?\
        \ WHERE refund_id=?::uuid AND state='reserved'"
        [PersistUTCTime now,PersistText (R.refundReferenceId ref)]
      rawExecute
        "UPDATE ticket_refund_request request SET status='approved',processed_at=?,updated_at=?\
        \ FROM event_ticket_refund_request_binding binding WHERE binding.request_id=request.id\
        \ AND binding.refund_id=?::uuid"
        [PersistUTCTime now,PersistUTCTime now,PersistText (R.refundReferenceId ref)]
      pure True

cancelTicketRefund :: Text -> R.RefundReference -> UTCTime -> SqlPersistT IO ()
cancelTicketRefund = cancelTicketRefundWithAuthority False

cancelTicketRefundAs :: AuthedUser -> R.RefundReference -> UTCTime -> SqlPersistT IO ()
cancelTicketRefundAs user = cancelTicketRefundWithAuthority (hasStrictAdminAccess user)
  (T.pack (show (fromSqlKey (auPartyId user))))

cancelTicketRefundWithAuthority :: Bool -> Text -> R.RefundReference -> UTCTime -> SqlPersistT IO ()
cancelTicketRefundWithAuthority strictAdmin actor ref now = do
  key <- orderForRefund ref
  withOrder key $ \event _ tickets -> do
    record <- loadRecord ref
    unless (not (T.null actor) && (strictAdmin || M.socialEventOrganizerPartyId event == Just actor ||
        actor == T.pack (show (R.rrRequestedBy record)))) $ fail "Refund cancellation is not authorized"
    rows <- allocationRows ref
    unless (not (null rows)) $ fail "Refund allocation is absent"
    let allocated = [ticketKey | (Single ticketKey,_,_) <- rows]
    if R.rrStatus record == "cancelled" then
      unless (all (\(_,_,Single state) -> state == "cancelled") rows) $
        fail "Cancelled refund requires ticket reconciliation"
    else do
      unless (all (\(_,_,Single state) -> state == "reserved") rows &&
        all (\(Entity ticketKey ticket) -> ticketKey `notElem` allocated ||
          M.eventTicketStatus ticket == "refund_pending") tickets) $
        fail "Refund tickets cannot be released"
      actorId <- case reads (T.unpack actor) of
        [(value,"")] | value > 0 -> pure value
        _ -> fail "Refund cancellation requires an authenticated party"
      _ <- either (fail . T.unpack) pure =<< R.cancelRefundRequest ref actorId now
      -- The charge of an order with an open verified reversal is gone; its
      -- tickets are released as cancelled, never re-issued.
      reversed <- verifiedReversalOpen key
      forM_ allocated $ \ticketKey -> update ticketKey
        [M.EventTicketStatus =. (if reversed then "cancelled" else "issued"),M.EventTicketUpdatedAt =. now]
      rawExecute
        "UPDATE event_ticket_refund_allocation SET state='cancelled',updated_at=?\
        \ WHERE refund_id=?::uuid AND state='reserved'"
        [PersistUTCTime now,PersistText (R.refundReferenceId ref)]

-- Reuses the legacy organizer request identity; canonical refund UUID is a
-- separate immutable binding, never stored in the Stripe-specific column.
loadTicketRefundReference :: M.TicketRefundRequestId -> SqlPersistT IO (Maybe R.RefundReference)
loadTicketRefundReference key = do
  rows <- rawSql "SELECT CAST(refund_id AS TEXT) FROM event_ticket_refund_request_binding WHERE request_id=?"
    [toPersistValue key]
  case rows of
    [] -> pure Nothing
    [Single ref] -> pure (Just (R.RefundReference ref))
    _ -> fail "Ticket refund request binding is ambiguous"

requestTicketRefundForOrder :: Text -> M.SocialEventId -> M.EventTicketOrderId
  -> Maybe Int -> Maybe Text -> UTCTime -> SqlPersistT IO (Entity M.TicketRefundRequest)
requestTicketRefundForOrder actor eventKey orderKey requestedAmount reason now = withOrder orderKey $
  \event order tickets -> do
    unless (M.eventTicketOrderEventId order == eventKey && not (T.null actor) &&
      (M.socialEventOrganizerPartyId event == Just actor || M.eventTicketOrderBuyerPartyId order == Just actor)) $
      fail "Refund requester is not authorized for this order"
    actorId <- case reads (T.unpack actor) of
      [(value,"")] | value > 0 -> pure value
      _ -> fail "Refund requester must be an authenticated party"
    existing <- selectFirst [M.TicketRefundRequestOrderId ==. orderKey,
      M.TicketRefundRequestStatus <-. ["pending","processing"]] [Asc M.TicketRefundRequestId]
    case existing of
      Just entity@(Entity priorKey prior) -> do
        priorBinding <- loadTicketRefundReference priorKey
        unless (maybe False (const True) priorBinding) $ fail "Legacy refund requires separate reconciliation"
        unless (M.ticketRefundRequestRequestedByPartyId prior == Just actor &&
          M.ticketRefundRequestReason prior == reason &&
          maybe True (== M.ticketRefundRequestAmountCents prior) requestedAmount) $
          fail "A different refund request is already active for this order"
        pure entity
      Nothing -> do
        -- PayPal refunds are executed by the provider; staff-verified bank
        -- transfers and cash sales are returned by staff and completed with
        -- the reference of that return.
        bindings <- rawSql
          "SELECT runtime.checkout_id::text,attempt.id::text,attempt.environment,attempt.merchant_account_ref,\
          \ runtime.checkout_total_minor,runtime.currency,attempt.provider FROM event_ticket_checkout_runtime runtime\
          \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=runtime.checkout_id\
          \ WHERE runtime.order_id=? AND runtime.event_id=? AND attempt.provider IN ('paypal','bank_transfer','cash','payphone','placetopay')\
          \ AND attempt.status='succeeded' AND attempt.currency=runtime.currency\
          \ AND attempt.amount_minor=runtime.checkout_total_minor"
          [toPersistValue orderKey,toPersistValue eventKey]
        (checkout,attempt,environment,merchant,total,currency,provider) <- case bindings of
          [(Single checkout,Single attempt,Single environment,Single merchant,Single total,Single currency,Single providerText)] ->
            case (providerText :: Text) of
              "paypal" -> pure (checkout,attempt,environment,merchant,total,currency,C.ProviderPayPal)
              "bank_transfer" -> pure (checkout,attempt,environment,merchant,total,currency,C.ProviderBankTransfer)
              "cash" -> pure (checkout,attempt,environment,merchant,total,currency,C.ProviderCash)
              "payphone" -> pure (checkout,attempt,environment,merchant,total,currency,C.ProviderPayPhone)
              "placetopay" -> pure (checkout,attempt,environment,merchant,total,currency,C.ProviderPlaceToPay)
              _ -> fail "Refund requires one verified ticket payment"
          _ -> fail "Refund requires one verified ticket payment"
        parsedEnvironment <- case (environment :: Text) of
          "sandbox" -> pure C.CheckoutSandbox
          "production" -> pure C.CheckoutProduction
          _ -> fail "Unknown immutable payment environment"
        portions <- either (fail . T.unpack) pure $
          ticketRefundAmounts total (map (fromSqlKey . entityKey) tickets)
        reversed <- if provider == C.ProviderPayPhone then verifiedReversalOpen orderKey else pure False
        let available = [ (key,amount) | (key,amount) <- portions,
              Entity ticketKey ticket <- tickets,fromSqlKey ticketKey == key,
              reservable reversed ticket,M.eventTicketCheckedInAt ticket == Nothing,
              M.eventTicketCurrentHolderPartyId ticket == M.eventTicketOriginalHolderPartyId ticket ]
            target = maybe (sum (map snd available)) fromIntegral requestedAmount
            -- Stable allocation has at most two adjacent cent amounts. Search
            -- their counts (at most 101 squared), not exponential ticket subsets
            -- or a prefix that excludes a valid remainder-cent ticket.
            lowAmount = minimum (total : map snd available)
            low = filter ((== lowAmount) . snd) available
            high = filter ((/= lowAmount) . snd) available
            counts = [(lo,hi) | lo <- [0..length low], hi <- [0..length high]]
            matches (lo,hi) = toInteger lo * toInteger lowAmount +
              toInteger hi * (toInteger lowAmount + 1) == toInteger target
            selected = case find matches counts of
              Just (lo,hi) -> take lo low <> take hi high
              Nothing -> []
        unless (target > 0 && sum (map snd selected) == target &&
            target <= fromIntegral (maxBound :: Int)) $
          fail "Refund must select a whole number of available tickets"
        -- PayPhone reverses a charge only whole and only on its own day;
        -- a Placetopay reverse is of the whole transaction as well.
        when (provider `elem` [C.ProviderPayPhone, C.ProviderPlaceToPay]
            && (target /= total || length selected /= length tickets)) $
          fail "This provider can only reverse the whole order"
        let request = M.TicketRefundRequest orderKey (Just actor) reason (fromIntegral target)
              "pending" Nothing Nothing Nothing Nothing Nothing now now
        requestKey <- insert request
        result <- requestTicketRefund actor eventKey orderKey R.RefundCreation
          { R.rcCheckout=C.CheckoutReference checkout,R.rcPaymentAttempt=C.PaymentAttemptReference attempt
          , R.rcProvider=provider,R.rcEnvironment=parsedEnvironment,R.rcMerchantRef=merchant
          , R.rcAmountMinor=target,R.rcCurrency=currency,R.rcReasonCode="customer_request"
          , R.rcIdempotencyKey="event-ticket-refund-request-" <> T.pack (show (fromSqlKey requestKey))
          , R.rcRequestedBy=actorId,R.rcCreatedAt=now } (map (toSqlKey . fst) selected)
        record <- either (fail . T.unpack) pure result
        rawExecute "INSERT INTO event_ticket_refund_request_binding(request_id,refund_id,created_at) VALUES (?,?::uuid,?)"
          [toPersistValue requestKey,PersistText (R.refundReferenceId (R.rrReference record)),PersistUTCTime now]
        pure (Entity requestKey request)

-- Captured gross and completed refunds are independent of legacy order status.
-- A fully refunded order still had gross revenue; partial refunds must reduce net.
capturedTicketRevenue :: M.SocialEventId -> Text
  -> SqlPersistT IO [(M.EventTicketOrderId,Int64,Int64)]
capturedTicketRevenue eventKey currency = do
  rows <- rawSql
    "SELECT runtime.order_id,checkout.paid_minor,checkout.refunded_minor,checkout.currency\
    \ FROM event_ticket_checkout_runtime runtime\
    \ JOIN commerce_checkout_session checkout ON checkout.id=runtime.checkout_id\
    \ WHERE runtime.event_id=? AND checkout.paid_minor>0"
    [toPersistValue eventKey]
  forM rows $ \(Single order,Single paid,Single refunded,Single storedCurrency) -> do
    unless (storedCurrency == currency && paid > 0 && refunded >= 0 && refunded <= paid) $
      fail "Ticket revenue currency or monetary evidence is inconsistent"
    pure (order,paid,refunded)

-- | An issued ticket can be reserved for a refund. A ticket cancelled by hand
-- can too, but only while a verified provider reversal of its order is open.
reservable :: Bool -> M.EventTicket -> Bool
reservable reversed ticket = M.eventTicketStatus ticket == "issued"
  || (reversed && M.eventTicketStatus ticket == "cancelled")

-- | Moves an order whose every ticket is refunded out of the issued
-- fulfillment states, so confirmation delivery and any reader of the runtime
-- see it as refunded. Runs inside the refund completion transaction.
retireRuntimeFulfillment :: M.EventTicketOrderId -> UTCTime -> SqlPersistT IO ()
retireRuntimeFulfillment key now = do
  current <- rawSql
    "SELECT fulfillment_status FROM event_ticket_checkout_runtime WHERE order_id=? FOR UPDATE"
    [toPersistValue key] :: SqlPersistT IO [Single Text]
  case current of
    [Single previous] | previous `elem` ["issued","transfer_requested","transferred"] -> do
      rawExecute
        "UPDATE event_ticket_checkout_runtime SET fulfillment_status='refunded',updated_at=?\
        \ WHERE order_id=? AND fulfillment_status=?"
        [PersistUTCTime now,toPersistValue key,PersistText previous]
      rawExecute
        "INSERT INTO event_ticket_fulfillment_event(order_id,from_status,to_status,actor_type,reason_code,notes)\
        \ VALUES (?,?,'refunded','system','refund_verified','Every ticket of the order was refunded after verified provider evidence')"
        [toPersistValue key,PersistText previous]
    _ -> pure ()

-- | A provider-side reversal of a whole verified ticket charge: an "Anular"
-- in PayPhone Business, which no notification announces, or a same-day
-- reverse TDF requested. Every field comes from the database binding and an
-- authenticated provider answer, never from a callback.
data TicketReversal = TicketReversal
  { trCheckout :: C.CheckoutReference
  , trAttempt :: C.PaymentAttemptReference
  , trProvider :: C.PaymentProvider
  , trEnvironment :: C.CheckoutEnvironment
  , trMerchantRef :: Text
  , trProviderResource :: Text
    -- ^ The binding's provider resource; the review exception is keyed by it.
  , trMerchantReference :: Text
    -- ^ The immutable client transaction ID the reversal was observed for.
  , trAmountMinor :: Int64
  , trCurrency :: Text
  , trCorrelationId :: Text
  , trOccurredAt :: UTCTime
  }

data TicketReversalOutcome
  = ReversalRecorded R.RefundReference
  | ReversalAlreadyRecorded
  | ReversalNeedsReview Text
  deriving (Eq, Show)

data ReversalRefundView = ReversalRefundView
  { rrvReference :: R.RefundReference
  , rrvStatus :: Text
  , rrvAmountMinor :: Int64
  , rrvProviderRefundId :: Maybe Text
  , rrvAllocated :: Bool
  } deriving (Eq, Show)

data ReversalSnapshot = ReversalSnapshot
  { rsCheckoutStatus :: Text
  , rsPaidMinor :: Int64
  , rsRefundedMinor :: Int64
  , rsReversalMinor :: Int64
  , rsRefunds :: [ReversalRefundView]
  } deriving (Eq, Show)

data ReversalPlan
  = PlanAlreadyRecorded
  | PlanCompleteExisting R.RefundReference
  | PlanReview Text
  deriving (Eq, Show)

-- | The stable provider evidence ID of a whole-charge reversal. One charge
-- has at most one reversal, and commerce_refund.provider_refund_id is unique,
-- so replaying the same observation can never complete a second refund.
providerReversalReference :: C.PaymentProvider -> Text -> Text
providerReversalReference provider merchantReference =
  T.take 256 (C.paymentProviderText provider <> "-reversal-" <> merchantReference)

-- | Pure decision for a verified whole-charge reversal. Evidence completes
-- only a whole-order refund that two different parties already requested and
-- approved (it is processing). Like an external PayPal refund, a reversal
-- with no such refund is never turned into an invented refund: it opens the
-- external_reversal_detected review, which fences admission until the
-- organizer request and a different approver record it.
planTicketReversal :: Text -> ReversalSnapshot -> ReversalPlan
planTicketReversal reversalId snapshot
  | rsReversalMinor snapshot <= 0 || rsReversalMinor snapshot /= rsPaidMinor snapshot =
      PlanReview "reversal_amount_mismatch"
  | any recordedHere refunds =
      if rsCheckoutStatus snapshot == "refunded" && rsRefundedMinor snapshot == rsPaidMinor snapshot
        then PlanAlreadyRecorded else PlanReview "reversal_projection_inconsistent"
  | any ((== "succeeded") . rrvStatus) refunds = PlanReview "prior_refund_recorded"
  | rsCheckoutStatus snapshot /= "paid" || rsRefundedMinor snapshot /= 0 =
      PlanReview "checkout_not_paid"
  | [own] <- filter active refunds
  , rrvStatus own == "processing"
  , rrvAmountMinor own == rsPaidMinor snapshot
  , rrvAllocated own
  , maybe True (== reversalId) (rrvProviderRefundId own) =
      PlanCompleteExisting (rrvReference own)
  | any active refunds = PlanReview "refund_awaiting_approval"
  | otherwise = PlanReview "awaiting_two_party_refund"
  where
    refunds = rsRefunds snapshot
    recordedHere refund =
      rrvStatus refund == "succeeded" && rrvProviderRefundId refund == Just reversalId
    active refund = rrvStatus refund `elem` ["requested","approved","processing","failed"]

-- | True while a verified PayPhone reversal of this order awaits its
-- two-party refund record. Only then may tickets that staff already
-- cancelled by hand be reserved for that refund.
verifiedReversalOpen :: M.EventTicketOrderId -> SqlPersistT IO Bool
verifiedReversalOpen key = do
  rows <- rawSql
    "SELECT EXISTS(SELECT 1 FROM event_ticket_checkout_runtime runtime\
    \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=runtime.checkout_id AND attempt.status='succeeded'\
    \ JOIN commerce_provider_binding binding ON binding.payment_attempt_id=attempt.id\
    \ AND binding.provider=attempt.provider AND binding.environment=attempt.environment\
    \ AND binding.merchant_account_ref=attempt.merchant_account_ref\
    \ JOIN commerce_reconciliation_exception exception ON exception.provider=binding.provider\
    \ AND exception.environment=binding.environment AND exception.merchant_account_ref=binding.merchant_account_ref\
    \ AND exception.provider_reference=binding.provider_resource_id\
    \ AND exception.internal_reference=runtime.order_id::text\
    \ WHERE runtime.order_id=? AND binding.provider='payphone' AND binding.resource_type='sale'\
    \ AND exception.exception_type='external_reversal_detected' AND exception.status IN ('open','assigned'))"
    [toPersistValue key]
  pure (rows == [Single True])

-- | Apply a verified whole-charge reversal in ONE caller-owned transaction.
-- Completion uses the canonical refund store, so the payment intent, checkout
-- totals, ledger, credit note, refund audit, tickets, inventory, order and
-- runtime move together or not at all, and the order's open reversal review
-- is resolved. Any other state opens (or keeps) that review.
recordTicketReversal :: TicketReversal -> SqlPersistT IO TicketReversalOutcome
recordTicketReversal reversal = do
  orders <- rawSql
    "SELECT order_id FROM event_ticket_checkout_runtime WHERE checkout_id=?::uuid"
    [checkoutParameter] :: SqlPersistT IO [Single M.EventTicketOrderId]
  case orders of
    [Single orderKey] -> withOrder orderKey $ \_ _ _ -> do
      checkouts <- rawSql
        "SELECT checkout.status,checkout.paid_minor,checkout.refunded_minor\
        \ FROM commerce_checkout_session checkout\
        \ JOIN commerce_payment_attempt attempt ON attempt.checkout_id=checkout.id\
        \ WHERE checkout.id=?::uuid AND attempt.id=?::uuid AND checkout.domain_type='event_ticket_order'\
        \ AND attempt.status='succeeded' AND attempt.provider=? AND attempt.environment=?\
        \ AND attempt.merchant_account_ref=? AND attempt.amount_minor=? AND attempt.currency=?\
        \ AND checkout.currency=attempt.currency FOR UPDATE OF checkout"
        [ checkoutParameter, attemptParameter
        , PersistText (C.paymentProviderText (trProvider reversal))
        , PersistText (C.checkoutEnvironmentText (trEnvironment reversal))
        , PersistText (trMerchantRef reversal), PersistInt64 (trAmountMinor reversal)
        , PersistText (trCurrency reversal)
        ] :: SqlPersistT IO [(Single Text,Single Int64,Single Int64)]
      case checkouts of
        [(Single status,Single paid,Single refunded)] -> do
          refundRows <- rawSql
            "SELECT refund.id::text,refund.status,refund.amount_minor,refund.provider_refund_id,\
            \ EXISTS(SELECT 1 FROM event_ticket_refund_allocation allocation WHERE allocation.refund_id=refund.id)\
            \ FROM commerce_refund refund WHERE refund.checkout_id=?::uuid ORDER BY refund.created_at,refund.id\
            \ FOR UPDATE OF refund"
            [checkoutParameter]
            :: SqlPersistT IO [(Single Text,Single Text,Single Int64,Single (Maybe Text),Single Bool)]
          let snapshot = ReversalSnapshot
                { rsCheckoutStatus = status, rsPaidMinor = paid, rsRefundedMinor = refunded
                , rsReversalMinor = trAmountMinor reversal
                , rsRefunds =
                    [ ReversalRefundView (R.RefundReference ref) refundStatus amount providerId allocated
                    | (Single ref,Single refundStatus,Single amount,Single providerId,Single allocated) <- refundRows ]
                }
          case planTicketReversal reversalId snapshot of
            PlanAlreadyRecorded -> pure ReversalAlreadyRecorded
            PlanReview code -> review orderKey code
            PlanCompleteExisting ref -> complete orderKey ref
        _ -> review orderKey "payment_binding_mismatch"
    _ -> fail "Reversal must bind exactly one canonical ticket order"
  where
    checkoutParameter = PersistText (C.checkoutReferenceId (trCheckout reversal))
    attemptParameter = PersistText (C.paymentAttemptReferenceId (trAttempt reversal))
    now = trOccurredAt reversal
    reversalId = providerReversalReference (trProvider reversal) (trMerchantReference reversal)
    orderText :: M.EventTicketOrderId -> Text
    orderText orderKey = T.pack (show (fromSqlKey orderKey))
    complete orderKey ref = do
      either (fail . T.unpack) pure =<< R.recordRefundPending ref reversalId now
      _ <- completeTicketRefund R.VerifiedRefund
        { R.vrRefund = ref, R.vrProviderRefund = reversalId
        , R.vrAmountMinor = trAmountMinor reversal, R.vrCurrency = trCurrency reversal
        , R.vrOccurredAt = now, R.vrCorrelationId = trCorrelationId reversal
        }
      rawExecute
        "UPDATE commerce_reconciliation_exception SET status='resolved',resolved_at=?,\
        \ resolution_notes=? WHERE provider=? AND environment=? AND merchant_account_ref=?\
        \ AND exception_type='external_reversal_detected' AND internal_reference=?\
        \ AND provider_reference=? AND status IN ('open','assigned')"
        [ PersistUTCTime now
        , PersistText ("Canonical refund " <> R.refundReferenceId ref <> " recorded from verified provider reversal evidence")
        , PersistText (C.paymentProviderText (trProvider reversal))
        , PersistText (C.checkoutEnvironmentText (trEnvironment reversal))
        , PersistText (trMerchantRef reversal), PersistText (orderText orderKey)
        , PersistText (trProviderResource reversal)
        ]
      audit "provider_reversal_recorded" (Just ref) Nothing
      pure (ReversalRecorded ref)
    review orderKey code = do
      C.recordReconciliationException (trProvider reversal) (trEnvironment reversal)
        (trMerchantRef reversal) "external_reversal_detected" (orderText orderKey)
        (trProviderResource reversal) (trAmountMinor reversal) (Just (trAmountMinor reversal))
        (trCurrency reversal) now
      audit "provider_reversal_review" Nothing (Just code)
      pure (ReversalNeedsReview code)
    audit :: Text -> Maybe R.RefundReference -> Maybe Text -> SqlPersistT IO ()
    audit eventType ref code = rawExecute
      "INSERT INTO commerce_checkout_audit_event\
      \ (checkout_id,event_type,actor_type,correlation_id,metadata)\
      \ VALUES (?::uuid,?,'provider',?,jsonb_strip_nulls(jsonb_build_object(\
      \ 'provider',?::text,'refund_id',?::text,'review_code',?::text,'amount_minor',?::bigint)))"
      [ checkoutParameter, PersistText eventType, PersistText (trCorrelationId reversal)
      , PersistText (C.paymentProviderText (trProvider reversal))
      , maybe PersistNull (PersistText . R.refundReferenceId) ref
      , maybe PersistNull PersistText code
      , PersistInt64 (trAmountMinor reversal)
      ]
