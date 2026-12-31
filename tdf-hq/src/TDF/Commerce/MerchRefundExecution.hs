{-# LANGUAGE OverloadedStrings #-}

-- | MKT-MERCH-REFUND-EXEC-001 (ADR 0141). The decisions behind executing an
-- approved refund of a store order, apart from the reads that feed them.
--
-- The shared refund ledger ("TDF.Commerce.RefundStore") is the authority on
-- money: its @processing@ status is a permit to ask the provider exactly once
-- and it never expires. This module decides what one more call to "execute"
-- may do given what is already recorded, so that a retry, a second person or
-- a restarted server never asks the provider a second time.
module TDF.Commerce.MerchRefundExecution
  ( RefundRail(..)
  , refundRailForProvider
  , refundRailText
  , ExecutionState(..)
  , executionStateText
  , parseExecutionState
  , ExecutionEvent(..)
  , advanceExecution
  , RefundFacts(..)
  , ExecutionStep(..)
  , decideExecution
  , decideManualReceipt
  , decideProviderReference
  ) where

import           Data.Int (Int64)
import           Data.Maybe (isJust)
import           Data.Text (Text)
import qualified Data.Text as T

-- | How the money of a refund goes back. PayPal has a refund call this system
-- can make and read back. Every other method is returned outside TDF and
-- proven with a receipt.
data RefundRail = RailPayPal | RailManual
  deriving (Eq, Show)

refundRailForProvider :: Text -> RefundRail
refundRailForProvider provider
  | T.toLower (T.strip provider) == "paypal" = RailPayPal
  | otherwise = RailManual

refundRailText :: RefundRail -> Text
refundRailText RailPayPal = "paypal"
refundRailText RailManual = "manual"

-- | How far an execution got. There is no state for "the provider refused":
-- the transport infers nothing from an error, so a request without a verified
-- answer is 'OutcomeUnknown' and keeps the refund's balance reserved.
data ExecutionState
  = Executing
  -- ^ The permit was taken. If nothing follows (the server stopped), nobody
  -- knows whether the provider was asked.
  | AwaitingReadback
  -- ^ The provider named a refund. It counts once the provider's own record
  -- of it is read back and matches.
  | OutcomeUnknown
  -- ^ The request had no usable answer.
  | Succeeded
  deriving (Eq, Show, Enum, Bounded)

executionStateText :: ExecutionState -> Text
executionStateText Executing = "executing"
executionStateText AwaitingReadback = "awaiting_readback"
executionStateText OutcomeUnknown = "outcome_unknown"
executionStateText Succeeded = "succeeded"

parseExecutionState :: Text -> Maybe ExecutionState
parseExecutionState raw = lookup raw [(executionStateText state, state) | state <- [minBound .. maxBound]]

data ExecutionEvent
  = ProviderNamedRefund
  -- ^ The provider answered with a refund identifier, or staff found it in
  -- the provider's panel.
  | NoUsableAnswer
  | VerifiedComplete
  -- ^ The provider's record was read back and matches, or a receipt of a
  -- refund made by hand was recorded.
  deriving (Eq, Show, Enum, Bounded)

-- | The only moves an execution makes. It never goes back, and nothing leaves
-- 'Succeeded'. The database enforces the same table
-- (@merch_refund_execution_guard@).
advanceExecution :: ExecutionState -> ExecutionEvent -> Maybe ExecutionState
advanceExecution Executing ProviderNamedRefund = Just AwaitingReadback
advanceExecution Executing NoUsableAnswer = Just OutcomeUnknown
advanceExecution Executing VerifiedComplete = Just Succeeded
advanceExecution OutcomeUnknown ProviderNamedRefund = Just AwaitingReadback
advanceExecution OutcomeUnknown VerifiedComplete = Just Succeeded
advanceExecution AwaitingReadback VerifiedComplete = Just Succeeded
advanceExecution _ _ = Nothing

-- | What is recorded about a refund when someone asks to execute it.
data RefundFacts = RefundFacts
  { rfStatus           :: Text
  -- ^ Status in the shared refund ledger.
  , rfRequestedBy      :: Int64
  , rfApprovedBy       :: Maybe Int64
  , rfRail             :: RefundRail
  , rfExecution        :: Maybe ExecutionState
  , rfProviderRefundId :: Maybe Text
  } deriving (Eq, Show)

data ExecutionStep
  = AskProvider
  -- ^ Take the permit and send the one refund request.
  | ReadProviderRecord
  -- ^ The provider already named a refund: only read it back.
  | WaitForStaff
  -- ^ The permit was used and nobody knows the outcome. Nothing is sent.
  | NothingLeft
  -- ^ The refund is complete.
  deriving (Eq, Show)

-- | The two-person rule, on what is recorded: a person other than the
-- requester approved, and the person acting now is not the requester.
independent :: Int64 -> RefundFacts -> Bool
independent actor facts =
  actor > 0 && actor /= rfRequestedBy facts
    && maybe False (\approver -> approver > 0 && approver /= rfRequestedBy facts) (rfApprovedBy facts)

-- | What "execute" may do. A refund is sent to the provider only from
-- @approved@, by someone who did not request it, on the PayPal rail. From
-- @processing@ nothing is ever sent again.
decideExecution :: Int64 -> RefundFacts -> Either Text ExecutionStep
decideExecution actor facts
  | rfStatus facts == "succeeded" = Right NothingLeft
  | rfStatus facts `elem` ["requested", "cancelled", "failed"] || not (independent actor facts) =
      Left "A refund is executed after a different person approved it, by someone other than its requester"
  | rfRail facts == RailManual =
      Left "This payment method is refunded outside TDF. Record the receipt of the refund instead"
  | rfStatus facts == "approved" && rfExecution facts == Nothing = Right AskProvider
  | rfStatus facts == "processing" && isJust (rfProviderRefundId facts) = Right ReadProviderRecord
  | rfStatus facts == "processing" = Right WaitForStaff
  | otherwise = Left "This refund cannot be executed in its current state"

-- | Whether a receipt of a refund made by hand may be recorded now.
decideManualReceipt :: Int64 -> RefundFacts -> Either Text ()
decideManualReceipt actor facts
  | rfRail facts /= RailManual =
      Left "A PayPal refund is confirmed by PayPal's own record, not by a receipt"
  | rfStatus facts == "succeeded" = Left "This refund is already complete"
  | not (independent actor facts) =
      Left "The receipt is recorded after a different person approved the refund, by someone other than its requester"
  | rfStatus facts == "approved" && rfExecution facts == Nothing = Right ()
  | rfStatus facts == "processing" && rfExecution facts `elem` [Just Executing, Just OutcomeUnknown] = Right ()
  | otherwise = Left "This refund is not waiting for a receipt"

-- | Whether staff may attach a refund identifier found in PayPal's panel. It
-- is only a candidate to read back, never proof, and it never replaces an
-- identifier already recorded.
decideProviderReference :: Int64 -> RefundFacts -> Either Text ()
decideProviderReference actor facts
  | rfRail facts /= RailPayPal = Left "Only a PayPal refund has a provider record to read back"
  | not (independent actor facts) =
      Left "The provider reference is recorded by someone other than the refund's requester, after approval"
  | rfStatus facts /= "processing" || rfExecution facts `notElem` [Just Executing, Just OutcomeUnknown] =
      Left "Only a refund whose outcome is unknown takes a provider reference"
  | isJust (rfProviderRefundId facts) = Left "This refund already names its provider refund"
  | otherwise = Right ()
