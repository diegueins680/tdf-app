-- MKT-MERCH-FEE-001 and MKT-MERCH-REFUND-EXEC-001 (ADR 0141).
--
-- 1. The processor's cost of each paid store order is a recorded fact with a
--    source, or it is unknown. An order whose cost is unknown cannot enter a
--    settlement. Nothing here guesses a cost.
-- 2. An approved refund of a store order can be executed: at PayPal through
--    the shared refund ledger, or outside TDF with a receipt recorded by a
--    person who did not request it.
--
-- Forward-only and repeatable. It turns no switch on: every refund route stays
-- behind `merch.refunds`, which is off everywhere.
BEGIN;
SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

-- ---------------------------------------------------------------------------
-- 1. Processor cost per order
-- ---------------------------------------------------------------------------

-- 'unknown' is the state of every order until a source says otherwise. Zero is
-- a cost only when a source recorded zero.
ALTER TABLE merch_order ADD COLUMN IF NOT EXISTS processor_fee_status TEXT NOT NULL DEFAULT 'unknown';
DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM merch_order WHERE processor_fee_status IN ('unknown','no_fee') AND processor_fee_minor <> 0) THEN
    RAISE EXCEPTION 'A store order carries a processor cost without a recorded source; review it before this migration';
  END IF;
END $$;
ALTER TABLE merch_order DROP CONSTRAINT IF EXISTS merch_order_processor_fee_status_check;
ALTER TABLE merch_order ADD CONSTRAINT merch_order_processor_fee_status_check
  CHECK (processor_fee_status IN ('unknown','provider_reported','staff_recorded','no_fee'));
ALTER TABLE merch_order DROP CONSTRAINT IF EXISTS merch_order_processor_fee_unknown_is_zero_check;
ALTER TABLE merch_order ADD CONSTRAINT merch_order_processor_fee_unknown_is_zero_check
  CHECK (processor_fee_status NOT IN ('unknown','no_fee') OR processor_fee_minor = 0);

-- Every change of an order's processor cost is one row here. The order's own
-- columns only ever repeat the newest row.
CREATE TABLE IF NOT EXISTS merch_order_processor_fee (
  seq BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  order_id UUID NOT NULL REFERENCES merch_order(id) ON DELETE RESTRICT,
  source TEXT NOT NULL,
  amount_minor BIGINT NOT NULL,
  currency TEXT NOT NULL,
  previous_status TEXT NOT NULL DEFAULT 'unknown',
  previous_amount_minor BIGINT NOT NULL DEFAULT 0,
  provider TEXT,
  provider_reference TEXT,
  evidence_reference TEXT,
  note TEXT,
  recorded_by BIGINT REFERENCES party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT merch_order_processor_fee_source_check
    CHECK (source IN ('provider_reported','staff_recorded','no_fee')),
  CONSTRAINT merch_order_processor_fee_amount_check
    CHECK (amount_minor >= 0 AND (source <> 'no_fee' OR amount_minor = 0)),
  CONSTRAINT merch_order_processor_fee_currency_check CHECK (currency ~ '^[A-Z]{3}$'),
  CONSTRAINT merch_order_processor_fee_staff_check
    CHECK (source <> 'staff_recorded' OR (recorded_by IS NOT NULL AND evidence_reference IS NOT NULL
      AND length(trim(evidence_reference)) BETWEEN 3 AND 160)),
  CONSTRAINT merch_order_processor_fee_provider_check
    CHECK (source <> 'provider_reported' OR (provider IS NOT NULL AND provider_reference IS NOT NULL)),
  CONSTRAINT merch_order_processor_fee_note_check
    CHECK (note IS NULL OR length(trim(note)) BETWEEN 1 AND 2000)
);
CREATE INDEX IF NOT EXISTS merch_order_processor_fee_order_idx
  ON merch_order_processor_fee(order_id, seq DESC);

-- Admission. Returning NULL records nothing: the fact is already known, or a
-- better source already spoke.
CREATE OR REPLACE FUNCTION merch_order_processor_fee_admit()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  target merch_order%ROWTYPE;
BEGIN
  SELECT * INTO target FROM merch_order WHERE id = NEW.order_id FOR UPDATE;
  IF NOT FOUND THEN
    RAISE EXCEPTION 'Processor cost names an unknown store order';
  END IF;
  -- A fully refunded order keeps the cost of its payment, so it can still be
  -- recorded: the settlement nets it (section 4).
  IF target.payment_status NOT IN ('paid','partially_refunded','refunded') THEN
    RAISE EXCEPTION 'A processor cost is recorded only for a paid store order';
  END IF;
  IF NEW.currency <> target.currency THEN
    RAISE EXCEPTION 'A processor cost is recorded in the currency of its order';
  END IF;
  IF target.processor_fee_status = NEW.source AND target.processor_fee_minor = NEW.amount_minor THEN
    RETURN NULL;
  END IF;
  IF NEW.source IN ('provider_reported','no_fee') AND target.processor_fee_status <> 'unknown' THEN
    RETURN NULL;
  END IF;
  IF NEW.source = 'staff_recorded' AND target.processor_fee_status NOT IN ('unknown','staff_recorded') THEN
    RAISE EXCEPTION 'The processor cost of this order was reported by its payment method and is not edited by hand';
  END IF;
  IF target.settlement_status NOT IN ('not_ready','ready') THEN
    RAISE EXCEPTION 'This order is already in a settlement; its processor cost can no longer change';
  END IF;
  IF NEW.amount_minor > target.product_subtotal_minor - target.discount_minor + target.shipping_minor
       + target.tax_minor - target.tdf_commission_minor THEN
    RAISE EXCEPTION 'The processor cost exceeds what the seller is owed for this order';
  END IF;
  NEW.previous_status := target.processor_fee_status;
  NEW.previous_amount_minor := target.processor_fee_minor;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_order_processor_fee_admit_trigger ON merch_order_processor_fee;
CREATE TRIGGER merch_order_processor_fee_admit_trigger
  BEFORE INSERT ON merch_order_processor_fee
  FOR EACH ROW EXECUTE FUNCTION merch_order_processor_fee_admit();

CREATE OR REPLACE FUNCTION merch_order_processor_fee_apply()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  UPDATE merch_order SET
    processor_fee_minor = NEW.amount_minor,
    processor_fee_status = NEW.source,
    seller_net_minor = product_subtotal_minor - discount_minor + shipping_minor + tax_minor
      - tdf_commission_minor - NEW.amount_minor,
    updated_at = now()
  WHERE id = NEW.order_id;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_order_processor_fee_apply_trigger ON merch_order_processor_fee;
CREATE TRIGGER merch_order_processor_fee_apply_trigger
  AFTER INSERT ON merch_order_processor_fee
  FOR EACH ROW EXECUTE FUNCTION merch_order_processor_fee_apply();

DROP TRIGGER IF EXISTS merch_order_processor_fee_immutable_trigger ON merch_order_processor_fee;
CREATE TRIGGER merch_order_processor_fee_immutable_trigger
  BEFORE UPDATE OR DELETE ON merch_order_processor_fee
  FOR EACH ROW EXECUTE FUNCTION merch_reject_immutable_mutation();

-- The order's snapshot guard, with one rule replaced. Before: a processor cost
-- could only rise (or fall on a refunded order), with no record of why. Now:
-- the cost and its status change only to what the newest ledger row says.
-- Everything else in this function is unchanged from
-- 2026-09-07_artist_merch_storefronts.sql.
CREATE OR REPLACE FUNCTION merch_protect_order_snapshots()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF (OLD.store_id, OLD.currency, OLD.product_subtotal_minor, OLD.discount_minor, OLD.tax_minor,
      OLD.shipping_minor, OLD.tdf_commission_bps, OLD.tdf_commission_minor, OLD.total_minor,
      OLD.shipping_method, OLD.shipping_zone_snapshot, OLD.recipient_snapshot,
      OLD.policy_snapshot, OLD.commission_snapshot, OLD.create_idempotency_key, OLD.create_request_sha256)
     IS DISTINCT FROM
     (NEW.store_id, NEW.currency, NEW.product_subtotal_minor, NEW.discount_minor, NEW.tax_minor,
      NEW.shipping_minor, NEW.tdf_commission_bps, NEW.tdf_commission_minor, NEW.total_minor,
      NEW.shipping_method, NEW.shipping_zone_snapshot, NEW.recipient_snapshot,
      NEW.policy_snapshot, NEW.commission_snapshot, NEW.create_idempotency_key, NEW.create_request_sha256) THEN
    RAISE EXCEPTION 'Merch order commercial snapshots are immutable';
  END IF;
  IF (NEW.processor_fee_minor, NEW.processor_fee_status)
     IS DISTINCT FROM (OLD.processor_fee_minor, OLD.processor_fee_status)
     AND NOT EXISTS (
       SELECT 1 FROM merch_order_processor_fee entry
       WHERE entry.order_id = NEW.id
         AND entry.seq = (SELECT max(newest.seq) FROM merch_order_processor_fee newest WHERE newest.order_id = NEW.id)
         AND entry.amount_minor = NEW.processor_fee_minor AND entry.source = NEW.processor_fee_status
     ) THEN
    RAISE EXCEPTION 'Processor fees can only be corrected through an audited adjustment';
  END IF;
  RETURN NEW;
END $$;

-- A settlement never includes an order whose processor cost is unknown,
-- whatever prepares it.
CREATE OR REPLACE FUNCTION merch_settlement_order_requires_processor_fee()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF EXISTS (SELECT 1 FROM merch_order WHERE id = NEW.order_id AND processor_fee_status = 'unknown') THEN
    RAISE EXCEPTION 'A settlement cannot include an order whose processor cost is unknown';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_settlement_order_processor_fee_trigger ON merch_settlement_order;
CREATE TRIGGER merch_settlement_order_processor_fee_trigger
  BEFORE INSERT ON merch_settlement_order
  FOR EACH ROW EXECUTE FUNCTION merch_settlement_order_requires_processor_fee();

-- ---------------------------------------------------------------------------
-- 2. Executing an approved refund
-- ---------------------------------------------------------------------------

-- One row per refund that someone started to execute. The shared refund ledger
-- (commerce_refund) stays the authority on money: 'processing' there is the
-- permit to ask the provider once, and only a verified completion makes it
-- 'succeeded'. This row says how far the execution got, so a retry or a
-- restart never asks the provider a second time.
CREATE TABLE IF NOT EXISTS merch_refund_execution (
  refund_id UUID PRIMARY KEY REFERENCES merch_refund_case(refund_id) ON DELETE RESTRICT,
  order_id UUID NOT NULL REFERENCES merch_order(id) ON DELETE RESTRICT,
  rail TEXT NOT NULL,
  state TEXT NOT NULL DEFAULT 'executing',
  provider_capture_id TEXT,
  provider_status TEXT,
  provider_fee_refunded_minor BIGINT,
  claimed_by BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  claimed_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  completed_at TIMESTAMPTZ,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT merch_refund_execution_rail_check CHECK (rail IN ('paypal','manual')),
  CONSTRAINT merch_refund_execution_state_check
    CHECK (state IN ('executing','awaiting_readback','outcome_unknown','succeeded')),
  CONSTRAINT merch_refund_execution_capture_check
    CHECK ((rail = 'paypal') = (provider_capture_id IS NOT NULL)),
  CONSTRAINT merch_refund_execution_fee_check
    CHECK (provider_fee_refunded_minor IS NULL OR provider_fee_refunded_minor >= 0),
  CONSTRAINT merch_refund_execution_completed_check
    CHECK ((state = 'succeeded') = (completed_at IS NOT NULL))
);
CREATE INDEX IF NOT EXISTS merch_refund_execution_order_idx
  ON merch_refund_execution(order_id, claimed_at DESC);

-- The execution only moves forward, and a completed one never changes.
--   executing         -> awaiting_readback | outcome_unknown | succeeded
--   outcome_unknown   -> awaiting_readback | succeeded
--   awaiting_readback -> succeeded
CREATE OR REPLACE FUNCTION merch_refund_execution_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF TG_OP = 'DELETE' THEN
    RAISE EXCEPTION 'A refund execution is kept with its refund';
  END IF;
  IF (NEW.refund_id, NEW.order_id, NEW.rail, NEW.provider_capture_id, NEW.claimed_by, NEW.claimed_at)
     IS DISTINCT FROM (OLD.refund_id, OLD.order_id, OLD.rail, OLD.provider_capture_id, OLD.claimed_by, OLD.claimed_at) THEN
    RAISE EXCEPTION 'A refund execution belongs to one refund, one rail and the person who started it';
  END IF;
  IF OLD.state = 'succeeded' THEN
    -- What the provider said about the completed refund is filled in once.
    IF (NEW.state, NEW.completed_at) IS DISTINCT FROM (OLD.state, OLD.completed_at)
       OR (OLD.provider_fee_refunded_minor IS NOT NULL
           AND NEW.provider_fee_refunded_minor IS DISTINCT FROM OLD.provider_fee_refunded_minor)
       OR (OLD.provider_status = 'COMPLETED' AND NEW.provider_status IS DISTINCT FROM 'COMPLETED') THEN
      RAISE EXCEPTION 'A completed refund execution never changes';
    END IF;
    RETURN NEW;
  END IF;
  IF NEW.state <> OLD.state AND NOT (
       (OLD.state = 'executing' AND NEW.state IN ('awaiting_readback','outcome_unknown','succeeded'))
    OR (OLD.state = 'outcome_unknown' AND NEW.state IN ('awaiting_readback','succeeded'))
    OR (OLD.state = 'awaiting_readback' AND NEW.state = 'succeeded')) THEN
    RAISE EXCEPTION 'A refund execution cannot move from % to %', OLD.state, NEW.state;
  END IF;
  IF NEW.state = 'succeeded' AND NOT EXISTS (
       SELECT 1 FROM commerce_refund refund WHERE refund.id = NEW.refund_id AND refund.status = 'succeeded') THEN
    RAISE EXCEPTION 'A refund execution completes only with its verified refund';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_refund_execution_guard_trigger ON merch_refund_execution;
CREATE TRIGGER merch_refund_execution_guard_trigger
  BEFORE UPDATE OR DELETE ON merch_refund_execution
  FOR EACH ROW EXECUTE FUNCTION merch_refund_execution_guard();

-- The execution completes in the same transaction as its refund: the moment
-- the shared ledger records the verified refund, whoever records it.
CREATE OR REPLACE FUNCTION merch_refund_execution_complete()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.status = 'succeeded' AND OLD.status IS DISTINCT FROM 'succeeded' THEN
    UPDATE merch_refund_execution
       SET state = 'succeeded', completed_at = now(), updated_at = now()
     WHERE refund_id = NEW.id AND state <> 'succeeded';
  END IF;
  RETURN NULL;
END $$;
DROP TRIGGER IF EXISTS merch_refund_execution_complete_trigger ON commerce_refund;
CREATE TRIGGER merch_refund_execution_complete_trigger
  AFTER UPDATE OF status ON commerce_refund
  FOR EACH ROW EXECUTE FUNCTION merch_refund_execution_complete();

-- An execution starts only for a refund that holds the provider permit, that a
-- different person approved, and that someone other than its requester starts.
CREATE OR REPLACE FUNCTION merch_refund_execution_admit()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  refund commerce_refund%ROWTYPE;
BEGIN
  SELECT * INTO refund FROM commerce_refund WHERE id = NEW.refund_id;
  IF NOT FOUND OR refund.status <> 'processing' OR refund.approved_by IS NULL
     OR refund.approved_by = refund.requested_by OR NEW.claimed_by = refund.requested_by
     OR NEW.state <> 'executing'
     OR (NEW.rail = 'paypal') <> (refund.provider = 'paypal')
     OR NOT EXISTS (SELECT 1 FROM merch_refund_case bound
                    WHERE bound.refund_id = NEW.refund_id AND bound.order_id = NEW.order_id) THEN
    RAISE EXCEPTION 'A refund is executed only after a different person approved it, on its own rail';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_refund_execution_admit_trigger ON merch_refund_execution;
CREATE TRIGGER merch_refund_execution_admit_trigger
  BEFORE INSERT ON merch_refund_execution
  FOR EACH ROW EXECUTE FUNCTION merch_refund_execution_admit();

-- The receipt of a refund made outside TDF (bank transfer, or a card method
-- with no refund call in this system). Same shape and rules as the receipt of
-- a settlement payment: a re-encoded private image, a checksum, a unique
-- external reference, never changed afterwards.
CREATE TABLE IF NOT EXISTS merch_refund_manual_evidence (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  refund_id UUID NOT NULL UNIQUE REFERENCES merch_refund_execution(refund_id) ON DELETE RESTRICT,
  evidence_object_key TEXT NOT NULL UNIQUE,
  mime_type TEXT NOT NULL,
  byte_size BIGINT NOT NULL,
  checksum_sha256 TEXT NOT NULL,
  external_reference TEXT NOT NULL UNIQUE,
  refunded_at TIMESTAMPTZ NOT NULL,
  amount_minor BIGINT NOT NULL,
  currency TEXT NOT NULL,
  notes TEXT,
  idempotency_key TEXT NOT NULL,
  request_sha256 TEXT NOT NULL,
  submitted_by BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (refund_id, idempotency_key),
  CONSTRAINT merch_refund_manual_evidence_object_check
    CHECK (evidence_object_key ~ '^merch-refunds/[0-9a-f-]{36}/[0-9a-f-]{36}\.jpg$'),
  CONSTRAINT merch_refund_manual_evidence_file_check
    CHECK (mime_type = 'image/jpeg' AND byte_size BETWEEN 1 AND 10485760 AND checksum_sha256 ~ '^[a-f0-9]{64}$'),
  CONSTRAINT merch_refund_manual_evidence_reference_check
    CHECK (external_reference ~ '^[A-Za-z0-9._-]{3,160}$'),
  CONSTRAINT merch_refund_manual_evidence_amount_check CHECK (amount_minor > 0 AND currency ~ '^[A-Z]{3}$'),
  CONSTRAINT merch_refund_manual_evidence_notes_check
    CHECK (notes IS NULL OR length(trim(notes)) BETWEEN 3 AND 2000),
  CONSTRAINT merch_refund_manual_evidence_request_check
    CHECK (length(idempotency_key) BETWEEN 8 AND 200 AND request_sha256 ~ '^[a-f0-9]{64}$')
);

CREATE OR REPLACE FUNCTION merch_refund_manual_evidence_admit()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  refund commerce_refund%ROWTYPE;
BEGIN
  SELECT * INTO refund FROM commerce_refund WHERE id = NEW.refund_id FOR UPDATE;
  IF NOT FOUND OR refund.status <> 'processing' OR refund.provider = 'paypal'
     OR refund.approved_by IS NULL OR refund.approved_by = refund.requested_by
     OR NEW.submitted_by = refund.requested_by
     OR NEW.amount_minor <> refund.amount_minor OR NEW.currency <> refund.currency
     OR NEW.refunded_at < refund.created_at OR NEW.refunded_at > now() + interval '5 minutes'
     OR NOT EXISTS (SELECT 1 FROM merch_refund_execution execution
                    WHERE execution.refund_id = NEW.refund_id AND execution.rail = 'manual'
                      AND execution.state IN ('executing','outcome_unknown')) THEN
    RAISE EXCEPTION 'A manual refund receipt must match an approved refund being executed by hand, and be recorded by someone other than its requester';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_refund_manual_evidence_admit_trigger ON merch_refund_manual_evidence;
CREATE TRIGGER merch_refund_manual_evidence_admit_trigger
  BEFORE INSERT ON merch_refund_manual_evidence
  FOR EACH ROW EXECUTE FUNCTION merch_refund_manual_evidence_admit();
DROP TRIGGER IF EXISTS merch_refund_manual_evidence_immutable_trigger ON merch_refund_manual_evidence;
CREATE TRIGGER merch_refund_manual_evidence_immutable_trigger
  BEFORE UPDATE OR DELETE ON merch_refund_manual_evidence
  FOR EACH ROW EXECUTE FUNCTION merch_reject_immutable_mutation();

-- ---------------------------------------------------------------------------
-- 3. The refunded amount of an order follows every refund
-- ---------------------------------------------------------------------------

-- The order copies its checkout's refunded amount when the checkout's status
-- changes (merch_apply_checkout_status). A second partial refund leaves the
-- checkout 'partially_refunded', so that copy did not run and the order kept
-- the amount of the first refund. Settlements read the order's amount. This
-- trigger copies it on every change, and repairs orders that already differ.
CREATE OR REPLACE FUNCTION merch_sync_order_refunded_amount()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.domain_type = 'merch_order' AND NEW.refunded_minor IS DISTINCT FROM OLD.refunded_minor THEN
    UPDATE merch_order SET refunded_minor = NEW.refunded_minor, updated_at = now()
      WHERE id::text = NEW.domain_order_id AND checkout_id = NEW.id
        AND refunded_minor IS DISTINCT FROM NEW.refunded_minor;
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_sync_order_refunded_amount_trigger ON commerce_checkout_session;
CREATE TRIGGER merch_sync_order_refunded_amount_trigger
  AFTER UPDATE OF refunded_minor ON commerce_checkout_session
  FOR EACH ROW EXECUTE FUNCTION merch_sync_order_refunded_amount();

UPDATE merch_order placed SET refunded_minor = checkout.refunded_minor, updated_at = now()
  FROM commerce_checkout_session checkout
  WHERE checkout.id = placed.checkout_id AND checkout.domain_type = 'merch_order'
    AND checkout.domain_order_id = placed.id::text
    AND checkout.status IN ('partially_refunded','refunded')
    AND placed.refunded_minor IS DISTINCT FROM checkout.refunded_minor;

-- ---------------------------------------------------------------------------
-- 4. A settlement that is not yet paid follows the refunds of its orders
-- ---------------------------------------------------------------------------

-- A settlement copies each order's refunded and returned-commission amounts
-- when it is prepared. A refund that completes afterwards changed the order
-- but not the copy, so the settlement could still be approved and paid for
-- the amount from before the refund. Now the copy follows the order while the
-- settlement is unpaid, and the settlement goes on hold: someone other than
-- its preparer has to approve the new total. A paid settlement is not
-- touched; its order becomes 'adjusted' as before (merch_apply_refund_state).
CREATE OR REPLACE FUNCTION merch_settlement_follow_orders(settlement_value UUID, order_value UUID)
RETURNS void LANGUAGE plpgsql AS $$
DECLARE
  target merch_settlement%ROWTYPE;
BEGIN
  -- The same row lock the payment receipt takes: one of the two goes first.
  SELECT * INTO target FROM merch_settlement WHERE id = settlement_value FOR UPDATE;
  IF NOT FOUND OR target.status NOT IN ('draft','under_review','approved','held') THEN
    RETURN;
  END IF;
  UPDATE merch_settlement_order linked
     SET refund_minor = placed.refunded_minor, adjustment_minor = placed.adjusted_minor
    FROM merch_order placed
   WHERE linked.settlement_id = settlement_value AND placed.id = linked.order_id
     AND (linked.refund_minor, linked.adjustment_minor)
         IS DISTINCT FROM (placed.refunded_minor, placed.adjusted_minor);
  IF NOT FOUND THEN
    RETURN;
  END IF;
  UPDATE merch_settlement settlement SET
    refunds_minor = totals.refunds,
    adjustments_minor = totals.adjustments,
    seller_net_minor = totals.seller_net,
    status = CASE WHEN settlement.status IN ('under_review','approved') THEN 'held' ELSE settlement.status END,
    review_notes = CASE WHEN settlement.status IN ('under_review','approved') THEN
      left(coalesce(settlement.review_notes || E'\n', '')
        || 'On hold: a refund of one of its orders completed after this settlement was prepared. Its totals were recalculated; review and approve it again.', 2000)
      ELSE settlement.review_notes END,
    updated_at = now()
  FROM (SELECT coalesce(sum(refund_minor), 0) AS refunds,
               coalesce(sum(adjustment_minor), 0) AS adjustments,
               coalesce(sum(seller_net_minor - refund_minor + adjustment_minor), 0) AS seller_net
          FROM merch_settlement_order WHERE settlement_id = settlement_value) totals
  WHERE settlement.id = settlement_value;
  UPDATE merch_order placed SET settlement_status = 'held', updated_at = now()
    FROM merch_settlement_order linked
   WHERE linked.settlement_id = settlement_value AND placed.id = linked.order_id
     AND placed.settlement_status IN ('under_review','approved');
  INSERT INTO merch_audit_event(store_id, actor_type, action, entity_type, entity_id, correlation_id, before_state, after_state, metadata)
  SELECT target.store_id, 'system', 'settlement.held_for_refund', 'settlement', settlement_value::text,
         gen_random_uuid()::text,
         jsonb_build_object('status', target.status, 'sellerNetMinor', target.seller_net_minor),
         jsonb_build_object('status', held.status, 'sellerNetMinor', held.seller_net_minor),
         jsonb_strip_nulls(jsonb_build_object('orderId', order_value))
    FROM merch_settlement held WHERE held.id = settlement_value;
END $$;

CREATE OR REPLACE FUNCTION merch_order_amounts_reach_settlement()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  settlement_value UUID;
BEGIN
  SELECT settlement_id INTO settlement_value FROM merch_settlement_order WHERE order_id = NEW.id;
  IF FOUND THEN
    PERFORM merch_settlement_follow_orders(settlement_value, NEW.id);
  END IF;
  RETURN NULL;
END $$;
DROP TRIGGER IF EXISTS merch_order_amounts_reach_settlement_trigger ON merch_order;
CREATE TRIGGER merch_order_amounts_reach_settlement_trigger
  AFTER UPDATE ON merch_order
  FOR EACH ROW
  WHEN ((OLD.refunded_minor, OLD.adjusted_minor) IS DISTINCT FROM (NEW.refunded_minor, NEW.adjusted_minor))
  EXECUTE FUNCTION merch_order_amounts_reach_settlement();

-- Approval and payment, whatever asks for them: refused while a refund of one
-- of the settlement's orders is open (it may complete at any moment), and
-- refused if the copy no longer matches its orders. A refund is always open,
-- in a committed state, before it completes, so a payment that passes this
-- check cannot overlap a completion it did not see.
CREATE OR REPLACE FUNCTION merch_settlement_refund_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF EXISTS (
    SELECT 1 FROM merch_settlement_order linked
    JOIN merch_order placed ON placed.id = linked.order_id
    WHERE linked.settlement_id = NEW.id
      AND ((linked.refund_minor, linked.adjustment_minor)
             IS DISTINCT FROM (placed.refunded_minor, placed.adjusted_minor)
           OR EXISTS (SELECT 1 FROM commerce_refund refund
                      WHERE refund.checkout_id = placed.checkout_id
                        AND refund.status IN ('requested','approved','processing')))
  ) THEN
    RAISE EXCEPTION 'A settlement is not approved or paid while a refund of one of its orders is open, or while its amounts differ from its orders';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_settlement_refund_guard_trigger ON merch_settlement;
CREATE TRIGGER merch_settlement_refund_guard_trigger
  BEFORE UPDATE OF status ON merch_settlement
  FOR EACH ROW
  WHEN (NEW.status IN ('approved','paid') AND NEW.status IS DISTINCT FROM OLD.status)
  EXECUTE FUNCTION merch_settlement_refund_guard();

-- Unpaid settlements whose copy already differs from their orders.
DO $$
DECLARE
  stale RECORD;
BEGIN
  FOR stale IN
    SELECT DISTINCT linked.settlement_id
      FROM merch_settlement_order linked
      JOIN merch_settlement settlement ON settlement.id = linked.settlement_id
      JOIN merch_order placed ON placed.id = linked.order_id
     WHERE settlement.status IN ('draft','under_review','approved','held')
       AND (linked.refund_minor, linked.adjustment_minor)
           IS DISTINCT FROM (placed.refunded_minor, placed.adjusted_minor)
  LOOP
    PERFORM merch_settlement_follow_orders(stale.settlement_id, NULL);
  END LOOP;
END $$;

COMMENT ON COLUMN merch_order.processor_fee_status IS 'Where processor_fee_minor comes from: unknown (nothing recorded; blocks settlement), provider_reported, staff_recorded or no_fee.';
COMMENT ON TABLE merch_order_processor_fee IS 'Append-only record of every processor cost recorded for a store order. The order repeats the newest row.';
COMMENT ON TABLE merch_refund_execution IS 'How far the execution of an approved store-order refund got. commerce_refund remains the authority on money.';
COMMENT ON COLUMN merch_refund_execution.provider_fee_refunded_minor IS 'The part of its own fee the provider reported giving back with this refund. NULL: it did not say. Never assumed.';
COMMENT ON TABLE merch_refund_manual_evidence IS 'Immutable receipt of a refund made outside TDF, recorded by someone other than the refund''s requester.';

COMMIT;
