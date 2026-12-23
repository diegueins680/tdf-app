-- MKT-MERCH-TRANSFER-001 (ADR 0140, addendum of 2026-12-23). Lets the buyer of
-- a store order pay by bank transfer: the order that chose the transfer keeps
-- its stock for a longer, bounded time while the buyer transfers and staff
-- confirm the money. Forward-only and repeatable. It turns no switch on.
BEGIN;
SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

-- 1. One row per store order that chose a bank transfer. It records who
--    reports the transfer (a contact record for the buyer, never a staff
--    account, so the reviewer is always a different person) and until when
--    the order keeps its stock.
CREATE TABLE IF NOT EXISTS merch_order_bank_transfer (
  order_id UUID PRIMARY KEY REFERENCES merch_order(id) ON DELETE RESTRICT,
  checkout_id UUID NOT NULL UNIQUE REFERENCES commerce_checkout_session(id) ON DELETE RESTRICT,
  submitter_party_id BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  selected_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  hold_expires_at TIMESTAMPTZ NOT NULL,
  CONSTRAINT merch_order_bank_transfer_hold_check
    CHECK (hold_expires_at > selected_at AND hold_expires_at <= selected_at + interval '7 days')
);
CREATE INDEX IF NOT EXISTS merch_order_bank_transfer_hold_idx
  ON merch_order_bank_transfer(hold_expires_at);

-- The row belongs to one order and one buyer contact; only its hold moves,
-- and only forward.
CREATE OR REPLACE FUNCTION merch_order_bank_transfer_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF TG_OP = 'DELETE' THEN
    RAISE EXCEPTION 'A bank transfer choice is kept with its order';
  END IF;
  IF (NEW.order_id, NEW.checkout_id, NEW.submitter_party_id, NEW.selected_at)
     IS DISTINCT FROM (OLD.order_id, OLD.checkout_id, OLD.submitter_party_id, OLD.selected_at) THEN
    RAISE EXCEPTION 'A bank transfer choice belongs to one order and one buyer';
  END IF;
  IF NEW.hold_expires_at < OLD.hold_expires_at THEN
    RAISE EXCEPTION 'A bank transfer hold is never shortened';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_order_bank_transfer_guard_trigger ON merch_order_bank_transfer;
CREATE TRIGGER merch_order_bank_transfer_guard_trigger
  BEFORE UPDATE OR DELETE ON merch_order_bank_transfer
  FOR EACH ROW EXECUTE FUNCTION merch_order_bank_transfer_guard();

-- The row must name the order's own checkout.
CREATE OR REPLACE FUNCTION merch_order_bank_transfer_binding()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM merch_order placed
    JOIN commerce_checkout_session checkout ON checkout.id = placed.checkout_id
    WHERE placed.id = NEW.order_id AND placed.checkout_id = NEW.checkout_id
      AND checkout.domain_type = 'merch_order' AND checkout.domain_order_id = placed.id::text
  ) THEN
    RAISE EXCEPTION 'Order and checkout binding is invalid';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_order_bank_transfer_binding_trigger ON merch_order_bank_transfer;
CREATE TRIGGER merch_order_bank_transfer_binding_trigger
  BEFORE INSERT ON merch_order_bank_transfer
  FOR EACH ROW EXECUTE FUNCTION merch_order_bank_transfer_binding();

-- 2. Expiry. An order that chose a transfer keeps its stock exactly until its
--    transfer hold ends: a transfer has no provider answer to wait for, so the
--    30-minute rule for payments in flight (2026-12-22) does not apply to it.
--    Every other order keeps the rule it had.
CREATE OR REPLACE FUNCTION merch_release_expired_reservations(at_value TIMESTAMPTZ DEFAULT now())
RETURNS INTEGER LANGUAGE plpgsql AS $$
DECLARE
  expired_count INTEGER;
BEGIN
  -- Expire the canonical checkout and let merch_apply_checkout_status release
  -- every linked inventory hold in the same transaction. Keeping checkout,
  -- order, and inventory transitions on one path also prevents a late browser
  -- return from reviving an order whose stock was already released.
  WITH expired AS (
    UPDATE commerce_checkout_session checkout
      SET status = 'expired', updated_at = at_value
      WHERE checkout.domain_type = 'merch_order'
        AND checkout.status IN ('holding','awaiting_payment','processing','failed')
        AND checkout.expires_at <= at_value
        AND CASE
          WHEN EXISTS (SELECT 1 FROM merch_order_bank_transfer transfer WHERE transfer.checkout_id = checkout.id)
            THEN NOT EXISTS (SELECT 1 FROM merch_order_bank_transfer transfer
                             WHERE transfer.checkout_id = checkout.id AND transfer.hold_expires_at > at_value)
          ELSE checkout.expires_at <= at_value - interval '30 minutes'
               OR NOT merch_checkout_payment_in_flight(checkout.id)
        END
      RETURNING checkout.id
  ) SELECT count(*) INTO expired_count FROM expired;
  RETURN expired_count;
END $$;

COMMENT ON TABLE merch_order_bank_transfer IS 'A store order whose buyer chose to pay by bank transfer: the buyer contact that reports the transfer and the time until which the order keeps its stock.';

COMMIT;
