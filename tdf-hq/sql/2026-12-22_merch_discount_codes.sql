-- MKT-MERCH-DISCOUNT-001, MKT-MERCH-GALLERY-001 (ADR 0139).
-- Seller-created discount codes per store, their redemptions, and the
-- made-to-order lead time of a product. Forward-only and repeatable.
BEGIN;
SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

-- ---------------------------------------------------------------------------
-- 1. Made-to-order lead time.
-- ---------------------------------------------------------------------------
ALTER TABLE merch_product ADD COLUMN IF NOT EXISTS lead_time_days INTEGER;
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM pg_constraint WHERE conname = 'merch_product_lead_time_days_check') THEN
    ALTER TABLE merch_product ADD CONSTRAINT merch_product_lead_time_days_check
      CHECK (lead_time_days IS NULL OR lead_time_days BETWEEN 1 AND 180);
  END IF;
END $$;

-- ---------------------------------------------------------------------------
-- 2. Discount codes. A code belongs to one store and is unique within it; the
--    same text may exist in another store. The seller absorbs the discount:
--    it reduces the product subtotal, and commission is charged on what is
--    left. Terms are immutable once created; a code can only be switched on
--    and off, so an order's discount can always be explained from its row.
-- ---------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS merch_discount_code (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  store_id UUID NOT NULL REFERENCES merch_store(id) ON DELETE RESTRICT,
  code TEXT NOT NULL,
  discount_kind TEXT NOT NULL,
  percent_bps INTEGER,
  amount_minor BIGINT,
  currency TEXT NOT NULL DEFAULT 'USD',
  starts_at TIMESTAMPTZ,
  ends_at TIMESTAMPTZ,
  max_redemptions INTEGER,
  min_subtotal_minor BIGINT NOT NULL DEFAULT 0,
  active BOOLEAN NOT NULL DEFAULT TRUE,
  created_by BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  version BIGINT NOT NULL DEFAULT 1,
  UNIQUE (store_id, code),
  CHECK (code ~ '^[A-Z0-9][A-Z0-9-]{2,31}$'),
  CHECK (currency = 'USD'),
  -- IS NOT NULL is spelled out: a CHECK passes on NULL, so "amount_minor > 0"
  -- alone would accept a fixed code with no amount.
  CHECK ((discount_kind = 'percent' AND percent_bps IS NOT NULL AND percent_bps BETWEEN 1 AND 10000 AND amount_minor IS NULL)
      OR (discount_kind = 'fixed' AND amount_minor IS NOT NULL AND amount_minor > 0 AND percent_bps IS NULL)),
  CHECK (ends_at IS NULL OR starts_at IS NULL OR ends_at > starts_at),
  CHECK (max_redemptions IS NULL OR max_redemptions > 0),
  CHECK (min_subtotal_minor >= 0)
);

CREATE OR REPLACE FUNCTION merch_discount_code_terms_immutable()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF (NEW.store_id, NEW.code, NEW.discount_kind, NEW.percent_bps, NEW.amount_minor, NEW.currency,
      NEW.starts_at, NEW.ends_at, NEW.max_redemptions, NEW.min_subtotal_minor, NEW.created_by, NEW.created_at)
     IS DISTINCT FROM
     (OLD.store_id, OLD.code, OLD.discount_kind, OLD.percent_bps, OLD.amount_minor, OLD.currency,
      OLD.starts_at, OLD.ends_at, OLD.max_redemptions, OLD.min_subtotal_minor, OLD.created_by, OLD.created_at) THEN
    RAISE EXCEPTION 'Discount code terms are immutable; create a new code instead' USING ERRCODE = '23514';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_discount_code_terms_immutable ON merch_discount_code;
CREATE TRIGGER merch_discount_code_terms_immutable
  BEFORE UPDATE ON merch_discount_code
  FOR EACH ROW EXECUTE FUNCTION merch_discount_code_terms_immutable();
DROP TRIGGER IF EXISTS merch_discount_code_no_delete ON merch_discount_code;
CREATE TRIGGER merch_discount_code_no_delete
  BEFORE DELETE ON merch_discount_code
  FOR EACH ROW EXECUTE FUNCTION merch_reject_immutable_mutation();

-- One redemption per order, written in the transaction that creates the order.
CREATE TABLE IF NOT EXISTS merch_discount_redemption (
  order_id UUID PRIMARY KEY REFERENCES merch_order(id) ON DELETE RESTRICT,
  discount_code_id UUID NOT NULL REFERENCES merch_discount_code(id) ON DELETE RESTRICT,
  store_id UUID NOT NULL REFERENCES merch_store(id) ON DELETE RESTRICT,
  code TEXT NOT NULL,
  discount_minor BIGINT NOT NULL CHECK (discount_minor > 0),
  terms_snapshot JSONB NOT NULL CHECK (jsonb_typeof(terms_snapshot) = 'object'),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX IF NOT EXISTS merch_discount_redemption_code_idx
  ON merch_discount_redemption(discount_code_id);

CREATE OR REPLACE FUNCTION merch_validate_discount_redemption()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  order_record merch_order%ROWTYPE;
BEGIN
  SELECT * INTO order_record FROM merch_order WHERE id = NEW.order_id;
  IF NOT FOUND OR order_record.store_id <> NEW.store_id
     OR order_record.discount_minor <> NEW.discount_minor THEN
    RAISE EXCEPTION 'Discount redemption must match its order store and discount' USING ERRCODE = '23514';
  END IF;
  IF NOT EXISTS (SELECT 1 FROM merch_discount_code code
                 WHERE code.id = NEW.discount_code_id AND code.store_id = NEW.store_id AND code.code = NEW.code) THEN
    RAISE EXCEPTION 'Discount redemption must use a code of the same store' USING ERRCODE = '23514';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_validate_discount_redemption ON merch_discount_redemption;
CREATE TRIGGER merch_validate_discount_redemption
  BEFORE INSERT ON merch_discount_redemption
  FOR EACH ROW EXECUTE FUNCTION merch_validate_discount_redemption();
DROP TRIGGER IF EXISTS merch_discount_redemption_immutable ON merch_discount_redemption;
CREATE TRIGGER merch_discount_redemption_immutable
  BEFORE UPDATE OR DELETE ON merch_discount_redemption
  FOR EACH ROW EXECUTE FUNCTION merch_reject_immutable_mutation();

-- An order with a discount must have a redemption that explains it. Deferred so
-- the order and its redemption can be written in either order in one transaction.
CREATE OR REPLACE FUNCTION merch_order_discount_needs_redemption()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.discount_minor > 0 AND NOT EXISTS (
       SELECT 1 FROM merch_discount_redemption redemption
       WHERE redemption.order_id = NEW.id AND redemption.discount_minor = NEW.discount_minor) THEN
    RAISE EXCEPTION 'An order discount requires a matching discount code redemption' USING ERRCODE = '23514';
  END IF;
  RETURN NULL;
END $$;
DROP TRIGGER IF EXISTS merch_order_discount_needs_redemption ON merch_order;
CREATE CONSTRAINT TRIGGER merch_order_discount_needs_redemption
  AFTER INSERT ON merch_order
  DEFERRABLE INITIALLY DEFERRED
  FOR EACH ROW EXECUTE FUNCTION merch_order_discount_needs_redemption();

-- Uses that still count against a code's cap. A cancelled order gives its use
-- back. An order whose payment failed gives it back only once its checkout can
-- no longer be paid: a failed checkout stays payable until it expires
-- (loadAuthorizedCheckout accepts 'failed'), and a retry keeps the order's
-- discount without asking for the code again, so releasing the use earlier
-- would let another buyer take it and both orders end up discounted.
CREATE OR REPLACE FUNCTION merch_discount_code_uses(code_value UUID)
RETURNS BIGINT LANGUAGE sql STABLE AS $$
  SELECT count(*) FROM merch_discount_redemption redemption
  JOIN merch_order placed ON placed.id = redemption.order_id
  WHERE redemption.discount_code_id = code_value
    AND placed.commercial_status <> 'cancelled'
    AND placed.payment_status <> 'cancelled'
    AND (placed.payment_status <> 'failed' OR EXISTS (
      SELECT 1 FROM commerce_checkout_session checkout
      WHERE checkout.id = placed.checkout_id
        AND (checkout.status = 'processing'
          OR (checkout.status IN ('awaiting_payment','failed') AND checkout.expires_at > now()))))
$$;

COMMIT;
