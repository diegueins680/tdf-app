-- MKT-MERCH-PAY-001 and MKT-MERCH-PAYOUT-001 (ADR 0140). Lets a merch order be
-- paid through the shared hosted payment runtime, behind its own switch, keeps
-- stock and the order consistent while a payment is in flight, and records who
-- a store is paid to. Forward-only and repeatable.
BEGIN;
SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

-- 1. A separate switch for hosted providers (card and wallet pages run by the
--    provider). Off everywhere; turning it on is an operations decision.
INSERT INTO revenue_feature_flag(flag_key, enabled, environment, reason)
SELECT 'merch.checkout.hosted', FALSE, environment,
       'Requires the legal and operations checklist for external sellers, a provider verified for the merchandise flow, and the payout pilot exception (ADR 0140)'
FROM (VALUES ('sandbox'),('staging'),('production')) AS environments(environment)
ON CONFLICT(flag_key, environment) DO NOTHING;

-- 2. A payment attempt that has started and has no final answer yet.
CREATE OR REPLACE FUNCTION merch_checkout_payment_in_flight(checkout_value UUID)
RETURNS BOOLEAN LANGUAGE sql STABLE AS $$
  SELECT EXISTS (
    SELECT 1 FROM commerce_payment_attempt attempt
    WHERE attempt.checkout_id = checkout_value
      AND attempt.status IN ('created','requires_customer_action','processing','requires_review')
  )
$$;

-- 3. Expiry waits for a payment in flight, for a bounded time. Without this a
--    buyer who is on the provider's page when the 20-minute hold ends would
--    have the stock released under a payment that then succeeds. The wait is
--    bounded (30 minutes past the hold) so an attempt that never gets an answer
--    cannot hold stock for ever; such an attempt is a reconciliation case.
--
--    Whether a checkout whose hold has ended may expire now. This is the only
--    place that states the rule: a later payment rail changes this function and
--    leaves the locking in merch_release_expired_reservations alone.
CREATE OR REPLACE FUNCTION merch_checkout_expiry_due(checkout_value UUID, at_value TIMESTAMPTZ)
RETURNS BOOLEAN LANGUAGE sql STABLE AS $$
  SELECT COALESCE((
    SELECT checkout.expires_at <= at_value
       AND (checkout.expires_at <= at_value - interval '30 minutes'
            OR NOT merch_checkout_payment_in_flight(checkout.id))
    FROM commerce_checkout_session checkout
    WHERE checkout.id = checkout_value
  ), FALSE)
$$;

CREATE OR REPLACE FUNCTION merch_release_expired_reservations(at_value TIMESTAMPTZ DEFAULT now())
RETURNS INTEGER LANGUAGE plpgsql AS $$
DECLARE
  candidate_id UUID;
  changed INTEGER;
  expired_count INTEGER := 0;
BEGIN
  -- Payment admission locks the checkout row and then records its attempt
  -- without changing that row. A single UPDATE that waited for the lock would
  -- go on with the attempts it saw before waiting, and release stock under a
  -- payment that had just started. So each candidate is locked first, and the
  -- rule is evaluated afterwards by a separate statement, which under READ
  -- COMMITTED sees everything committed while this function waited.
  FOR candidate_id IN
    SELECT checkout.id
    FROM commerce_checkout_session checkout
    WHERE checkout.domain_type = 'merch_order'
      AND checkout.status IN ('holding','awaiting_payment','processing','failed')
      AND checkout.expires_at <= at_value
    FOR UPDATE OF checkout
  LOOP
    -- Expire the canonical checkout and let merch_apply_checkout_status release
    -- every linked inventory hold in the same transaction. Keeping checkout,
    -- order, and inventory transitions on one path also prevents a late browser
    -- return from reviving an order whose stock was already released.
    UPDATE commerce_checkout_session checkout
      SET status = 'expired', updated_at = at_value
      WHERE checkout.id = candidate_id
        AND merch_checkout_expiry_due(checkout.id, at_value);
    GET DIAGNOSTICS changed = ROW_COUNT;
    expired_count := expired_count + changed;
  END LOOP;
  RETURN expired_count;
END $$;

-- 3b. The payout pilot (ADR 0140, decision 5). TDF collects for a store and
--     pays it by hand only when a merchant invitation opened the store, and
--     only while that invitation's pilot lasts. An invitation without pilot
--     terms opens a store but grants no pilot.
CREATE OR REPLACE FUNCTION merch_store_payout_pilot_open(store_value UUID, at_value TIMESTAMPTZ DEFAULT now())
RETURNS BOOLEAN LANGUAGE sql STABLE AS $$
  SELECT EXISTS (
    SELECT 1 FROM merch_merchant_invitation invitation
    WHERE invitation.store_id = store_value
      AND invitation.revoked_at IS NULL
      AND invitation.pilot_days IS NOT NULL
      AND at_value >= invitation.store_opened_at
      AND at_value < invitation.store_opened_at + make_interval(days => invitation.pilot_days)
  )
$$;

-- 4. Who TDF pays and who invoices the buyer (MKT-MERCH-PAYOUT-001). One row
--    per store, written by the store's finance members and checked by a
--    different person on staff. The seller is the seller of record: the row
--    keeps the date she accepted that.
CREATE TABLE IF NOT EXISTS merch_store_payout_profile (
  store_id UUID PRIMARY KEY REFERENCES merch_store(id) ON DELETE RESTRICT,
  tax_regime TEXT NOT NULL,
  tax_id TEXT NOT NULL,
  legal_name TEXT NOT NULL,
  bank_name TEXT NOT NULL,
  account_type TEXT NOT NULL,
  account_number TEXT NOT NULL,
  account_holder_name TEXT NOT NULL,
  account_holder_id TEXT NOT NULL,
  seller_of_record_accepted_at TIMESTAMPTZ NOT NULL,
  status TEXT NOT NULL DEFAULT 'submitted',
  verified_by BIGINT REFERENCES party(id) ON DELETE RESTRICT,
  verified_at TIMESTAMPTZ,
  updated_by BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  version BIGINT NOT NULL DEFAULT 1,
  CONSTRAINT merch_store_payout_profile_regime_check
    CHECK (tax_regime IN ('ruc_general','rimpe_emprendedor','rimpe_negocio_popular')),
  CONSTRAINT merch_store_payout_profile_tax_id_check CHECK (tax_id ~ '^[0-9]{10}001$'),
  CONSTRAINT merch_store_payout_profile_legal_name_check CHECK (char_length(btrim(legal_name)) BETWEEN 3 AND 160),
  CONSTRAINT merch_store_payout_profile_bank_check CHECK (char_length(btrim(bank_name)) BETWEEN 2 AND 80),
  CONSTRAINT merch_store_payout_profile_account_type_check CHECK (account_type IN ('savings','checking')),
  CONSTRAINT merch_store_payout_profile_account_check CHECK (account_number ~ '^[0-9]{6,20}$'),
  CONSTRAINT merch_store_payout_profile_holder_check CHECK (char_length(btrim(account_holder_name)) BETWEEN 3 AND 160),
  CONSTRAINT merch_store_payout_profile_holder_id_check CHECK (account_holder_id ~ '^[0-9]{10}([0-9]{3})?$'),
  CONSTRAINT merch_store_payout_profile_status_check CHECK (status IN ('submitted','verified')),
  CONSTRAINT merch_store_payout_profile_verified_check
    CHECK ((status = 'verified') = (verified_by IS NOT NULL AND verified_at IS NOT NULL)),
  CONSTRAINT merch_store_payout_profile_second_person_check
    CHECK (verified_by IS NULL OR verified_by <> updated_by)
);

-- Any change to who is paid or who invoices puts the row back to unchecked,
-- whoever makes it, so a verified mark always describes the current details.
CREATE OR REPLACE FUNCTION merch_store_payout_profile_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF TG_OP = 'DELETE' THEN
    RAISE EXCEPTION 'Payout details are replaced, never deleted';
  END IF;
  IF NEW.store_id <> OLD.store_id THEN
    RAISE EXCEPTION 'Payout details belong to one store';
  END IF;
  IF (NEW.tax_regime, NEW.tax_id, NEW.legal_name, NEW.bank_name, NEW.account_type,
      NEW.account_number, NEW.account_holder_name, NEW.account_holder_id)
     IS DISTINCT FROM
     (OLD.tax_regime, OLD.tax_id, OLD.legal_name, OLD.bank_name, OLD.account_type,
      OLD.account_number, OLD.account_holder_name, OLD.account_holder_id) THEN
    NEW.status := 'submitted';
    NEW.verified_by := NULL;
    NEW.verified_at := NULL;
  END IF;
  NEW.version := OLD.version + 1;
  NEW.updated_at := now();
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS merch_store_payout_profile_guard_trigger ON merch_store_payout_profile;
CREATE TRIGGER merch_store_payout_profile_guard_trigger
  BEFORE UPDATE OR DELETE ON merch_store_payout_profile
  FOR EACH ROW EXECUTE FUNCTION merch_store_payout_profile_guard();

COMMENT ON TABLE merch_store_payout_profile IS 'Tax identity and bank account a store is paid to. Personal data: read by the store''s finance members (account masked) and by strict admins only.';

COMMIT;
