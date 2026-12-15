-- Explicit opt-in: an approved booking policy may state that its hourly rate
-- already includes tax, so the customer pays exactly the advertised price.
-- Existing policies and checkouts keep additive tax; nothing is rewritten.
BEGIN;
ALTER TABLE service_booking_commerce_policy ADD COLUMN IF NOT EXISTS tax_included BOOLEAN NOT NULL DEFAULT FALSE;
ALTER TABLE service_booking_checkout_runtime ADD COLUMN IF NOT EXISTS tax_included BOOLEAN NOT NULL DEFAULT FALSE;

-- total_minor = subtotal_minor + tax_minor (original constraint) still holds.
-- In inclusive mode the total is the advertised rate times the billed units and
-- the tax is extracted from it with half-up rounding, matching the binary.
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM pg_constraint
    WHERE conrelid='service_booking_checkout_runtime'::regclass AND conname='service_booking_included_tax_arithmetic') THEN
    ALTER TABLE service_booking_checkout_runtime ADD CONSTRAINT service_booking_included_tax_arithmetic CHECK (
      NOT tax_included OR (
        duration_minutes % rate_unit_minutes = 0
        AND total_minor::numeric = rate_minor::numeric * (duration_minutes / rate_unit_minutes)
        AND tax_minor = round(total_minor::numeric * tax_bps / (10000 + tax_bps))));
  END IF;
END $$;

-- A separate trigger (not a change to service_booking_validate_policy) so that
-- re-applying the original booking migration cannot drop this protection.
CREATE OR REPLACE FUNCTION service_booking_policy_tax_mode_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF OLD.approval_status = 'approved' AND NEW.tax_included IS DISTINCT FROM OLD.tax_included THEN
    RAISE EXCEPTION 'Approved booking policy tax mode is immutable; create a new version' USING ERRCODE='23514';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS trg_service_booking_policy_tax_mode ON service_booking_commerce_policy;
CREATE TRIGGER trg_service_booking_policy_tax_mode BEFORE UPDATE ON service_booking_commerce_policy
FOR EACH ROW EXECUTE FUNCTION service_booking_policy_tax_mode_guard();

-- An old writer that omits the column cannot apply additive tax to a policy
-- whose advertised rate includes it, and the purchased mode never changes.
CREATE OR REPLACE FUNCTION service_booking_checkout_tax_mode_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE policy_tax_included BOOLEAN;
BEGIN
  IF TG_OP = 'UPDATE' THEN
    IF NEW.tax_included IS DISTINCT FROM OLD.tax_included THEN
      RAISE EXCEPTION 'Purchased booking tax mode is immutable' USING ERRCODE='23514';
    END IF;
  ELSE
    SELECT tax_included INTO policy_tax_included
    FROM service_booking_commerce_policy WHERE id = NEW.policy_id FOR SHARE;
    IF policy_tax_included IS NULL OR NEW.tax_included IS DISTINCT FROM policy_tax_included THEN
      RAISE EXCEPTION 'Booking tax mode must match the approved policy' USING ERRCODE='23514';
    END IF;
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS trg_service_booking_checkout_tax_mode ON service_booking_checkout_runtime;
CREATE TRIGGER trg_service_booking_checkout_tax_mode BEFORE INSERT OR UPDATE ON service_booking_checkout_runtime
FOR EACH ROW EXECUTE FUNCTION service_booking_checkout_tax_mode_guard();

-- Preserve original history rows and authors; annotate the legacy default.
LOCK TABLE service_booking_commerce_policy_history IN SHARE ROW EXCLUSIVE MODE;
INSERT INTO service_booking_commerce_policy_history(policy_id, service_offering_id, policy_version, snapshot, changed_by)
SELECT h.policy_id, h.service_offering_id, h.policy_version,
  h.snapshot || jsonb_build_object('tax_included', false, 'tax_mode_origin_history_id', h.id, 'tax_mode_origin_changed_at', h.changed_at),
  'migration:2026-11-30_service_booking_inclusive_tax'
FROM service_booking_commerce_policy_history h
WHERE NOT (h.snapshot ? 'tax_included') AND NOT EXISTS (
  SELECT 1 FROM service_booking_commerce_policy_history c
  WHERE c.changed_by = 'migration:2026-11-30_service_booking_inclusive_tax'
    AND c.snapshot->>'tax_mode_origin_history_id' = h.id::text);
COMMIT;
