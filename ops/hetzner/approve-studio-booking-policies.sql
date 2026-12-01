-- Approve and activate the first paid studio booking policies (December 2026).
--
-- Reviewed data change for production (docs/revenue/operaciones/cobros.md,
-- section B, step 2). Run it only after:
--   1. migration 2026-11-30_service_booking_inclusive_tax is applied, and
--   2. the accountant has confirmed the IVA rate (decision 19).
-- It does not turn on commerce.service_bookings; that is a separate step with
-- the owner's approval.
--
-- Dry run (default): shows what would be approved and rolls back.
--   psql -v ON_ERROR_STOP=1 -v approved_by='diego' -f approve-studio-booking-policies.sql
-- Apply:
--   psql -v ON_ERROR_STOP=1 -v approved_by='diego' -v apply=1 -f approve-studio-booking-policies.sql
--
-- Prices are the published, IVA-inclusive prices of docs/revenue/precios.md:
-- the customer pays exactly rate x hours. An approved policy is immutable; to
-- change a price or term, approve a new policy_version and retire this one.
-- Re-running after a successful apply changes nothing.

\set ON_ERROR_STOP 1
\if :{?approved_by}
\else
DO $$ BEGIN RAISE EXCEPTION 'Set the approver: psql -v approved_by=<name> ...'; END $$;
\endif

BEGIN;
SET LOCAL lock_timeout = '5s';
SELECT set_config('tdf.actor_id', :'approved_by', TRUE);

CREATE TEMP TABLE studio_policy_input ON COMMIT DROP AS
SELECT code, rate_minor, :'approved_by'::TEXT AS approved_by
FROM (VALUES
  ('band-recording', 2500::BIGINT),
  ('voice-recording', 3500::BIGINT),
  ('rehearsal', 3000::BIGINT),
  ('dj-booth-practice', 1500::BIGINT)
) AS input(code, rate_minor);

DO $$
DECLARE problems TEXT;
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM information_schema.columns
    WHERE table_schema = current_schema() AND table_name = 'service_booking_commerce_policy'
      AND column_name = 'tax_included'
  ) THEN
    RAISE EXCEPTION 'Apply migration 2026-11-30_service_booking_inclusive_tax before approving tax-inclusive policies';
  END IF;
  IF EXISTS (SELECT 1 FROM studio_policy_input WHERE length(btrim(approved_by)) = 0) THEN
    RAISE EXCEPTION 'approved_by must name the person approving';
  END IF;

  -- Each service must be one active, linked USD offering whose catalog rate is
  -- the published price, so the catalog and the checkout show the same amount.
  SELECT string_agg(format('%s: %s', input.code, issue), '; ' ORDER BY input.code) INTO problems
  FROM studio_policy_input input
  CROSS JOIN LATERAL (
    SELECT CASE
      WHEN count(offering.id) = 0 THEN 'no active offering with this code'
      WHEN count(offering.id) > 1 THEN 'more than one active offering with this code'
      WHEN bool_or(offering.legacy_service_catalog_id IS NULL) THEN 'offering is not linked to the service catalog'
      WHEN bool_or(currency.code IS DISTINCT FROM 'USD') THEN 'offering currency is not USD'
      WHEN bool_or(offering.default_rate_cents IS DISTINCT FROM input.rate_minor::INTEGER)
        THEN format('catalog rate is %s cents, published price is %s', min(offering.default_rate_cents), input.rate_minor)
    END AS issue
    FROM service_offering offering
    LEFT JOIN currency_reference currency ON currency.id = offering.currency_id
    WHERE offering.code = input.code AND offering.active AND offering.deprecated_at IS NULL
  ) checked
  WHERE issue IS NOT NULL;
  IF problems IS NOT NULL THEN
    RAISE EXCEPTION 'Studio offerings are not ready: %', problems;
  END IF;

  -- Another active policy would be silently replaced in the customer's eyes.
  SELECT string_agg(format('%s has active policy %s', input.code, policy.policy_version), '; ') INTO problems
  FROM studio_policy_input input
  JOIN service_offering offering ON offering.code = input.code AND offering.active AND offering.deprecated_at IS NULL
  JOIN service_booking_commerce_policy policy ON policy.service_offering_id = offering.id AND policy.active
  WHERE policy.policy_version <> 'estudio-2026-12-v1';
  IF problems IS NOT NULL THEN
    RAISE EXCEPTION 'Retire the active policy first: %', problems;
  END IF;
END $$;

INSERT INTO service_booking_commerce_policy(
  service_offering_id, policy_version, currency, rate_minor, rate_unit_minutes,
  tax_bps, tax_included, deposit_bps, hold_minutes, min_duration_minutes,
  max_duration_minutes, duration_step_minutes, cancellation_window_hours, timezone,
  terms_version, terms_summary, approval_status, active, approved_at, approved_by
)
SELECT
  offering.id, 'estudio-2026-12-v1', 'USD', input.rate_minor, 60,
  1500, TRUE, 5000, 15, 60,
  840, 60, 24, 'America/Guayaquil',
  'reservas-estudio-2026-12-v1',
  'Reservas con el 50 % del valor; el precio incluye IVA. El saldo se paga el día de la sesión, antes de empezar. '
  || 'La reserva queda confirmada cuando TDF comprueba el pago. Puedes cambiar la fecha o cancelar con devolución '
  || 'del depósito hasta 24 horas antes de la sesión. Con menos de 24 horas, o si no asistes, el depósito no se devuelve. '
  || 'El tiempo reservado corre desde la hora acordada, aunque llegues tarde.',
  'approved', TRUE, NOW(), input.approved_by
FROM studio_policy_input input
JOIN service_offering offering ON offering.code = input.code AND offering.active AND offering.deprecated_at IS NULL
ON CONFLICT (service_offering_id, policy_version) DO NOTHING;

-- A pre-existing row with this version must be exactly this approved policy.
DO $$
DECLARE problems TEXT;
BEGIN
  SELECT string_agg(input.code, ', ' ORDER BY input.code) INTO problems
  FROM studio_policy_input input
  JOIN service_offering offering ON offering.code = input.code AND offering.active AND offering.deprecated_at IS NULL
  LEFT JOIN service_booking_commerce_policy policy
    ON policy.service_offering_id = offering.id AND policy.policy_version = 'estudio-2026-12-v1'
  WHERE policy.id IS NULL OR NOT (
    policy.approval_status = 'approved' AND policy.active AND policy.tax_included
    AND policy.rate_minor = input.rate_minor AND policy.rate_unit_minutes = 60
    AND policy.tax_bps = 1500 AND policy.deposit_bps = 5000 AND policy.hold_minutes = 15
    AND policy.min_duration_minutes = 60 AND policy.max_duration_minutes = 840
    AND policy.duration_step_minutes = 60 AND policy.cancellation_window_hours = 24
    AND policy.terms_version = 'reservas-estudio-2026-12-v1');
  IF problems IS NOT NULL THEN
    RAISE EXCEPTION 'Policy estudio-2026-12-v1 exists with different terms for: %', problems;
  END IF;
END $$;

-- What the customer is charged for one and two hours (minor units).
SELECT input.code, policy.policy_version, policy.rate_minor AS price_per_hour,
  policy.rate_minor - round(policy.rate_minor::NUMERIC * policy.tax_bps / (10000 + policy.tax_bps))::BIGINT AS one_hour_base,
  round(policy.rate_minor::NUMERIC * policy.tax_bps / (10000 + policy.tax_bps))::BIGINT AS one_hour_iva,
  round(policy.rate_minor::NUMERIC * policy.deposit_bps / 10000)::BIGINT AS one_hour_deposit,
  policy.rate_minor * 2 AS two_hours_total,
  policy.approved_by
FROM studio_policy_input input
JOIN service_offering offering ON offering.code = input.code AND offering.active AND offering.deprecated_at IS NULL
JOIN service_booking_commerce_policy policy
  ON policy.service_offering_id = offering.id AND policy.policy_version = 'estudio-2026-12-v1'
ORDER BY input.code;

\if :{?apply}
COMMIT;
\echo 'Studio booking policies approved. commerce.service_bookings is still off until the owner turns it on.'
\else
ROLLBACK;
\echo 'Dry run: nothing was changed. Re-run with -v apply=1 to approve.'
\endif
