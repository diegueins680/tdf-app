-- Preflight for PayPhone Botón card payments in production.
--
-- Read-only companion to docs/revenue/operaciones/cobros.md, section C. It
-- lists every database gate for the private USD 1.00 ticket trial and for the
-- public card route, in the order the server checks them, and says which are
-- still closed. ops/hetzner/payphone-card-public-evidence.sql records the
-- production evidence that opens gates 9 and 10 for the public. It changes
-- nothing: the transaction is READ ONLY and rolls back.
--
--   psql -X -v ON_ERROR_STOP=1 -f payphone-card-trial-preflight.sql
--
-- "trial" is what the private trial needs (TDF.Commerce.ProviderCapabilityStore,
-- PAYPHONE_CARD_TRIAL_CHECKOUT_ID). "public" is what a card route for every
-- buyer needs: the same gates, with both card capabilities production_verified.
--
-- It cannot see the server's environment. A route also needs, on every API
-- instance: PAYPHONE_TOKEN, PAYPHONE_STORE_ID (equal to the account's
-- merchant_account_ref), PAYPHONE_RESPONSE_URL (https),
-- COMMERCE_PROVIDER_QUERY_RECOVERY_ENABLED=true, COMMERCE_EVENT_ENCRYPTION_KEY
-- (32 to 256 characters) and, for the trial, PAYPHONE_CARD_TRIAL_CHECKOUT_ID.
-- ops/hetzner/inspect-runtime.py reports the boolean ones without their values.
--
-- No output contains a credential. The merchant reference is reported only as
-- present or absent.

\set ON_ERROR_STOP 1

BEGIN READ ONLY;
SET LOCAL lock_timeout = '5s';

WITH account AS (
  SELECT id, contract_status, credential_status, merchant_account_ref,
         settlement_currency, status, enabled, feature_flag_key
  FROM public.commerce_provider_account
  WHERE provider = 'payphone' AND environment = 'production'
), flag AS (
  SELECT flag_key, enabled FROM public.revenue_feature_flag WHERE environment = 'production'
), card AS (
  SELECT capability.capability, capability.verification_status
  FROM public.commerce_provider_capability capability
  JOIN account ON account.id = capability.provider_account_id
  WHERE capability.payment_method = 'card'
), gate(position, gate, state, trial_ok, public_ok, to_open) AS (
  SELECT 1, 'account row', CASE WHEN count(*) = 1 THEN 'present' ELSE 'missing' END,
    count(*) = 1, count(*) = 1,
    'Apply migration 2026-09-09_canonical_payment_lifecycle'
  FROM account
  UNION ALL
  SELECT 2, 'account contract_status', coalesce(max(contract_status), 'missing'),
    coalesce(bool_and(contract_status = 'approved'), FALSE),
    coalesce(bool_and(contract_status = 'approved'), FALSE),
    'Set to approved once the PayPhone production merchant agreement is reviewed'
  FROM account
  UNION ALL
  SELECT 3, 'account credential_status', coalesce(max(credential_status), 'missing'),
    coalesce(bool_and(credential_status = 'validated'), FALSE),
    coalesce(bool_and(credential_status = 'validated'), FALSE),
    'Set to validated after an authenticated read-only request with the production token'
  FROM account
  UNION ALL
  SELECT 4, 'account merchant_account_ref',
    CASE WHEN bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0) THEN 'present' ELSE 'absent' END,
    coalesce(bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0), FALSE),
    coalesce(bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0), FALSE),
    'Set to the production store identifier, the same value as PAYPHONE_STORE_ID'
  FROM account
  UNION ALL
  SELECT 5, 'account settlement_currency', coalesce(max(settlement_currency), 'missing'),
    coalesce(bool_and(settlement_currency = 'USD'), FALSE),
    coalesce(bool_and(settlement_currency = 'USD'), FALSE),
    'Must be USD'
  FROM account
  UNION ALL
  SELECT 6, 'account status', coalesce(max(status), 'missing'),
    coalesce(bool_and(status = 'ready'), FALSE), coalesce(bool_and(status = 'ready'), FALSE),
    'Set to ready, with verified_at and verified_by, after gates 2 to 5'
  FROM account
  UNION ALL
  SELECT 7, 'account enabled', coalesce(bool_and(enabled)::TEXT, 'missing'),
    coalesce(bool_and(enabled), FALSE), coalesce(bool_and(enabled), FALSE),
    'Enable last, after PAYPHONE_CARD_TRIAL_CHECKOUT_ID is set on every instance'
  FROM account
  UNION ALL
  SELECT 8, 'flag ' || coalesce(max(account.feature_flag_key), 'checkout.payphone'),
    coalesce(bool_and(flag.enabled)::TEXT, 'missing'),
    coalesce(bool_and(flag.enabled), FALSE), coalesce(bool_and(flag.enabled), FALSE),
    'Enable for production with the owner''s approval'
  FROM account LEFT JOIN flag ON flag.flag_key = account.feature_flag_key
  UNION ALL
  SELECT 8 + required.position, 'capability card/' || required.capability,
    coalesce(max(card.verification_status), 'no row'),
    coalesce(bool_and(card.verification_status IN ('sandbox_verified', 'production_verified')), FALSE),
    coalesce(bool_and(card.verification_status = 'production_verified'), FALSE),
    'Record the 17 November sandbox evidence as sandbox_verified; production_verified after the real charge and its reversal (payphone-card-public-evidence.sql)'
  FROM (VALUES (1, 'one_time'), (2, 'server_verification')) AS required(position, capability)
  LEFT JOIN card ON card.capability = required.capability
  GROUP BY required.position, required.capability
  UNION ALL
  SELECT 11, 'query recovery tables',
    CASE WHEN to_regclass('public.commerce_provider_query_job') IS NOT NULL
          AND to_regclass('public.commerce_provider_query_budget') IS NOT NULL
      THEN 'present' ELSE 'missing' END,
    to_regclass('public.commerce_provider_query_job') IS NOT NULL
      AND to_regclass('public.commerce_provider_query_budget') IS NOT NULL,
    to_regclass('public.commerce_provider_query_job') IS NOT NULL
      AND to_regclass('public.commerce_provider_query_budget') IS NOT NULL,
    'Apply migration 2026-09-15_provider_query_recovery'
  UNION ALL
  SELECT 11 + required.position, 'flag ' || required.flag_key,
    coalesce(max(flag.enabled::TEXT), 'missing'),
    coalesce(bool_and(flag.enabled), FALSE), coalesce(bool_and(flag.enabled), FALSE),
    required.to_open
  FROM (VALUES
    (1, 'checkout.provider_query_recovery',
      'Enable for production; PayPhone reverses a payment not confirmed within 5 minutes'),
    (2, 'checkout.payphone.notifications',
      'Enable for production; the browser return and PayPhone''s callback enter through it'),
    (3, 'checkout.provider_event_worker',
      'Enable for production; it confirms the stored return')
  ) AS required(position, flag_key, to_open)
  LEFT JOIN flag ON flag.flag_key = required.flag_key
  GROUP BY required.position, required.flag_key, required.to_open
)
SELECT position AS "#", gate, state,
  CASE WHEN trial_ok THEN 'open' ELSE 'CLOSED' END AS trial,
  CASE WHEN public_ok THEN 'open' ELSE 'CLOSED' END AS public,
  CASE WHEN trial_ok AND public_ok THEN '' ELSE to_open END AS "to open"
FROM gate
UNION ALL
SELECT 99, 'VERDICT',
  format('%s closed for the trial, %s for the public route',
    count(*) FILTER (WHERE NOT trial_ok), count(*) FILTER (WHERE NOT public_ok)),
  CASE WHEN bool_and(trial_ok) THEN 'READY' ELSE 'NOT READY' END,
  CASE WHEN bool_and(public_ok) THEN 'READY' ELSE 'NOT READY' END,
  CASE
    WHEN bool_and(public_ok) THEN 'Database is ready for the public card route; check the server environment'
    WHEN bool_and(trial_ok) THEN 'Database is ready for the private USD 1.00 trial; check the server environment'
    ELSE 'Open the CLOSED gates above, in order'
  END
FROM gate
ORDER BY 1;

ROLLBACK;
