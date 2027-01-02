-- Preflight for Datafast (Dataweb) card payments in production.
--
-- Read-only companion to docs/revenue/operaciones/cobros.md, section E. It
-- lists every database gate for the private USD 1.00 ticket trial and for the
-- public card route, in the order the server checks them, and says which are
-- still closed. It changes nothing: the transaction is READ ONLY and rolls back.
--
--   psql -X -v ON_ERROR_STOP=1 -f datafast-card-trial-preflight.sql
--
-- "trial" is what the private trial needs (TDF.Commerce.ProviderCapabilityStore,
-- DATAFAST_CARD_TRIAL_CHECKOUT_ID). "public" is what a card route for every
-- buyer needs: the same gates, with both card capabilities production_verified.
--
-- It cannot see the server's environment. A route also needs, on every API
-- instance: DATAFAST_ENV=production, DATAFAST_BASE_URL on a production
-- oppwa.com host, DATAFAST_ENTITY_ID (equal to the account's
-- merchant_account_ref), DATAFAST_BEARER_TOKEN, DATAFAST_MID, DATAFAST_TID,
-- DATAFAST_PSERV, DATAFAST_USER_DATA2, no DATAFAST_TEST_MODE and, for the
-- trial, DATAFAST_CARD_TRIAL_CHECKOUT_ID.
--
-- No output contains a credential. The merchant reference is reported only as
-- present or absent.

\set ON_ERROR_STOP 1

BEGIN READ ONLY;
SET LOCAL lock_timeout = '5s';

WITH account AS (
  SELECT * FROM public.commerce_provider_account
  WHERE provider = 'datafast' AND environment = 'production'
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
    'Set to approved once the Datafast production affiliation contract is reviewed'
  FROM account
  UNION ALL
  SELECT 3, 'account credential_status', coalesce(max(credential_status), 'missing'),
    coalesce(bool_and(credential_status = 'validated'), FALSE),
    coalesce(bool_and(credential_status = 'validated'), FALSE),
    'Set to validated after an authenticated read-only request with the production credentials'
  FROM account
  UNION ALL
  SELECT 4, 'account merchant_account_ref',
    CASE WHEN bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0) THEN 'present' ELSE 'absent' END,
    coalesce(bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0), FALSE),
    coalesce(bool_or(length(btrim(coalesce(merchant_account_ref, ''))) > 0), FALSE),
    'Set to the production entity identifier, the same value as DATAFAST_ENTITY_ID'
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
    'Enable last, after DATAFAST_CARD_TRIAL_CHECKOUT_ID is set on every instance'
  FROM account
  UNION ALL
  SELECT 8, 'flag ' || coalesce(max(account.feature_flag_key), 'checkout.datafast'),
    coalesce(bool_and(flag.enabled)::TEXT, 'missing'),
    coalesce(bool_and(flag.enabled), FALSE), coalesce(bool_and(flag.enabled), FALSE),
    'Enable for production with the owner''s approval'
  FROM account LEFT JOIN flag ON flag.flag_key = account.feature_flag_key
  UNION ALL
  SELECT 8 + required.position, 'capability card/' || required.capability,
    coalesce(max(card.verification_status), 'no row'),
    coalesce(bool_and(card.verification_status IN ('sandbox_verified', 'production_verified')), FALSE),
    coalesce(bool_and(card.verification_status = 'production_verified'), FALSE),
    'Record the December 2026 certification evidence as sandbox_verified; production_verified after the real charge and its reversal'
  FROM (VALUES (1, 'one_time'), (2, 'server_verification')) AS required(position, capability)
  LEFT JOIN card ON card.capability = required.capability
  GROUP BY required.position, required.capability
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
