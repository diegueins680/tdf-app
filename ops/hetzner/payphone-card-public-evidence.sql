-- Record the production evidence that opens PayPhone card payments to every buyer.
--
-- Reviewed data change for production (docs/revenue/operaciones/cobros.md,
-- section C, "Check before offering it to the public", step 5). The private
-- USD 1.00 ticket trial ran on 15 December 2026 (order 13): PayPhone approved
-- the charge and the owner voided it the same day. This script marks
-- card/one_time and card/server_verification on the PayPhone production
-- account as production_verified, which is what TDF.Commerce.ProviderCapabilityStore
-- needs before it offers the card route to anyone other than the trial checkout.
--
-- It refuses unless:
--   1. the PayPhone production account is ready, enabled, with an approved
--      contract, validated credentials and a store identifier;
--   2. at least one production event-ticket checkout was paid by card through
--      PayPhone (a succeeded attempt whose payment intent is a card payment,
--      bound to a PayPhone sale; a PayPhone wallet payment does not count),
--      and that same checkout's whole charge was refunded through TDF's refund path
--      (a succeeded commerce_refund for the full attempt amount), so the
--      reversal is recorded in TDF and not only in PayPhone Business;
--   3. no PayPhone production external_reversal_detected exception is still
--      open or assigned.
-- It does not remove PAYPHONE_CARD_TRIAL_CHECKOUT_ID. While that variable is
-- set on any API instance, cards stay hidden from every other checkout. Remove
-- it on every instance after applying, then check the public lookup.
--
-- Dry run (default): shows the evidence and what would change, then rolls back.
--   psql -X -v ON_ERROR_STOP=1 -v verified_by='diego' -f payphone-card-public-evidence.sql
-- Apply:
--   psql -X -v ON_ERROR_STOP=1 -v verified_by='diego' -v apply=1 -f payphone-card-public-evidence.sql
--
-- Re-running after a successful apply changes nothing. No output contains a
-- credential or the store identifier.

\set ON_ERROR_STOP 1
\if :{?verified_by}
\else
DO $$ BEGIN RAISE EXCEPTION 'Set the person recording the evidence: psql -v verified_by=<name> ...'; END $$;
\endif

BEGIN;
SET LOCAL lock_timeout = '5s';
SELECT set_config('tdf.actor_id', :'verified_by', TRUE) AS actor,
  set_config('tdf.payphone_card_verified_by', :'verified_by', TRUE) AS recorder \gset

CREATE TEMP TABLE payphone_card_evidence ON COMMIT DROP AS
SELECT
  checkout.id AS checkout_id,
  attempt.id AS attempt_id,
  attempt.amount_minor,
  attempt.created_at AS attempt_created_at,
  checkout.paid_at,
  refund.completed_at AS refunded_at
FROM commerce_checkout_session checkout
JOIN commerce_payment_attempt attempt
  ON attempt.checkout_id = checkout.id
 AND attempt.provider = 'payphone'
 AND attempt.environment = 'production'
 AND attempt.status = 'succeeded'
JOIN commerce_payment_intent intent
  ON intent.id = attempt.payment_intent_id
 AND intent.checkout_id = checkout.id
 AND intent.payment_method = 'card'
JOIN commerce_provider_binding binding
  ON binding.payment_attempt_id = attempt.id
 AND binding.provider = 'payphone'
 AND binding.environment = 'production'
 AND binding.resource_type = 'sale'
JOIN commerce_refund refund
  ON refund.checkout_id = checkout.id
 AND refund.status = 'succeeded'
 AND refund.amount_minor = attempt.amount_minor
WHERE checkout.environment = 'production'
  AND checkout.domain_type = 'event_ticket_order'
  AND checkout.paid_at IS NOT NULL;

DO $$
DECLARE
  problems TEXT;
  open_reversals INTEGER;
BEGIN
  IF length(btrim(current_setting('tdf.payphone_card_verified_by'))) = 0 THEN
    RAISE EXCEPTION 'verified_by must name the person recording the evidence';
  END IF;

  SELECT CASE
    WHEN count(*) = 0 THEN 'no PayPhone production account row'
    ELSE nullif(concat_ws('; ',
      CASE WHEN NOT bool_and(account.status = 'ready') THEN 'status is ' || max(account.status) END,
      CASE WHEN NOT bool_and(account.enabled) THEN 'account is not enabled' END,
      CASE WHEN NOT bool_and(account.contract_status = 'approved') THEN 'contract_status is ' || max(account.contract_status) END,
      CASE WHEN NOT bool_and(account.credential_status = 'validated') THEN 'credential_status is ' || max(account.credential_status) END,
      CASE WHEN NOT bool_and(length(btrim(coalesce(account.merchant_account_ref, ''))) > 0) THEN 'store identifier is absent' END
    ), '')
  END INTO problems
  FROM commerce_provider_account account
  WHERE account.provider = 'payphone' AND account.environment = 'production';
  IF problems IS NOT NULL THEN
    RAISE EXCEPTION 'The PayPhone production account is not ready: %', problems;
  END IF;

  IF NOT EXISTS (SELECT 1 FROM payphone_card_evidence) THEN
    RAISE EXCEPTION 'No production card checkout was both paid through PayPhone and fully refunded in TDF. Record the trial order''s reversal first (cobros.md, section C, step 4).';
  END IF;

  SELECT count(*) INTO open_reversals
  FROM commerce_reconciliation_exception exception
  WHERE exception.provider = 'payphone'
    AND exception.environment = 'production'
    AND exception.exception_type = 'external_reversal_detected'
    AND exception.status IN ('open', 'assigned');
  IF open_reversals > 0 THEN
    RAISE EXCEPTION '% PayPhone reversal review(s) are still open. Record each reversal as a refund first.', open_reversals;
  END IF;
END $$;

\echo 'Evidence: paid by card through PayPhone and fully refunded in TDF'
SELECT
  checkout_id AS checkout,
  amount_minor,
  to_char(paid_at AT TIME ZONE 'America/Guayaquil', 'YYYY-MM-DD HH24:MI') AS paid_quito,
  round(extract(epoch FROM paid_at - attempt_created_at) / 60.0, 1) AS minutes_from_attempt_to_paid,
  to_char(refunded_at AT TIME ZONE 'America/Guayaquil', 'YYYY-MM-DD HH24:MI') AS refunded_quito
FROM payphone_card_evidence
ORDER BY paid_at;

\echo 'Card capabilities before'
SELECT capability.capability, capability.verification_status, capability.verified_at
FROM commerce_provider_capability capability
JOIN commerce_provider_account account ON account.id = capability.provider_account_id
WHERE account.provider = 'payphone' AND account.environment = 'production'
  AND capability.payment_method = 'card'
ORDER BY capability.capability;

INSERT INTO commerce_provider_capability (
  provider_account_id, payment_method, capability, verification_status,
  source_reference, verified_at
)
SELECT
  account.id, 'card', required.capability, 'production_verified',
  format('docs/revenue/operaciones/cobros.md#C; production USD 1.00 ticket trial 2026-12-15 paid and refunded; recorded by %s',
    current_setting('tdf.payphone_card_verified_by')),
  NOW()
FROM commerce_provider_account account
CROSS JOIN (VALUES ('one_time'), ('server_verification')) AS required(capability)
WHERE account.provider = 'payphone' AND account.environment = 'production'
ON CONFLICT (provider_account_id, payment_method, capability) DO UPDATE
SET verification_status = EXCLUDED.verification_status,
    source_reference = EXCLUDED.source_reference,
    verified_at = EXCLUDED.verified_at,
    updated_at = NOW()
WHERE commerce_provider_capability.verification_status <> 'production_verified';

\echo 'Card capabilities after'
SELECT capability.capability, capability.verification_status, capability.verified_at
FROM commerce_provider_capability capability
JOIN commerce_provider_account account ON account.id = capability.provider_account_id
WHERE account.provider = 'payphone' AND account.environment = 'production'
  AND capability.payment_method = 'card'
ORDER BY capability.capability;

-- Commit only when apply is exactly 1: \if :{?apply} would also commit apply=0.
\if :{?apply}
SELECT :'apply' = '1' AS apply_confirmed \gset
\else
\set apply_confirmed false
\endif
\if :apply_confirmed
COMMIT;
\echo 'Applied. Now remove PAYPHONE_CARD_TRIAL_CHECKOUT_ID on every API instance and restart them.'
\else
ROLLBACK;
\echo 'Dry run: nothing was changed. Re-run with -v apply=1 to record the evidence.'
\endif
