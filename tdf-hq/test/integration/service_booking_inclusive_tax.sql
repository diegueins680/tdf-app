BEGIN;
-- An approved policy whose $25.00 hourly rate already includes 15% tax.
INSERT INTO service_catalog VALUES (990, 'Inclusive studio', 'Recording');
INSERT INTO service_offering(id, legacy_service_catalog_id, code, default_rate_cents, currency_id,
  tax_rate_id, default_duration_minutes, active, version)
SELECT '99000000-0000-4000-8000-000000000001', 990, 'inclusive-recording', 2500, id, NULL, 60, TRUE, 1
FROM currency_reference WHERE code = 'USD' LIMIT 1;
INSERT INTO service_booking_commerce_policy(id, service_offering_id, policy_version, currency,
  rate_minor, rate_unit_minutes, tax_bps, tax_included, deposit_bps, hold_minutes,
  min_duration_minutes, max_duration_minutes, duration_step_minutes, terms_version,
  terms_summary, approval_status, active, approved_at, approved_by)
VALUES ('99000000-0000-4000-8000-000000000002', '99000000-0000-4000-8000-000000000001',
  'inclusive-v1', 'USD', 2500, 60, 1500, TRUE, 5000, 15, 60, 480, 60, 'inclusive-terms-v1',
  'Inclusive test policy.', 'approved', TRUE, NOW(), 'fixture');

CREATE FUNCTION pg_temp.inclusive_booking(bid BIGINT, hours INTEGER, tax BIGINT, mode BOOLEAN)
RETURNS void LANGUAGE plpgsql AS $$
DECLARE total BIGINT := 2500 * hours;
DECLARE deposit BIGINT := (2500 * hours) / 2;
DECLARE cid UUID := gen_random_uuid();
DECLARE starts TIMESTAMPTZ := TIMESTAMPTZ '2031-01-01 15:00:00+00' + make_interval(days => bid::INTEGER);
BEGIN
  INSERT INTO service_order(id, customer_id, catalog_id, service_offering_id, service_kind, title,
    status, price_quoted_cents, quote_sent_at, scheduled_start, scheduled_end, created_at)
  VALUES (bid, 101, 990, '99000000-0000-4000-8000-000000000001', 'Recording', 'Inclusive session',
    'deposit_due', total, NOW(), starts, starts + make_interval(hours => hours), NOW());
  INSERT INTO booking(id, title, service_order_id, party_id, service_offering_id, starts_at, ends_at,
    status, created_at)
  VALUES (bid, 'Inclusive session', bid, 101, '99000000-0000-4000-8000-000000000001', starts,
    starts + make_interval(hours => hours), 'Tentative', NOW());
  INSERT INTO commerce_checkout_session(id, domain_type, domain_order_id, status, environment, currency,
    subtotal_minor, total_minor, customer_email, lookup_token_hash, idempotency_key, expires_at)
  VALUES (cid, 'service_booking', bid::TEXT, 'awaiting_payment', 'sandbox', 'USD', deposit, deposit,
    'inclusive@example.com', encode(digest('checkout' || bid, 'sha256'), 'hex'),
    'inclusive-checkout-' || bid || '-0000', NOW() + INTERVAL '15 minutes');
  INSERT INTO service_booking_checkout_runtime(booking_id, service_order_id, checkout_id,
    service_offering_id, policy_id, policy_version, lookup_token_hash, create_idempotency_key,
    create_request_sha256, fulfillment_status, deposit_status, balance_status, starts_at, ends_at,
    timezone, duration_minutes, currency, rate_minor, rate_unit_minutes, tax_bps, tax_included,
    deposit_bps, subtotal_minor, tax_minor, total_minor, deposit_minor, balance_minor,
    terms_version, terms_accepted_at, hold_expires_at)
  VALUES (bid, bid, cid, '99000000-0000-4000-8000-000000000001',
    '99000000-0000-4000-8000-000000000002', 'inclusive-v1',
    encode(digest('lookup' || bid, 'sha256'), 'hex'), 'inclusive-runtime-' || bid || '-0000',
    encode(digest('request' || bid, 'sha256'), 'hex'), 'on_hold', 'awaiting_payment', 'not_due',
    starts, starts + make_interval(hours => hours), 'America/Guayaquil', hours * 60, 'USD', 2500, 60,
    1500, mode, 5000, total - tax, tax, total, deposit, total - deposit, 'inclusive-terms-v1', NOW(),
    NOW() + INTERVAL '15 minutes');
END $$;

-- The same values the binary computes (TDF.Commerce.ServiceBookings tests).
SELECT pg_temp.inclusive_booking(991, 1, 326, TRUE);
SELECT pg_temp.inclusive_booking(992, 2, 652, TRUE);
SELECT pg_temp.inclusive_booking(993, 3, 978, TRUE);
SELECT pg_temp.inclusive_booking(994, 4, 1304, TRUE);
SELECT pg_temp.inclusive_booking(995, 5, 1630, TRUE);

DO $$ BEGIN
  IF (SELECT array_agg(total_minor ORDER BY booking_id) FROM service_booking_checkout_runtime
      WHERE booking_id BETWEEN 991 AND 995) <> ARRAY[2500,5000,7500,10000,12500]::BIGINT[] THEN
    RAISE EXCEPTION 'Customers were not charged the advertised tax-inclusive price';
  END IF;
  BEGIN
    PERFORM pg_temp.inclusive_booking(996, 4, 1305, TRUE);
    RAISE EXCEPTION 'Incorrect included tax was accepted';
  EXCEPTION WHEN check_violation THEN
    IF SQLERRM NOT LIKE '%service_booking_included_tax_arithmetic%' THEN RAISE; END IF;
  END;
  BEGIN
    PERFORM pg_temp.inclusive_booking(997, 1, 0, FALSE);
    RAISE EXCEPTION 'An old writer applied additive tax to an inclusive policy';
  EXCEPTION WHEN check_violation THEN
    IF SQLERRM NOT LIKE '%Booking tax mode must match%' THEN RAISE; END IF;
  END;
  BEGIN
    UPDATE service_booking_checkout_runtime SET tax_included = FALSE WHERE booking_id = 991;
    RAISE EXCEPTION 'Purchased booking tax mode was mutable';
  EXCEPTION WHEN check_violation THEN
    IF SQLERRM NOT LIKE '%Purchased booking tax mode is immutable%' THEN RAISE; END IF;
  END;
  BEGIN
    UPDATE service_booking_commerce_policy SET tax_included = FALSE
      WHERE id = '99000000-0000-4000-8000-000000000002';
    RAISE EXCEPTION 'Approved policy tax mode was mutable';
  EXCEPTION WHEN check_violation THEN
    IF SQLERRM NOT LIKE '%Approved booking policy tax mode is immutable%' THEN RAISE; END IF;
  END;
  IF NOT EXISTS (SELECT 1 FROM service_booking_commerce_policy_history
      WHERE policy_id = '99000000-0000-4000-8000-000000000002'
        AND (snapshot->>'tax_included')::BOOLEAN) THEN
    RAISE EXCEPTION 'Policy history omitted the approved tax mode';
  END IF;
END $$;
ROLLBACK;
