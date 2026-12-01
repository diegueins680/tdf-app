-- BOOK-PUBLIC-INTAKE-001, SCHOOL-PUBLIC-INTAKE-001: staff are told in the app
-- when a visitor asks for studio time or a trial class. Installations that
-- keep an allowlist of notification types would refuse those rows, and the
-- refused insert also cancels the email and WhatsApp alerts that follow it.
-- Installations without an allowlist stay without one. Safe to run again.
BEGIN;
SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '30s';
DO $$
DECLARE
  previous text;
  missing text;
BEGIN
  SELECT pg_get_expr(conbin, conrelid) INTO previous FROM pg_constraint
  WHERE conrelid = 'notification'::regclass
    AND conname = 'notification_notif_type_check' AND contype = 'c';
  SELECT string_agg(quote_literal(wanted), ',' ORDER BY wanted) INTO missing
  FROM unnest(ARRAY['public_booking_request', 'public_trial_request']) AS wanted
  WHERE position(quote_literal(wanted) IN previous) = 0;
  IF previous IS NOT NULL AND missing IS NOT NULL THEN
    ALTER TABLE notification DROP CONSTRAINT notification_notif_type_check;
    EXECUTE format(
      'ALTER TABLE notification ADD CONSTRAINT notification_notif_type_check CHECK ((%s) OR notif_type IN (%s))',
      previous, missing);
  END IF;
END $$;
COMMIT;
