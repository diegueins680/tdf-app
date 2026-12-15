-- COURSE-FOLLOWUP-REMINDER and the public course sign-up staff alert: staff
-- are told in the app when a follow-up on a course registration comes due and
-- when someone signs up for a course from the public site. Installations that
-- keep an allowlist of notification types would refuse those rows (the
-- follow-up reminder type was written from 2026-11-20 but never admitted),
-- and a refused insert also cancels the email and WhatsApp alerts that follow
-- it. Installations without an allowlist stay without one. Safe to run again.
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
  FROM unnest(ARRAY['course_follow_up_reminder', 'public_course_registration']) AS wanted
  WHERE position(quote_literal(wanted) IN previous) = 0;
  IF previous IS NOT NULL AND missing IS NOT NULL THEN
    ALTER TABLE notification DROP CONSTRAINT notification_notif_type_check;
    EXECUTE format(
      'ALTER TABLE notification ADD CONSTRAINT notification_notif_type_check CHECK ((%s) OR notif_type IN (%s))',
      previous, missing);
  END IF;
END $$;
COMMIT;
