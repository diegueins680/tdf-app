-- Reverses 2026-12-22_event_incentive_vouchers.sql. Deletes every campaign,
-- voucher and pending email code.
BEGIN;
SET LOCAL lock_timeout = '10s';
DROP TABLE IF EXISTS public.event_incentive_email_code;
DROP TABLE IF EXISTS public.event_incentive_voucher;
DROP TABLE IF EXISTS public.event_incentive_campaign;
COMMIT;
