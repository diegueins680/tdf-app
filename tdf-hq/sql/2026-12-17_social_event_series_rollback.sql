-- Rollback for 2026-12-17_social_event_series.sql. Removes only the series
-- records; every event created as part of a series stays as an ordinary event.
BEGIN;
DROP TABLE IF EXISTS public.social_event_series_member;
DROP TABLE IF EXISTS public.social_event_series;
COMMIT;
