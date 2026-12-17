-- Rollback of 2026-11-28_event_tournament.sql (EVT-TOURNAMENT-001).
-- Destroys every tournament, registered pair and result. Export
-- event_tournament_pair first if any pair has signed up.

BEGIN;

DROP TABLE IF EXISTS public.event_tournament_match;
DROP TABLE IF EXISTS public.event_tournament_pair;
DROP TABLE IF EXISTS public.event_tournament;

COMMIT;
