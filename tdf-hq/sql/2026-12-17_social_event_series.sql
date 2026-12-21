-- EVT-SERIES-001: events that repeat. Each date stays an ordinary social_event
-- with its own page, tickets and RSVPs; a series only records which events were
-- created together from one original. Additive: creates no events or members.
BEGIN;

SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

CREATE TABLE IF NOT EXISTS public.social_event_series (
  id BIGSERIAL PRIMARY KEY,
  organizer_party_id TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
  CONSTRAINT social_event_series_organizer_check CHECK (btrim(organizer_party_id) <> '')
);

-- One series per event. Deleting an event removes only its membership.
CREATE TABLE IF NOT EXISTS public.social_event_series_member (
  id BIGSERIAL PRIMARY KEY,
  series_id BIGINT NOT NULL REFERENCES public.social_event_series(id) ON DELETE CASCADE,
  event_id BIGINT NOT NULL REFERENCES public.social_event(id) ON DELETE CASCADE,
  CONSTRAINT unique_social_event_series_member UNIQUE (event_id)
);

CREATE INDEX IF NOT EXISTS social_event_series_member_series_idx
  ON public.social_event_series_member (series_id);

COMMIT;
