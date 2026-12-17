-- EVT-TOURNAMENT-001 (formal/system/event-pairs-tournament.md): one pairs
-- tournament per event (for example a "Torneo de 40"), its registered pairs
-- and its single-elimination bracket.
--
-- Additive: three new tables and nothing else. No existing row changes and no
-- tournament exists until an organizer saves one, so every event page answers
-- exactly as before until then.
--
-- Deleting an event removes its tournament and bracket, but is refused while
-- the tournament still holds pairs (their contact and payment record).

BEGIN;

SET LOCAL lock_timeout = '10s';

CREATE TABLE IF NOT EXISTS public.event_tournament (
  id BIGSERIAL PRIMARY KEY,
  event_id BIGINT NOT NULL REFERENCES public.social_event(id) ON DELETE CASCADE,
  enabled BOOLEAN NOT NULL DEFAULT FALSE,
  title TEXT NOT NULL DEFAULT 'Torneo de 40',
  registration_deadline TIMESTAMPTZ,
  fee_minor BIGINT NOT NULL DEFAULT 0,
  currency TEXT NOT NULL DEFAULT 'USD',
  max_pairs INT,
  chicas_to_win INT NOT NULL DEFAULT 2,
  rules_text TEXT,
  prize_text TEXT,
  status TEXT NOT NULL DEFAULT 'registration',
  third_place BOOLEAN NOT NULL DEFAULT FALSE,
  draw_seed BIGINT,
  drawn_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT unique_event_tournament_event UNIQUE (event_id),
  CONSTRAINT event_tournament_title_check CHECK (char_length(btrim(title)) BETWEEN 1 AND 80),
  CONSTRAINT event_tournament_fee_check CHECK (fee_minor BETWEEN 0 AND 1000000),
  CONSTRAINT event_tournament_currency_check CHECK (currency ~ '^[A-Z]{3}$'),
  CONSTRAINT event_tournament_max_pairs_check CHECK (max_pairs IS NULL OR max_pairs BETWEEN 2 AND 256),
  CONSTRAINT event_tournament_chicas_check CHECK (chicas_to_win BETWEEN 1 AND 5),
  CONSTRAINT event_tournament_status_check CHECK (status IN ('registration', 'drawn', 'finished')),
  CONSTRAINT event_tournament_draw_check CHECK ((status = 'registration') = (drawn_at IS NULL))
);

CREATE TABLE IF NOT EXISTS public.event_tournament_pair (
  id BIGSERIAL PRIMARY KEY,
  tournament_id BIGINT NOT NULL REFERENCES public.event_tournament(id),
  code TEXT NOT NULL,
  pair_name TEXT,
  player1_name TEXT NOT NULL,
  player2_name TEXT NOT NULL,
  contact_phone TEXT NOT NULL,
  contact_email TEXT,
  dedupe_key TEXT NOT NULL,
  payment_status TEXT NOT NULL DEFAULT 'pending',
  paid_at TIMESTAMPTZ,
  status TEXT NOT NULL DEFAULT 'registered',
  source TEXT NOT NULL DEFAULT 'public',
  terms_accepted_at TIMESTAMPTZ,
  seed_position INT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT unique_event_tournament_pair_code UNIQUE (code),
  CONSTRAINT event_tournament_pair_payment_check CHECK (payment_status IN ('pending', 'paid')),
  CONSTRAINT event_tournament_pair_paid_at_check CHECK ((payment_status = 'paid') = (paid_at IS NOT NULL)),
  CONSTRAINT event_tournament_pair_status_check CHECK (status IN ('registered', 'withdrawn')),
  CONSTRAINT event_tournament_pair_source_check CHECK (source IN ('public', 'organizer')),
  CONSTRAINT event_tournament_pair_names_check CHECK (
    char_length(player1_name) BETWEEN 2 AND 80
    AND char_length(player2_name) BETWEEN 2 AND 80
    AND (pair_name IS NULL OR char_length(pair_name) BETWEEN 1 AND 60)),
  CONSTRAINT event_tournament_pair_phone_check CHECK (contact_phone ~ '^[+]?[0-9]{7,15}$'),
  CONSTRAINT event_tournament_pair_seed_check CHECK (seed_position IS NULL OR seed_position >= 1)
);

-- The same pair cannot be registered twice in one tournament; a withdrawn
-- registration does not block signing up again.
CREATE UNIQUE INDEX IF NOT EXISTS event_tournament_pair_active_dedupe_idx
  ON public.event_tournament_pair (tournament_id, dedupe_key)
  WHERE status = 'registered';

CREATE INDEX IF NOT EXISTS event_tournament_pair_tournament_idx
  ON public.event_tournament_pair (tournament_id, id);

CREATE TABLE IF NOT EXISTS public.event_tournament_match (
  id BIGSERIAL PRIMARY KEY,
  tournament_id BIGINT NOT NULL REFERENCES public.event_tournament(id) ON DELETE CASCADE,
  round INT NOT NULL,
  position INT NOT NULL,
  third_place BOOLEAN NOT NULL DEFAULT FALSE,
  pair_a_id BIGINT REFERENCES public.event_tournament_pair(id),
  pair_b_id BIGINT REFERENCES public.event_tournament_pair(id),
  is_bye BOOLEAN NOT NULL DEFAULT FALSE,
  chicas_a INT,
  chicas_b INT,
  points_a INT,
  points_b INT,
  winner_pair_id BIGINT REFERENCES public.event_tournament_pair(id),
  table_number INT,
  played_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT unique_event_tournament_match_slot UNIQUE (tournament_id, round, position),
  CONSTRAINT event_tournament_match_slot_check CHECK (round >= 1 AND position >= 0),
  CONSTRAINT event_tournament_match_distinct_check CHECK (pair_a_id IS DISTINCT FROM pair_b_id OR pair_a_id IS NULL),
  CONSTRAINT event_tournament_match_winner_check CHECK (
    winner_pair_id IS NULL OR winner_pair_id = pair_a_id OR winner_pair_id = pair_b_id),
  CONSTRAINT event_tournament_match_score_check CHECK (
    (chicas_a IS NULL) = (chicas_b IS NULL)
    AND (chicas_a IS NULL OR (chicas_a >= 0 AND chicas_b >= 0 AND chicas_a <> chicas_b))
    AND (chicas_a IS NULL OR winner_pair_id IS NOT NULL)
    AND (points_a IS NULL OR points_a BETWEEN 0 AND 9999)
    AND (points_b IS NULL OR points_b BETWEEN 0 AND 9999)),
  CONSTRAINT event_tournament_match_bye_check CHECK (
    NOT is_bye OR (chicas_a IS NULL AND pair_b_id IS NULL AND winner_pair_id = pair_a_id)),
  CONSTRAINT event_tournament_match_table_check CHECK (table_number IS NULL OR table_number BETWEEN 1 AND 999)
);

COMMIT;
