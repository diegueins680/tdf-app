-- TDF programming is an editorial designation independent of venue, ticket sales,
-- or the account that entered an event. Only operations writes this relation.
BEGIN;
SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '30s';

CREATE TABLE IF NOT EXISTS directory_tdf_event (
  event_id bigint PRIMARY KEY REFERENCES social_event(id) ON DELETE CASCADE
);

-- Identify the ten reviewed listings across databases before attaching the
-- designation. Future edits (including a rename or reschedule) keep it by ID.
WITH reviewed(event_id, title, starts_at, venue_name) AS (
  VALUES (220::bigint, 'Quito en lo Alto', TIMESTAMPTZ '2026-12-05 19:00Z', 'Domo del Pululahua')
  UNION ALL
  SELECT 240 + week, 'Jueves de Jam en TDF Estudios',
         TIMESTAMPTZ '2026-12-03 22:00Z' + week * INTERVAL '168 hours',
         'TDF Records - Studio Legends'
  FROM generate_series(0, 8) AS weeks(week)
)
INSERT INTO directory_tdf_event (event_id)
SELECT e.id
FROM reviewed r
JOIN social_event e ON e.id = r.event_id AND e.title = r.title AND e.start_time = r.starts_at
JOIN venue v ON v.id = e.venue_id AND v.name = r.venue_name
ON CONFLICT (event_id) DO NOTHING;

COMMIT;
