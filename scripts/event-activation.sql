-- One aggregate row. Both seven-day cohorts have had 168 hours to act.
-- Uses retained server state, never client conversion events or onboarding flags.
BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY;
SET LOCAL search_path = pg_catalog, public;
SET LOCAL statement_timeout = '15s';
SET LOCAL lock_timeout = '2s';
SET LOCAL TIME ZONE 'UTC';
WITH windows AS (
  SELECT period, CURRENT_TIMESTAMP - days_back * interval '24 hours' AS start_at,
         CURRENT_TIMESTAMP - (days_back - 7) * interval '24 hours' AS end_at
  FROM (VALUES ('current',14), ('previous',21)) AS dates(period,days_back)
), responses AS (
  SELECT r.party_id, r.event_id, r.created_at, r.updated_at
  FROM public.event_rsvp r
  JOIN public.directory_public_rsvp_event e ON e.id = r.event_id
  WHERE r.status IN ('accepted','maybe')
    AND r.created_at >= CURRENT_TIMESTAMP - interval '672 hours'
    AND r.updated_at >= r.created_at AND r.updated_at <= CURRENT_TIMESTAMP
    AND NOT EXISTS (
      SELECT 1 FROM public.external_event_ref x
      WHERE x.event_id = r.event_id AND lower(trim(x.source_status)) = 'suppressed'
    )
), credited AS (
  SELECT r.*, a.party_id AS artist_party_id
  FROM responses r
  JOIN public.event_artist l ON l.event_id = r.event_id
  JOIN public.social_artist_profile a ON a.id = l.artist_id
), follows AS (
  -- Native social follows use a profile key, web fan follows use Party keys.
  -- Keep the earliest surviving edge so a later cross-client follow cannot
  -- promote an older relationship into this week's cohort.
  SELECT fan_party_id, artist_party_id, min(created_at) AS created_at
  FROM (
    SELECT fan_party_id::text, artist_party_id::text, created_at FROM public.fan_follow
    UNION ALL
    SELECT fan.id::text, artist.id::text, f.created_at
    FROM public.artist_follow f
    JOIN public.social_artist_profile a ON a.id = f.artist_id
    JOIN public.party fan ON fan.id::text = f.follower_party_id
    JOIN public.party artist ON artist.id::text = a.party_id
  ) edges
  WHERE fan_party_id <> artist_party_id
  GROUP BY fan_party_id, artist_party_id
), relationships AS (
  SELECT w.period, f.fan_party_id, f.artist_party_id,
    EXISTS (SELECT 1 FROM credited r
      WHERE r.party_id = f.fan_party_id AND r.artist_party_id = f.artist_party_id
        AND r.created_at >= f.created_at - interval '168 hours'
        AND r.updated_at < f.created_at) AS prior_rsvp,
    EXISTS (SELECT 1 FROM credited r
      WHERE r.party_id = f.fan_party_id AND r.artist_party_id = f.artist_party_id
        AND r.created_at > f.created_at
        AND r.updated_at < f.created_at + interval '168 hours') AS subsequent_rsvp
  FROM windows w JOIN follows f ON f.created_at >= w.start_at AND f.created_at < w.end_at
), counts AS (
  SELECT w.period, jsonb_build_object(
    'start_at', w.start_at, 'end_at', w.end_at,
    'recorded_signups', s.total, 'signups_with_positive_rsvp_7d', s.responded,
    'retained_follows', f.total, 'follows_after_lineup_rsvp_7d', f.prior,
    'follows_with_later_lineup_rsvp_7d', f.subsequent,
    'rsvp_follow_rsvp_pairs', f.both
  ) AS metrics
  FROM windows w
  CROSS JOIN LATERAL (
    SELECT count(*) AS total, count(*) FILTER (WHERE EXISTS (
      SELECT 1 FROM responses r WHERE r.party_id = p.party_id::text
        AND r.created_at >= p.signup_completed_at
        AND r.updated_at < p.signup_completed_at + interval '168 hours'
    )) AS responded
    FROM public.user_onboarding_progress p
    WHERE p.signup_completed_at >= w.start_at AND p.signup_completed_at < w.end_at
  ) s
  CROSS JOIN LATERAL (
    SELECT count(*) AS total, count(*) FILTER (WHERE prior_rsvp) AS prior,
      count(*) FILTER (WHERE subsequent_rsvp) AS subsequent,
      count(*) FILTER (WHERE prior_rsvp AND subsequent_rsvp) AS both
    FROM relationships WHERE period = w.period
  ) f
)
SELECT jsonb_build_object('schema_version',1,'source','event-activation-retained-state',
  'collected_at',CURRENT_TIMESTAMP,'periods',jsonb_object_agg(period,metrics))
FROM counts;
COMMIT;
