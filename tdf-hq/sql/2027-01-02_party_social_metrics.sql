BEGIN;
SET LOCAL lock_timeout='10s';
-- CRM contact audience figures (CRM-PARTY-SOCIAL-METRIC-001): when staff add a contact they record how
-- many followers its public profile showed that day. One row per contact, network and day keeps the
-- history; the network is a lowercase name such as instagram, with no fixed list. The view gives the latest figure per contact and network for sorting and filtering.
CREATE TABLE IF NOT EXISTS party_social_metric (
  party_id        bigint NOT NULL REFERENCES party(id) ON DELETE CASCADE,
  platform        text   NOT NULL CHECK (platform ~ '^[a-z][a-z0-9_]{1,30}$'),
  observed_on     date   NOT NULL,
  follower_count  integer NOT NULL CHECK (follower_count >= 0),
  following_count integer CHECK (following_count >= 0),
  post_count      integer CHECK (post_count >= 0),
  category        text CHECK (char_length(category) BETWEEN 1 AND 80),
  verified        boolean,
  recorded_at     timestamptz NOT NULL DEFAULT now(),
  PRIMARY KEY (party_id, platform, observed_on)
);
CREATE INDEX IF NOT EXISTS party_social_metric_platform_followers
  ON party_social_metric (platform, follower_count DESC);

CREATE OR REPLACE VIEW party_social_metric_latest AS
  SELECT DISTINCT ON (party_id, platform)
         party_id, platform, observed_on, follower_count, following_count, post_count, category, verified
    FROM party_social_metric
   ORDER BY party_id, platform, observed_on DESC;

-- Recording the same contact, network and day again replaces that day's figures.
CREATE OR REPLACE FUNCTION party_social_metric_record(
  p_party bigint, p_platform text, p_observed_on date, p_followers integer,
  p_following integer DEFAULT NULL, p_posts integer DEFAULT NULL,
  p_category text DEFAULT NULL, p_verified boolean DEFAULT NULL) RETURNS void
LANGUAGE sql AS $$
  INSERT INTO party_social_metric(party_id, platform, observed_on, follower_count, following_count, post_count, category, verified)
  VALUES (p_party, lower(trim(p_platform)), p_observed_on, p_followers, p_following, p_posts, nullif(trim(p_category), ''), p_verified)
  ON CONFLICT (party_id, platform, observed_on) DO UPDATE
    SET follower_count = EXCLUDED.follower_count, following_count = EXCLUDED.following_count,
        post_count = EXCLUDED.post_count, category = EXCLUDED.category, verified = EXCLUDED.verified,
        recorded_at = now()
$$;
COMMIT;
