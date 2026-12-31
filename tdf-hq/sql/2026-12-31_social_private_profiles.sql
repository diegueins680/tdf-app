-- Private profiles and follow approval (SOCIAL-PRIVATE-PROFILE-001,
-- formal/system/social-private-profiles.md). Additive; no flag changes and no
-- historical data repair. Profiles stay public unless their owner chooses private.
-- Apply after 2026-12-10_social_block_follow_revocation.
BEGIN;

ALTER TABLE social_v2_preference
  ADD COLUMN IF NOT EXISTS private_profile boolean NOT NULL DEFAULT false;
ALTER TABLE social_v2_pair
  ADD COLUMN IF NOT EXISTS follow_request_a boolean NOT NULL DEFAULT false,
  ADD COLUMN IF NOT EXISTS follow_request_b boolean NOT NULL DEFAULT false;
-- The owner's pending requests, read by social_v2_me.
CREATE INDEX IF NOT EXISTS social_v2_pair_request_a ON social_v2_pair(party_b,updated_at)
  WHERE follow_request_a;
CREATE INDEX IF NOT EXISTS social_v2_pair_request_b ON social_v2_pair(party_a,updated_at)
  WHERE follow_request_b;

-- Every writer of the pair row keeps these two rules, including the block and
-- closure paths written before this migration: a block leaves no pending
-- request, and a side never both follows and waits for approval.
CREATE OR REPLACE FUNCTION social_v2_pair_follow_requests() RETURNS trigger
LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.block_a OR NEW.block_b THEN
    NEW.follow_request_a := false;
    NEW.follow_request_b := false;
  END IF;
  IF NEW.follow_a THEN NEW.follow_request_a := false; END IF;
  IF NEW.follow_b THEN NEW.follow_request_b := false; END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS social_v2_pair_follow_requests ON social_v2_pair;
CREATE TRIGGER social_v2_pair_follow_requests BEFORE INSERT OR UPDATE ON social_v2_pair
  FOR EACH ROW EXECUTE FUNCTION social_v2_pair_follow_requests();

-- People only: an account with an artist profile is public whatever it stored
-- before it became an artist. Organizations are not social accounts at all.
CREATE OR REPLACE FUNCTION social_v2_private(p bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT EXISTS (SELECT 1 FROM social_v2_preference s WHERE s.party_id=p AND s.private_profile)
    AND NOT EXISTS (SELECT 1 FROM artist_profile a WHERE a.artist_party_id=p)
$$;

-- Who reads more than the name and photo of a profile: the owner, anyone when
-- the profile is public, an approved follower, and a mutual connection.
-- Callers establish live accounts and blocks first; this grants nothing alone.
CREATE OR REPLACE FUNCTION social_v2_profile_open(viewer bigint, target bigint) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT viewer=target OR NOT social_v2_private(target) OR EXISTS (
    SELECT 1 FROM social_v2_pair p
    WHERE p.party_a=least(viewer,target) AND p.party_b=greatest(viewer,target)
      AND NOT (p.block_a OR p.block_b)
      AND ((CASE WHEN viewer=p.party_a THEN p.follow_a ELSE p.follow_b END)
        OR (p.consent_a AND p.consent_b)))
$$;

-- DTO constructor: callers must establish live account/visibility policy.
-- STABLE, no longer IMMUTABLE: it reads whether the target is private, so that
-- every payload built from it (state, own relationships, both Discover
-- functions) tells a follow that is immediate from one that needs approval.
CREATE OR REPLACE FUNCTION social_v2_pair_json(viewer bigint, target bigint, p social_v2_pair)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('partyId',target,'revision',coalesce(p.revision,0),
    'following',CASE WHEN viewer=p.party_a THEN p.follow_a ELSE coalesce(p.follow_b,false) END,
    'requested',CASE WHEN viewer=p.party_a THEN p.consent_a ELSE coalesce(p.consent_b,false) END,
    'incoming',CASE WHEN viewer=p.party_a THEN p.consent_b ELSE coalesce(p.consent_a,false) END,
    'connected',coalesce(p.consent_a AND p.consent_b,false) AND NOT coalesce(p.block_a OR p.block_b,false),
    'blocked',CASE WHEN viewer=p.party_a THEN p.block_a ELSE coalesce(p.block_b,false) END,
    'muted',CASE WHEN viewer=p.party_a THEN p.mute_a ELSE coalesce(p.mute_b,false) END,
    'dismissed',CASE WHEN viewer=p.party_a THEN p.dismiss_a ELSE coalesce(p.dismiss_b,false) END,
    'followRequested',CASE WHEN viewer=p.party_a THEN p.follow_request_a ELSE coalesce(p.follow_request_b,false) END,
    'followRequestIncoming',CASE WHEN viewer=p.party_a THEN p.follow_request_b ELSE coalesce(p.follow_request_a,false) END,
    'followedBy',CASE WHEN viewer=p.party_a THEN p.follow_b ELSE coalesce(p.follow_a,false) END,
    'private',social_v2_private(target))
$$;
CREATE OR REPLACE FUNCTION social_v2_state(viewer bigint, target bigint) RETURNS jsonb
LANGUAGE sql STABLE AS $$
  SELECT social_v2_pair_json(viewer,target,p)
  FROM (VALUES(1)) seed(n) LEFT JOIN social_v2_pair p
    ON p.party_a=least(viewer,target) AND p.party_b=greatest(viewer,target)
$$;

-- The text of 2026-12-10_social_block_follow_revocation with three additions:
-- the operations approve, reject and remove; a follow of a private profile
-- waits as a request; unfollow also withdraws a waiting request.
CREATE OR REPLACE FUNCTION social_v2_mutate(actor bigint, target bigint, op text,
  expected bigint, request_id text) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE p social_v2_pair%ROWTYPE; previous social_v2_command%ROWTYPE;
  side_a boolean; result_value jsonb; waits boolean;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF actor IS NULL OR target IS NULL OR actor <= 0 OR target <= 0 OR actor=target
    OR expected IS NULL OR expected < 0 OR request_id IS NULL
    OR length(request_id) NOT BETWEEN 1 AND 80 OR op IS NULL
    OR op NOT IN ('request','accept','disconnect','follow','unfollow','block','unblock',
                  'mute','unmute','dismiss','undismiss','approve','reject','remove') THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  -- Both account and preference revocation take these locks in the same order.
  PERFORM id FROM party WHERE id IN (actor,target) ORDER BY id FOR UPDATE;
  -- Fence credential revocation as well as actor preference changes.
  PERFORM id FROM user_credential WHERE party_id IN (actor,target) ORDER BY id FOR UPDATE;
  IF NOT social_v2_live(actor) OR NOT social_v2_live(target) THEN
    RETURN '{"error":"unavailable"}'::jsonb;
  END IF;
  INSERT INTO social_v2_pair(party_a,party_b)
    VALUES(least(actor,target),greatest(actor,target)) ON CONFLICT DO NOTHING;
  SELECT * INTO STRICT p FROM social_v2_pair
    WHERE party_a=least(actor,target) AND party_b=greatest(actor,target) FOR UPDATE;
  side_a := actor=p.party_a;
  -- Revalidate before replay. Never return a previous success through a current denial.
  IF (p.block_a OR p.block_b) AND op NOT IN ('block','unblock','disconnect','unfollow') THEN
    RETURN '{"error":"unavailable"}'::jsonb;
  END IF;
  SELECT * INTO previous FROM social_v2_command c WHERE c.actor=actor AND c.request_key=request_id;
  IF FOUND THEN
    IF previous.target<>target OR previous.operation<>op OR previous.expected_revision<>expected THEN
      RETURN '{"error":"request_key_conflict"}'::jsonb;
    END IF;
    -- Return current state, not old consent. No repeated side effect.
    RETURN social_v2_state(actor,target);
  END IF;
  IF p.revision<>expected THEN RETURN '{"error":"revision_conflict"}'::jsonb; END IF;
  IF (SELECT count(*) FROM social_v2_command c WHERE c.actor=actor
      AND c.created_at > clock_timestamp()-interval '1 minute') >= 60 THEN
    RETURN '{"error":"rate_limited"}'::jsonb;
  END IF;
  IF op='accept' AND NOT (CASE WHEN side_a THEN p.consent_b ELSE p.consent_a END) THEN
    RETURN '{"error":"no_request"}'::jsonb;
  END IF;
  -- Approval needs the other side's waiting request; the target's account lock
  -- above already serializes it with that side's withdrawal.
  IF op='approve' AND NOT (CASE WHEN side_a THEN p.follow_request_b ELSE p.follow_request_a END) THEN
    RETURN '{"error":"no_request"}'::jsonb;
  END IF;
  -- The target's privacy is read under its account lock, which
  -- social_v2_preferences also takes, so a follow never crosses a change of it.
  waits := op='follow' AND social_v2_private(target)
    AND NOT (CASE WHEN side_a THEN p.follow_a ELSE p.follow_b END);
  UPDATE social_v2_pair SET
    consent_a=CASE WHEN op='block' OR (side_a AND op='disconnect') THEN false
      WHEN side_a AND op IN ('request','accept') THEN true ELSE consent_a END,
    consent_b=CASE WHEN op='block' OR (NOT side_a AND op='disconnect') THEN false
      WHEN NOT side_a AND op IN ('request','accept') THEN true ELSE consent_b END,
    follow_a=CASE WHEN op='block' THEN false
      WHEN side_a AND op='follow' THEN NOT waits
      WHEN side_a AND op='unfollow' THEN false
      WHEN NOT side_a AND op='approve' THEN true
      WHEN NOT side_a AND op='remove' THEN false ELSE follow_a END,
    follow_b=CASE WHEN op='block' THEN false
      WHEN NOT side_a AND op='follow' THEN NOT waits
      WHEN NOT side_a AND op='unfollow' THEN false
      WHEN side_a AND op='approve' THEN true
      WHEN side_a AND op='remove' THEN false ELSE follow_b END,
    follow_request_a=CASE WHEN op='block' THEN false
      WHEN side_a AND op='follow' THEN waits
      WHEN side_a AND op='unfollow' THEN false
      WHEN NOT side_a AND op IN ('approve','reject','remove') THEN false ELSE follow_request_a END,
    follow_request_b=CASE WHEN op='block' THEN false
      WHEN NOT side_a AND op='follow' THEN waits
      WHEN NOT side_a AND op='unfollow' THEN false
      WHEN side_a AND op IN ('approve','reject','remove') THEN false ELSE follow_request_b END,
    block_a=CASE WHEN side_a AND op IN ('block','unblock') THEN op='block' ELSE block_a END,
    block_b=CASE WHEN NOT side_a AND op IN ('block','unblock') THEN op='block' ELSE block_b END,
    mute_a=CASE WHEN side_a AND op IN ('mute','unmute') THEN op='mute' ELSE mute_a END,
    mute_b=CASE WHEN NOT side_a AND op IN ('mute','unmute') THEN op='mute' ELSE mute_b END,
    dismiss_a=CASE WHEN side_a AND op IN ('dismiss','undismiss') THEN op='dismiss' ELSE dismiss_a END,
    dismiss_b=CASE WHEN NOT side_a AND op IN ('dismiss','undismiss') THEN op='dismiss' ELSE dismiss_b END,
    revision=revision+1, updated_at=clock_timestamp()
    WHERE party_a=p.party_a AND party_b=p.party_b;
  -- Use the same revocation boundary as interaction_block. The ordered
  -- account/credential/pair locks above remain held until commit.
  IF op='block' THEN
    PERFORM interaction_sever_follows(actor,target);
  END IF;
  result_value := social_v2_state(actor,target);
  INSERT INTO social_v2_command(actor,request_key,target,operation,expected_revision,result)
    VALUES(actor,request_id,target,op,expected,result_value);
  RETURN result_value;
END $$;
-- PL/pgSQL argument names intentionally public contract; resolve SQL column collisions explicitly.
ALTER FUNCTION social_v2_mutate(bigint,bigint,text,bigint,text) SET plpgsql.variable_conflict = use_variable;

-- Five-argument form; the four-argument one stays for servers released before
-- this migration and never changes private_profile. make_private NULL keeps
-- the stored choice. Going public approves the requests that were waiting:
-- a public profile has nobody left to approve them.
CREATE OR REPLACE FUNCTION social_v2_preferences(actor bigint, discover boolean,
  personalize boolean, make_private boolean, expected bigint) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE rev bigint; was_private boolean; now_private boolean;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF discover IS NULL OR personalize IS NULL OR expected IS NULL OR expected<0 THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  PERFORM id FROM party WHERE id=actor FOR UPDATE;
  PERFORM id FROM user_credential WHERE party_id=actor ORDER BY id FOR UPDATE;
  IF NOT social_v2_live(actor) THEN RETURN '{"error":"unavailable"}'::jsonb; END IF;
  INSERT INTO social_v2_preference(party_id) VALUES(actor) ON CONFLICT DO NOTHING;
  SELECT revision,private_profile INTO rev,was_private
    FROM social_v2_preference WHERE party_id=actor FOR UPDATE;
  IF rev<>expected THEN RETURN '{"error":"revision_conflict"}'::jsonb; END IF;
  now_private := coalesce(make_private,was_private);
  IF now_private AND NOT was_private
     AND EXISTS(SELECT 1 FROM artist_profile a WHERE a.artist_party_id=actor) THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  UPDATE social_v2_preference SET discoverable=discover,personalized=personalize,
    private_profile=now_private,revision=revision+1,updated_at=clock_timestamp()
    WHERE party_id=actor;
  IF was_private AND NOT now_private THEN
    UPDATE social_v2_pair SET follow_a=true,follow_request_a=false,
      revision=revision+1,updated_at=clock_timestamp()
      WHERE party_b=actor AND follow_request_a AND NOT (block_a OR block_b);
    UPDATE social_v2_pair SET follow_b=true,follow_request_b=false,
      revision=revision+1,updated_at=clock_timestamp()
      WHERE party_a=actor AND follow_request_b AND NOT (block_a OR block_b);
  END IF;
  RETURN jsonb_build_object('revision',rev+1,'discoverable',discover,'personalized',personalize,
    'private',social_v2_private(actor));
END $$;
REVOKE ALL ON FUNCTION social_v2_preferences(bigint,boolean,boolean,boolean,bigint) FROM PUBLIC;

-- Closing social participation also withdraws requests in both directions.
CREATE OR REPLACE FUNCTION social_v2_close(actor bigint) RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  PERFORM id FROM party WHERE id=actor FOR UPDATE;
  IF NOT social_v2_live(actor) THEN RETURN '{"error":"unavailable"}'::jsonb; END IF;
  INSERT INTO social_v2_preference(party_id,closed) VALUES(actor,true)
    ON CONFLICT(party_id) DO UPDATE SET closed=true,discoverable=false,
      revision=social_v2_preference.revision+1,updated_at=clock_timestamp();
  UPDATE social_v2_pair SET consent_a=false,consent_b=false,follow_a=false,follow_b=false,
    follow_request_a=false,follow_request_b=false,
    revision=revision+1,updated_at=clock_timestamp() WHERE party_a=actor OR party_b=actor;
  RETURN '{"closed":true}'::jsonb;
END $$;

-- The text of 2026-09-14_social_v2_read_models with one more condition: a
-- private author's posts reach the author and the author's approved followers.
CREATE OR REPLACE FUNCTION social_v2_feed(actor bigint, before_position bigint, page_size integer)
RETURNS jsonb LANGUAGE plpgsql STABLE AS $$
DECLARE result_value jsonb;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF page_size IS NULL OR page_size NOT BETWEEN 1 AND 50 OR before_position<=0 THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  IF NOT social_v2_live(actor) THEN RETURN '{"error":"unavailable"}'::jsonb; END IF;
  WITH membership AS MATERIALIZED (
    -- Start from the viewer's authoritative clubs. An empty/sparse membership
    -- must not inspect the global publication history to discover no matches.
    SELECT c.id,c.artist_party_id FROM fan_follow f JOIN fan_club c ON c.artist_party_id=f.artist_party_id
      WHERE f.fan_party_id=actor
    UNION SELECT c.id,c.artist_party_id FROM fan_club c WHERE c.artist_party_id=actor
    UNION SELECT c.id,c.artist_party_id FROM fan_club_officer o JOIN fan_club c ON c.id=o.club_id
      WHERE o.fan_party_id=actor
  ), clubs AS MATERIALIZED (
    SELECT c.* FROM membership c JOIN party artist ON artist.id=c.artist_party_id
      LEFT JOIN social_v2_preference pref ON pref.party_id=artist.id
      LEFT JOIN social_v2_pair r ON r.party_a=least(actor,artist.id) AND r.party_b=greatest(actor,artist.id)
    WHERE NOT artist.is_org AND NOT coalesce(pref.closed,false)
      AND EXISTS(SELECT 1 FROM user_credential u WHERE u.party_id=artist.id AND u.active)
      AND NOT coalesce(r.block_a OR r.block_b,false)
      AND NOT coalesce(CASE WHEN actor=r.party_a THEN r.mute_a ELSE r.mute_b END,false)
  ), eligible AS (
    SELECT s.position,s.published_at,p.id,p.title,p.content,p.created_at,
      p.fan_party_id AS author_id,a.display_name,c.artist_party_id
    FROM clubs c JOIN fan_club_post p ON p.club_id=c.id
      JOIN social_v2_publication s ON s.post_id=p.id JOIN party a ON a.id=p.fan_party_id
      LEFT JOIN social_v2_preference pref ON pref.party_id=a.id
      LEFT JOIN social_v2_pair r ON r.party_a=least(actor,a.id) AND r.party_b=greatest(actor,a.id)
    WHERE (before_position IS NULL OR s.position<before_position)
      AND NOT p.is_hidden AND p.parent_id IS NULL
      AND NOT a.is_org AND NOT coalesce(pref.closed,false)
      AND EXISTS(SELECT 1 FROM user_credential u WHERE u.party_id=a.id AND u.active)
      AND NOT coalesce(r.block_a OR r.block_b,false)
      AND NOT coalesce(CASE WHEN actor=r.party_a THEN r.mute_a ELSE r.mute_b END,false)
      -- Membership above grants access; follows here select subscriptions only.
      AND (EXISTS(SELECT 1 FROM fan_follow f WHERE f.fan_party_id=actor AND f.artist_party_id=c.artist_party_id)
        OR coalesce(CASE WHEN actor=r.party_a THEN r.follow_a ELSE r.follow_b END,false))
      -- A waiting request is not a follow; follow_a/follow_b are set on approval.
      AND (a.id=actor OR NOT coalesce(pref.private_profile,false)
        OR EXISTS(SELECT 1 FROM artist_profile ap WHERE ap.artist_party_id=a.id)
        OR coalesce(CASE WHEN actor=r.party_a THEN r.follow_a ELSE r.follow_b END,false))
    ORDER BY s.position DESC LIMIT page_size+1
  ), page AS (SELECT * FROM eligible ORDER BY position DESC LIMIT page_size)
  SELECT jsonb_build_object('items',coalesce((SELECT jsonb_agg(jsonb_build_object(
    'postId',id,'position',position::text,'publishedAt',published_at,'createdAt',created_at,
    'title',title,'content',content,'authorId',author_id,'authorName',display_name,
    'artistId',artist_party_id) ORDER BY position DESC) FROM page),'[]'::jsonb),
    'nextCursor',CASE WHEN (SELECT count(*) FROM eligible)>page_size
      THEN (SELECT min(position)::text FROM page) ELSE NULL END) INTO result_value;
  RETURN result_value;
END $$;

-- The text of 2026-09-14_social_v2_read_models plus the owner's privacy choice
-- and the follow requests waiting for the owner, oldest first.
CREATE OR REPLACE FUNCTION social_v2_me(actor bigint) RETURNS jsonb LANGUAGE plpgsql STABLE AS $$
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF NOT social_v2_live(actor) THEN RETURN '{"error":"unavailable"}'::jsonb; END IF;
  RETURN jsonb_build_object('discoverable',coalesce((SELECT discoverable FROM social_v2_preference
    WHERE party_id=actor),false),'personalized',coalesce((SELECT personalized FROM social_v2_preference
    WHERE party_id=actor),true),'revision',coalesce((SELECT revision FROM social_v2_preference
    WHERE party_id=actor),0),'relationships',coalesce((
      SELECT jsonb_agg(social_v2_pair_json(actor,id,pair_state)||jsonb_build_object('displayName',display_name)) FROM (
        SELECT a.id,a.display_name,p AS pair_state FROM social_v2_pair p JOIN party a
          ON a.id=CASE WHEN p.party_a=actor THEN p.party_b ELSE p.party_a END
        WHERE (p.party_a=actor OR p.party_b=actor) AND social_v2_live(a.id)
          AND (social_v2_allowed(actor,a.id) OR CASE WHEN actor=p.party_a THEN p.block_a ELSE p.block_b END)
        ORDER BY p.updated_at DESC,a.id LIMIT 50
      ) visible), '[]'::jsonb))
    || jsonb_build_object('private',social_v2_private(actor),
      'privateAllowed',NOT EXISTS(SELECT 1 FROM artist_profile a WHERE a.artist_party_id=actor),
      'followRequests',coalesce((
        SELECT jsonb_agg(social_v2_pair_json(actor,id,pair_state)||jsonb_build_object('displayName',display_name)
          ORDER BY asked,id) FROM (
          SELECT a.id,a.display_name,p AS pair_state,p.updated_at AS asked FROM social_v2_pair p JOIN party a
            ON a.id=CASE WHEN p.party_a=actor THEN p.party_b ELSE p.party_a END
          WHERE ((p.party_b=actor AND p.follow_request_a) OR (p.party_a=actor AND p.follow_request_b))
            AND social_v2_allowed(actor,a.id)
          ORDER BY p.updated_at,a.id LIMIT 50
        ) waiting), '[]'::jsonb));
END $$;

-- The text of 2026-09-15_social_v2_profile_reads; bio and city of a private
-- profile are withheld from a viewer social_v2_profile_open does not admit.
-- Name and photo stay, so the profile can be found and a follow requested.
CREATE OR REPLACE FUNCTION social_v2_profiles(actor bigint,requested bigint[])
RETURNS TABLE(profile_id bigint,party_name text,profile_name text,avatar_url text,bio text,city text)
LANGUAGE plpgsql STABLE AS $$
BEGIN
  IF requested IS NULL OR cardinality(requested)>100 OR
     EXISTS(SELECT 1 FROM unnest(requested) n WHERE n IS NULL OR n<=0) OR
     cardinality(requested)<>(SELECT count(DISTINCT n) FROM unnest(requested) n) THEN
    RAISE EXCEPTION 'invalid profile identifiers' USING ERRCODE='22023';
  END IF;
  RETURN QUERY
    SELECT p.id,p.display_name::text,f.display_name::text,f.avatar_url::text,
      CASE WHEN o.open THEN f.bio::text END,CASE WHEN o.open THEN f.city::text END
    FROM social_v2_profile_eligible(actor,requested) r
    JOIN party p ON p.id=r.profile_id
    LEFT JOIN fan_profile f ON f.fan_party_id=p.id
    CROSS JOIN LATERAL (SELECT social_v2_profile_open(actor,p.id) AS open) o
    ORDER BY r.ordinal;
END $$;

REVOKE ALL ON FUNCTION social_v2_feed(bigint,bigint,integer) FROM PUBLIC;
REVOKE ALL ON FUNCTION social_v2_me(bigint) FROM PUBLIC;
REVOKE ALL ON FUNCTION social_v2_close(bigint) FROM PUBLIC;
COMMIT;
