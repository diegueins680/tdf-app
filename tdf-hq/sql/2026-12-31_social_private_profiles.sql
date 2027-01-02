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
DECLARE rev bigint; was_private boolean; now_private boolean; waiting bigint[] := '{}';
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF discover IS NULL OR personalize IS NULL OR expected IS NULL OR expected<0 THEN
    RETURN '{"error":"invalid"}'::jsonb;
  END IF;
  PERFORM id FROM party WHERE id=actor FOR UPDATE;
  -- Going public approves whoever is waiting and tells them, and that notice
  -- needs each requester's account row. The server's session wrapper already
  -- holds the owner's row when this runs, and a relationship command holds the
  -- lower account while it waits for the higher one, so waiting here for a
  -- requester's row could leave the two waiting on each other. Take only the
  -- rows that are free; the other requesters are approved without the notice.
  IF make_private IS NOT DISTINCT FROM false THEN
    SELECT coalesce(array_agg(id),'{}') INTO waiting FROM (
      SELECT id FROM party WHERE id IN (
        SELECT party_a FROM social_v2_pair WHERE party_b=actor AND follow_request_a
        UNION SELECT party_b FROM social_v2_pair WHERE party_a=actor AND follow_request_b)
      ORDER BY id FOR UPDATE SKIP LOCKED) held;
  END IF;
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
      WHERE party_b=actor AND follow_request_a AND NOT (block_a OR block_b) AND party_a=ANY(waiting);
    UPDATE social_v2_pair SET follow_b=true,follow_request_b=false,
      revision=revision+1,updated_at=clock_timestamp()
      WHERE party_a=actor AND follow_request_b AND NOT (block_a OR block_b) AND party_b=ANY(waiting);
    -- A requester whose row was busy, or whose request arrived after the rows
    -- above were taken, is approved too, but without the notice: that
    -- requester's row is not held here.
    PERFORM set_config('tdf.social_follow_quiet','on',true);
    UPDATE social_v2_pair SET follow_a=true,follow_request_a=false,
      revision=revision+1,updated_at=clock_timestamp()
      WHERE party_b=actor AND follow_request_a AND NOT (block_a OR block_b);
    UPDATE social_v2_pair SET follow_b=true,follow_request_b=false,
      revision=revision+1,updated_at=clock_timestamp()
      WHERE party_a=actor AND follow_request_b AND NOT (block_a OR block_b);
    PERFORM set_config('tdf.social_follow_quiet','off',true);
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

-- The owner hears of a new request and the follower of its approval through
-- the existing inbox. An AFTER trigger, so every writer of the pair row is
-- covered: the command, going public, a block, closure. Minimized content like
-- chat notices: no name in the inbox. A notice does not outlive what it says:
-- a withdrawn, rejected or blocked request removes its notice, and an approval
-- notice goes when the follow ends.
-- Installations that keep an allowlist of notification types would refuse the
-- two new ones, and a refused notice would cancel the follow itself. Admit them
-- the way 2026-12-01_course_notification_types does; installations without an
-- allowlist stay without one. Safe to run again.
DO $$
DECLARE
  previous text;
  missing text;
BEGIN
  SELECT pg_get_expr(conbin, conrelid) INTO previous FROM pg_constraint
  WHERE conrelid = 'notification'::regclass
    AND conname = 'notification_notif_type_check' AND contype = 'c';
  SELECT string_agg(quote_literal(wanted), ',' ORDER BY wanted) INTO missing
  FROM unnest(ARRAY['social.follow.request', 'social.follow.approved']) AS wanted
  WHERE position(quote_literal(wanted) IN previous) = 0;
  IF previous IS NOT NULL AND missing IS NOT NULL THEN
    ALTER TABLE notification DROP CONSTRAINT notification_notif_type_check;
    EXECUTE format(
      'ALTER TABLE notification ADD CONSTRAINT notification_notif_type_check CHECK ((%s) OR notif_type IN (%s))',
      previous, missing);
  END IF;
END $$;
CREATE OR REPLACE FUNCTION social_v2_pair_follow_notices() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE side record; fresh boolean := TG_OP='INSERT';
BEGIN
  FOR side IN SELECT * FROM (VALUES
      (NEW.party_a,NEW.party_b,NEW.follow_request_a,NEW.follow_a,
        CASE WHEN fresh THEN false ELSE OLD.follow_request_a END,CASE WHEN fresh THEN false ELSE OLD.follow_a END),
      (NEW.party_b,NEW.party_a,NEW.follow_request_b,NEW.follow_b,
        CASE WHEN fresh THEN false ELSE OLD.follow_request_b END,CASE WHEN fresh THEN false ELSE OLD.follow_b END))
      v(follower,owner,waits,follows,waited,followed)
  LOOP
    IF side.waited AND NOT side.waits OR side.waits AND NOT side.waited THEN
      DELETE FROM notification WHERE recipient_party_id=side.owner
        AND notif_type='social.follow.request' AND target_type='social_follow_request'
        AND target_id=side.follower;
    END IF;
    IF side.followed AND NOT side.follows OR side.waits AND NOT side.waited THEN
      DELETE FROM notification WHERE recipient_party_id=side.follower
        AND notif_type='social.follow.approved' AND target_type='party_profile'
        AND target_id=side.owner;
    END IF;
    IF side.waits AND NOT side.waited THEN
      INSERT INTO notification(recipient_party_id,notif_type,title,body,target_type,target_id,is_read,created_at)
        VALUES(side.owner,'social.follow.request','Nueva solicitud para seguirte',
          'Una persona quiere seguirte en TDF. Aprueba o rechaza la solicitud en Comunidad.',
          'social_follow_request',side.follower,false,clock_timestamp());
    ELSIF side.waited AND side.follows AND NOT side.followed
      AND coalesce(current_setting('tdf.social_follow_quiet',true),'off')<>'on' THEN
      INSERT INTO notification(recipient_party_id,notif_type,title,body,target_type,target_id,is_read,created_at)
        VALUES(side.follower,'social.follow.approved','Solicitud aprobada',
          'Aprobaron tu solicitud para seguir un perfil en TDF.',
          'party_profile',side.owner,false,clock_timestamp());
    END IF;
  END LOOP;
  RETURN NULL;
END $$;
DROP TRIGGER IF EXISTS social_v2_pair_follow_notices ON social_v2_pair;
CREATE TRIGGER social_v2_pair_follow_notices AFTER INSERT OR UPDATE ON social_v2_pair
  FOR EACH ROW EXECUTE FUNCTION social_v2_pair_follow_notices();

-- A directory block severs follows without setting the pair's block flags, so
-- it has to clear a waiting request itself. The request notice goes with it.
CREATE OR REPLACE FUNCTION interaction_sever_follows(actor bigint,peer bigint) RETURNS void
LANGUAGE sql AS $$
 UPDATE social_v2_pair SET consent_a=false,consent_b=false,follow_a=false,follow_b=false,
   follow_request_a=false,follow_request_b=false
 WHERE party_a=least(actor,peer) AND party_b=greatest(actor,peer);
 DELETE FROM fan_follow WHERE (fan_party_id=actor AND artist_party_id=peer)
   OR (fan_party_id=peer AND artist_party_id=actor);
 DELETE FROM party_follow WHERE (follower_party_id=actor AND following_party_id=peer)
   OR (follower_party_id=peer AND following_party_id=actor)
$$;

-- The photo wall of 2026-12-04_profile_photo_wall with the privacy rule added:
-- a private profile's wall, and a private author's photos on any wall, are
-- read only by a viewer that profile admits, and only such a viewer posts on it.
DO $$ BEGIN
  IF to_regclass('profile_photo_post') IS NOT NULL THEN
    EXECUTE $wall$
CREATE OR REPLACE FUNCTION profile_photo_wall(viewer bigint,target bigint,before_id bigint,asset_base text)
RETURNS SETOF jsonb LANGUAGE sql STABLE AS $f$
  SELECT jsonb_build_object('id',p.id,'authorId',p.author_id,'authorName',coalesce(nullif(f.display_name,''),a.display_name),
    'caption',p.caption,'createdAt',p.created_at,'photos',media.urls)
  FROM profile_photo_post p JOIN party a ON a.id=p.author_id
  LEFT JOIN fan_profile f ON f.fan_party_id=a.id
  CROSS JOIN LATERAL (
    SELECT jsonb_agg(asset_base || '/content/' || u.id::text ||
      CASE u.media_type WHEN 'image/jpeg' THEN '.jpg' WHEN 'image/png' THEN '.png'
        WHEN 'image/webp' THEN '.webp' WHEN 'image/gif' THEN '.gif' END ORDER BY item.ord) urls
    FROM unnest(p.file_ids) WITH ORDINALITY item(id,ord)
    JOIN content_storage_upload u ON u.id=item.id AND u.owner_party_id=p.author_id
      AND u.destination='tdf' AND u.visibility='public' AND u.status='completed'
  ) media
  WHERE p.profile_id=target AND NOT p.removed AND (before_id IS NULL OR p.id<before_id)
    AND social_v2_allowed(viewer,target) AND social_v2_allowed(viewer,p.author_id)
    AND social_v2_allowed(target,p.author_id) AND media.urls IS NOT NULL
    AND social_v2_profile_open(viewer,target) AND social_v2_profile_open(viewer,p.author_id)
  ORDER BY p.id DESC LIMIT 20
$f$
    $wall$;
    EXECUTE $post$
CREATE OR REPLACE FUNCTION profile_photo_post_create(actor bigint, target bigint, request uuid, body text, photos uuid[])
RETURNS bigint LANGUAGE plpgsql AS $f$
DECLARE existing profile_photo_post; accepted int; new_id bigint;
BEGIN
  IF NOT social_v2_allowed(actor,target) OR NOT social_v2_profile_open(actor,target) THEN RETURN -1; END IF;
  IF request IS NULL OR body IS NULL OR length(body)>1000 OR photos IS NULL OR
     cardinality(photos) NOT BETWEEN 1 AND 12 OR
     (SELECT count(DISTINCT f) FROM unnest(photos) f) <> cardinality(photos) THEN RETURN -2; END IF;
  -- The handler holds the actor and target locks inside the authenticated write.
  SELECT * INTO existing FROM profile_photo_post WHERE author_id=actor AND request_id=request;
  IF FOUND THEN
    IF existing.profile_id=target AND existing.caption=body AND existing.file_ids=photos AND NOT existing.removed
      THEN RETURN existing.id; END IF;
    RETURN -3;
  END IF;
  SELECT count(*) INTO accepted FROM (
    SELECT id FROM content_storage_upload WHERE id=ANY(photos) AND owner_party_id=actor AND
      destination='tdf' AND visibility='public' AND status='completed' AND
      media_type IN ('image/jpeg','image/png','image/webp','image/gif') ORDER BY id FOR SHARE
  ) ready;
  IF accepted<>cardinality(photos) THEN RETURN -2; END IF;
  INSERT INTO profile_photo_post(profile_id,author_id,request_id,caption,file_ids)
    VALUES(target,actor,request,body,photos) RETURNING id INTO new_id;
  RETURN new_id;
END $f$
    $post$;
  END IF;
END $$;

-- The text of 2026-12-02_music_neighborhood with two changes: a follow that
-- starts or ends at a private profile is drawn only for a viewer that profile
-- admits (its sharing switch still applies), and each item says whether a
-- follow needs approval and whether the viewer's request is waiting.
CREATE OR REPLACE FUNCTION music_neighborhood(actor bigint, focus bigint, mode text)
RETURNS jsonb LANGUAGE plpgsql STABLE AS $$
DECLARE personal boolean;
BEGIN
  IF NOT EXISTS (SELECT FROM social_v2_runtime WHERE enabled) THEN RETURN '{"error":"disabled"}'; END IF;
  IF mode NOT IN ('artist','collaborator') THEN RETURN '{"error":"invalid"}'; END IF;
  IF NOT interaction_actor_live(actor) THEN RETURN '{"error":"unavailable"}'; END IF;
  SELECT coalesce((SELECT personalized FROM social_v2_preference WHERE party_id=actor),true) INTO personal;
  RETURN (WITH visible AS MATERIALIZED (
    SELECT p.id,p.display_name, coalesce(n.share_edges,false) AS shares,n.style,n.offers,
      social_v2_pair_json(actor,p.id,r) AS relationship
    FROM social_v2_preference s JOIN party p ON p.id=s.party_id
    LEFT JOIN music_neighborhood_profile n ON n.party_id=p.id
    LEFT JOIN social_v2_pair r ON r.party_a=least(actor,p.id) AND r.party_b=greatest(actor,p.id)
    WHERE p.id<>actor AND s.discoverable AND NOT s.closed AND interaction_actor_live(p.id) AND NOT interaction_blocked(actor,p.id)
      AND NOT coalesce(CASE WHEN actor=r.party_a THEN r.mute_a OR r.dismiss_a ELSE r.mute_b OR r.dismiss_b END,false)
  ), edges AS MATERIALIZED (
    -- Only the viewer sees their own outgoing edges without joint publication consent.
    SELECT e.src,e.dst FROM social_v2_pair p
    CROSS JOIN LATERAL (VALUES(p.party_a,p.party_b,p.follow_a),(p.party_b,p.party_a,p.follow_b)) e(src,dst,follows)
    JOIN visible dest ON dest.id=e.dst LEFT JOIN visible src ON src.id=e.src
    WHERE e.follows AND NOT interaction_blocked(e.src,e.dst)
      AND (e.src=actor OR (src.shares AND dest.shares
        AND social_v2_profile_open(actor,e.src) AND social_v2_profile_open(actor,e.dst)))
  ), mutuals AS (
    SELECT b.src,count(*) AS total FROM edges a JOIN edges b ON b.dst=a.dst
    WHERE personal AND a.src=actor AND b.src<>actor GROUP BY b.src
  ), recordings AS (
    SELECT recording_id FROM music_favorite WHERE party_id=actor
    UNION SELECT recording_id FROM music_playback_history WHERE party_id=actor AND play_count>=2
  ), listening_artists AS (
    SELECT DISTINCT pub.artist_party_id FROM music_neighborhood_profile me
    JOIN recordings ON true JOIN music_release_track track USING(recording_id)
    JOIN music_public_release pub ON pub.release_version_id=track.release_version_id
    JOIN visible source ON source.id=pub.artist_party_id
    WHERE me.party_id=actor AND personal AND me.use_listening AND mode='artist'
  ), listening_genres AS (
    SELECT DISTINCT g.genre_id FROM listening_artists a JOIN artist_profile_genre_membership g USING(artist_party_id)
  ), candidates AS (
    SELECT v.*, (outgoing.dst IS NOT NULL) AS edge,
      personal AND music_neighborhood_overlap(me.seeks,v.offers)>0 AS skill,
      CASE WHEN personal THEN (music_neighborhood_overlap(me.style,v.style) + (SELECT count(*)
        FROM fan_profile_genre_membership f JOIN artist_profile_genre_membership g USING(genre_id)
        WHERE f.fan_party_id=actor AND g.artist_party_id=v.id)) ELSE 0 END AS genres,
      coalesce(m.total,0) AS mutual,
      EXISTS(SELECT FROM listening_genres l JOIN artist_profile_genre_membership g USING(genre_id) WHERE g.artist_party_id=v.id) AS listening,
      EXISTS(SELECT FROM artist_profile ap WHERE ap.artist_party_id=v.id) AS artist
    FROM visible v LEFT JOIN edges outgoing ON outgoing.src=focus AND outgoing.dst=v.id
    LEFT JOIN mutuals m ON m.src=v.id LEFT JOIN music_neighborhood_profile me ON me.party_id=actor
    WHERE v.id<>focus
  ), scored AS (
    SELECT *, (CASE WHEN mode='collaborator' AND skill THEN 3 ELSE 0 END + least(2,genres + listening::int)) AS fit
    FROM candidates WHERE (focus=actor OR edge) AND
      (edge OR CASE WHEN mode='artist' THEN artist ELSE coalesce(offers,'')<>'' END)
  ), weighted AS (
    SELECT s.*,coalesce(m.genres_weight*least(s.genres,5)/5.0 + m.mutual_weight*least(s.mutual,10)/10.0,0) AS learned
    FROM scored s LEFT JOIN music_neighborhood_model m ON m.mode=$3 AND personal
  ), ranked AS (
    SELECT *,row_number() OVER (PARTITION BY edge ORDER BY fit DESC,learned DESC,mutual DESC,md5(id::text||current_date::text),id) AS pos FROM weighted
  )
  SELECT CASE WHEN focus<>actor AND NOT EXISTS(SELECT FROM visible WHERE id=focus)
    THEN '{"error":"unavailable"}'::jsonb ELSE jsonb_build_object(
    'center',(SELECT display_name FROM party WHERE id=focus),
    'preferences',(SELECT jsonb_build_object('style',style,'offers',offers,'seeks',seeks,'shareEdges',share_edges,'useListening',use_listening)
      FROM music_neighborhood_profile WHERE party_id=actor),
    'items',coalesce((SELECT jsonb_agg(jsonb_build_object('partyId',id,'displayName',display_name,
      'edge',edge,'fit',fit,'mutual',mutual,'genre',genres>0,'listening',listening,'skill',coalesce(skill,false) AND mode='collaborator',
      'following',(relationship->>'following')::boolean,'revision',(relationship->>'revision')::bigint,
      'private',(relationship->>'private')::boolean,'followRequested',(relationship->>'followRequested')::boolean)
      ORDER BY fit DESC,learned DESC,mutual DESC,pos,id) FROM ranked WHERE pos<=10),'[]'::jsonb)) END);
END $$;

-- The text of 2026-12-02_listener_charts; a private owner's shared chart is
-- read by the owner and by viewers the profile admits. A signed-out viewer
-- (NULL) reads the chart of a public owner only.
CREATE OR REPLACE FUNCTION music_listener_chart(owner_id bigint, viewer_id bigint, territory text)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH visibility AS (
    SELECT EXISTS (SELECT FROM music_shared_listener_chart s WHERE s.party_id=owner_id) AS shared
  )
  SELECT jsonb_build_object('published',shared,'songs',COALESCE((
    SELECT jsonb_agg(item || jsonb_build_object('playCount',plays)
                     ORDER BY plays DESC,last_play DESC,recording_id)
    FROM (
      SELECT r.item,counts.* FROM (
        SELECT e.recording_id,count(*) AS plays,max(e.occurred_at) AS last_play
        FROM music_playback_event e
        WHERE e.party_id=owner_id AND e.eligible_play
          AND e.occurred_at > CURRENT_TIMESTAMP - interval '720 hours'
          AND e.occurred_at <= CURRENT_TIMESTAMP
        GROUP BY e.recording_id
      ) counts
      JOIN LATERAL music_profile_recordings(NULL,counts.recording_id,territory) r ON TRUE
      ORDER BY plays DESC,last_play DESC,counts.recording_id LIMIT 10
    ) ranked
  ),'[]'::jsonb))
  FROM visibility WHERE owner_id=viewer_id OR (shared AND social_v2_profile_open(viewer_id,owner_id))
$$;

REVOKE ALL ON FUNCTION social_v2_feed(bigint,bigint,integer) FROM PUBLIC;
REVOKE ALL ON FUNCTION social_v2_me(bigint) FROM PUBLIC;
REVOKE ALL ON FUNCTION social_v2_close(bigint) FROM PUBLIC;
REVOKE ALL ON FUNCTION music_neighborhood(bigint,bigint,text) FROM PUBLIC;
COMMIT;
