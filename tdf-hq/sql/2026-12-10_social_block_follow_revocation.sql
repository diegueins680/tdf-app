-- Repair the canonical social block path; no flag changes or historical data repair.
-- Preserve the existing function identity, ACL, replay and revision semantics.
BEGIN;
CREATE OR REPLACE FUNCTION social_v2_mutate(actor bigint, target bigint, op text,
  expected bigint, request_id text) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE p social_v2_pair%ROWTYPE; previous social_v2_command%ROWTYPE;
  side_a boolean; result_value jsonb;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM social_v2_runtime WHERE enabled) THEN
    RETURN '{"error":"disabled"}'::jsonb;
  END IF;
  IF actor IS NULL OR target IS NULL OR actor <= 0 OR target <= 0 OR actor=target
    OR expected IS NULL OR expected < 0 OR request_id IS NULL
    OR length(request_id) NOT BETWEEN 1 AND 80 OR op IS NULL
    OR op NOT IN ('request','accept','disconnect','follow','unfollow','block','unblock',
                  'mute','unmute','dismiss','undismiss') THEN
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
  UPDATE social_v2_pair SET
    consent_a=CASE WHEN op='block' OR (side_a AND op='disconnect') THEN false
      WHEN side_a AND op IN ('request','accept') THEN true ELSE consent_a END,
    consent_b=CASE WHEN op='block' OR (NOT side_a AND op='disconnect') THEN false
      WHEN NOT side_a AND op IN ('request','accept') THEN true ELSE consent_b END,
    follow_a=CASE WHEN op='block' THEN false WHEN side_a AND op IN ('follow','unfollow')
      THEN op='follow' ELSE follow_a END,
    follow_b=CASE WHEN op='block' THEN false WHEN NOT side_a AND op IN ('follow','unfollow')
      THEN op='follow' ELSE follow_b END,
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
COMMIT;
