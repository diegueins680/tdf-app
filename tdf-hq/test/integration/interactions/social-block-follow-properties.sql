-- Full-schema regression for the canonical social-v2 block route.
BEGIN;
SET LOCAL plpgsql.check_asserts=on;
INSERT INTO party(id,display_name,is_org,created_at)
SELECT n,'Social block synthetic '||n,false,now() FROM generate_series(917100001,917100003) n;
INSERT INTO user_credential(party_id,username,password_hash,active)
SELECT n,'social-block-fixture-'||n,'not-a-login-hash',true FROM generate_series(917100001,917100003) n;
UPDATE social_v2_runtime SET enabled=true WHERE singleton;
INSERT INTO social_v2_pair(party_a,party_b,consent_a,consent_b,follow_a,follow_b,revision)
VALUES(917100001,917100002,true,true,true,true,7);
INSERT INTO fan_follow(fan_party_id,artist_party_id,created_at)
VALUES(917100001,917100002,now()),(917100002,917100001,now()),(917100001,917100003,now());
INSERT INTO party_follow(follower_party_id,following_party_id,via_nfc,created_at)
VALUES(917100001,917100002,false,now()),(917100002,917100001,false,now()),(917100001,917100003,false,now());
DO $$
DECLARE r jsonb;
BEGIN
  r:=social_v2_mutate(917100001,917100002,'block',6,'stale-block');
  ASSERT r->>'error'='revision_conflict',r::text;
  ASSERT (SELECT count(*)=2 FROM fan_follow WHERE fan_party_id IN (917100001,917100002) AND artist_party_id IN (917100001,917100002));
  r:=social_v2_mutate(917100001,917100002,'block',7,'block-a');
  ASSERT r->>'blocked'='true' AND r->>'revision'='8',r::text;
  ASSERT NOT EXISTS(SELECT 1 FROM fan_follow WHERE fan_party_id IN (917100001,917100002) AND artist_party_id IN (917100001,917100002)), 'Blocked pair remains a fan recommendation seed';
  ASSERT NOT EXISTS(SELECT 1 FROM party_follow WHERE follower_party_id IN (917100001,917100002) AND following_party_id IN (917100001,917100002)), 'Legacy friend edge survives block';
  ASSERT (SELECT NOT (consent_a OR consent_b OR follow_a OR follow_b) FROM social_v2_pair WHERE party_a=917100001 AND party_b=917100002);
  ASSERT EXISTS(SELECT 1 FROM fan_follow WHERE fan_party_id=917100001 AND artist_party_id=917100003), 'Unrelated seed deleted';
  ASSERT EXISTS(SELECT 1 FROM party_follow WHERE follower_party_id=917100001 AND following_party_id=917100003), 'Unrelated friend deleted';
  ASSERT NOT EXISTS(SELECT 1 FROM social_v2_profile_eligible(917100001,ARRAY[917100002::bigint]));
  ASSERT NOT EXISTS(SELECT 1 FROM social_v2_profile_eligible(917100002,ARRAY[917100001::bigint]));
  ASSERT social_v2_mutate(917100002,917100001,'follow',8,'denied-follow')->>'error'='unavailable';
  ASSERT social_v2_mutate(917100001,917100002,'block',7,'block-a')->>'revision'='8', 'Replay must not advance revision';
  r:=social_v2_mutate(917100001,917100002,'unblock',8,'unblock-a');
  ASSERT r->>'blocked'='false' AND r->>'revision'='9',r::text;
  ASSERT NOT EXISTS(SELECT 1 FROM fan_follow WHERE fan_party_id IN (917100001,917100002) AND artist_party_id IN (917100001,917100002)), 'Unblock restored subscription';
  ASSERT NOT EXISTS(SELECT 1 FROM party_follow WHERE follower_party_id IN (917100001,917100002) AND following_party_id IN (917100001,917100002));
  -- Model a new explicit follow after unblock; a stale block replay must not delete it.
  INSERT INTO fan_follow(fan_party_id,artist_party_id,created_at) VALUES(917100002,917100001,now());
  ASSERT social_v2_mutate(917100001,917100002,'block',7,'block-a')->>'revision'='9';
  ASSERT EXISTS(SELECT 1 FROM fan_follow WHERE fan_party_id=917100002 AND artist_party_id=917100001), 'Replay re-applied revocation';
  r:=social_v2_mutate(917100002,917100001,'block',9,'block-b');
  ASSERT r->>'blocked'='true' AND r->>'revision'='10',r::text;
  ASSERT NOT EXISTS(SELECT 1 FROM fan_follow WHERE fan_party_id=917100002 AND artist_party_id=917100001), 'Reverse block failed to revoke subscription';
END $$;
ROLLBACK;
