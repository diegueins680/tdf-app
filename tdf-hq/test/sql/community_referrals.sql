-- Run with psql -X -v ON_ERROR_STOP=1 in an empty disposable test database.
SET plpgsql.check_asserts = on;
CREATE TEMP TABLE party (id bigint PRIMARY KEY);
SET search_path TO pg_temp;
\ir ../../sql/2026-09-06_user_onboarding_progress.sql
\ir ../../sql/2026-11-30_community_referrals.sql
INSERT INTO party SELECT generate_series(1, 9);
INSERT INTO community_referral_code VALUES
  (1, 'f65269ca-12ab-4904-aad5-3d748acc0581'),
  (2, '00defbfa-0315-4ab6-9c60-a837fff84cda');
INSERT INTO user_onboarding_progress (party_id, signup_completed_at)
  SELECT id, now() - CASE WHEN id = 5 THEN interval '25 hours' ELSE interval '2 hours' END
  FROM party WHERE id <> 6;

DO $$
DECLARE
  a uuid := 'f65269ca-12ab-4904-aad5-3d748acc0581';
  b uuid := '00defbfa-0315-4ab6-9c60-a837fff84cda';
BEGIN
  ASSERT NOT pg_temp.claim_community_referral(1,a,true), 'self-referral';
  ASSERT NOT pg_temp.claim_community_referral(3,a,false), 'no consent';
  ASSERT NOT pg_temp.claim_community_referral(3,gen_random_uuid(),true), 'unissued token';
  ASSERT NOT pg_temp.claim_community_referral(5,a,true), 'expired signup window';
  ASSERT NOT pg_temp.claim_community_referral(6,a,true), 'unknown signup';
  ASSERT pg_temp.claim_community_referral(3,a,true), 'first claim';
  ASSERT pg_temp.claim_community_referral(3,a,true), 'retry';
  ASSERT NOT pg_temp.claim_community_referral(3,b,true), 'competing issuer';
  ASSERT pg_temp.claim_community_referral(4,b,true);
  ASSERT (SELECT referred_accounts = 2 AND activated_accounts = 0 FROM community_referral_summary);
END;
$$;

UPDATE user_onboarding_progress SET first_value = 'artist_followed',
  completed_at = statement_timestamp(),
  first_value_completed_at = CASE WHEN party_id = 4 THEN signup_completed_at ELSE statement_timestamp() END
WHERE party_id IN (3,4,7);

DO $$
BEGIN
  ASSERT NOT pg_temp.claim_community_referral(7,'f65269ca-12ab-4904-aad5-3d748acc0581',true);
  ASSERT (SELECT referred_accounts = 2 AND activated_accounts = 1 FROM community_referral_summary),
    'only a verified value after consent counts';
END;
$$;
