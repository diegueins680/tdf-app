BEGIN;

CREATE TABLE IF NOT EXISTS community_referral_code (
  owner_party_id bigint PRIMARY KEY REFERENCES party(id) ON DELETE CASCADE,
  code uuid NOT NULL UNIQUE
);

CREATE TABLE IF NOT EXISTS community_referral_claim (
  referred_party_id bigint PRIMARY KEY REFERENCES party(id) ON DELETE CASCADE,
  referrer_party_id bigint NOT NULL REFERENCES community_referral_code(owner_party_id) ON DELETE CASCADE,
  consented_at timestamptz NOT NULL DEFAULT statement_timestamp(),
  CHECK (referred_party_id <> referrer_party_id)
);

CREATE OR REPLACE FUNCTION claim_community_referral(recipient bigint, token uuid, consent boolean)
RETURNS boolean LANGUAGE plpgsql AS $$
DECLARE
  issuer bigint;
BEGIN
  IF consent IS DISTINCT FROM true THEN RETURN false; END IF;
  SELECT owner_party_id INTO issuer FROM community_referral_code WHERE code = token;
  IF issuer IS NULL OR issuer = recipient THEN RETURN false; END IF;

  INSERT INTO community_referral_claim (referred_party_id, referrer_party_id)
  SELECT recipient, issuer FROM user_onboarding_progress
  WHERE party_id = recipient AND completed_at IS NULL
    AND signup_completed_at BETWEEN statement_timestamp() - interval '24 hours' AND statement_timestamp()
  ON CONFLICT (referred_party_id) DO NOTHING;

  RETURN EXISTS (SELECT FROM community_referral_claim
    WHERE referred_party_id = recipient AND referrer_party_id = issuer);
END;
$$;

CREATE OR REPLACE VIEW community_referral_summary AS
SELECT count(*) AS referred_accounts,
       count(*) FILTER (WHERE p.first_value IS NOT NULL AND
         p.first_value_completed_at BETWEEN c.consented_at AND
           LEAST(statement_timestamp(), p.signup_completed_at + interval '24 hours')
       ) AS activated_accounts
FROM community_referral_claim c LEFT JOIN user_onboarding_progress p
  ON p.party_id = c.referred_party_id;

COMMIT;
