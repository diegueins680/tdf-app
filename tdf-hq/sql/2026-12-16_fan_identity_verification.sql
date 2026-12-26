-- One person, one supporter: a Google sign-in plus a phone proven on WhatsApp.
-- The fan writes to TDF's WhatsApp with a one-time code; Meta's signed webhook stores
-- the message with the sender's number, and this trigger binds it. Nothing is sent
-- by TDF, so no template, payment method or per-message charge is involved.
-- Contract and bounded model: formal/contests/README.md (Fan identity).
CREATE TABLE fan_identity_challenge (
  party bigint PRIMARY KEY REFERENCES party(id),
  code text NOT NULL UNIQUE CHECK (code ~ '^[A-HJ-NP-Z2-9]{8}$'),
  created_at timestamptz NOT NULL, expires_at timestamptz NOT NULL,
  problem text CHECK (problem IN ('phone-in-use')),
  CHECK (created_at<expires_at)
);
-- Only a hash of the number is kept here; the message itself stays in whats_app_message.
CREATE TABLE fan_verified_phone (
  party bigint PRIMARY KEY REFERENCES party(id),
  phone_hash text NOT NULL UNIQUE CHECK (phone_hash ~ '^[0-9a-f]{64}$'),
  message_id bigint NOT NULL UNIQUE REFERENCES whats_app_message(id),
  verified_at timestamptz NOT NULL
);
REVOKE ALL ON fan_identity_challenge, fan_verified_phone FROM PUBLIC;

CREATE FUNCTION fan_identity_has_google(actor bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM auth_provider_identity i JOIN user_credential c ON c.id=i.credential_id
    WHERE c.party_id=actor AND c.active AND i.issuer='https://accounts.google.com')
$$;

-- An eligible supporter has both proofs. Scoring uses only this predicate.
CREATE FUNCTION fan_identity_eligible(actor bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT fan_identity_has_google(actor) AND EXISTS(SELECT 1 FROM fan_verified_phone WHERE party=actor)
$$;

CREATE FUNCTION fan_identity(actor bigint) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('google',fan_identity_has_google(actor),
    'whatsapp',EXISTS(SELECT 1 FROM fan_verified_phone WHERE party=actor),
    'code',(SELECT code FROM fan_identity_challenge WHERE party=actor AND expires_at>clock_timestamp()),
    'expiresAt',(SELECT expires_at FROM fan_identity_challenge WHERE party=actor AND expires_at>clock_timestamp()),
    'problem',(SELECT problem FROM fan_identity_challenge WHERE party=actor))
$$;

CREATE FUNCTION fan_identity_start(actor bigint) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE now_at timestamptz:=clock_timestamp(); fresh text; alphabet constant text:='ABCDEFGHJKLMNPQRSTUVWXYZ23456789';
BEGIN
  PERFORM 1 FROM party WHERE id=actor FOR UPDATE;
  IF NOT FOUND THEN RAISE EXCEPTION 'Cuenta no encontrada.'; END IF;
  -- A live code is reused for a minute so repeated clicks do not invalidate a message in flight.
  IF NOT EXISTS(SELECT 1 FROM fan_verified_phone WHERE party=actor) AND NOT EXISTS(SELECT 1 FROM fan_identity_challenge
      WHERE party=actor AND expires_at>now_at AND created_at>now_at-interval '1 minute' AND problem IS NULL) THEN
    LOOP
      SELECT string_agg(substr(alphabet,1+get_byte(b,i)%32,1),'' ORDER BY i) INTO fresh
        FROM gen_random_bytes(8) b, generate_series(0,7) i;
      BEGIN
        INSERT INTO fan_identity_challenge(party,code,created_at,expires_at) VALUES(actor,fresh,now_at,now_at+interval '15 minutes')
        ON CONFLICT(party) DO UPDATE SET code=excluded.code,created_at=excluded.created_at,expires_at=excluded.expires_at,problem=NULL;
        EXIT;
      EXCEPTION WHEN unique_violation THEN NULL; -- another party holds this code; draw again
      END;
    END LOOP;
  END IF;
  RETURN fan_identity(actor);
END $$;

CREATE FUNCTION fan_identity_bind_whatsapp() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE wanted text; ch fan_identity_challenge; digits text; hashed text;
BEGIN
  wanted:=substring(upper(coalesce(NEW.text,'')) FROM 'TDF[- :]*([A-HJ-NP-Z2-9]{8})');
  digits:=regexp_replace(NEW.sender_id,'[^0-9]','','g');
  IF wanted IS NULL THEN RETURN NULL; END IF;
  -- TDF promises to send nothing during this step: a verification message never gets an automatic reply.
  UPDATE whats_app_message SET reply_status='ignored' WHERE id=NEW.id AND reply_status='pending';
  IF length(digits) NOT BETWEEN 8 AND 15 THEN RETURN NULL; END IF;
  SELECT * INTO ch FROM fan_identity_challenge WHERE code=wanted AND expires_at>clock_timestamp() FOR UPDATE;
  IF ch.party IS NULL THEN RETURN NULL; END IF;
  hashed:=encode(digest('tdf-fan-phone:'||digits,'sha256'),'hex');
  BEGIN
    INSERT INTO fan_verified_phone(party,phone_hash,message_id,verified_at) VALUES(ch.party,hashed,NEW.id,clock_timestamp());
    DELETE FROM fan_identity_challenge WHERE party=ch.party;
  EXCEPTION WHEN unique_violation THEN
    -- The number already proves another account, or this account already has one.
    UPDATE fan_identity_challenge SET problem='phone-in-use',expires_at=clock_timestamp()
      WHERE party=ch.party AND NOT EXISTS(SELECT 1 FROM fan_verified_phone WHERE party=ch.party);
    DELETE FROM fan_identity_challenge WHERE party=ch.party AND EXISTS(SELECT 1 FROM fan_verified_phone WHERE party=ch.party);
  END;
  RETURN NULL;
END $$;
CREATE TRIGGER fan_identity_bind_whatsapp AFTER INSERT ON whats_app_message
FOR EACH ROW WHEN (NEW.direction='incoming') EXECUTE FUNCTION fan_identity_bind_whatsapp();

-- Contest routes carry identity: the desk reads it and one action starts a code.
CREATE OR REPLACE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op='identity-start' THEN RETURN fan_identity_start(actor_id); END IF;
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
