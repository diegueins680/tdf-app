-- psql -X -v ON_ERROR_STOP=1 -f fan_identity_verification.sql against a disposable PostgreSQL.
-- Narrow copies of the account and WhatsApp tables; synthetic numbers only.
BEGIN;
CREATE SCHEMA fan_identity_rehearsal;
SET LOCAL search_path=fan_identity_rehearsal,public;
CREATE EXTENSION IF NOT EXISTS pgcrypto;
CREATE TABLE party(id bigint PRIMARY KEY);
CREATE TABLE user_credential(id bigint PRIMARY KEY, party_id bigint, active boolean);
CREATE TABLE auth_provider_identity(issuer text, subject text, credential_id bigint, PRIMARY KEY(issuer,subject));
CREATE TABLE whats_app_message(id bigserial PRIMARY KEY, external_id text UNIQUE, sender_id text, text text, direction text,
 reply_status text NOT NULL DEFAULT 'pending');
-- Stand-ins for the contest functions the migration routes to.
CREATE TABLE music_contest_open_call(edition text);
CREATE FUNCTION music_contest_open_act(k text,a bigint,s boolean,d boolean,op text,b jsonb) RETURNS jsonb LANGUAGE sql AS $$ SELECT '{}'::jsonb $$;
CREATE FUNCTION event_production_import_kit(k text,a bigint,s boolean,d boolean,b jsonb) RETURNS jsonb LANGUAGE sql AS $$ SELECT '{}'::jsonb $$;
CREATE FUNCTION event_production_act(k text,a bigint,s boolean,d boolean,op text,b jsonb) RETURNS jsonb LANGUAGE sql AS $$ SELECT '{}'::jsonb $$;
CREATE FUNCTION event_production_contest_act(k text,a bigint,s boolean,d boolean,op text,b jsonb) RETURNS jsonb LANGUAGE sql AS $$ SELECT '{}'::jsonb $$;
\ir ../../sql/2026-12-16_fan_identity_verification.sql
CREATE FUNCTION ensure(ok boolean, message text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN IF ok IS DISTINCT FROM true THEN RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='Assertion failed: '||message; END IF; END $$;
CREATE FUNCTION inbound(phone text, body text, dir text DEFAULT 'incoming') RETURNS void LANGUAGE sql AS $$
  INSERT INTO whats_app_message(external_id,sender_id,text,direction) VALUES(gen_random_uuid()::text,phone,body,dir) $$;
CREATE FUNCTION code(p bigint) RETURNS text LANGUAGE sql AS $$ SELECT music_contest_change('x',p,false,false,'identity-start','{}')->>'code' $$;

INSERT INTO party SELECT generate_series(1,6);
INSERT INTO user_credential VALUES(11,1,true),(12,2,true),(13,3,true),(14,4,false);
INSERT INTO auth_provider_identity VALUES('https://accounts.google.com','g1',11),('https://accounts.google.com','g2',12),('https://accounts.google.com','g4',14);

-- Codes are random, stable for a minute, and private to their account.
SELECT ensure(code(1) ~ '^[A-HJ-NP-Z2-9]{8}$','code format');
SELECT ensure(code(1)=code(1),'repeated click keeps the code');
SELECT ensure(code(1)<>code(2),'codes differ between accounts');
SELECT ensure(NOT fan_identity_eligible(1),'a code alone proves nothing');

-- Only an incoming message carrying a live code binds a number.
SELECT inbound('593990000001','TDF-'||code(1),'outgoing');
SELECT inbound('593990000001','hola, ¿cómo voto?');
SELECT inbound('593990000001','TDF-ABCDEFGH');
SELECT ensure(NOT (fan_identity(1)->>'whatsapp')::boolean,'unrelated messages bind nothing');
SELECT inbound('+593 99 000 0001','Mi código tdf '||lower(code(1))||' gracias');
SELECT ensure((fan_identity(1)->>'whatsapp')::boolean AND fan_identity(1)->>'code' IS NULL,'bound from a natural message');
SELECT ensure(fan_identity_eligible(1),'Google plus WhatsApp is eligible');
SELECT ensure((SELECT count(*)=0 FROM fan_verified_phone WHERE phone_hash ~ '5939900'),'number is stored hashed');

-- The same number cannot prove a second account; the attempt is explained, not hidden.
SELECT inbound('593990000001','TDF-'||code(2));
SELECT ensure(NOT (fan_identity(2)->>'whatsapp')::boolean AND fan_identity(2)->>'problem'='phone-in-use','shared phone refused');
SELECT ensure(fan_identity(2)->>'code' IS NULL,'refused code is spent');
SELECT ensure(code(2) IS NOT NULL,'a new code after a refusal');
SELECT ensure(fan_identity(2)->>'problem' IS NULL,'the new code clears the problem');
SELECT inbound('593990000002','TDF-'||code(2));
SELECT ensure(fan_identity_eligible(2),'second person with own phone');

-- An account keeps its first number; replaying its old message changes nothing.
SELECT code(1);
SELECT ensure(fan_identity(1)->>'code' IS NULL,'no new code once verified');
SELECT ensure((SELECT count(*)=2 FROM fan_verified_phone),'two bindings');

-- Expired codes do nothing.
SELECT code(3);
UPDATE fan_identity_challenge SET created_at=clock_timestamp()-interval '20 minutes',expires_at=clock_timestamp()-interval '1 second' WHERE party=3;
SELECT inbound('593990000003','TDF-'||(SELECT code FROM fan_identity_challenge WHERE party=3));
SELECT ensure(NOT (fan_identity(3)->>'whatsapp')::boolean AND fan_identity(3)->>'code' IS NULL,'expired code');

-- WhatsApp without Google, or Google on an inactive login, is not eligible.
SELECT inbound('593990000003','TDF-'||code(3));
SELECT ensure((fan_identity(3)->>'whatsapp')::boolean AND NOT fan_identity_eligible(3),'no Google');
SELECT inbound('593990000004','TDF-'||code(4));
SELECT ensure(NOT fan_identity_eligible(4),'inactive credential');

-- A failure inside binding never rejects the webhook's message.
SELECT inbound(repeat('9',40),'TDF-'||code(5));
SELECT ensure((SELECT count(*)=1 FROM whats_app_message WHERE sender_id=repeat('9',40)),'odd sender still stored');

-- Verification messages, accepted or refused, never get an automatic reply; other messages still do.
SELECT ensure((SELECT bool_and(reply_status='ignored') FROM whats_app_message WHERE direction='incoming' AND upper(text) ~ 'TDF[- :]*[A-HJ-NP-Z2-9]{8}'),
  'verification messages leave the auto-reply queue');
SELECT ensure((SELECT reply_status='pending' FROM whats_app_message WHERE text='hola, ¿cómo voto?'),'other messages stay queued');
SELECT ensure((SELECT reply_status='pending' FROM whats_app_message WHERE direction='outgoing'),'outgoing messages are untouched');
SELECT 'fan identity OK' AS result;
ROLLBACK;
