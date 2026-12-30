-- psql -X -v ON_ERROR_STOP=1 -f music_contest_fan_score.sql against a disposable PostgreSQL.
-- Narrow copies of the account, fan club and interaction tables; synthetic people only.
BEGIN;
CREATE SCHEMA music_contest_score_rehearsal;
SET LOCAL search_path=music_contest_score_rehearsal,public;
CREATE EXTENSION IF NOT EXISTS pgcrypto;
CREATE TABLE party(id bigint PRIMARY KEY,display_name text);
CREATE TABLE artist_profile(artist_party_id bigint PRIMARY KEY);
CREATE TABLE genre(code text PRIMARY KEY, active boolean);
CREATE TABLE social_event(id bigint PRIMARY KEY);
CREATE TABLE event_ticket_tier(id bigint PRIMARY KEY,event_id bigint,code text,is_active boolean,currency text, price_cents int,allow_transfers boolean);
CREATE TABLE event_ticket_order(id bigint PRIMARY KEY,status text);
CREATE TABLE content_storage_upload(id uuid PRIMARY KEY,owner_party_id bigint,media_type text,visibility text,destination text,status text);
CREATE TABLE commerce_checkout_session(id uuid PRIMARY KEY,status text,paid_minor int,total_minor int,refunded_minor int);
CREATE TABLE event_ticket_checkout_runtime(order_id bigint PRIMARY KEY,event_id bigint,tier_id bigint,quantity int,
 unit_price_minor int,net_face_value_minor int,currency text,checkout_id uuid,lookup_token_hash text,create_idempotency_key text);
CREATE TABLE fan_follow(artist_party_id bigint,fan_party_id bigint,created_at timestamptz NOT NULL DEFAULT now(),
 PRIMARY KEY(artist_party_id,fan_party_id));
CREATE TABLE user_credential(id bigint PRIMARY KEY, party_id bigint, active boolean);
CREATE TABLE auth_provider_identity(issuer text, subject text, credential_id bigint,
 created_at timestamptz NOT NULL DEFAULT now(), PRIMARY KEY(issuer,subject));
CREATE TABLE whats_app_message(id bigserial PRIMARY KEY, external_id text UNIQUE, sender_id text, text text, direction text,
 reply_status text NOT NULL DEFAULT 'pending');
CREATE TABLE fan_club(id bigserial PRIMARY KEY, artist_party_id bigint UNIQUE);
CREATE TABLE fan_club_post(id bigserial PRIMARY KEY, club_id bigint, fan_party_id bigint, parent_id bigint, is_hidden boolean NOT NULL DEFAULT false);
CREATE TABLE interaction_target(id uuid PRIMARY KEY DEFAULT gen_random_uuid(), entity_kind text, entity_key text, UNIQUE(entity_kind,entity_key));
CREATE TABLE interaction_reaction(target_id uuid, actor_id bigint, created_at timestamptz NOT NULL DEFAULT now(), PRIMARY KEY(target_id,actor_id));
CREATE TABLE interaction_comment(id uuid PRIMARY KEY DEFAULT gen_random_uuid(), target_id uuid, author_id bigint, state text NOT NULL DEFAULT 'visible',
 created_at timestamptz NOT NULL DEFAULT now(), updated_at timestamptz NOT NULL DEFAULT now());
CREATE TABLE band(id uuid PRIMARY KEY DEFAULT gen_random_uuid(), party_id bigint UNIQUE);
CREATE TABLE band_member(band_id uuid, party_id bigint, PRIMARY KEY(band_id,party_id));
CREATE TABLE interaction_runtime(singleton boolean PRIMARY KEY DEFAULT true, enabled boolean NOT NULL DEFAULT true,
 activated_once boolean NOT NULL DEFAULT true);
INSERT INTO interaction_runtime DEFAULT VALUES;
\ir ../../sql/2026-12-01_music_contest.sql
\ir ../../sql/2026-12-15_music_contest_open_call.sql
\ir ../../sql/2026-12-16_fan_identity_verification.sql
\ir ../../sql/2026-12-17_music_contest_fan_score.sql

CREATE FUNCTION ensure(ok boolean, message text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN IF ok IS DISTINCT FROM true THEN RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='Assertion failed: '||message; END IF; END $$;
CREATE FUNCTION refuses(actor bigint,staff boolean,op text,body jsonb,expected text) RETURNS void LANGUAGE plpgsql AS $$
DECLARE seen text;
BEGIN
  BEGIN PERFORM music_contest_change('batalla-de-bandas-2027',actor,staff,false,op,body);
  EXCEPTION WHEN raise_exception OR check_violation THEN seen:=SQLERRM; END;
  IF seen IS NULL OR seen !~ expected THEN
    RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE=format('%s should fail with %s, got %s',op,expected,coalesce(seen,'success')); END IF;
END $$;
CREATE FUNCTION act(actor bigint, staff boolean, director boolean, op text, body jsonb) RETURNS jsonb LANGUAGE sql AS $$
  SELECT music_contest_change('batalla-de-bandas-2027',actor,staff,director,op,body) $$;
CREATE FUNCTION form(n bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('genre','Rock','song','Canción '||n,
  'media',md5(n::text),'credits','Composición propia','contactName','Contacto '||n,'contactPhone','+593 99 000 000'||n,'city','Quito',
  'links',jsonb_build_array('https://example.com/banda'),'lineup',jsonb_build_array('Voz'),'minors',false,
  'adult',true,'original',true,'available',true,'travel',true,'accepted',true,'terms',repeat('Bases ',12)||'fin') $$;
CREATE FUNCTION entry_of(artist_id bigint) RETURNS bigint LANGUAGE sql AS $$ SELECT id FROM music_contest_entry WHERE artist=artist_id $$;
-- Points of one person for one artist, from the support function itself.
CREATE FUNCTION pts(artist_id bigint, fan_id bigint) RETURNS int LANGUAGE sql AS $$
  SELECT coalesce((SELECT points FROM music_contest_open_support('batalla-de-bandas-2027') WHERE entry=entry_of(artist_id) AND fan=fan_id),0) $$;
CREATE FUNCTION board_points(artist_id bigint) RETURNS int LANGUAGE sql AS $$
  SELECT (r->>'points')::int FROM jsonb_array_elements(music_contest_open_board('batalla-de-bandas-2027')->'rows') r WHERE (r->>'artist')::bigint=artist_id $$;
CREATE FUNCTION post(artist_id bigint, author bigint DEFAULT NULL) RETURNS uuid LANGUAGE sql AS $$
  INSERT INTO fan_club(artist_party_id) VALUES(artist_id) ON CONFLICT(artist_party_id) DO NOTHING;
  WITH p AS (INSERT INTO fan_club_post(club_id,fan_party_id) SELECT id,coalesce(author,artist_id) FROM fan_club WHERE artist_party_id=artist_id RETURNING id)
  INSERT INTO interaction_target(entity_kind,entity_key) SELECT 'club_post',id::text FROM p RETURNING id $$;
-- A verified person: Google login linked a year ago plus a bound phone, verified a day ago.
CREATE FUNCTION person(n bigint) RETURNS void LANGUAGE sql AS $$
  INSERT INTO user_credential VALUES(n,n,true);
  INSERT INTO auth_provider_identity VALUES('https://accounts.google.com','g'||n,n,now()-interval '1 year');
  INSERT INTO whats_app_message(external_id,sender_id,text,direction) VALUES('m'||n,'59399'||lpad(n::text,7,'0'),'x','incoming');
  INSERT INTO fan_verified_phone SELECT n,encode(digest('p'||n,'sha256'),'hex'),id,now()-interval '1 day' FROM whats_app_message WHERE external_id='m'||n $$;

INSERT INTO party SELECT n,'Persona '||n FROM generate_series(1,60) n;
UPDATE party SET display_name='Banda '||id WHERE id<=3;
INSERT INTO artist_profile SELECT n FROM generate_series(1,3) n;
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM generate_series(1,3) n;

-- Three bands apply; 1 and 2 are finalists, 3 is not.
SELECT act(50,true,false,'open-save',jsonb_build_object('terms',repeat('Bases ',12)||'fin'));
UPDATE music_contest SET registration_starts=now()-interval '10 days',registration_ends=now()+interval '1 day',
  opens_at=now()+interval '2 days',closes_at=now()+interval '7 days',show_date=(now()+interval '20 days')::date WHERE slug='batalla-de-bandas-2027';
SELECT act(51,false,true,'open-publish',form(1));
SELECT act(n,false,false,'open-apply',form(n)) FROM generate_series(1,3) n;
SELECT act(50,true,false,'open-review',jsonb_build_object('entry',e.id,'shortlisted',true,'note','Finalista','updatedAt',a.updated_at))
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist IN (1,2);
SELECT ensure(music_contest_open_board('batalla-de-bandas-2027') IS NULL,'no table before the competition');

-- The competition runs from an hour ago for five days.
UPDATE music_contest SET registration_ends=now()-interval '2 hours',opens_at=now()-interval '1 hour',closes_at=now()+interval '5 days' WHERE slug='batalla-de-bandas-2027';
SELECT person(n) FROM generate_series(10,20) n;
CREATE TEMP TABLE posts AS SELECT a AS artist,g,post(a) AS target FROM generate_series(1,3) a, generate_series(1,6) g;

-- A full supporter: member, 6 reactions (5 count) and 4 commented posts (3 count) = 5+5+6.
INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(1,10,now()-interval '90 days');
INSERT INTO interaction_reaction(target_id,actor_id) SELECT target,10 FROM posts WHERE artist=1;
INSERT INTO interaction_comment(target_id,author_id) SELECT target,10 FROM posts WHERE artist=1 AND g<=4;
INSERT INTO interaction_comment(target_id,author_id) SELECT target,10 FROM posts WHERE artist=1 AND g=1;
SELECT ensure(pts(1,10)=16,'caps: 5 + 5 + 2x3');
SELECT ensure(board_points(1)=16 AND (music_contest_open_board('batalla-de-bandas-2027')->>'provisional')::boolean,'public provisional total');

-- Membership alone counts, even an old one; a follow of a non-finalist counts nowhere.
INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(2,11,now()-interval '1 year'),(3,11,now());
SELECT ensure(pts(2,11)=5,'member only');
SELECT ensure(board_points(3) IS NULL,'non-finalists are not on the table');

-- Activity outside the window, on fans' posts or replies, or moderated away, does not count.
INSERT INTO interaction_reaction(target_id,actor_id,created_at) SELECT target,12,now()-interval '2 hours' FROM posts WHERE artist=2 AND g=1;
INSERT INTO interaction_reaction(target_id,actor_id) VALUES(post(2,13),12),(post(2,13),14);
INSERT INTO interaction_comment(target_id,author_id,state) SELECT target,12,'hidden' FROM posts WHERE artist=2 AND g=2;
UPDATE fan_club_post SET is_hidden=true WHERE id=(SELECT entity_key::bigint FROM interaction_target t JOIN posts p ON p.target=t.id WHERE artist=2 AND g=3);
INSERT INTO interaction_reaction(target_id,actor_id) SELECT target,12 FROM posts WHERE artist=2 AND g=3;
SELECT ensure(pts(2,12)=0 AND pts(2,14)=0,'only artist posts, in time, visible');
INSERT INTO interaction_reaction(target_id,actor_id) SELECT target,12 FROM posts WHERE artist=2 AND g=4;
SELECT ensure(pts(2,12)=1,'one valid reaction');

-- Unverified accounts, the band itself and the artist count for nothing.
INSERT INTO fan_follow(artist_party_id,fan_party_id) VALUES(1,30),(1,1),(2,1);
INSERT INTO interaction_reaction(target_id,actor_id) SELECT target,30 FROM posts WHERE artist=1;
SELECT ensure(pts(1,30)=0 AND pts(1,1)=0,'unverified and own band excluded');
SELECT person(1);
SELECT ensure(pts(1,1)=0,'still not for their own band once verified');
SELECT ensure(pts(2,1)=5,'a finalist may support another finalist');
UPDATE user_credential SET active=false WHERE id=15;
INSERT INTO fan_follow(artist_party_id,fan_party_id) VALUES(1,15);
SELECT ensure(pts(1,15)=0,'inactive Google login does not count');

-- The fan score scales to the leader.
SELECT ensure((SELECT (r->>'fanScore')::numeric FROM jsonb_array_elements(music_contest_open_board('batalla-de-bandas-2027')->'rows') r
  WHERE (r->>'artist')::bigint=1)=100,'leader has 100');
SELECT ensure((SELECT (r->>'fanScore')::numeric FROM jsonb_array_elements(music_contest_open_board('batalla-de-bandas-2027')->'rows') r
  WHERE (r->>'artist')::bigint=2)=round(100.0*11/16,2),'others scale to the leader');

-- Each person sees only their own contribution; staff see the people behind totals.
SELECT ensure((SELECT (m->>'points')::int FROM jsonb_array_elements(music_contest_open_fan_desk('batalla-de-bandas-2027',10,false)->'mine') m
  WHERE (m->>'entry')::bigint=entry_of(1))=16,'own support');
SELECT ensure(music_contest_open_fan_desk('batalla-de-bandas-2027',10,false)->'supporters'='null'::jsonb,'no supporter list for fans');
SELECT ensure(jsonb_array_length(music_contest_open_fan_desk('batalla-de-bandas-2027',50,true)->'supporters')=4,'staff list');

-- Exclusion: staff only, with a reason, for a finalist; reversible and logged.
SELECT refuses(10,false,'fan-exclude',jsonb_build_object('entry',entry_of(1),'fan',10,'reason','Cuenta duplicada detectada'),'gestión');
SELECT refuses(50,true,'fan-exclude',jsonb_build_object('entry',entry_of(1),'fan',10,'reason','corto'),'motivo');
SELECT refuses(50,true,'fan-exclude',jsonb_build_object('entry',entry_of(3),'fan',10,'reason','Cuenta duplicada detectada'),'finalista');
SELECT act(50,true,false,'fan-exclude',jsonb_build_object('entry',entry_of(1),'fan',10,'reason','Cuenta duplicada detectada'));
SELECT ensure(pts(1,10)=0 AND board_points(1)=0,'excluded person removed');
SELECT ensure((SELECT count(*)=1 FROM music_contest_review WHERE action='fan-exclude' AND detail->>'reason'='Cuenta duplicada detectada'),'exclusion logged');
SELECT act(50,true,false,'fan-include',jsonb_build_object('entry',entry_of(1),'fan',10,'reason','Revisado: es otra persona'));
SELECT ensure(pts(1,10)=16,'restored');

-- Close: what counted at the close stays, later changes do not move the score.
-- One transaction has one now(): place the competition's activity half an hour before the close.
UPDATE fan_follow SET created_at=now()-interval '30 minutes' WHERE created_at=now();
UPDATE interaction_reaction SET created_at=now()-interval '30 minutes' WHERE created_at=now();
UPDATE interaction_comment SET created_at=now()-interval '30 minutes' WHERE created_at=now();
UPDATE music_contest SET closes_at=now()-interval '1 minute' WHERE slug='batalla-de-bandas-2027';
SELECT ensure(NOT (music_contest_open_board('batalla-de-bandas-2027')->>'provisional')::boolean,'final after close');
DELETE FROM fan_follow WHERE artist_party_id=1 AND fan_party_id=10;
DELETE FROM interaction_reaction WHERE actor_id=10;
UPDATE interaction_comment SET state='deleted',updated_at=now() WHERE author_id=10;
SELECT ensure(pts(1,10)=16,'unfollow, unreact and delete after close keep the score');
INSERT INTO fan_follow(artist_party_id,fan_party_id) VALUES(1,10);
SELECT ensure(pts(1,10)=16,'refollow does not double');
INSERT INTO fan_follow(artist_party_id,fan_party_id) VALUES(1,16);
INSERT INTO interaction_reaction(target_id,actor_id) SELECT target,16 FROM posts WHERE artist=1;
SELECT ensure(pts(1,16)=0,'new activity after close counts nothing');
SELECT person(40); INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(2,40,now()-interval '3 days');
UPDATE fan_verified_phone SET verified_at=now() WHERE party=40;
SELECT ensure(pts(2,40)=0,'verifying after the close is too late');
-- A phone proven in time with a Google sign-in linked only after the close counts nothing either.
SELECT person(41); INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(2,41,now()-interval '3 days');
SELECT ensure(pts(2,41)=5,'both proofs before the close count');
UPDATE auth_provider_identity SET created_at=now() WHERE credential_id=41;
SELECT ensure(pts(2,41)=0,'linking Google after the close is too late');
UPDATE interaction_comment SET state='removed' WHERE author_id=10 AND target_id IN (SELECT target FROM posts WHERE artist=1 AND g<=2);
SELECT ensure(pts(1,10)=14,'moderation after the close still removes a comment');
-- Deleting a comment that moderation had hidden never brings it back.
UPDATE interaction_comment SET state='deleted',updated_at=now() WHERE author_id=12 AND state='hidden';
SELECT ensure(pts(2,12)=1,'a hidden comment stays out once deleted');
-- Hiding a post after the close removes the kept reactions and comments on it, like live ones.
UPDATE fan_club_post SET is_hidden=true WHERE id IN (SELECT entity_key::bigint FROM interaction_target t JOIN posts p ON p.target=t.id WHERE artist=1 AND g IN (5,6));
SELECT ensure(pts(1,10)=13,'kept reactions follow their post');
UPDATE fan_club_post SET is_hidden=true WHERE id=(SELECT entity_key::bigint FROM interaction_target t JOIN posts p ON p.target=t.id WHERE artist=1 AND g=3);
SELECT ensure(pts(1,10)=10,'kept comments follow their post');

-- Exclusions end when the announcement day starts.
UPDATE music_contest SET show_date=(now() AT TIME ZONE 'America/Guayaquil')::date-1 WHERE slug='batalla-de-bandas-2027';
SELECT refuses(50,true,'fan-exclude',jsonb_build_object('entry',entry_of(1),'fan',11,'reason','Cuenta duplicada detectada'),'anuncian');
SELECT 'fan score OK';
ROLLBACK;
