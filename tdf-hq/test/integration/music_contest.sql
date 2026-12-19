-- psql -X -v ON_ERROR_STOP=1 -f music_contest.sql against a disposable PostgreSQL.
-- Transaction-local schema. Its narrow external tables model upstream receipts, never real money.
BEGIN;
CREATE SCHEMA music_contest_rehearsal;
SET LOCAL search_path=music_contest_rehearsal,public;
CREATE EXTENSION IF NOT EXISTS pgcrypto;
CREATE TABLE party(id bigint PRIMARY KEY,display_name text);
CREATE TABLE artist_profile(artist_party_id bigint PRIMARY KEY);
CREATE TABLE genre(code text PRIMARY KEY, active boolean);
CREATE TABLE social_event(id bigint PRIMARY KEY);
CREATE TABLE event_ticket_tier(id bigint PRIMARY KEY,event_id bigint,code text,is_active boolean,currency text, price_cents int,allow_transfers boolean);
CREATE TABLE event_ticket_order(id bigint PRIMARY KEY,status text);
CREATE TABLE content_storage_upload(id uuid PRIMARY KEY,owner_party_id bigint,media_type text,visibility text,destination text,status text,deleted_at timestamptz);
CREATE TABLE commerce_checkout_session(id uuid PRIMARY KEY,status text,paid_minor int,total_minor int,refunded_minor int);
CREATE TABLE event_ticket_checkout_runtime(order_id bigint PRIMARY KEY,event_id bigint,tier_id bigint,quantity int,
 unit_price_minor int,net_face_value_minor int,currency text,checkout_id uuid,lookup_token_hash text,create_idempotency_key text);
CREATE TABLE fan_follow(artist_party_id bigint,fan_party_id bigint,PRIMARY KEY(artist_party_id,fan_party_id));
\ir ../../sql/2026-12-01_music_contest.sql
CREATE FUNCTION ensure(ok boolean, message text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN IF ok IS DISTINCT FROM true THEN RAISE EXCEPTION 'Assertion failed: %',message; END IF; END $$;
INSERT INTO party SELECT n,'Ensayo '||n FROM generate_series(1,8) n;
INSERT INTO artist_profile VALUES(1),(2); INSERT INTO genre VALUES('rock',true);
INSERT INTO social_event VALUES(9);
INSERT INTO event_ticket_tier VALUES(5,9,'contest-registration',true,'USD',1500,false);
SELECT ensure(music_contest_page('spacetrip-2027')->>'phase'='draft','initial state');
SELECT music_contest_act('ensayo',8,true,'configure',jsonb_build_object('title','Ensayo','venue','Domo','showDate',current_date+10,
 'opens',now()+interval '2 day','closes',now()+interval '4 day','registrationStarts',now()-interval '1 day',
 'registrationEnds',now()+interval '1 day','genres',array['rock'],'terms',repeat('Condiciones ',5),'tierId',5,'eventId',9));
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM generate_series(1,2)n;
-- A deleted upload cannot be bound to a candidature.
INSERT INTO content_storage_upload VALUES(md5('deleted')::uuid,1,'audio/mpeg','public','tdf','completed',now());
DO $$ BEGIN
 PERFORM music_contest_act('ensayo',1,false,'apply',jsonb_build_object('genre','rock','song','Borrada','media',md5('deleted'),
   'credits','Composición propia','terms',repeat('Condiciones ',5),'consent',true,'members',array[6]));
 RAISE EXCEPTION USING ERRCODE='XX000', MESSAGE='Deleted upload accepted';
EXCEPTION WHEN raise_exception THEN
 PERFORM ensure(SQLERRM='Selecciona audio o video público de tu cuenta TDF.','deleted upload refused: '||SQLERRM);
END $$;
DO $$ DECLARE n int; form jsonb; BEGIN FOR n IN 1..2 LOOP
 form:=jsonb_build_object('genre','rock','song','Canción '||n,'media',md5(n::text),'credits','Composición propia',
 'terms',repeat('Condiciones ',5),'consent',true,'members',array[6]);
 PERFORM music_contest_act('ensayo',n,false,'apply',form);
 IF n=2 THEN PERFORM music_contest_act('ensayo',n,false,'apply',form); END IF;
 INSERT INTO event_ticket_order VALUES(n,'pending');
 INSERT INTO commerce_checkout_session VALUES(md5(n::text)::uuid,'processing',0,1500,0);
 INSERT INTO event_ticket_checkout_runtime VALUES(n,9,5,1,1500,1500,'USD',md5(n::text)::uuid,encode(digest('claim'||n,'sha256'),'hex'),(SELECT checkout_key::text FROM music_contest_entry WHERE artist=n));
 form:=jsonb_build_object('entry',n,'orderId',n,'token','claim'||n);
 PERFORM music_contest_act('ensayo',n,false,'receipt',form);
 PERFORM music_contest_act('ensayo',n,false,'receipt',form);
 BEGIN PERFORM music_contest_act('ensayo',8,true,'approve',form); RAISE EXCEPTION USING ERRCODE='XX000', MESSAGE='Unpaid admission allowed';
 EXCEPTION WHEN raise_exception THEN NULL; END;
 UPDATE commerce_checkout_session SET status='paid',paid_minor=1500 WHERE id=md5(n::text)::uuid;
 UPDATE event_ticket_order SET status='paid' WHERE id=n;
 INSERT INTO fan_follow VALUES(n,4);
 PERFORM music_contest_act('ensayo',8,true,'approve',form);
 END LOOP; END $$;
SELECT ensure((SELECT count(*)=2 FROM music_contest_entry),'one entry per project');
UPDATE music_contest SET registration_starts=now()-interval '4 days',registration_ends=now()-interval '3 days',opens_at=now()-interval '2 days' WHERE slug='ensayo';
DELETE FROM fan_follow WHERE fan_party_id=4;
INSERT INTO fan_follow VALUES(1,4),(2,4),(1,3),(2,3),(1,6);
SELECT music_contest_act('ensayo',3,false,'react','{"entry":1,"active":true}');
SELECT music_contest_act('ensayo',3,false,'react','{"entry":1,"active":true}');
SELECT ensure((SELECT points=4 FROM music_contest_ranking WHERE id=1),'deduplicate prior, member, reaction retry');
SELECT music_contest_act('ensayo',3,false,'react','{"entry":1,"active":false}');
SELECT ensure((SELECT points=3 FROM music_contest_ranking WHERE id=1),'reaction withdrawn');
DELETE FROM fan_follow WHERE artist_party_id=1 AND fan_party_id=3;
SELECT ensure((SELECT points=0 FROM music_contest_ranking WHERE id=1),'new follower left');
INSERT INTO fan_follow VALUES(1,3);
SELECT music_contest_act('ensayo',5,false,'react','{"entry":1,"active":true}');
SELECT music_contest_act('ensayo',5,false,'react','{"entry":2,"active":true}');
SELECT ensure((SELECT count(*)=2 FROM music_contest_ranking WHERE position=1 AND points=4),'tied genre and support without follow');
SELECT music_contest_act('ensayo',8,true,'exclude','{"entry":1,"fan":5,"reason":"Revisión documentada"}');
SELECT ensure((SELECT points=3 FROM music_contest_ranking WHERE id=1),'correction');
SELECT music_contest_act('ensayo',8,true,'restore','{"entry":1,"fan":5,"reason":"Descargo admitido"}');
UPDATE music_contest SET closes_at=now()-interval '1 hour' WHERE slug='ensayo';
DELETE FROM fan_follow WHERE fan_party_id=3;
SELECT ensure((SELECT count(*)=2 FROM music_contest_ranking WHERE points=4),'cutoff frozen');
SELECT music_contest_act('ensayo',3,false,'observe','{"reason":"Revisión de empate"}');
SELECT music_contest_act('ensayo',8,true,'resolve','{"observation":1,"reason":"Revisado con los dos participantes"}');
UPDATE music_contest SET registration_starts=now()-interval '7 days',registration_ends=now()-interval '6 days',
 opens_at=now()-interval '5 days',closes_at=now()-interval '3 days' WHERE slug='ensayo';
SELECT music_contest_act('ensayo',8,true,'winner','{"entry":2,"reason":"Acta de jurado, mayor nota de interpretación"}');
SELECT music_contest_act('ensayo',8,true,'publish','{"entry":2,"path":"/records?recording=demo-2"}');
SELECT music_contest_act('ensayo',3,false,'visit','{"entry":2}');
SELECT music_contest_act('ensayo',3,false,'listen','{"entry":2}');
SELECT music_contest_act('ensayo',3,false,'listen','{"entry":2}');
-- The D+30 cutoff is midnight in Ecuador, so take the date there (not the session time zone).
UPDATE music_contest SET show_date=(now() AT TIME ZONE 'America/Guayaquil')::date-31 WHERE slug='ensayo';
SELECT ensure((SELECT (q->>'retained')::int=0 AND (q->>'returned')::int=1 AND (q->>'listened')::int=1 FROM jsonb_array_elements(music_contest_desk('ensayo',8,true)->'cohorts') q WHERE q->>'id'='2'),'D+30 and deduplicated returns');
SELECT ensure(jsonb_array_length(music_contest_desk('ensayo',3,false)->'cohorts')=0,'private cohort report');
SELECT ensure((SELECT jsonb_array_length(snapshot)=2 FROM music_contest_winner),'category snapshot');
SELECT ensure((SELECT count(*)=1 FROM jsonb_array_elements(music_contest_page('ensayo')->'ranking') x WHERE x->>'winner'='true'),'one public winner');
\if :{?ranking_refinement}
\i :ranking_refinement
\endif
ROLLBACK;
