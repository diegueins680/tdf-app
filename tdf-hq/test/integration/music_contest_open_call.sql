-- psql -X -v ON_ERROR_STOP=1 -f music_contest_open_call.sql against a disposable PostgreSQL.
-- Transaction-local schema with narrow external tables and synthetic applicants.
BEGIN;
CREATE SCHEMA music_contest_open_rehearsal;
SET LOCAL search_path=music_contest_open_rehearsal,public;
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
CREATE TABLE fan_follow(artist_party_id bigint,fan_party_id bigint,PRIMARY KEY(artist_party_id,fan_party_id));
CREATE TABLE band(id uuid PRIMARY KEY DEFAULT gen_random_uuid(), party_id bigint UNIQUE);
CREATE TABLE band_member(band_id uuid, party_id bigint, PRIMARY KEY(band_id,party_id));
CREATE TABLE interaction_runtime(singleton boolean PRIMARY KEY DEFAULT true, enabled boolean NOT NULL DEFAULT false,
 activated_once boolean NOT NULL DEFAULT false);
INSERT INTO interaction_runtime DEFAULT VALUES;
\ir ../../sql/2026-12-01_music_contest.sql
\ir ../../sql/2026-12-15_music_contest_open_call.sql
-- The paid path keeps its own wrapper; here it only has to be reached.
CREATE FUNCTION event_production_contest_act(k text,a bigint,admin boolean,director boolean,op text,b jsonb)
RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('paid',op) $$;

CREATE FUNCTION ensure(ok boolean, message text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN IF ok IS DISTINCT FROM true THEN RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='Assertion failed: '||message; END IF; END $$;
-- Passes only when the change is refused for the expected reason and leaves no trace.
CREATE FUNCTION refuses(actor bigint,staff boolean,director boolean,op text,body jsonb,expected text) RETURNS void LANGUAGE plpgsql AS $$
DECLARE seen text;
BEGIN
  BEGIN PERFORM music_contest_change('batalla-de-bandas-2027',actor,staff,director,op,body);
  EXCEPTION WHEN raise_exception OR check_violation THEN seen:=SQLERRM; END;
  IF seen IS NULL OR seen !~ expected THEN
    RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE=format('%s should fail with %s, got %s',op,expected,coalesce(seen,'success')); END IF;
END $$;
CREATE FUNCTION form(n bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('genre','Cumbia punk','song','Canción '||n,
  'media',md5(n::text),'credits','Composición propia','contactName','Contacto '||n,'contactPhone','+593 99 000 000'||n,'city','Quito',
  'links',jsonb_build_array('https://example.com/banda'),'lineup',jsonb_build_array('Voz','Batería'),'minors',false,
  'adult',true,'original',true,'available',true,'travel',true,'accepted',true,'terms',repeat('Bases ',12)||'fin') $$;

CREATE FUNCTION mark(artist_id bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('entry',e.id,'shortlisted',true,'note','Buena toma','updatedAt',a.updated_at)
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist=artist_id $$;

INSERT INTO party SELECT n,'Banda '||n FROM generate_series(1,20) n;
INSERT INTO artist_profile SELECT n FROM generate_series(1,12) n;
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM generate_series(1,13) n;
INSERT INTO content_storage_upload VALUES(md5('private')::uuid,1,'audio/mpeg','private','tdf','completed');

-- The paid edition is untouched, and formats never mix.
SELECT ensure((SELECT format='paid-support' AND fee_minor=1500 FROM music_contest WHERE slug='spacetrip-2027'),'paid edition keeps its format');
SELECT ensure(music_contest_public('spacetrip-2027')=music_contest_page('spacetrip-2027'),'paid page unchanged');
SELECT ensure(music_contest_change('spacetrip-2027',1,false,false,'apply','{}')->>'paid'='apply','paid actions keep their path');
SELECT refuses(1,true,true,'apply',form(1),'no corresponde');
SELECT ensure(music_contest_public('no-existe') IS NULL,'unknown edition');
DO $$ BEGIN UPDATE music_contest SET fee_minor=0 WHERE slug='spacetrip-2027'; RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='free paid edition';
EXCEPTION WHEN check_violation THEN NULL; END $$;
DO $$ BEGIN UPDATE music_contest SET fee_minor=100 WHERE slug='batalla-de-bandas-2027'; RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='charged open call';
EXCEPTION WHEN check_violation THEN NULL; END $$;

-- Only the director opens, and only the exact terms on file.
SELECT ensure(music_contest_public('batalla-de-bandas-2027')->>'phase'='draft','starts closed');
SELECT refuses(1,false,false,'open-apply',form(1),'cerrada');
SELECT refuses(1,false,false,'open-save','{"terms":"x"}','gestión');
SELECT music_contest_change('batalla-de-bandas-2027',19,true,false,'open-save',jsonb_build_object('terms',repeat('Bases ',12)||'fin'));
SELECT ensure(music_contest_public('batalla-de-bandas-2027')->>'terms'='','draft terms are private');
SELECT refuses(19,true,false,'open-publish',form(1),'dirección');
SELECT refuses(20,false,true,'open-publish','{"terms":"otra versión"}','versión vigente');
UPDATE music_contest SET registration_starts=now()-interval '1 day',registration_ends=now()+interval '5 days',
  opens_at=now()+interval '7 days',closes_at=now()+interval '12 days' WHERE slug='batalla-de-bandas-2027';
-- Fan support is counted from the canonical interactions, so they must be active first.
SELECT refuses(20,false,true,'open-publish',form(1),'interacciones');
UPDATE interaction_runtime SET enabled=true,activated_once=true;
SELECT music_contest_change('batalla-de-bandas-2027',20,false,true,'open-publish',form(1));
SELECT music_contest_change('batalla-de-bandas-2027',20,false,true,'open-publish',form(1));
SELECT ensure((SELECT count(*)=1 FROM music_contest_review WHERE action='open-publish'),'opening retry is recorded once');
SELECT ensure(music_contest_public('batalla-de-bandas-2027')->>'phase'='registration','opened');
SELECT refuses(19,true,false,'open-save','{"terms":"cambio"}','no cambian');

-- Every declaration is required; each refusal leaves nothing behind.
SELECT refuses(1,false,false,'open-apply',form(1)||jsonb_build_object(k,false),'declaraciones|acepta') FROM unnest(array['adult','original','available','travel','accepted']) k;
SELECT refuses(1,false,false,'open-apply',form(1)-'travel','declaraciones');
SELECT refuses(1,false,false,'open-apply',form(1)||'{"terms":"anterior"}','acepta');
SELECT refuses(1,false,false,'open-apply',form(1)||'{"minors":true}','representante');
SELECT refuses(13,false,false,'open-apply',form(13),'perfil de artista');
SELECT refuses(1,false,false,'open-apply',form(1)||jsonb_build_object('media',md5('2')),'audio o video');
SELECT refuses(1,false,false,'open-apply',form(1)||jsonb_build_object('media',md5('private')),'audio o video');
SELECT refuses(1,false,false,'open-apply',form(1)||'{"links":["javascript:alert(1)"]}','enlaces');
SELECT refuses(1,false,false,'open-apply',form(1)||'{"lineup":[]}','integrantes');
SELECT refuses(1,false,false,'open-apply',form(1)||'{"contactPhone":"hola"}','contact_phone');
SELECT ensure((SELECT count(*)=0 FROM music_contest_entry),'refusals are atomic');

-- One application per project, editable and private.
-- Band 3 has two linked member accounts in TDF; they are recorded with the application.
INSERT INTO band(party_id) VALUES(3);
INSERT INTO band_member SELECT id,m FROM band, unnest(array[15,16]) m WHERE party_id=3;
SELECT music_contest_change('batalla-de-bandas-2027',n,false,false,'open-apply',form(n)) FROM generate_series(1,12) n;
SELECT ensure((SELECT members='{3,15,16}' FROM music_contest_entry WHERE artist=3),'linked member accounts are recorded');
SELECT ensure((SELECT members='{1}' FROM music_contest_entry WHERE artist=1),'a solo applicant is the only member');
INSERT INTO band_member SELECT id,17 FROM band WHERE party_id=3;
SELECT music_contest_change('batalla-de-bandas-2027',3,false,false,'open-apply',form(3));
SELECT ensure((SELECT members='{3,15,16,17}' FROM music_contest_entry WHERE artist=3),'an edited application refreshes its members');
SELECT music_contest_change('batalla-de-bandas-2027',1,false,false,'open-apply',form(1)||'{"minors":true,"guardian":true,"song":"Nueva"}');
SELECT ensure((SELECT count(*)=12 AND count(*) FILTER (WHERE song='Nueva')=1 FROM music_contest_entry),'one application per artist');
SELECT ensure(jsonb_array_length(music_contest_open_desk('batalla-de-bandas-2027',2,false,false)->'applications')=1,'applicant sees only their own');
SELECT ensure(NOT (music_contest_open_desk('batalla-de-bandas-2027',2,false,false)->'applications'->0 ? 'shortlisted'),'review stays internal');
SELECT ensure(music_contest_open_desk('batalla-de-bandas-2027',2,false,false)->>'draftTerms' IS NULL,'draft terms stay internal');
SELECT ensure(jsonb_array_length(music_contest_open_desk('batalla-de-bandas-2027',13,false,false)->'applications')=0,'others see nothing');
SELECT ensure(position('099' in music_contest_public('batalla-de-bandas-2027')::text)=0 AND music_contest_public('batalla-de-bandas-2027')->'ranking'='[]','public page lists no applicant');

-- The shortlist never passes its limit, and a changed or withdrawn application leaves it.
SELECT refuses(1,false,false,'open-review','{"entry":1,"shortlisted":true}','gestión');
SELECT refuses(19,true,false,'open-review','{"entry":1}','preseleccionada');
SELECT music_contest_change('batalla-de-bandas-2027',19,true,false,'open-review',mark(n)) FROM generate_series(1,10) n;
SELECT refuses(19,true,false,'open-review',mark(11)||'{"updatedAt":"2026-01-01T00:00:00Z"}','cambió');
SELECT refuses(19,true,false,'open-review',mark(11),'Ya hay 10');
SELECT music_contest_change('batalla-de-bandas-2027',19,true,false,'open-review',mark(10));
SELECT music_contest_change('batalla-de-bandas-2027',1,false,false,'open-apply',form(1));
SELECT music_contest_change('batalla-de-bandas-2027',2,false,false,'open-withdraw','{}');
SELECT ensure((SELECT count(*)=8 FROM music_contest_application WHERE shortlisted),'edit and withdrawal clear the mark');
SELECT refuses(19,true,false,'open-review',mark(2),'no disponible');
SELECT music_contest_change('batalla-de-bandas-2027',2,false,false,'open-apply',form(2));
SELECT ensure((SELECT NOT withdrawn FROM music_contest_entry WHERE artist=2),'can return before the deadline');

-- After the deadline applications are fixed; review ends when the competition starts.
UPDATE music_contest SET registration_starts=now()-interval '9 days',registration_ends=now()-interval '1 second' WHERE slug='batalla-de-bandas-2027';
SELECT refuses(3,false,false,'open-apply',form(3),'cerrada');
SELECT refuses(3,false,false,'open-withdraw','{}','cerrada');
SELECT music_contest_change('batalla-de-bandas-2027',19,true,false,'open-review',mark(11));
UPDATE music_contest SET opens_at=now()-interval '1 second' WHERE slug='batalla-de-bandas-2027';
SELECT refuses(19,true,false,'open-review',mark(12),'preselección');
SELECT 'open call OK' AS result;
ROLLBACK;
