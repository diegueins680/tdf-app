-- psql -X -v ON_ERROR_STOP=1 -f music_contest_jury.sql against a disposable PostgreSQL.
-- Narrow copies of the account, fan club and interaction tables; synthetic people only.
BEGIN;
CREATE SCHEMA music_contest_jury_rehearsal;
SET LOCAL search_path=music_contest_jury_rehearsal,public;
CREATE EXTENSION IF NOT EXISTS pgcrypto;
CREATE TABLE party(id bigint PRIMARY KEY,display_name text);
CREATE TABLE artist_profile(artist_party_id bigint PRIMARY KEY, hero_image_url text);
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
\ir ../../sql/2026-12-18_music_contest_jury.sql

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


CREATE FUNCTION mark(juror bigint, artist_id bigint, score int) RETURNS jsonb LANGUAGE sql AS $$
  SELECT act(juror,false,juror=51,'jury-mark',jsonb_build_object('entry',entry_of(artist_id),'score',score,'note','')) $$;
CREATE FUNCTION refuses_as(actor bigint,director boolean,op text,body jsonb,expected text) RETURNS void LANGUAGE plpgsql AS $$
DECLARE seen text;
BEGIN
  BEGIN PERFORM music_contest_change('batalla-de-bandas-2027',actor,false,director,op,body);
  EXCEPTION WHEN raise_exception OR check_violation THEN seen:=SQLERRM; END;
  IF seen IS NULL OR seen !~ expected THEN
    RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE=format('%s should fail with %s, got %s',op,expected,coalesce(seen,'success')); END IF;
END $$;
CREATE FUNCTION ranked(artist_id bigint, field text) RETURNS numeric LANGUAGE sql AS $$
  SELECT (r->>field)::numeric FROM jsonb_array_elements(music_contest_open_ranking('batalla-de-bandas-2027')) r
  WHERE (r->>'artist')::bigint=artist_id $$;
CREATE FUNCTION public_result() RETURNS jsonb LANGUAGE sql AS $$
  SELECT music_contest_public('batalla-de-bandas-2027')->'openCall'->'result' $$;

INSERT INTO party SELECT n,'Persona '||n FROM generate_series(1,60) n;
UPDATE party SET display_name='Banda '||id WHERE id<=4;
INSERT INTO artist_profile SELECT n FROM generate_series(1,4) n;
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM generate_series(1,4) n;

-- Four bands apply; 1, 2 and 3 are finalists. 51 directs.
SELECT act(50,true,false,'open-save',jsonb_build_object('terms',repeat('Bases ',12)||'fin'));
UPDATE music_contest SET registration_starts=now()-interval '10 days',registration_ends=now()+interval '1 day',
  opens_at=now()+interval '2 days',closes_at=now()+interval '7 days',show_date=(now()+interval '20 days')::date WHERE slug='batalla-de-bandas-2027';
UPDATE music_contest_open_call SET recording_starts=(now()+interval '25 days')::date,recording_ends=(now()+interval '30 days')::date;
SELECT act(51,false,true,'open-publish',form(1));
SELECT act(n,false,false,'open-apply',form(n)) FROM generate_series(1,4) n;
SELECT act(50,true,false,'open-review',jsonb_build_object('entry',e.id,'shortlisted',true,'note','Finalista','updatedAt',a.updated_at))
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist IN (1,2,3);
-- 53 plays in band 3: linked in TDF, so the application records the account.
INSERT INTO band(party_id) VALUES(3);
INSERT INTO band_member SELECT id,53 FROM band WHERE party_id=3;
SELECT act(3,false,false,'open-apply',form(3));
SELECT act(50,true,false,'open-review',jsonb_build_object('entry',e.id,'shortlisted',true,'note','Finalista','updatedAt',a.updated_at))
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist=3;
SELECT ensure((SELECT members='{3,53}' FROM music_contest_entry WHERE artist=3),'band member recorded');

-- The jury forms by invitation: three seats here.
UPDATE music_contest_open_call SET jury_size=3;
SELECT refuses(20,false,'jury-invite',jsonb_build_object('name','Alguien','handle','alguien'),'gestión');
SELECT refuses(50,true,'jury-invite',jsonb_build_object('name','Alguien','handle','con espacio'),'Instagram');
CREATE TEMP TABLE invites AS SELECT p AS person,act(50,true,false,'jury-invite',jsonb_build_object('name','Invitado '||p,'handle','@Invitado'||p)) AS r
  FROM unnest(ARRAY[51,52,54,55,1]) p;
CREATE FUNCTION token_of(p bigint) RETURNS text LANGUAGE sql AS $$ SELECT r->>'token' FROM invites WHERE person=p $$;
CREATE FUNCTION accept(p bigint, who bigint DEFAULT NULL) RETURNS jsonb LANGUAGE sql AS $$
  SELECT act(coalesce(who,p),false,false,'jury-accept',jsonb_build_object('token',token_of(p))) $$;
CREATE FUNCTION seated() RETURNS bigint[] LANGUAGE sql AS $$ SELECT coalesce(array_agg(juror ORDER BY juror),'{}') FROM music_contest_open_juror $$;
SELECT ensure((SELECT count(*)=5 FROM music_contest_open_jury_invite WHERE token_hash NOT LIKE '%'||token_of(51)||'%'),'tokens stored hashed');
SELECT refuses(50,true,'jury-invite',jsonb_build_object('name','Otra vez','handle','invitado51'),'Ya invitaste');
SELECT refuses(60,false,'jury-accept',jsonb_build_object('token','no-existe'),'no es válida');
-- Applicants cannot sit on the jury.
SELECT refuses(1,false,'jury-accept',jsonb_build_object('token',token_of(1)),'Postulaste');

-- 51 is ready on accepting; 52 accepts first but has no photo yet; 54 is ready next.
INSERT INTO artist_profile VALUES(51,'https://img.test/51.jpg'),(54,'https://img.test/54.jpg'),(55,'https://img.test/55.jpg');
SELECT accept(52);
SELECT ensure(seated()='{}' AND NOT (music_contest_open_jury_desk('batalla-de-bandas-2027',52,false,false)->'invitation'->>'ready')::boolean,'no photo, no seat');
SELECT accept(51);
SELECT refuses(53,false,'jury-accept',jsonb_build_object('token',token_of(51)),'ya fue aceptada');
SELECT accept(54);
SELECT ensure(seated()='{51,54}','seats in order of readiness');
INSERT INTO artist_profile VALUES(52,'');
SELECT ensure(seated()='{51,54}','an empty photo is no photo');
UPDATE artist_profile SET hero_image_url='https://img.test/52.jpg' WHERE artist_party_id=52;
SELECT ensure(seated()='{51,52,54}','the photo takes the last seat');
SELECT accept(55);
SELECT ensure(seated()='{51,52,54}' AND (music_contest_open_jury_desk('batalla-de-bandas-2027',55,false,false)->'invitation'->>'waiting')::int=0,'substitute waits first');
-- Jurors and applicants stay apart: a juror, or a band with a juror in it, cannot apply,
-- and a band with a juror among its accounts cannot be shortlisted.
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM unnest(ARRAY[52,55]) n;
SELECT refuses(52,false,'open-apply',form(52),'jurado');
SELECT refuses(55,false,'open-apply',form(55),'jurado');
INSERT INTO band(party_id) VALUES(4);
INSERT INTO band_member SELECT id,51 FROM band WHERE party_id=4;
SELECT refuses(4,false,'open-apply',form(4),'jurado');
DELETE FROM band_member WHERE party_id=51;
UPDATE music_contest_entry SET members=members||51::bigint WHERE artist=4;
SELECT refuses(50,true,'open-review',(SELECT jsonb_build_object('entry',e.id,'shortlisted',true,'note','Finalista','updatedAt',a.updated_at)
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist=4),'integrante en el jurado');
UPDATE music_contest_entry SET members='{4}' WHERE artist=4;
SELECT ensure((SELECT count(*)=3 FROM music_contest_review WHERE action='jury-seated'),'each seat is logged for its announcement');
SELECT ensure(jsonb_array_length(music_contest_public('batalla-de-bandas-2027')->'openCall'->'jury')=3
  AND music_contest_public('batalla-de-bandas-2027')->'openCall'->'jury'->0->>'photo'='https://img.test/51.jpg','seated jurors are public');
SELECT ensure(jsonb_array_length(music_contest_open_jury_desk('batalla-de-bandas-2027',50,true,false)->'invites')=5,'staff see the invitations');
-- A juror who leaves frees the seat for the first substitute.
SELECT act(54,false,false,'jury-leave','{}');
SELECT ensure(seated()='{51,52,55}','substitute seated');
SELECT refuses(54,false,'jury-accept',jsonb_build_object('token',token_of(54)),'dejaste');
-- The director may remove and appoint, within the seats.
SELECT refuses_as(50,false,'jury-remove',jsonb_build_object('party',55),'dirección');
SELECT act(51,false,true,'jury-remove',jsonb_build_object('party',55));
SELECT refuses_as(51,true,'jury-appoint',jsonb_build_object('party',53),'postuló');
SELECT refuses_as(51,true,'jury-appoint',jsonb_build_object('party',4),'postuló');
-- 53 later leaves band 3 and joins the jury; staff then find the account still on the
-- application, so 53 has a conflict with band 3 and must abstain there.
UPDATE music_contest_entry SET members='{3}' WHERE artist=3;
SELECT act(51,false,true,'jury-appoint',jsonb_build_object('party',53));
UPDATE music_contest_entry SET members='{3,53}' WHERE artist=3;
-- 56 accepts and waits as a substitute.
INSERT INTO artist_profile VALUES(56,'https://img.test/56.jpg');
SELECT act(50,true,false,'jury-invite',jsonb_build_object('name','Invitado 56','handle','invitado56'))->>'token' AS t56 \gset
SELECT act(56,false,false,'jury-accept',jsonb_build_object('token',:'t56'));
SELECT refuses_as(51,true,'jury-appoint',jsonb_build_object('party',56),'ya tiene 3');
SELECT ensure(seated()='{51,52,53}','three jurors');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score',80),'empieza');

-- The competition: opened 100 hours ago, still running.
UPDATE music_contest SET registration_ends=now()-interval '101 hours',opens_at=now()-interval '100 hours',closes_at=now()+interval '1 day'
  WHERE slug='batalla-de-bandas-2027';
SELECT refuses(50,true,'jury-invite',jsonb_build_object('name','Tarde','handle','tarde'),'terminó');
-- Until the first mark, a seat vacated after the opening goes to the first waiting substitute.
SAVEPOINT vacancy;
SELECT act(52,false,false,'jury-leave','{}');
SELECT ensure(seated()='{51,53,56}','a substitute fills a seat vacated after the opening');
ROLLBACK TO SAVEPOINT vacancy;
SELECT person(n) FROM generate_series(10,15) n;
SELECT person(52);
-- Phones verified during the competition, before the close.
UPDATE fan_verified_phone SET verified_at=now()-interval '90 hours';
-- Band 1: one member; band 2: two; band 3: one. Juror 52's follow counts for nobody.
INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES
  (1,10,now()-interval '60 hours'),(2,11,now()-interval '60 hours'),(2,12,now()-interval '60 hours'),
  (3,13,now()-interval '60 hours'),(1,52,now()-interval '60 hours');
SELECT ensure(NOT EXISTS(SELECT 1 FROM music_contest_open_support('batalla-de-bandas-2027') WHERE fan=52),'jurors add no fan support');
-- A Google sign-in linked after the close adds nothing (rehearsed, then undone).
SAVEPOINT late_google;
UPDATE auth_provider_identity SET created_at=(SELECT closes_at FROM music_contest WHERE slug='batalla-de-bandas-2027') WHERE credential_id=10;
SELECT ensure(NOT EXISTS(SELECT 1 FROM music_contest_open_support('batalla-de-bandas-2027') WHERE fan=10),'Google linked at or after the close does not count');
ROLLBACK TO SAVEPOINT late_google;
SELECT ensure(EXISTS(SELECT 1 FROM music_contest_open_support('batalla-de-bandas-2027') WHERE fan=10),'Google linked before the close counts');

-- Marks: jurors only, whole numbers 0-100, abstention with a reason, never on one's own band.
SELECT refuses_as(20,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score',80),'Solo el jurado');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score',101),'entero');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score',7.5),'entero');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score','80'),'entero');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(4),'score',80),'finalista');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'abstain',true,'note','corto'),'abstención');
SELECT refuses_as(53,false,'jury-mark',jsonb_build_object('entry',entry_of(3),'score',100),'conflicto');
SELECT act(53,false,false,'jury-mark',jsonb_build_object('entry',entry_of(3),'abstain',true,'note','Toco en esta banda.'));
SELECT mark(51,1,90),mark(52,1,10);
SELECT mark(52,1,80);
SELECT ensure((SELECT score FROM music_contest_open_jury_mark WHERE juror=52)=80,'a juror may change a mark before the jury is complete');
SELECT ensure(NOT EXISTS(SELECT 1 FROM music_contest_review WHERE action='jury-mark' AND detail ? 'score'),'scores are not in the log');
SELECT refuses_as(51,true,'jury-remove',jsonb_build_object('party',53),'empezó');
SELECT refuses(53,false,'jury-leave','{}','empezó');

-- Sealed: a juror sees only their own marks; staff see progress; no preview yet.
SELECT ensure((SELECT count(*) FROM jsonb_array_elements(music_contest_open_jury_desk('batalla-de-bandas-2027',52,false,false)->'finalists') f
  WHERE f->'mine' IS NOT NULL AND f->'mine'<>'null'::jsonb)=1,'own marks only');
SELECT ensure(music_contest_open_jury_desk('batalla-de-bandas-2027',20,false,false)->'finalists'='null'::jsonb,'fans see no jury desk');
SELECT ensure((SELECT (j->>'marked')::int FROM jsonb_array_elements(music_contest_open_jury_desk('batalla-de-bandas-2027',50,true,false)->'jurors') j
  WHERE (j->>'party')::bigint=53)=1,'staff progress');
SELECT ensure(music_contest_open_jury_desk('batalla-de-bandas-2027',51,true,true)->'preview'='null'::jsonb,'no preview before complete');
SELECT ensure((SELECT (f->>'conflict')::boolean FROM jsonb_array_elements(music_contest_open_jury_desk('batalla-de-bandas-2027',53,false,false)->'finalists') f
  WHERE (f->>'artist')::bigint=3),'conflict shown');

-- Complete the jury: band 1 = 90,80,70; band 2 = 40,50,60; band 3 = 90,70 and an abstention.
SELECT mark(53,1,70),mark(51,2,40),mark(52,2,50),mark(53,2,60),mark(51,3,90);
SELECT ensure(NOT music_contest_open_jury_complete('batalla-de-bandas-2027'),'one mark missing');
SELECT mark(52,3,70);
SELECT ensure(music_contest_open_jury_complete('batalla-de-bandas-2027'),'complete');
SELECT refuses_as(52,false,'jury-mark',jsonb_build_object('entry',entry_of(1),'score',100),'cerradas');

-- Fans: band 2 = 100, bands 1 and 3 = 50. Final: 0.7 fan + 0.3 jury.
SELECT ensure(ranked(1,'juryScore')=80 AND ranked(2,'juryScore')=50 AND ranked(3,'juryScore')=80,'jury average without abstentions');
SELECT ensure(ranked(2,'final')=85 AND ranked(1,'final')=59 AND ranked(3,'final')=59,'weighted final');
SELECT ensure(ranked(2,'position')=1 AND ranked(1,'position')=2 AND ranked(3,'position')=2,'equal final, jury and members share a place');
SELECT ensure(jsonb_array_length(music_contest_open_jury_desk('batalla-de-bandas-2027',51,true,true)->'preview')=3,'director preview');
SELECT ensure(music_contest_open_jury_desk('batalla-de-bandas-2027',50,true,false)->'preview'='null'::jsonb,'preview is for the director');

-- The announcement: director only, from the announcement day and 48 hours after the close.
SELECT refuses_as(51,true,'result-announce',jsonb_build_object('winner',entry_of(2)),'anuncia');
UPDATE music_contest SET closes_at=now()-interval '49 hours',show_date=(now() AT TIME ZONE 'America/Guayaquil')::date WHERE slug='batalla-de-bandas-2027';
SELECT refuses(50,true,'result-announce',jsonb_build_object('winner',entry_of(2)),'dirección');
SELECT refuses_as(51,true,'result-announce',jsonb_build_object('winner',entry_of(1)),'cambió');

-- A tie at the top needs the director's reason (rehearsed, then undone).
SAVEPOINT tie;
INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(1,14,now()-interval '60 hours'),(3,15,now()-interval '60 hours');
UPDATE music_contest_open_jury_mark SET score=50 WHERE score IS NOT NULL;
SELECT ensure(ranked(1,'position')=1 AND ranked(2,'position')=1 AND ranked(3,'position')=1,'three-way tie');
SELECT refuses_as(51,true,'result-announce',jsonb_build_object('winner',entry_of(1)),'empate');
SELECT act(51,false,true,'result-announce',jsonb_build_object('winner',entry_of(1),'reason','Mejor propuesta en vivo según el jurado.'));
SELECT ensure(jsonb_array_length(public_result()->'tied')=3 AND public_result()->>'reason' LIKE 'Mejor%','tie reason published');
ROLLBACK TO SAVEPOINT tie;

SELECT ensure(public_result()='null'::jsonb,'nothing public before the announcement');
SELECT act(51,false,true,'result-announce',jsonb_build_object('winner',entry_of(2)));
SELECT ensure((public_result()->>'winner')::bigint=entry_of(2) AND public_result()->>'name'='Banda 2','winner published');
SELECT ensure(jsonb_array_length(public_result()->'rows')=3 AND public_result()->>'reason'='','public table, no tie reason');
SELECT refuses_as(51,true,'result-announce',jsonb_build_object('winner',entry_of(2)),'ya fue anunciado');
SELECT refuses_as(51,true,'jury-mark',jsonb_build_object('entry',entry_of(2),'score',1),'ya fue anunciado');

-- The snapshot does not move with later fan activity.
INSERT INTO fan_follow(artist_party_id,fan_party_id,created_at) VALUES(1,15,now()-interval '60 hours');
SELECT ensure((SELECT (r->>'final')::numeric FROM jsonb_array_elements(public_result()->'rows') r WHERE (r->>'artist')::bigint=1)=59,'frozen');

-- If the winner cannot record, the prize passes down the table with a reason.
SELECT refuses_as(51,true,'result-pass',jsonb_build_object('from',entry_of(2),'winner',entry_of(1),'reason','corto'),'siguiente');
SELECT refuses_as(51,true,'result-pass',jsonb_build_object('from',entry_of(1),'winner',entry_of(3),'reason','No puede viajar en esas fechas.'),'cambió');
SELECT act(51,false,true,'result-pass',jsonb_build_object('from',entry_of(2),'winner',entry_of(1),'reason','No puede viajar en esas fechas.'));
SELECT refuses_as(51,true,'result-pass',jsonb_build_object('from',entry_of(1),'winner',entry_of(2),'reason','Tampoco puede grabar ese día.'),'siguiente');
SELECT act(51,false,true,'result-pass',jsonb_build_object('from',entry_of(1),'winner',entry_of(3),'reason','Tampoco puede grabar ese día.'));
SELECT ensure((public_result()->>'winner')::bigint=entry_of(3) AND jsonb_array_length(public_result()->'passed')=2,'passed twice, logged');
SELECT refuses_as(51,true,'result-pass',jsonb_build_object('from',entry_of(3),'winner',entry_of(2),'reason','Nadie más puede grabar.'),'No quedan');
SELECT ensure((SELECT count(*)=3 FROM music_contest_review WHERE action IN ('result-announce','result-pass')),'decisions logged');
SELECT 'jury OK';
ROLLBACK;
