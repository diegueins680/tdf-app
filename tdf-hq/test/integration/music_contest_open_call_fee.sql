-- psql -X -v ON_ERROR_STOP=1 -f music_contest_open_call_fee.sql against a disposable PostgreSQL.
-- Narrow copies of the account, fan club and interaction tables; synthetic people only.
BEGIN;
CREATE SCHEMA music_contest_fee_rehearsal;
SET LOCAL search_path=music_contest_fee_rehearsal,public;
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

\ir ../../sql/2027-01-01_music_contest_open_call_fee.sql

CREATE FUNCTION ensure(ok boolean, message text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN IF ok IS DISTINCT FROM true THEN RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='Assertion failed: '||message; END IF; END $$;
CREATE FUNCTION refuses(actor bigint,staff boolean,director boolean,op text,body jsonb,expected text) RETURNS void LANGUAGE plpgsql AS $$
DECLARE seen text;
BEGIN
  BEGIN PERFORM music_contest_change('batalla-de-bandas-2027',actor,staff,director,op,body);
  EXCEPTION WHEN raise_exception OR check_violation THEN seen:=SQLERRM; END;
  IF seen IS NULL OR seen !~ expected THEN
    RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE=format('%s should fail with %s, got %s',op,expected,coalesce(seen,'success')); END IF;
END $$;
CREATE FUNCTION act(actor bigint, staff boolean, director boolean, op text, body jsonb) RETURNS jsonb LANGUAGE sql AS $$
  SELECT music_contest_change('batalla-de-bandas-2027',actor,staff,director,op,body) $$;
CREATE FUNCTION form(n bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('genre','Rock','song','Canción '||n,
  'media',md5(n::text),'credits','Composición propia','contactName','Contacto '||n,'contactPhone','+593 99 000 000'||n,'city','Quito',
  'links',jsonb_build_array('https://example.com/banda'),'lineup',jsonb_build_array('Voz','Bajo','Batería'),'minors',false,
  'adult',true,'original',true,'available',true,'travel',true,'accepted',true,'terms',repeat('Bases ',12)||'fin') $$;
CREATE FUNCTION entry_of(artist_id bigint) RETURNS bigint LANGUAGE sql AS $$ SELECT id FROM music_contest_entry WHERE artist=artist_id $$;
CREATE FUNCTION mark(artist_id bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('entry',e.id,'shortlisted',true,'note','','updatedAt',a.updated_at)
  FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id WHERE e.artist=artist_id $$;
-- What the storefront does when a buyer reserves: the checkout row names the idempotency key it was given.
CREATE FUNCTION buy(order_no bigint, artist_id bigint, tier_no bigint DEFAULT 900, qty int DEFAULT 1, price int DEFAULT 1000) RETURNS void LANGUAGE sql AS $$
  INSERT INTO event_ticket_order VALUES(order_no,'pending');
  INSERT INTO commerce_checkout_session VALUES(md5('s'||order_no)::uuid,'pending',0,price*qty,0);
  INSERT INTO event_ticket_checkout_runtime VALUES(order_no,90,tier_no,qty,price,price,'USD',md5('s'||order_no)::uuid,
    encode(digest('k'||order_no,'sha256'),'hex'),(SELECT checkout_key::text FROM music_contest_entry WHERE artist=artist_id)) $$;
CREATE FUNCTION settle(order_no bigint, outcome text) RETURNS void LANGUAGE sql AS $$
  UPDATE event_ticket_order SET status=CASE outcome WHEN 'paid' THEN 'paid' ELSE 'cancelled' END WHERE id=order_no;
  UPDATE commerce_checkout_session SET status=outcome,paid_minor=CASE outcome WHEN 'paid' THEN total_minor ELSE 0 END WHERE id=md5('s'||order_no)::uuid $$;

INSERT INTO party SELECT n,'Banda '||n FROM generate_series(1,20) n;
INSERT INTO artist_profile SELECT n FROM generate_series(1,12) n;
INSERT INTO content_storage_upload SELECT md5(n::text)::uuid,n,'audio/mpeg','public','tdf','completed' FROM generate_series(1,12) n;
INSERT INTO social_event VALUES(90),(91);
INSERT INTO event_ticket_tier VALUES(900,90,'contest-registration',true,'USD',1000,false),
  (901,91,'general',true,'USD',1000,false),(902,91,'contest-registration',true,'USD',1000,true);
UPDATE music_contest SET registration_starts=now()-interval '1 day',registration_ends=now()+interval '5 days',
  opens_at=now()+interval '7 days',closes_at=now()+interval '12 days' WHERE slug='batalla-de-bandas-2027';
SELECT act(19,true,false,'open-save',jsonb_build_object('terms',repeat('Bases ',12)||'fin'));

-- A free open call stays possible, and a charged one needs its tier.
SELECT ensure((SELECT fee_minor=0 AND tier IS NULL FROM music_contest WHERE slug='batalla-de-bandas-2027'),'starts free');
DO $$ BEGIN UPDATE music_contest SET fee_minor=1000 WHERE slug='batalla-de-bandas-2027'; RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='fee without tier';
EXCEPTION WHEN check_violation THEN NULL; END $$;
DO $$ BEGIN UPDATE music_contest SET fee_minor=0 WHERE slug='spacetrip-2027'; RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='free paid edition';
EXCEPTION WHEN check_violation THEN NULL; END $$;

-- Staff choose the fee from a dedicated registration tier, before opening only.
SELECT refuses(1,false,false,'open-fee','{"tierId":900}','gestión');
SELECT refuses(19,true,false,'open-fee','{"tierId":901}','contest-registration');
SELECT refuses(19,true,false,'open-fee','{"tierId":902}','contest-registration');
SELECT refuses(19,true,false,'open-fee','{"tierId":999}','contest-registration');
SELECT act(19,true,false,'open-fee','{"tierId":900}');
SELECT ensure((SELECT fee_minor=1000 AND tier=900 AND registration_event=90 FROM music_contest WHERE slug='batalla-de-bandas-2027'),'fee stored from the tier');
SELECT act(19,true,false,'open-fee','{"tierId":null}');
SELECT ensure((SELECT fee_minor=0 AND tier IS NULL FROM music_contest WHERE slug='batalla-de-bandas-2027'),'fee can be removed before opening');
SELECT act(19,true,false,'open-fee','{"tierId":900}');
SELECT ensure(music_contest_public('batalla-de-bandas-2027')->>'feeMinor'='1000','public page shows the fee');
SELECT ensure(music_contest_public('batalla-de-bandas-2027')->'tierId'='null'::jsonb,'tier stays private while closed');

-- Opening refuses a tier that no longer sells the stored fee.
UPDATE event_ticket_tier SET price_cents=1200 WHERE id=900;
SELECT refuses(20,false,true,'open-publish',form(1),'tarifa de inscripción cambió');
UPDATE event_ticket_tier SET price_cents=1000 WHERE id=900;
-- ...or a tier renamed away from registration after the fee was saved.
UPDATE event_ticket_tier SET code='general' WHERE id=900;
SELECT refuses(20,false,true,'open-publish',form(1),'tarifa de inscripción cambió');
UPDATE event_ticket_tier SET code='contest-registration' WHERE id=900;
SELECT act(20,false,true,'open-publish',form(1));
SELECT ensure((music_contest_public('batalla-de-bandas-2027')->>'tierId')::bigint=900,'open page names the tier');
SELECT refuses(19,true,false,'open-fee','{"tierId":null}','no cambia');

-- The storefront binds only the one registration of a live application.
SELECT act(n,false,false,'open-apply',form(n)) FROM generate_series(1,6) n;
DO $$ BEGIN PERFORM buy(101,1,900,2); RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='two registrations'; EXCEPTION WHEN raise_exception THEN
  IF SQLERRM !~ 'candidatura vigente' THEN RAISE; END IF; END $$;
DO $$ BEGIN PERFORM buy(102,1,900,1,500); RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='discounted'; EXCEPTION WHEN raise_exception THEN
  IF SQLERRM !~ 'candidatura vigente' THEN RAISE; END IF; END $$;
DO $$ BEGIN PERFORM buy(103,13); RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='no application'; EXCEPTION WHEN raise_exception OR not_null_violation THEN NULL; END $$;
SELECT buy(110,1); SELECT buy(120,2); SELECT buy(130,3); SELECT buy(140,4);
SELECT ensure((SELECT order_id=110 FROM music_contest_entry WHERE artist=1),'reservation binds the application');
DO $$ BEGIN PERFORM buy(111,1); RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='second order'; EXCEPTION WHEN raise_exception THEN
  IF SQLERRM !~ 'candidatura vigente' THEN RAISE; END IF; END $$;
-- General tickets of other events are not affected.
INSERT INTO event_ticket_checkout_runtime VALUES(150,91,901,4,1000,1000,'USD',md5('x')::uuid,'h','k');

-- Only reconciled payments can be shortlisted.
SELECT settle(110,'paid'); SELECT settle(120,'failed'); SELECT settle(130,'paid');
SELECT refuses(19,true,false,'open-review',mark(2),'pago conciliado');
SELECT refuses(19,true,false,'open-review',mark(4),'pago conciliado');
SELECT refuses(19,true,false,'open-review',mark(5),'pago conciliado');
SELECT act(19,true,false,'open-review',mark(1));
SELECT act(19,true,false,'open-review',mark(3));
SELECT ensure(music_contest_open_paid(entry_of(1)) AND NOT music_contest_open_paid(entry_of(2)),'paid predicate');
-- Staff and the director see every payment; an applicant sees only their own, and only ended orders may be replaced.
CREATE FUNCTION desk_app(viewer bigint, staff boolean, director boolean, artist_id bigint) RETURNS jsonb LANGUAGE sql AS $$
  SELECT x FROM jsonb_array_elements(music_contest_open_desk('batalla-de-bandas-2027',viewer,staff,director)->'applications') x
  WHERE (x->>'artist')::bigint=artist_id $$;
SELECT ensure((desk_app(20,true,true,1)->>'paid')::boolean AND NOT (desk_app(20,true,true,2)->>'paid')::boolean,'director sees payments');
SELECT ensure((desk_app(2,false,false,2)->>'paymentFinal')::boolean AND NOT (desk_app(4,false,false,4)->>'paymentFinal')::boolean,'final versus live orders');
SELECT ensure(desk_app(2,false,false,1) IS NULL,'others stay private');
-- A refunded registration is no longer paid.
UPDATE commerce_checkout_session SET refunded_minor=1000,status='refunded' WHERE id=md5('s130')::uuid;
SELECT ensure(NOT music_contest_open_paid(entry_of(3)),'refund removes the payment');
SELECT act(19,true,false,'open-review',mark(3)||'{"shortlisted":false}');
SELECT refuses(19,true,false,'open-review',mark(3),'pago conciliado');

-- After a final failure the applicant starts again; a live order cannot be replaced.
SELECT refuses(4,false,false,'open-renew','{}','estado final');
SELECT refuses(6,false,false,'open-renew','{}','estado final');
SELECT act(2,false,false,'open-renew','{}');
SELECT ensure((SELECT order_id IS NULL FROM music_contest_entry WHERE artist=2),'renew frees the application');
SELECT buy(121,2); SELECT settle(121,'paid');
SELECT ensure(music_contest_open_paid(entry_of(2)),'second order pays');
SELECT act(19,true,false,'open-review',mark(2));

-- An order bought on another device binds with its lookup key, only to its own application.
SELECT act(5,false,false,'open-apply',form(5));
UPDATE music_contest_entry SET order_id=NULL WHERE artist=6;
INSERT INTO event_ticket_order VALUES(160,'paid');
INSERT INTO commerce_checkout_session VALUES(md5('s160')::uuid,'paid',1000,1000,0);
ALTER TABLE event_ticket_checkout_runtime DISABLE TRIGGER music_contest_bind_registration;
INSERT INTO event_ticket_checkout_runtime VALUES(160,90,900,1,1000,1000,'USD',md5('s160')::uuid,
  encode(digest('k160','sha256'),'hex'),(SELECT checkout_key::text FROM music_contest_entry WHERE artist=6));
ALTER TABLE event_ticket_checkout_runtime ENABLE TRIGGER music_contest_bind_registration;
SELECT refuses(5,false,false,'open-receipt','{"orderId":160,"token":"k160"}','clave de consulta');
SELECT refuses(6,false,false,'open-receipt','{"orderId":160,"token":"otra"}','clave de consulta');
SELECT act(6,false,false,'open-receipt','{"orderId":160,"token":"k160"}');
SELECT ensure(music_contest_open_paid(entry_of(6)),'receipt binds a paid order');
SELECT ensure((SELECT count(*)=0 FROM music_contest_review WHERE detail ? 'token'),'lookup keys are not logged');

-- Withdrawing keeps the payment, and applying again reuses it.
SELECT act(1,false,false,'open-withdraw','{}');
SELECT ensure((SELECT order_id=110 FROM music_contest_entry WHERE artist=1),'withdrawal keeps the order');
SELECT refuses(1,false,false,'open-renew','{}','vigente');
SELECT act(1,false,false,'open-apply',form(1));
SELECT ensure(music_contest_open_paid(entry_of(1)),'returning applicant stays paid');

-- Payment closes with applications.
UPDATE music_contest SET registration_starts=now()-interval '9 days',registration_ends=now()-interval '1 second' WHERE slug='batalla-de-bandas-2027';
DO $$ BEGIN PERFORM buy(170,5); RAISE EXCEPTION USING ERRCODE='XX000',MESSAGE='late payment'; EXCEPTION WHEN raise_exception THEN
  IF SQLERRM !~ 'candidatura vigente' THEN RAISE; END IF; END $$;
SELECT refuses(4,false,false,'open-receipt','{"orderId":140,"token":"k140"}','cerrada');
SELECT 'open call fee OK' AS result;
ROLLBACK;
