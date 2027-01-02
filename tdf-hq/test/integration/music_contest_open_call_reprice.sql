-- psql -X -v ON_ERROR_STOP=1 -f music_contest_open_call_reprice.sql against a disposable PostgreSQL.
-- Narrow copies of the account, fan club and interaction tables; synthetic people only.
BEGIN;
CREATE SCHEMA music_contest_reprice_rehearsal;
SET LOCAL search_path=music_contest_reprice_rehearsal,public;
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
\ir ../../sql/2027-01-02_music_contest_open_call_reprice.sql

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
CREATE FUNCTION desk_app(viewer bigint, staff boolean, director boolean, artist_id bigint) RETURNS jsonb LANGUAGE sql AS $$
  SELECT x FROM jsonb_array_elements(music_contest_open_desk('batalla-de-bandas-2027',viewer,staff,director)->'applications') x
  WHERE (x->>'artist')::bigint=artist_id $$;
CREATE FUNCTION new_terms() RETURNS text LANGUAGE sql AS $$ SELECT repeat('Bases con inscripción pagada ',3)||'fin' $$;
CREATE FUNCTION reprice(tier_no bigint) RETURNS jsonb LANGUAGE sql AS $$ SELECT jsonb_build_object('tierId',tier_no,'terms',new_terms()) $$;

-- The call opens free, as production did on 31 December.
SELECT act(20,false,true,'open-publish',form(1));
SELECT ensure((SELECT enabled AND fee_minor=0 FROM music_contest WHERE slug='batalla-de-bandas-2027'),'opened free');
SELECT act(1,false,false,'open-apply',form(1));
SELECT act(2,false,false,'open-apply',form(2));
SELECT act(2,false,false,'open-withdraw','{}');

-- Only direction, with new terms and a registration-only tier, while applications are open.
SELECT refuses(19,true,false,'open-reprice',reprice(900),'dirección');
SELECT refuses(20,false,true,'open-reprice',jsonb_build_object('tierId',900,'terms',repeat('Bases ',12)||'fin'),'bases nuevas');
SELECT refuses(20,false,true,'open-reprice',jsonb_build_object('tierId',900,'terms','corto'),'bases nuevas');
SELECT refuses(20,false,true,'open-reprice',reprice(901),'tarifa USD');
SELECT refuses(20,false,true,'open-reprice',reprice(902),'tarifa USD');
SELECT refuses(19,true,false,'open-fee','{"tierId":900}','ya está abierta');
SAVEPOINT late;
UPDATE music_contest SET registration_ends=now()-interval '1 second' WHERE slug='batalla-de-bandas-2027';
SELECT refuses(20,false,true,'open-reprice',reprice(900),'plazo');
ROLLBACK TO SAVEPOINT late;

SELECT act(20,false,true,'open-reprice',reprice(900));
SELECT ensure((SELECT fee_minor=1000 AND registration_event=90 AND tier=900 AND terms=new_terms() AND enabled
  FROM music_contest WHERE slug='batalla-de-bandas-2027'),'fee, tier and terms change together');
SELECT ensure((SELECT count(*) FROM music_contest_open_fee_exempt)=2,'earlier applications, withdrawn included, keep free terms');
SELECT ensure((SELECT detail->>'exempted' FROM music_contest_review WHERE action='open-reprice')='2','review log records the change');
SELECT ensure(music_contest_open_paid(entry_of(1)) AND (desk_app(20,true,true,1)->>'feeExempt')::boolean
  AND (desk_app(1,false,false,1)->>'paid')::boolean,'earlier applicant counts as paid');
SELECT refuses(20,false,true,'open-reprice',reprice(900),'ya cobra');

-- New applicants accept the new terms and pay before shortlisting.
SELECT refuses(3,false,false,'open-apply',form(3),'bases vigentes');
SELECT act(3,false,false,'open-apply',form(3)||jsonb_build_object('terms',new_terms()));
SELECT ensure(NOT music_contest_open_paid(entry_of(3)) AND NOT (desk_app(20,true,true,3)->>'feeExempt')::boolean,'new applicant owes the fee');
SELECT act(19,true,false,'open-review',mark(1));
SELECT refuses(19,true,false,'open-review',mark(3),'pago conciliado');
SELECT buy(300,3);
SELECT settle(300,'paid');
SELECT act(19,true,false,'open-review',mark(3));

-- Editing or re-applying keeps the exemption.
SELECT act(2,false,false,'open-apply',form(2)||jsonb_build_object('terms',new_terms()));
SELECT ensure(music_contest_open_paid(entry_of(2)),'re-applied earlier applicant stays exempt');
SELECT act(19,true,false,'open-review',mark(2));
SELECT 'open call reprice OK' AS result;
ROLLBACK;
