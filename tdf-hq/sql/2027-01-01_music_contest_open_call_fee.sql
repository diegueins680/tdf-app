-- An open call may charge one registration fee per application.
-- The fee reuses the paid editions' storefront path: a dedicated event tier with code
-- contest-registration, bound to the application's checkout key before the gateway collects.
-- Contract and bounded model: formal/contests/README.md (Registration fee).
ALTER TABLE music_contest DROP CONSTRAINT music_contest_format;
ALTER TABLE music_contest ADD CONSTRAINT music_contest_format CHECK (
  (format='paid-support' AND fee_minor>0 AND cardinality(genres) BETWEEN 1 AND 32
    AND (NOT enabled OR (registration_event IS NOT NULL AND tier IS NOT NULL)))
  OR (format='open-call' AND cardinality(genres)=0 AND (
    (fee_minor=0 AND registration_event IS NULL AND tier IS NULL)
    OR (fee_minor>0 AND registration_event IS NOT NULL AND tier IS NOT NULL))));

-- Whether the application counts as paid: free editions need nothing; paid ones need
-- the reconciled order of exactly one registration at the edition's fee.
CREATE FUNCTION music_contest_open_paid(entry_id bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT c.fee_minor=0 OR EXISTS(SELECT 1 FROM music_contest_payment p WHERE p.entry_id=e.id AND p.verified)
  FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition WHERE e.id=entry_id
$$;

-- The fee is chosen before the call opens, from a tier that can only sell this registration.
CREATE FUNCTION music_contest_open_fee(key text, actor_id bigint, staff boolean, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; t event_ticket_tier;
BEGIN
  IF NOT staff THEN RAISE EXCEPTION 'Se requiere gestión del concurso.'; END IF;
  SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  IF c.slug IS NULL OR c.format<>'open-call' THEN RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  IF c.enabled THEN RAISE EXCEPTION 'La convocatoria ya está abierta y su inscripción no cambia.'; END IF;
  IF body->'tierId' IS NULL OR jsonb_typeof(body->'tierId')='null' THEN
    UPDATE music_contest SET fee_minor=0,registration_event=NULL,tier=NULL WHERE slug=key;
  ELSE
    SELECT * INTO t FROM event_ticket_tier WHERE id=(body->>'tierId')::bigint;
    IF NOT FOUND OR EXISTS(SELECT 1 FROM event_ticket_tier WHERE event_id=t.event_id AND id<>t.id AND is_active)
      OR lower(t.code)<>'contest-registration' OR NOT t.is_active OR t.currency<>'USD' OR t.price_cents<=0 OR t.allow_transfers
      OR EXISTS(SELECT 1 FROM music_contest WHERE tier=t.id AND slug<>key) THEN
      RAISE EXCEPTION 'Se necesita una tarifa USD de inscripción sin transferencias, código contest-registration, única activa en su evento.'; END IF;
    UPDATE music_contest SET fee_minor=t.price_cents,registration_event=t.event_id,tier=t.id WHERE slug=key;
  END IF;
  INSERT INTO music_contest_review(edition,actor,action,detail) VALUES(key,actor_id,'open-fee',body);
  RETURN jsonb_build_object('saved',true);
END $$;

-- Opening a paid call needs the tier to still sell exactly the stored fee.
CREATE FUNCTION music_contest_open_fee_ready() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.enabled AND NOT OLD.enabled AND NEW.format='open-call' AND NEW.fee_minor>0 AND NOT EXISTS(
    SELECT 1 FROM event_ticket_tier t WHERE t.id=NEW.tier AND t.event_id=NEW.registration_event AND t.is_active
      AND t.price_cents=NEW.fee_minor AND t.currency='USD' AND NOT t.allow_transfers) THEN
    RAISE EXCEPTION 'La tarifa de inscripción cambió. Guárdala otra vez antes de abrir.'; END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER music_contest_open_fee_ready BEFORE UPDATE OF enabled ON music_contest
FOR EACH ROW EXECUTE FUNCTION music_contest_open_fee_ready();

-- Only paid applications can be shortlisted, and so only they reach the fan competition.
CREATE FUNCTION music_contest_open_shortlist_paid() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.shortlisted AND NOT OLD.shortlisted AND NOT music_contest_open_paid(NEW.entry) THEN
    RAISE EXCEPTION 'Falta el pago conciliado de la inscripción.'; END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER music_contest_open_shortlist_paid BEFORE UPDATE OF shortlisted ON music_contest_application
FOR EACH ROW EXECUTE FUNCTION music_contest_open_shortlist_paid();

-- The storefront binds a registration to the one live application of the buyer's checkout key.
-- Paid editions accept it until admission closes; open calls until applications close.
CREATE OR REPLACE FUNCTION music_contest_bind_checkout() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE candidate bigint;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM event_ticket_tier WHERE id=NEW.tier_id AND lower(code)='contest-registration') THEN
    RETURN NEW;
  END IF;
  SELECT e.id INTO candidate FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition
    WHERE c.tier=NEW.tier_id AND c.registration_event=NEW.event_id AND c.enabled
      AND e.checkout_key::text=NEW.create_idempotency_key AND NOT e.approved AND NOT e.withdrawn
      AND clock_timestamp()>=c.registration_starts
      AND clock_timestamp()<CASE WHEN c.format='open-call' THEN c.registration_ends ELSE c.opens_at END
      AND c.fee_minor=NEW.unit_price_minor AND c.fee_minor=NEW.net_face_value_minor AND NEW.quantity=1
      AND NEW.currency='USD' AND e.order_id IS NULL FOR UPDATE OF e;
  IF candidate IS NULL THEN RAISE EXCEPTION 'Inicia el pago desde tu candidatura vigente.'; END IF;
  UPDATE music_contest_entry SET order_id=NEW.order_id WHERE id=candidate;
  RETURN NEW;
END $$;

-- The applicant binds an order bought on another device, or starts a new one after a final failure.
-- A paid registration is never released: withdrawing keeps it, and applying again reuses it.
CREATE FUNCTION music_contest_open_pay(key text, actor_id bigint, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; e music_contest_entry; ref_order bigint;
BEGIN
  SELECT * INTO c FROM music_contest WHERE slug=key FOR SHARE;
  IF c.slug IS NULL OR c.format<>'open-call' OR c.fee_minor=0 THEN RAISE EXCEPTION 'Esta convocatoria no cobra inscripción.'; END IF;
  IF NOT c.enabled OR clock_timestamp()<c.registration_starts OR clock_timestamp()>=c.registration_ends THEN
    RAISE EXCEPTION 'La convocatoria está cerrada.'; END IF;
  SELECT * INTO e FROM music_contest_entry WHERE edition=key AND artist=actor_id FOR UPDATE;
  IF e.id IS NULL OR e.withdrawn THEN RAISE EXCEPTION 'No tienes una postulación vigente en esta edición.'; END IF;
  IF op='open-renew' THEN
    IF NOT EXISTS(SELECT 1 FROM music_contest_payment WHERE entry_id=e.id AND status IN ('failed','expired','cancelled','refunded')) THEN
      RAISE EXCEPTION 'Revisa el estado final de la orden anterior.'; END IF;
    UPDATE music_contest_entry SET checkout_key=gen_random_uuid(),order_id=NULL WHERE id=e.id;
  ELSIF op='open-receipt' THEN
    ref_order:=(body->>'orderId')::bigint;
    IF NOT EXISTS(SELECT 1 FROM event_ticket_checkout_runtime r
      WHERE r.order_id=ref_order AND r.event_id=c.registration_event AND r.tier_id=c.tier AND r.quantity=1
      AND r.currency='USD' AND r.unit_price_minor=c.fee_minor AND r.net_face_value_minor=c.fee_minor
      AND r.create_idempotency_key=e.checkout_key::text AND r.lookup_token_hash=encode(digest(body->>'token','sha256'),'hex')) THEN
      RAISE EXCEPTION 'Comprueba la orden y su clave de consulta.'; END IF;
    IF e.order_id IS NOT NULL AND e.order_id<>ref_order AND EXISTS
      (SELECT 1 FROM music_contest_payment WHERE entry_id=e.id AND status NOT IN ('expired','cancelled','failed','refunded'))
      THEN RAISE EXCEPTION 'La primera orden sigue vigente.'; END IF;
    UPDATE music_contest_entry SET order_id=ref_order WHERE id=e.id;
  ELSE RAISE EXCEPTION 'Operación desconocida.'; END IF;
  INSERT INTO music_contest_review(edition,actor,action,detail) VALUES(key,actor_id,op,jsonb_build_object('entry',e.id));
  RETURN jsonb_build_object('saved',true);
END $$;

CREATE OR REPLACE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op='identity-start' THEN RETURN fan_identity_start(actor_id); END IF;
  IF op IN ('fan-exclude','fan-include') THEN RETURN music_contest_open_exclude(key,actor_id,admin OR director,op,body); END IF;
  IF op LIKE 'jury-%' THEN RETURN music_contest_open_jury_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF op LIKE 'result-%' THEN RETURN music_contest_open_result_act(key,actor_id,director,op,body); END IF;
  IF op='open-fee' THEN RETURN music_contest_open_fee(key,actor_id,admin OR director,body); END IF;
  IF op IN ('open-receipt','open-renew') THEN RETURN music_contest_open_pay(key,actor_id,op,body); END IF;
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
