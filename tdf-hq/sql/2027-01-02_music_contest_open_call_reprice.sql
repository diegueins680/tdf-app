-- A free open call that is already open may start charging once, before applications close.
-- Direction approves the new terms and the registration tier in one step; applications received
-- before that step keep the free terms they accepted and count as paid.
-- Contract and bounded model: formal/contests/README.md (Registration fee).
CREATE TABLE music_contest_open_fee_exempt (
  entry bigint PRIMARY KEY REFERENCES music_contest_entry(id),
  edition text NOT NULL REFERENCES music_contest(slug),
  exempted_at timestamptz NOT NULL DEFAULT now()
);

CREATE OR REPLACE FUNCTION music_contest_open_paid(entry_id bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT c.fee_minor=0 OR EXISTS(SELECT 1 FROM music_contest_open_fee_exempt x WHERE x.entry=e.id)
    OR EXISTS(SELECT 1 FROM music_contest_payment p WHERE p.entry_id=e.id AND p.verified)
  FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition WHERE e.id=entry_id
$$;

-- Applications take the edition row FOR SHARE, so none is accepted halfway through this change.
CREATE FUNCTION music_contest_open_reprice(key text, actor_id bigint, director boolean, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; t event_ticket_tier; new_terms text; exempted integer;
BEGIN
  IF NOT director THEN RAISE EXCEPTION 'Decisión reservada a dirección.'; END IF;
  SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  IF c.slug IS NULL OR c.format<>'open-call' THEN RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  IF NOT c.enabled THEN RAISE EXCEPTION 'La convocatoria aún no está abierta: guarda la inscripción en el borrador.'; END IF;
  IF c.fee_minor>0 THEN RAISE EXCEPTION 'La convocatoria ya cobra inscripción.'; END IF;
  IF clock_timestamp()>=c.registration_ends THEN RAISE EXCEPTION 'El plazo de postulación ya terminó.'; END IF;
  new_terms:=trim(coalesce(body->>'terms',''));
  IF length(new_terms)<40 OR new_terms=c.terms THEN
    RAISE EXCEPTION 'Escribe las bases nuevas con la inscripción pagada.'; END IF;
  SELECT * INTO t FROM event_ticket_tier WHERE id=(body->>'tierId')::bigint;
  IF NOT FOUND OR EXISTS(SELECT 1 FROM event_ticket_tier WHERE event_id=t.event_id AND id<>t.id AND is_active)
    OR lower(t.code)<>'contest-registration' OR NOT t.is_active OR t.currency<>'USD' OR t.price_cents<=0 OR t.allow_transfers
    OR EXISTS(SELECT 1 FROM music_contest WHERE tier=t.id AND slug<>key) THEN
    RAISE EXCEPTION 'Se necesita una tarifa USD de inscripción sin transferencias, código contest-registration, única activa en su evento.'; END IF;
  INSERT INTO music_contest_open_fee_exempt(entry,edition)
    SELECT id,key FROM music_contest_entry WHERE edition=key ON CONFLICT DO NOTHING;
  GET DIAGNOSTICS exempted = ROW_COUNT;
  UPDATE music_contest SET fee_minor=t.price_cents,registration_event=t.event_id,tier=t.id,terms=new_terms WHERE slug=key;
  INSERT INTO music_contest_review(edition,actor,action,detail)
    VALUES(key,actor_id,'open-reprice',jsonb_build_object('tierId',t.id,'feeMinor',t.price_cents,'exempted',exempted,'terms',new_terms));
  RETURN jsonb_build_object('saved',true);
END $$;

-- The desk reads payment through the same rule as shortlisting, and marks free-terms applications.
CREATE OR REPLACE FUNCTION music_contest_open_desk(key text, actor_id bigint, staff boolean, director boolean)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('staff',staff,'director',director,
    'draftTerms',CASE WHEN staff THEN c.terms END,
    'applications',coalesce((SELECT jsonb_agg(jsonb_build_object(
      'id',e.id,'artist',e.artist,'mine',e.artist=actor_id,'name',p.display_name,'genre',e.genre,'song',e.song,'credits',e.credits,
      'media',e.media,'media_type',u.media_type,'withdrawn',e.withdrawn,
      'contactName',a.contact_name,'contactPhone',a.contact_phone,'city',a.city,'links',a.links,'lineup',a.lineup,
      'hasMinors',a.has_minors,'submittedAt',a.submitted_at,'updatedAt',a.updated_at,
      'paid',c.fee_minor=0 OR x.entry IS NOT NULL OR coalesce(pay.verified,false),'feeExempt',x.entry IS NOT NULL,
      'orderId',e.order_id,'payment',pay.status,
      'paymentFinal',coalesce(pay.status IN ('failed','expired','cancelled','refunded'),false))
      || CASE WHEN staff THEN jsonb_build_object('shortlisted',a.shortlisted,'reviewNote',a.review_note) ELSE '{}'::jsonb END
      ORDER BY e.id)
      FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id JOIN party p ON p.id=e.artist
      JOIN content_storage_upload u ON u.id=e.media LEFT JOIN music_contest_payment pay ON pay.entry_id=e.id
      LEFT JOIN music_contest_open_fee_exempt x ON x.entry=e.id
      WHERE e.edition=key AND (staff OR e.artist=actor_id)),'[]'::jsonb))
  FROM music_contest c JOIN music_contest_open_call o ON o.edition=c.slug WHERE c.slug=key
$$;

CREATE OR REPLACE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op='identity-start' THEN RETURN fan_identity_start(actor_id); END IF;
  IF op IN ('fan-exclude','fan-include') THEN RETURN music_contest_open_exclude(key,actor_id,admin OR director,op,body); END IF;
  IF op LIKE 'jury-%' THEN RETURN music_contest_open_jury_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF op LIKE 'result-%' THEN RETURN music_contest_open_result_act(key,actor_id,director,op,body); END IF;
  IF op='open-fee' THEN RETURN music_contest_open_fee(key,actor_id,admin OR director,body); END IF;
  IF op='open-reprice' THEN RETURN music_contest_open_reprice(key,actor_id,director,body); END IF;
  IF op IN ('open-receipt','open-renew') THEN RETURN music_contest_open_pay(key,actor_id,op,body); END IF;
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
