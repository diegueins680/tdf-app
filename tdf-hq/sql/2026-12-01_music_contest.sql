-- Reusable music competitions. Admission uses a dedicated registration event/tier.
CREATE TABLE music_contest (
  slug text PRIMARY KEY CHECK (slug ~ '^[a-z0-9][a-z0-9-]{1,79}$'),
  title text NOT NULL CHECK (length(trim(title)) BETWEEN 1 AND 160),
  venue text NOT NULL, show_date date NOT NULL,
  genres text[] NOT NULL CHECK (cardinality(genres) BETWEEN 1 AND 32),
  registration_starts timestamptz NOT NULL, registration_ends timestamptz NOT NULL,
  opens_at timestamptz NOT NULL, closes_at timestamptz NOT NULL,
  registration_event bigint REFERENCES social_event(id),
  tier bigint UNIQUE REFERENCES event_ticket_tier(id),
  fee_minor integer NOT NULL CHECK (fee_minor > 0),
  terms text NOT NULL DEFAULT '', enabled boolean NOT NULL DEFAULT false,
  CHECK (registration_starts < registration_ends AND registration_ends <= opens_at AND opens_at < closes_at), CHECK (NOT enabled OR
    (registration_event IS NOT NULL AND tier IS NOT NULL AND length(trim(terms)) >= 40))
);
INSERT INTO music_contest(slug,title,venue,show_date,genres,registration_starts,registration_ends,opens_at,closes_at,fee_minor)
VALUES ('spacetrip-2027','SpaceTrip','Domo del Pululahua','2027-07-17',
 ARRAY['rock','pop','hip-hop','pasillo','electronic'],'2027-05-03 09:00-05','2027-05-24 20:00-05','2027-06-01 12:00-05','2027-06-20 20:00-05',1500);

CREATE TABLE music_contest_entry (
  id bigserial PRIMARY KEY, edition text NOT NULL REFERENCES music_contest(slug),
  artist bigint NOT NULL REFERENCES party(id), genre text NOT NULL,
  song text NOT NULL CHECK (length(trim(song)) BETWEEN 1 AND 160),
  media uuid NOT NULL REFERENCES content_storage_upload(id), credits text NOT NULL CHECK(length(trim(credits)) BETWEEN 1 AND 2000),
  members bigint[] NOT NULL, accepted_terms text NOT NULL, accepted_at timestamptz NOT NULL DEFAULT now(),
  checkout_key uuid NOT NULL UNIQUE DEFAULT gen_random_uuid(),
  order_id bigint UNIQUE REFERENCES event_ticket_order(id), approved boolean NOT NULL DEFAULT false, withdrawn boolean NOT NULL DEFAULT false,
  premiered_at timestamptz, session_path text CHECK (session_path ~ '^/records\?(session|recording)=[a-zA-Z0-9-]+$'),
  UNIQUE (edition,artist)
);
CREATE INDEX music_contest_artist_lookup ON music_contest_entry(artist,edition) WHERE approved;
CREATE TABLE music_contest_fan (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), fan bigint NOT NULL REFERENCES party(id),
  retained boolean NOT NULL DEFAULT true, returned boolean NOT NULL DEFAULT false, listened boolean NOT NULL DEFAULT false,
  prior boolean NOT NULL, following boolean NOT NULL, PRIMARY KEY(entry,fan)
);
CREATE TABLE music_contest_reaction (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), fan bigint NOT NULL REFERENCES party(id),
  PRIMARY KEY(entry,fan)
);
CREATE TABLE music_contest_observation (
  id bigserial PRIMARY KEY, edition text NOT NULL REFERENCES music_contest(slug),
  actor bigint NOT NULL REFERENCES party(id), reason text NOT NULL CHECK(length(trim(reason)) BETWEEN 1 AND 1200),
  resolution text, created_at timestamptz NOT NULL DEFAULT now()
);
CREATE TABLE music_contest_exclusion (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), fan bigint NOT NULL REFERENCES party(id),
  PRIMARY KEY(entry,fan)
);
CREATE TABLE music_contest_review (
  id bigserial PRIMARY KEY, edition text NOT NULL REFERENCES music_contest(slug),
  actor bigint NOT NULL REFERENCES party(id), action text NOT NULL, detail jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT now()
);
CREATE TABLE music_contest_winner (
  edition text NOT NULL REFERENCES music_contest(slug), genre text NOT NULL,
  entry bigint NOT NULL UNIQUE REFERENCES music_contest_entry(id), reason text NOT NULL,
  snapshot jsonb NOT NULL, PRIMARY KEY(edition,genre)
);

-- Keep opening membership current until the common start. After the cutoff
-- no ordinary follow/unfollow can change a contest score, even if reviewed later.
CREATE FUNCTION music_contest_track_follow() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE change_time timestamptz; target bigint; supporter bigint; active boolean;
BEGIN
  active := TG_OP='INSERT';
  IF active THEN target:=NEW.artist_party_id; supporter:=NEW.fan_party_id;
  ELSE target:=OLD.artist_party_id; supporter:=OLD.fan_party_id; END IF;
  change_time:=clock_timestamp();
  INSERT INTO music_contest_fan(entry,fan,prior,following)
  SELECT e.id,supporter, CASE WHEN change_time<c.opens_at THEN active ELSE NOT active END,active
    FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition
    WHERE e.artist=target AND e.approved AND c.enabled AND change_time<c.closes_at
  ON CONFLICT(entry,fan) DO UPDATE SET following=excluded.following,
    prior=CASE WHEN change_time<(SELECT c.opens_at FROM music_contest_entry e
      JOIN music_contest c ON c.slug=e.edition WHERE e.id=excluded.entry)
      THEN excluded.following ELSE music_contest_fan.prior END;
  -- Only the qualified closing cohort is tracked after the vote. Freeze it
  -- again at the end of local calendar day festival + 30.
  UPDATE music_contest_fan f SET retained=active FROM music_contest_entry e
    JOIN music_contest c ON c.slug=e.edition WHERE f.entry=e.id AND e.artist=target
    AND f.fan=supporter AND f.following AND NOT f.prior AND c.enabled AND e.approved
    AND change_time>=c.closes_at AND change_time<((c.show_date+31)::timestamp AT TIME ZONE 'America/Guayaquil');
  RETURN NULL;
END $$;
CREATE TRIGGER music_contest_follow_change AFTER INSERT OR DELETE ON fan_follow
FOR EACH ROW EXECUTE FUNCTION music_contest_track_follow();

CREATE VIEW music_contest_scores AS
SELECT e.id,e.edition,e.artist,e.genre,e.song,e.media,e.credits,e.session_path,
 p.display_name AS artist_name,u.media_type,
 (SELECT count(*) FROM music_contest_fan f WHERE f.entry=e.id AND f.following AND NOT f.prior
   AND NOT (f.fan=ANY(e.members)) AND NOT EXISTS
   (SELECT 1 FROM music_contest_exclusion x WHERE x.entry=e.id AND x.fan=f.fan)) AS fans,
 (SELECT count(*) FROM music_contest_reaction r WHERE r.entry=e.id AND NOT (r.fan=ANY(e.members))
   AND NOT EXISTS (SELECT 1 FROM music_contest_exclusion x WHERE x.entry=e.id AND x.fan=r.fan)) AS reactions
FROM music_contest_entry e JOIN party p ON p.id=e.artist JOIN content_storage_upload u ON u.id=e.media
WHERE e.approved AND NOT e.withdrawn;

CREATE VIEW music_contest_ranking AS SELECT s.*, 3*fans+reactions AS points,
 dense_rank() OVER (PARTITION BY edition,genre ORDER BY 3*fans+reactions DESC,fans DESC) AS position
 FROM music_contest_scores s;

CREATE FUNCTION music_contest_page(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
 SELECT jsonb_build_object('title',c.title,'venue',c.venue,'showDate',c.show_date,'genres',c.genres,
 'registrationStarts',c.registration_starts,'registrationEnds',c.registration_ends,'opens',c.opens_at,'closes',c.closes_at,'asOf',statement_timestamp(),'feeMinor',c.fee_minor,
 'eventId',CASE WHEN c.enabled THEN c.registration_event END,'tierId',CASE WHEN c.enabled THEN c.tier END,
 'terms',c.terms,'phase',CASE WHEN NOT c.enabled THEN 'draft' WHEN now()<c.registration_starts THEN 'upcoming' WHEN now()<c.registration_ends THEN 'registration' WHEN now()<c.opens_at THEN 'admission'
 WHEN now()<c.closes_at THEN 'voting' ELSE 'closed' END,
 'ranking',coalesce((SELECT jsonb_agg(to_jsonb(r) - 'edition' || jsonb_build_object('winner',w.entry IS NOT NULL,
 'reason',w.reason) ORDER BY r.genre,r.position,r.id)
 FROM music_contest_ranking r LEFT JOIN music_contest_winner w ON w.entry=r.id
 WHERE r.edition=c.slug AND now()>=c.opens_at),'[]'::jsonb))
 FROM music_contest c WHERE c.slug=key
$$;

CREATE VIEW music_contest_payment AS SELECT e.id AS entry_id, r.order_id, s.status,
 (s.status='paid' AND s.paid_minor=s.total_minor AND s.refunded_minor=0 AND o.status='paid'
  AND r.quantity=1 AND r.unit_price_minor=c.fee_minor AND r.net_face_value_minor=c.fee_minor
  AND r.currency='USD' AND r.tier_id=c.tier AND r.event_id=c.registration_event) AS verified
 FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition
 JOIN event_ticket_checkout_runtime r ON r.order_id=e.order_id
 JOIN event_ticket_order o ON o.id=e.order_id JOIN commerce_checkout_session s ON s.id=r.checkout_id;

CREATE FUNCTION music_contest_desk(key text,actor_id bigint,staff boolean) RETURNS jsonb LANGUAGE sql STABLE AS $$
 SELECT jsonb_build_object('entries',coalesce((SELECT jsonb_agg(jsonb_build_object(
 'id',e.id,'artist',e.artist,'name',p.display_name,'song',e.song,'genre',e.genre,'credits',e.credits,
 'media',e.media,'media_type',u.media_type,'checkoutKey',CASE WHEN actor_id=e.artist THEN e.checkout_key END,'members',e.members,'orderId',e.order_id,
 'payment',pay.status,'verified',coalesce(pay.verified,false),'approved',e.approved) ORDER BY e.id)
 FROM music_contest_entry e JOIN party p ON p.id=e.artist JOIN content_storage_upload u ON u.id=e.media
 LEFT JOIN music_contest_payment pay ON pay.entry_id=e.id WHERE e.edition=key AND (staff OR e.artist=actor_id)),'[]'::jsonb),
 'supported',coalesce((SELECT jsonb_agg(r.entry) FROM music_contest_reaction r JOIN music_contest_entry e
 ON e.id=r.entry WHERE e.edition=key AND r.fan=actor_id),'[]'::jsonb),
 'cohorts',CASE WHEN staff THEN (SELECT coalesce(jsonb_agg(to_jsonb(q)),'[]'::jsonb) FROM (
 SELECT e.id,e.song,count(f.fan) AS acquired,
 CASE WHEN now()>=((c.show_date+31)::timestamp AT TIME ZONE 'America/Guayaquil') THEN count(f.fan) FILTER (WHERE retained) END AS retained,
 CASE WHEN e.premiered_at IS NOT NULL THEN count(f.fan) FILTER (WHERE returned) END AS returned,
 CASE WHEN e.premiered_at IS NOT NULL THEN count(f.fan) FILTER (WHERE listened) END AS listened
 FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition LEFT JOIN music_contest_fan f
 ON f.entry=e.id AND NOT f.prior AND f.following AND NOT (f.fan=ANY(e.members))
 AND NOT EXISTS(SELECT 1 FROM music_contest_exclusion x WHERE x.entry=e.id AND x.fan=f.fan)
 WHERE e.edition=key AND e.approved AND now()>=c.closes_at GROUP BY e.id,c.show_date) q) ELSE '[]'::jsonb END,
 'observations',coalesce((SELECT jsonb_agg(to_jsonb(o) ORDER BY o.id) FROM music_contest_observation o
 WHERE o.edition=key AND (staff OR o.actor=actor_id)),'[]'::jsonb))
$$;

CREATE FUNCTION music_contest_act(key text, actor_id bigint, staff boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; e music_contest_entry; t event_ticket_tier; member_ids bigint[];
  ref_order bigint; target bigint; detail text; entries jsonb; receipt_id bigint;
  labels text[]; cutoff timestamptz; checked_at timestamptz;
BEGIN
  IF op IN ('configure','approve','exclude','restore','withdraw','resolve','winner','publish') AND NOT staff THEN
    RAISE EXCEPTION 'Se requiere gestión del concurso.'; END IF;
  IF op IN ('approve','winner') THEN LOCK TABLE fan_follow IN SHARE MODE; END IF;
  SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  IF op='configure' THEN
    IF c.enabled OR key !~ '^[a-z0-9][a-z0-9-]{1,79}$' THEN RAISE EXCEPTION 'La edición está bloqueada o el identificador es inválido.'; END IF;
    SELECT array_agg(DISTINCT value) INTO labels FROM jsonb_array_elements_text(body->'genres');
    IF labels IS NULL OR EXISTS(SELECT 1 FROM unnest(labels) l WHERE NOT EXISTS
      (SELECT 1 FROM genre WHERE code=l AND active)) THEN RAISE EXCEPTION 'Revisa los géneros activos.'; END IF;
    SELECT * INTO t FROM event_ticket_tier WHERE id=(body->>'tierId')::bigint;
    IF NOT FOUND OR EXISTS(SELECT 1 FROM event_ticket_tier WHERE event_id=t.event_id AND id<>t.id AND is_active) OR lower(t.code)<>'contest-registration' OR NOT t.is_active OR t.currency<>'USD'
      OR t.event_id IS DISTINCT FROM (body->>'eventId')::bigint OR t.price_cents<=0 OR t.allow_transfers THEN
      RAISE EXCEPTION 'Se necesita una tarifa USD de inscripción sin transferencias, código contest-registration.'; END IF;
    IF (body->>'registrationEnds')::timestamptz<=clock_timestamp() OR (body->>'opens')::timestamptz<=clock_timestamp() OR (body->>'showDate')::date <
      (((body->>'closes')::timestamptz + interval '48 hours') AT TIME ZONE 'America/Guayaquil')::date THEN
      RAISE EXCEPTION 'Revisa las fechas y el plazo de observación.'; END IF;
    INSERT INTO music_contest(slug,title,venue,show_date,genres,registration_starts,registration_ends,opens_at,closes_at,registration_event,tier,fee_minor,terms,enabled)
    VALUES(key,body->>'title',body->>'venue',(body->>'showDate')::date,labels,(body->>'registrationStarts')::timestamptz,(body->>'registrationEnds')::timestamptz,(body->>'opens')::timestamptz,
      (body->>'closes')::timestamptz,t.event_id,t.id,t.price_cents,body->>'terms',true)
    ON CONFLICT(slug) DO UPDATE SET title=excluded.title,venue=excluded.venue,show_date=excluded.show_date,genres=excluded.genres,
      registration_starts=excluded.registration_starts,registration_ends=excluded.registration_ends,opens_at=excluded.opens_at,closes_at=excluded.closes_at,registration_event=excluded.registration_event,tier=excluded.tier,
      fee_minor=excluded.fee_minor,terms=excluded.terms,enabled=true WHERE NOT music_contest.enabled;
    IF NOT FOUND THEN RAISE EXCEPTION 'Otra persona ya abrió esta edición.'; END IF;
  ELSE
    IF c.slug IS NULL OR NOT c.enabled THEN RAISE EXCEPTION 'La edición todavía no está abierta.'; END IF;
    checked_at:=clock_timestamp();
    IF op IN ('apply','receipt','renew','approve') AND checked_at>=c.opens_at THEN RAISE EXCEPTION 'Terminó la inscripción.'; END IF;
    IF op='apply' AND (checked_at<c.registration_starts OR checked_at>=c.registration_ends AND NOT EXISTS (SELECT 1 FROM music_contest_entry WHERE edition=key AND artist=actor_id)) THEN RAISE EXCEPTION 'La convocatoria está cerrada.'; END IF;
    IF op='apply' THEN
      IF (body->>'terms') IS DISTINCT FROM c.terms OR (body->>'consent') IS DISTINCT FROM 'true'
        OR NOT coalesce((body->>'genre')=ANY(c.genres),false)
        OR NOT EXISTS (SELECT 1 FROM artist_profile WHERE artist_party_id=actor_id) THEN
        RAISE EXCEPTION 'Activa tu perfil artístico, elige una categoría y acepta las bases vigentes.'; END IF;
      -- FOR SHARE holds the upload until the entry commits, so a concurrent deletion
      -- waits and then sees the entry that references it.
      PERFORM 1 FROM content_storage_upload u WHERE u.id=(body->>'media')::uuid
        AND u.owner_party_id=actor_id AND u.visibility='public' AND u.destination='tdf' AND u.status='completed'
        AND u.deleted_at IS NULL AND (u.media_type LIKE 'audio/%' OR u.media_type LIKE 'video/%') FOR SHARE;
      IF NOT FOUND THEN RAISE EXCEPTION 'Selecciona audio o video público de tu cuenta TDF.'; END IF;
      SELECT array_agg(DISTINCT n ORDER BY n) INTO member_ids FROM
        (SELECT actor_id AS n UNION ALL SELECT value::bigint FROM jsonb_array_elements_text(body->'members')) m;
      IF cardinality(member_ids)>100 OR EXISTS (SELECT 1 FROM unnest(member_ids) n WHERE NOT EXISTS
        (SELECT 1 FROM party WHERE id=n)) THEN RAISE EXCEPTION 'Revisa los identificadores de los integrantes.'; END IF;
      INSERT INTO music_contest_entry(edition,artist,genre,song,media,credits,members,accepted_terms)
      VALUES(key,actor_id,body->>'genre',trim(body->>'song'),(body->>'media')::uuid,trim(body->>'credits'),member_ids,c.terms)
      ON CONFLICT(edition,artist) DO UPDATE SET genre=excluded.genre,song=excluded.song,media=excluded.media,
        credits=excluded.credits,members=excluded.members,accepted_terms=excluded.accepted_terms,accepted_at=now()
        WHERE NOT music_contest_entry.approved;
      IF NOT FOUND THEN RAISE EXCEPTION 'La candidatura ya fue aprobada.'; END IF;
    ELSIF op='resolve' THEN
      IF length(trim(coalesce(body->>'reason',''))) NOT BETWEEN 4 AND 1200 THEN RAISE EXCEPTION 'Fundamenta la resolución.'; END IF;
      UPDATE music_contest_observation SET resolution=body->>'reason' WHERE edition=key AND id=(body->>'observation')::bigint AND resolution IS NULL;
      IF NOT FOUND THEN RAISE EXCEPTION 'Folio inexistente o resuelto.'; END IF;
    ELSIF op='observe' THEN
      IF checked_at<c.opens_at OR checked_at>=c.closes_at+interval '48 hours' THEN RAISE EXCEPTION 'Observaciones fuera de plazo.'; END IF;
      INSERT INTO music_contest_observation(edition,actor,reason) VALUES(key,actor_id,body->>'reason');
    ELSE
      SELECT * INTO e FROM music_contest_entry WHERE edition=key AND id=(body->>'entry')::bigint FOR UPDATE;
      IF e.id IS NULL THEN RAISE EXCEPTION 'Candidatura no encontrada.'; END IF;
      IF op='renew' THEN
        IF actor_id<>e.artist OR e.approved OR NOT EXISTS (SELECT 1 FROM music_contest_payment
          WHERE entry_id=e.id AND status IN ('failed','expired','cancelled','refunded')) THEN
          RAISE EXCEPTION 'Revisa el estado final de la orden anterior.'; END IF;
        UPDATE music_contest_entry SET checkout_key=gen_random_uuid(),order_id=NULL WHERE id=e.id;
      ELSIF op='receipt' THEN
        ref_order:=(body->>'orderId')::bigint;
        IF e.artist<>actor_id OR e.approved OR NOT EXISTS(SELECT 1 FROM event_ticket_checkout_runtime r
          WHERE r.order_id=ref_order AND r.event_id=c.registration_event AND r.tier_id=c.tier AND r.quantity=1
          AND r.currency='USD' AND r.unit_price_minor=c.fee_minor AND r.net_face_value_minor=c.fee_minor
          AND r.create_idempotency_key=e.checkout_key::text AND r.lookup_token_hash=encode(digest(body->>'token','sha256'),'hex')) THEN
          RAISE EXCEPTION 'Comprueba la orden y su clave de consulta.'; END IF;
        IF e.order_id IS NOT NULL AND e.order_id<>ref_order AND EXISTS
          (SELECT 1 FROM music_contest_payment WHERE entry_id=e.id AND status NOT IN ('expired','cancelled','failed','refunded'))
          THEN RAISE EXCEPTION 'La primera orden sigue vigente.'; END IF;
        UPDATE music_contest_entry SET order_id=ref_order WHERE id=e.id;
      ELSIF op='approve' THEN
        IF NOT EXISTS(SELECT 1 FROM music_contest_payment WHERE entry_id=e.id AND verified) THEN RAISE EXCEPTION 'Falta el pago conciliado.'; END IF;
        IF NOT e.approved THEN
          UPDATE music_contest_entry SET approved=true WHERE id=e.id;
          INSERT INTO music_contest_fan(entry,fan,prior,following)
            SELECT e.id,fan_party_id,true,true FROM fan_follow WHERE artist_party_id=e.artist;
        END IF;
      ELSIF op='react' THEN
        IF NOT e.approved OR e.withdrawn OR checked_at<c.opens_at OR checked_at>=c.closes_at OR actor_id=ANY(e.members) THEN
          RAISE EXCEPTION 'Apoyo fuera de plazo o no elegible.'; END IF;
        IF body->'active'='true'::jsonb THEN INSERT INTO music_contest_reaction VALUES(e.id,actor_id) ON CONFLICT DO NOTHING;
        ELSIF body->'active'='false'::jsonb THEN DELETE FROM music_contest_reaction WHERE entry=e.id AND fan=actor_id;
        ELSE RAISE EXCEPTION 'Indica el estado de apoyo.'; END IF;
      ELSIF op IN ('exclude','restore') THEN
        IF NOT e.approved OR EXISTS(SELECT 1 FROM music_contest_winner WHERE edition=key AND genre=e.genre)
          THEN RAISE EXCEPTION 'La categoría no admite correcciones.'; END IF;
        target:=(body->>'fan')::bigint;
        IF length(trim(coalesce(body->>'reason',''))) NOT BETWEEN 4 AND 1200 OR NOT
          (EXISTS(SELECT 1 FROM music_contest_reaction WHERE entry=e.id AND fan=target) OR
           EXISTS(SELECT 1 FROM music_contest_fan WHERE entry=e.id AND fan=target))
          THEN RAISE EXCEPTION 'Falta identificar el apoyo y documentar la revisión.'; END IF;
        IF op='exclude' THEN INSERT INTO music_contest_exclusion VALUES(e.id,target) ON CONFLICT DO NOTHING;
        ELSE DELETE FROM music_contest_exclusion WHERE entry=e.id AND fan=target; END IF;
      ELSIF op='withdraw' THEN
        IF EXISTS(SELECT 1 FROM music_contest_winner WHERE edition=key AND genre=e.genre) OR length(trim(coalesce(body->>'reason',''))) NOT BETWEEN 4 AND 1200 THEN RAISE EXCEPTION 'Revisa el fundamento y el estado de la categoría.'; END IF;
        UPDATE music_contest_entry SET withdrawn=true WHERE id=e.id;
      ELSIF op='winner' THEN
        IF EXISTS(SELECT 1 FROM music_contest_observation WHERE edition=key AND resolution IS NULL) THEN RAISE EXCEPTION 'Resuelve las observaciones pendientes.'; END IF;
        IF checked_at<c.closes_at+interval '48 hours' OR NOT EXISTS (SELECT 1 FROM music_contest_ranking
          WHERE id=e.id AND position=1) OR NOT EXISTS(SELECT 1 FROM music_contest_payment WHERE entry_id=e.id AND verified)
          OR length(trim(coalesce(body->>'reason',''))) NOT BETWEEN 4 AND 1200 THEN
          RAISE EXCEPTION 'Verifica plazo, pago, primer lugar y fundamento del jurado.'; END IF;
        SELECT jsonb_agg(jsonb_build_object('entry',id,'fans',fans,'reactions',reactions,'points',points,'position',position)
          ORDER BY position,id) INTO entries FROM music_contest_ranking WHERE edition=key AND genre=e.genre;
        INSERT INTO music_contest_winner VALUES(key,e.genre,e.id,body->>'reason',entries);
      ELSIF op IN ('visit','listen') THEN
        IF e.premiered_at IS NOT NULL AND checked_at>=e.premiered_at AND checked_at<e.premiered_at+interval '7 days' THEN
          UPDATE music_contest_fan SET returned=true,listened=(listened OR op='listen')
          WHERE entry=e.id AND fan=actor_id AND following AND NOT prior AND NOT (actor_id=ANY(e.members));
        END IF;
      ELSIF op='publish' THEN
        IF NOT EXISTS(SELECT 1 FROM music_contest_winner WHERE entry=e.id) THEN RAISE EXCEPTION 'Primero confirma el ganador.'; END IF;
        IF coalesce(body->>'path','') !~ '^/records[?](session|recording)=[a-zA-Z0-9-]+$' THEN RAISE EXCEPTION 'Selecciona una publicación TDF válida.'; END IF;
        UPDATE music_contest_entry SET session_path=body->>'path',premiered_at=coalesce(premiered_at,checked_at) WHERE id=e.id;
      ELSE RAISE EXCEPTION 'Operación desconocida.'; END IF;
    END IF;
  END IF;
  IF op IN ('configure','approve','exclude','restore','withdraw','resolve','winner','publish') THEN
    INSERT INTO music_contest_review(edition,actor,action,detail) VALUES(key,actor_id,op,body-'token');
  END IF;
  RETURN jsonb_build_object('saved',true);
END $$;


-- The ordinary storefront still processes money. Bind its reservation atomically
-- to the one authenticated application before the gateway can collect funds.
CREATE FUNCTION music_contest_bind_checkout() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE candidate bigint;
BEGIN
  IF NOT EXISTS(SELECT 1 FROM event_ticket_tier WHERE id=NEW.tier_id AND lower(code)='contest-registration') THEN
    RETURN NEW;
  END IF;
  SELECT e.id INTO candidate FROM music_contest_entry e JOIN music_contest c ON c.slug=e.edition
    WHERE c.tier=NEW.tier_id AND c.registration_event=NEW.event_id AND c.enabled
      AND e.checkout_key::text=NEW.create_idempotency_key AND NOT e.approved AND NOT e.withdrawn
      AND clock_timestamp()>=c.registration_starts AND clock_timestamp()<c.opens_at
      AND c.fee_minor=NEW.unit_price_minor AND c.fee_minor=NEW.net_face_value_minor AND NEW.quantity=1
      AND NEW.currency='USD' AND e.order_id IS NULL FOR UPDATE OF e;
  IF candidate IS NULL THEN RAISE EXCEPTION 'Inicia el pago desde tu candidatura vigente.'; END IF;
  UPDATE music_contest_entry SET order_id=NEW.order_id WHERE id=candidate;
  RETURN NEW;
END $$;
CREATE TRIGGER music_contest_bind_registration AFTER INSERT ON event_ticket_checkout_runtime
FOR EACH ROW EXECUTE FUNCTION music_contest_bind_checkout();
