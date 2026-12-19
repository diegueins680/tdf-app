-- Event planning extends the event, storage, ticket inventory and finance ledgers.
CREATE TABLE event_production_edition (
  slug text PRIMARY KEY CHECK (slug ~ '^[a-z0-9][a-z0-9-]{1,79}$'),
  event_id bigint NOT NULL UNIQUE REFERENCES social_event(id),
  venue text NOT NULL, festival_day date NOT NULL,
  capacity integer NOT NULL CHECK (capacity BETWEEN 0 AND 1000000),
  crew integer NOT NULL CHECK (crew>=0), invitations integer NOT NULL CHECK (invitations>=0),
  ticket_minor integer NOT NULL DEFAULT 0 CHECK(ticket_minor>=0),
  contest boolean NOT NULL DEFAULT false, CHECK(crew+invitations<=capacity)
);
CREATE TABLE event_production_assignment (
  edition text NOT NULL REFERENCES event_production_edition, actor bigint NOT NULL REFERENCES party(id),
  role text NOT NULL CHECK(role IN ('production','finance','jury')), PRIMARY KEY(edition,actor,role)
);
CREATE TABLE event_production_cost (
  line_id bigint PRIMARY KEY REFERENCES event_budget_line(id), qty integer NOT NULL CHECK(qty BETWEEN 0 AND 1000000),
  unit_minor integer NOT NULL CHECK(unit_minor>=0)
);
CREATE TABLE event_production_scenario (
  edition text NOT NULL REFERENCES event_production_edition, name text NOT NULL CHECK(length(trim(name)) BETWEEN 1 AND 90),
  tickets integer NOT NULL CHECK(tickets BETWEEN 0 AND 1000000), applications integer NOT NULL CHECK(applications BETWEEN 0 AND 100000),
  sponsor_minor integer NOT NULL CHECK(sponsor_minor>=0), barter_minor integer NOT NULL CHECK(barter_minor>=0),
  early_qty integer NOT NULL CHECK(early_qty>=0), general_qty integer NOT NULL CHECK(general_qty>=0),
  early_minor integer NOT NULL CHECK(early_minor>=0), general_minor integer NOT NULL CHECK(general_minor>=0), last_minor integer NOT NULL CHECK(last_minor>=0),
  registration_minor integer NOT NULL CHECK(registration_minor>=0), cost_per_head integer NOT NULL CHECK(cost_per_head>=0),
  fee_bps integer NOT NULL CHECK(fee_bps BETWEEN 0 AND 10000), contingency_bps integer NOT NULL CHECK(contingency_bps BETWEEN 0 AND 10000),
  PRIMARY KEY(edition,name)
);
CREATE TABLE event_production_sponsor (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY, edition text NOT NULL REFERENCES event_production_edition,
  name text NOT NULL CHECK(length(trim(name)) BETWEEN 1 AND 180), cash_minor bigint NOT NULL CHECK(cash_minor BETWEEN 0 AND 100000000000),
  kind_minor bigint NOT NULL CHECK(kind_minor BETWEEN 0 AND 100000000000), signed boolean NOT NULL DEFAULT false,
  agreement uuid REFERENCES content_storage_upload, UNIQUE(edition,name)
);
CREATE TABLE event_production_credit (
  edition text NOT NULL REFERENCES event_production_edition, ref text NOT NULL CHECK(length(trim(ref)) BETWEEN 1 AND 120),
  sponsor bigint NOT NULL REFERENCES event_production_sponsor, ledger bigint NOT NULL UNIQUE REFERENCES event_finance_entry(id),
  PRIMARY KEY(edition,ref)
);
-- Posted sponsorships keep the accounting identity accepted against the contract.
-- An operator can void one and post its correction under a fresh reference.
CREATE FUNCTION event_production_protect_credit() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF EXISTS (SELECT 1 FROM event_production_credit WHERE ledger=OLD.id) AND
     (ROW(NEW.event_id,NEW.amount_cents,NEW.currency,NEW.direction,NEW.source,NEW.category,NEW.external_ref)
      IS DISTINCT FROM ROW(OLD.event_id,OLD.amount_cents,OLD.currency,OLD.direction,OLD.source,OLD.category,OLD.external_ref)
      OR (NEW.status IS DISTINCT FROM OLD.status AND NOT (OLD.status='posted' AND NEW.status='void'))) THEN
    RAISE EXCEPTION USING ERRCODE='PT409', MESSAGE='Void the sponsorship credit before recording a correction under a new reference';
  END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER event_production_protect_credit BEFORE UPDATE OF event_id,amount_cents,currency,direction,source,category,external_ref,status
  ON event_finance_entry FOR EACH ROW EXECUTE FUNCTION event_production_protect_credit();

CREATE TABLE event_production_item (
  edition text NOT NULL REFERENCES event_production_edition, code text NOT NULL CHECK(length(trim(code)) BETWEEN 1 AND 120),
  kind text NOT NULL CHECK(kind IN ('task','stage','risk','campaign','history','deliverable','rights','terms','jury')),
  title text NOT NULL CHECK(length(trim(title)) BETWEEN 1 AND 240), detail text NOT NULL CHECK(length(detail)<=80000),
  responsible text NOT NULL DEFAULT '', day_offset integer NOT NULL DEFAULT 0 CHECK(abs(day_offset)<=3660),
  done boolean NOT NULL DEFAULT false, source text, asset uuid REFERENCES content_storage_upload,
  candidate bigint REFERENCES music_contest_entry(id), version integer NOT NULL DEFAULT 1, PRIMARY KEY(edition,code)
);
CREATE TABLE event_production_change (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY, edition text NOT NULL REFERENCES event_production_edition,
  actor bigint REFERENCES party(id), action text NOT NULL, previous jsonb, current_value jsonb, at timestamptz NOT NULL DEFAULT clock_timestamp()
);

CREATE FUNCTION event_production_new(k text, title text, venue text, festival_day date, has_contest boolean, organizer bigint)
RETURNS bigint LANGUAGE plpgsql AS $$
DECLARE event_key bigint; plan_id uuid;
BEGIN
  IF length(trim(title)) NOT BETWEEN 1 AND 180 OR length(trim(venue)) NOT BETWEEN 1 AND 180 THEN RAISE EXCEPTION 'Revisa el nombre y el recinto.'; END IF;
  SELECT s.id INTO STRICT plan_id FROM workflow_state s JOIN workflow_definition w ON w.id=s.workflow_id
    WHERE w.code='social-event-lifecycle' AND s.code='planning' AND s.active AND w.active;
  INSERT INTO social_event(organizer_party_id,title,start_time,capacity,timezone,metadata,workflow_state_id,event_type_id)
  VALUES(organizer::text,title,festival_day::timestamp AT TIME ZONE 'America/Guayaquil',0,'America/Guayaquil','{"isPublic":false,"currency":"USD"}',plan_id,
    (SELECT id FROM event_type WHERE code='concert')) RETURNING id INTO event_key;
  INSERT INTO event_production_edition VALUES(k,event_key,venue,festival_day,0,0,0,0,has_contest);
  RETURN event_key;
END $$;

SELECT event_production_new('spacetrip-2027','SpaceTrip','Domo del Pululahua','2027-07-17',true,NULL);
UPDATE event_production_edition SET capacity=500,crew=50,invitations=20 WHERE slug='spacetrip-2027';
UPDATE social_event SET capacity=430 WHERE id=(SELECT event_id FROM event_production_edition WHERE slug='spacetrip-2027');

CREATE FUNCTION event_production_desk(k text, actor_id bigint, admin boolean, director boolean)
RETURNS jsonb LANGUAGE sql STABLE AS $$
 WITH grants AS (
   SELECT admin OR director OR EXISTS(SELECT 1 FROM event_production_assignment WHERE edition=k AND actor=actor_id AND role='finance') AS finance,
          admin OR director OR EXISTS(SELECT 1 FROM event_production_assignment WHERE edition=k AND actor=actor_id AND role='production') AS production,
          EXISTS(SELECT 1 FROM event_production_assignment WHERE edition=k AND actor=actor_id AND role='jury') AS jury
 ), budget AS (
   SELECT l.id,l.code,l.name,l.line_type,l.planned_cents,c.qty,c.unit_minor FROM event_budget_line l
   JOIN event_production_edition e ON e.event_id=l.event_id LEFT JOIN event_production_cost c ON c.line_id=l.id WHERE e.slug=k
 ), sponsors AS (
   SELECT s.*,coalesce((SELECT sum(f.amount_cents) FROM event_production_credit c JOIN event_finance_entry f ON f.id=c.ledger
     WHERE c.edition=k AND c.sponsor=s.id AND f.status='posted'),0) AS received FROM event_production_sponsor s WHERE s.edition=k
 )
 SELECT jsonb_build_object('edition',to_jsonb(e)||jsonb_build_object('title',se.title,'sellable',se.capacity),
   'finance',g.finance,'production',g.production,'direction',director,'jury',g.jury,
   'budget',CASE WHEN g.finance OR g.production THEN coalesce((SELECT jsonb_agg(to_jsonb(b) ORDER BY b.code) FROM budget b),'[]') ELSE '[]'::jsonb END,
   'scenarios',CASE WHEN g.finance THEN coalesce((SELECT jsonb_agg(to_jsonb(v) ORDER BY v.name) FROM event_production_scenario v WHERE v.edition=k),'[]') ELSE '[]'::jsonb END,
   -- Same actual balance as the event finance summary: posted manual entries,
   -- captured ticket checkouts net of completed refunds, and legacy ticket orders.
   'cashMinor',CASE WHEN g.finance THEN (SELECT coalesce(sum(CASE direction WHEN 'income' THEN amount_cents ELSE -amount_cents END),0)
      FROM event_finance_entry f WHERE f.event_id=e.event_id AND f.status='posted' AND f.currency='USD')
    + (SELECT coalesce(sum(s.paid_minor-s.refunded_minor),0) FROM event_ticket_checkout_runtime r
      JOIN commerce_checkout_session s ON s.id=r.checkout_id WHERE r.event_id=e.event_id AND s.paid_minor>0 AND s.currency='USD')
    + (SELECT coalesce(sum(CASE o.status WHEN 'paid' THEN o.amount_cents ELSE -o.amount_cents END),0) FROM event_ticket_order o
      WHERE o.event_id=e.event_id AND o.status IN ('paid','refunded') AND o.currency='USD' AND NOT EXISTS(SELECT 1
        FROM event_ticket_checkout_runtime r JOIN commerce_checkout_session s ON s.id=r.checkout_id
        WHERE r.order_id=o.id AND r.event_id=e.event_id AND s.paid_minor>0)) END,
   'sponsors',CASE WHEN g.finance THEN coalesce((SELECT jsonb_agg(to_jsonb(s) ORDER BY s.name) FROM sponsors s),'[]') ELSE '[]'::jsonb END,
   'items',coalesce((SELECT jsonb_agg(to_jsonb(i)||jsonb_build_object('due',e.festival_day+i.day_offset) ORDER BY i.day_offset,i.code)
    FROM event_production_item i WHERE i.edition=k AND ((g.production OR g.finance) OR
      (g.jury AND i.kind='jury' AND i.responsible=actor_id::text))),'[]'),
   'audit',CASE WHEN g.production OR g.finance THEN coalesce((SELECT jsonb_agg(to_jsonb(a) ORDER BY a.id DESC) FROM
      (SELECT id,actor,action,at FROM event_production_change WHERE edition=k ORDER BY id DESC LIMIT 100) a),'[]') ELSE '[]'::jsonb END)
 FROM event_production_edition e JOIN social_event se ON se.id=e.event_id CROSS JOIN grants g
 WHERE e.slug=k AND (g.finance OR g.production OR g.jury)
$$;

CREATE FUNCTION event_production_act(k text, actor_id bigint, admin boolean, director boolean, op text, b jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE e event_production_edition; origin event_production_edition; project bigint; sold bigint; available integer;
  fin boolean; prod boolean; juror boolean; item event_production_item; oldrow jsonb; afterrow jsonb;
  sp event_production_sponsor; receipt event_production_credit; posted bigint; qty integer; amount bigint; unit integer;
  doc uuid; target bigint; slug text; code text; kind text;
BEGIN
  SELECT * INTO e FROM event_production_edition WHERE event_production_edition.slug=k FOR UPDATE;
  -- Qualify similarly named variables explicitly in SQL predicates.
  IF op='studio-create' THEN
    IF NOT admin AND NOT director AND NOT EXISTS(SELECT 1 FROM event_production_assignment a WHERE a.edition=k AND a.actor=actor_id AND a.role='production') THEN RAISE EXCEPTION 'Se requiere producción de la edición de origen.'; END IF;
    slug:=b->>'slug';
    project:=event_production_new(slug,b->>'title',b->>'venue',(b->>'date')::date,coalesce((b->>'contest')::boolean,false),actor_id);
    INSERT INTO event_production_assignment VALUES(slug,actor_id,'production');
    IF k IS DISTINCT FROM slug AND (b->>'copyBudget'='true' OR b->>'copyTasks'='true') THEN
      IF e.slug IS NULL THEN RAISE EXCEPTION 'Selecciona una edición de origen.'; END IF;
      IF b->>'copyBudget'='true' THEN
        INSERT INTO event_production_scenario SELECT slug,v.name,v.tickets,v.applications,v.sponsor_minor,v.barter_minor,v.early_qty,v.general_qty,v.early_minor,v.general_minor,
          v.last_minor,v.registration_minor,v.cost_per_head,v.fee_bps,v.contingency_bps FROM event_production_scenario v WHERE v.edition=k;
        INSERT INTO event_budget_line(event_id,code,name,line_type,category,planned_cents) SELECT project,l.code,l.name,l.line_type,l.category,l.planned_cents FROM event_budget_line l WHERE l.event_id=e.event_id;
        INSERT INTO event_production_cost SELECT dest.id,src.qty,src.unit_minor FROM event_production_cost src JOIN event_budget_line l ON l.id=src.line_id
          JOIN event_budget_line dest ON dest.event_id=project AND dest.code=l.code WHERE l.event_id=e.event_id;
      END IF;
      IF b->>'copyTasks'='true' THEN
        INSERT INTO event_production_item(edition,code,kind,title,detail,day_offset)
          SELECT slug,i.code,i.kind,i.title,'',i.day_offset FROM event_production_item i WHERE i.edition=k AND i.kind IN ('task','stage','risk','campaign');
      END IF;
    END IF;
    INSERT INTO event_production_change(edition,actor,action,current_value) VALUES(slug,actor_id,op,jsonb_build_object('source',k));
    RETURN jsonb_build_object('saved',true,'edition',slug);
  END IF;
  IF e.slug IS NULL THEN RAISE EXCEPTION 'Edición de producción inexistente.'; END IF;
  fin:=admin OR director OR EXISTS(SELECT 1 FROM event_production_assignment a WHERE a.edition=k AND a.actor=actor_id AND a.role='finance');
  prod:=admin OR director OR EXISTS(SELECT 1 FROM event_production_assignment a WHERE a.edition=k AND a.actor=actor_id AND a.role='production');
  juror:=EXISTS(SELECT 1 FROM event_production_assignment a WHERE a.edition=k AND a.actor=actor_id AND a.role='jury');
  IF op='studio-grant' THEN
    IF NOT director THEN RAISE EXCEPTION 'Se requiere aprobación de dirección.'; END IF;
    IF coalesce((b->>'active')::boolean,true) THEN
      INSERT INTO event_production_assignment VALUES(k,(b->>'party')::bigint,b->>'role') ON CONFLICT DO NOTHING;
    ELSE
      DELETE FROM event_production_assignment a WHERE a.edition=k AND a.actor=(b->>'party')::bigint AND a.role=b->>'role';
    END IF;
    afterrow:=b;
  ELSIF op='studio-capacity' THEN
    IF NOT prod THEN RAISE EXCEPTION 'Se requiere producción.'; END IF;
    PERFORM 1 FROM social_event WHERE id=e.event_id FOR UPDATE;
    SELECT coalesce(sum(quantity_sold),0) INTO sold FROM event_ticket_tier WHERE event_id=e.event_id;
    available:=(b->>'capacity')::integer-(b->>'crew')::integer-(b->>'invitations')::integer;
    IF available<sold THEN RAISE EXCEPTION 'Los cupos comprometidos superan la capacidad disponible.'; END IF;
    oldrow:=to_jsonb(e);
    UPDATE event_production_edition SET capacity=(b->>'capacity')::integer,crew=(b->>'crew')::integer,invitations=(b->>'invitations')::integer,
      ticket_minor=(b->>'ticketMinor')::integer WHERE event_id=e.event_id RETURNING to_jsonb(event_production_edition.*) INTO afterrow;
    UPDATE social_event SET capacity=available,updated_at=now() WHERE id=e.event_id;
  ELSIF op='studio-budget' THEN
    IF NOT (fin OR prod) THEN RAISE EXCEPTION 'Se requiere producción o finanzas.'; END IF;
    qty:=(b->>'qty')::integer;unit:=(b->>'unitMinor')::integer;
    IF coalesce(b->>'type','') NOT IN ('income','expense') OR length(trim(coalesce(b->>'code',''))) NOT BETWEEN 1 AND 90 OR length(trim(coalesce(b->>'name',''))) NOT BETWEEN 1 AND 240 THEN RAISE EXCEPTION 'Revisa el rubro.'; END IF;
    SELECT to_jsonb(l) INTO oldrow FROM event_budget_line l WHERE l.event_id=e.event_id AND l.code=b->>'code';
    INSERT INTO event_budget_line(event_id,code,name,line_type,category,planned_cents) VALUES(e.event_id,b->>'code',b->>'name',b->>'type','production',qty::bigint*unit)
    ON CONFLICT ON CONSTRAINT unique_event_budget_line_code DO UPDATE SET name=excluded.name,line_type=excluded.line_type,planned_cents=excluded.planned_cents,updated_at=now() RETURNING id INTO target;
    INSERT INTO event_production_cost VALUES(target,qty,unit) ON CONFLICT(line_id) DO UPDATE SET qty=excluded.qty,unit_minor=excluded.unit_minor;
    afterrow:=b;
  ELSIF op='studio-scenario' THEN
    IF NOT fin THEN RAISE EXCEPTION 'Se requiere finanzas.'; END IF;
    SELECT to_jsonb(v) INTO oldrow FROM event_production_scenario v WHERE v.edition=k AND v.name=b->>'name';
    INSERT INTO event_production_scenario VALUES(k,b->>'name',(b->>'tickets')::integer,(b->>'applications')::integer,
      (b->>'sponsor_minor')::integer,(b->>'barter_minor')::integer,(b->>'early_qty')::integer,(b->>'general_qty')::integer,
      (b->>'early_minor')::integer,(b->>'general_minor')::integer,(b->>'last_minor')::integer,(b->>'registration_minor')::integer,
      (b->>'cost_per_head')::integer,(b->>'fee_bps')::integer,(b->>'contingency_bps')::integer)
    ON CONFLICT(edition,name) DO UPDATE SET tickets=excluded.tickets,applications=excluded.applications,sponsor_minor=excluded.sponsor_minor,barter_minor=excluded.barter_minor,
      early_qty=excluded.early_qty,general_qty=excluded.general_qty,early_minor=excluded.early_minor,general_minor=excluded.general_minor,last_minor=excluded.last_minor,
      registration_minor=excluded.registration_minor,cost_per_head=excluded.cost_per_head,fee_bps=excluded.fee_bps,contingency_bps=excluded.contingency_bps
    RETURNING to_jsonb(event_production_scenario.*) INTO afterrow;
  ELSIF op='studio-sponsor' THEN
    IF NOT fin THEN RAISE EXCEPTION 'Se requiere finanzas.'; END IF;
    SELECT * INTO sp FROM event_production_sponsor s WHERE s.edition=k AND s.name=b->>'name';
    IF sp.signed THEN RAISE EXCEPTION 'El compromiso firmado está cerrado.'; END IF;
    oldrow:=to_jsonb(sp);
    INSERT INTO event_production_sponsor(edition,name,cash_minor,kind_minor) VALUES(k,b->>'name',(b->>'cashMinor')::bigint,(b->>'kindMinor')::bigint)
    ON CONFLICT(edition,name) DO UPDATE SET cash_minor=excluded.cash_minor,kind_minor=excluded.kind_minor RETURNING to_jsonb(event_production_sponsor.*) INTO afterrow;
  ELSIF op IN ('studio-sign','studio-credit') THEN
    IF NOT fin THEN RAISE EXCEPTION 'Se requiere finanzas.'; END IF;
    SELECT * INTO sp FROM event_production_sponsor s WHERE s.edition=k AND s.id=(b->>'sponsor')::bigint FOR UPDATE;
    IF NOT FOUND THEN RAISE EXCEPTION 'Auspicio ajeno o inexistente.'; END IF;
    IF op='studio-sign' THEN
      doc:=(b->>'asset')::uuid;
      IF sp.signed AND sp.agreement=doc THEN RETURN '{"saved":true}'; END IF;
      -- Hold the file until this commits, so a concurrent deletion sees the contract or makes it unavailable here.
      PERFORM 1 FROM content_storage_upload WHERE id=doc AND owner_party_id=actor_id AND visibility='private' AND destination='tdf' AND status='completed' AND deleted_at IS NULL FOR SHARE;
      IF NOT FOUND OR sp.signed THEN RAISE EXCEPTION 'Adjunta el contrato privado firmado.'; END IF;
      UPDATE event_production_sponsor SET signed=true,agreement=doc WHERE id=sp.id;
    ELSE
      amount:=(b->>'minor')::bigint;
      SELECT * INTO receipt FROM event_production_credit c WHERE c.edition=k AND c.ref=b->>'ref';
      IF FOUND THEN
        IF receipt.sponsor=sp.id AND (SELECT amount_cents FROM event_finance_entry WHERE id=receipt.ledger AND status='posted')=amount THEN RETURN '{"saved":true}'; END IF;
        RAISE EXCEPTION 'La referencia ya corresponde a otro abono.';
      END IF;
      SELECT coalesce(sum(l.amount_cents),0) INTO posted FROM event_production_credit c JOIN event_finance_entry l ON l.id=c.ledger WHERE c.sponsor=sp.id AND l.status='posted';
      IF NOT sp.signed OR amount IS NULL OR amount<=0 OR posted+amount>sp.cash_minor THEN RAISE EXCEPTION 'El abono requiere contrato y saldo suficiente.'; END IF;
      INSERT INTO event_finance_entry(event_id,direction,source,category,concept,amount_cents,currency,status,external_ref,occurred_at,recorded_by_party_id)
        VALUES(e.event_id,'income','manual','sponsorship',sp.name,amount,'USD','posted',b->>'ref',now(),actor_id::text) RETURNING id INTO target;
      INSERT INTO event_production_credit VALUES(k,b->>'ref',sp.id,target);
    END IF;
    afterrow:=b;
  ELSIF op='studio-item' THEN
    code:=b->>'code';kind:=b->>'kind';doc:=nullif(b->>'asset','')::uuid;
    SELECT * INTO item FROM event_production_item i WHERE i.edition=k AND i.code=b->>'code';
    IF item.kind IS NOT NULL AND item.kind<>kind THEN RAISE EXCEPTION 'El código ya tiene otro tipo.'; END IF;
    IF kind IN ('rights','terms') AND NOT director THEN RAISE EXCEPTION 'Se requiere aprobación de dirección.'; END IF;
    IF kind='jury' AND NOT director AND NOT coalesce(juror AND item.responsible=actor_id::text AND b->>'responsible'=actor_id::text AND item.candidate=(b->>'candidate')::bigint,false) THEN RAISE EXCEPTION 'Se requiere asignación personal de jurado.'; END IF;
    IF NOT (prod OR fin OR director OR (juror AND kind='jury')) THEN RAISE EXCEPTION 'Se requiere acceso a esta edición.'; END IF;
    IF doc IS NOT NULL AND (item.asset IS DISTINCT FROM doc OR item.asset IS NULL) THEN
      PERFORM 1 FROM content_storage_upload WHERE id=doc AND owner_party_id=actor_id AND destination='tdf' AND visibility='private' AND status='completed' AND deleted_at IS NULL FOR SHARE;
      IF NOT FOUND THEN RAISE EXCEPTION 'Se necesita un archivo privado de tu cuenta.'; END IF;
    END IF;
    target:=nullif(b->>'candidate','')::bigint;
    IF target IS NOT NULL AND NOT EXISTS(SELECT 1 FROM music_contest_entry WHERE id=target AND edition=k) THEN RAISE EXCEPTION 'Candidatura ajena a la edición.'; END IF;
    IF kind='rights' AND (target IS NULL OR doc IS NULL OR length(trim(coalesce(b->>'detail','')))<10) THEN RAISE EXCEPTION 'Se necesitan candidatura, autorización adjunta y usos concedidos.'; END IF;
    IF coalesce(item.version,0)<>coalesce((b->>'version')::integer,0) THEN RAISE EXCEPTION 'El registro cambió; recarga su última versión.'; END IF;
    oldrow:=to_jsonb(item);
    INSERT INTO event_production_item(edition,code,kind,title,detail,responsible,day_offset,done,source,asset,candidate)
    VALUES(k,code,kind,b->>'title',coalesce(b->>'detail',''),coalesce(b->>'responsible',''),coalesce((b->>'offset')::integer,0),
      coalesce((b->>'done')::boolean,false),b->>'source',doc,target)
    ON CONFLICT ON CONSTRAINT event_production_item_pkey DO UPDATE SET title=excluded.title,detail=excluded.detail,responsible=excluded.responsible,day_offset=excluded.day_offset,
      done=excluded.done,source=excluded.source,asset=excluded.asset,candidate=excluded.candidate,version=event_production_item.version+1
      RETURNING to_jsonb(event_production_item.*) INTO afterrow;
  ELSE RAISE EXCEPTION 'Operación de producción desconocida.';
  END IF;
  INSERT INTO event_production_change(edition,actor,action,previous,current_value) VALUES(k,actor_id,op,oldrow,afterrow);
  RETURN '{"saved":true}';
END $$;

-- Publish a native Records session and link it to the adjudicated entry atomically.
CREATE TABLE event_production_premiere (
  entry bigint PRIMARY KEY REFERENCES music_contest_entry, session_id uuid NOT NULL UNIQUE REFERENCES recording_session,
  audio_id uuid NOT NULL REFERENCES content_storage_upload, video_id uuid NOT NULL REFERENCES content_storage_upload,
  songs jsonb NOT NULL, credits text NOT NULL, rights_code text NOT NULL, rights_version integer NOT NULL
);
CREATE FUNCTION event_production_premiere_save(k text, actor_id bigint, b jsonb) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE candidate music_contest_entry; rights event_production_item; saved event_production_premiere;
  collection editorial_collection; master content_storage_upload; source jsonb; sources jsonb:='[]'; kind text;
  suffix text; catalog_id_value uuid; state_id uuid; session_type uuid; resource uuid; provider uuid; session_key uuid;
  titles jsonb:=b->'songs'; credits_value text:=trim(b->>'credits'); canonical text; title_value text;
BEGIN
  SELECT * INTO candidate FROM music_contest_entry WHERE edition=k AND id=(b->>'entry')::bigint FOR UPDATE;
  IF NOT FOUND THEN RAISE EXCEPTION 'Selecciona una candidatura de esta edición.'; END IF;
  IF NOT EXISTS(SELECT 1 FROM music_contest_winner WHERE entry=candidate.id) THEN RAISE EXCEPTION 'Primero confirma el ganador.'; END IF;
  SELECT i.* INTO rights FROM event_production_item i JOIN content_storage_upload u ON u.id=i.asset
    WHERE i.edition=k AND i.kind='rights' AND i.candidate=candidate.id AND i.done AND u.status='completed' AND u.deleted_at IS NULL ORDER BY i.code LIMIT 1;
  IF NOT FOUND THEN RAISE EXCEPTION 'Falta la autorización vigente de esta candidatura.'; END IF;
  IF jsonb_typeof(titles) IS DISTINCT FROM 'array' OR jsonb_array_length(titles) NOT BETWEEN 4 AND 5
    OR EXISTS(SELECT 1 FROM jsonb_array_elements(titles) t WHERE jsonb_typeof(t)<>'string' OR length(trim(t#>>'{}')) NOT BETWEEN 1 AND 180)
    OR coalesce(length(credits_value),0) NOT BETWEEN 4 AND 2000 THEN RAISE EXCEPTION 'Registra cuatro o cinco temas y sus créditos.'; END IF;
  SELECT * INTO saved FROM event_production_premiere WHERE entry=candidate.id;
  IF FOUND THEN
    IF saved.audio_id=(b->>'audio')::uuid AND saved.video_id=(b->>'video')::uuid AND saved.songs=titles AND saved.credits=credits_value THEN
      RETURN jsonb_build_object('saved',true,'session',saved.session_id);
    END IF;
    RAISE EXCEPTION 'La sesión ya tiene una versión publicada.';
  END IF;
  FOREACH kind IN ARRAY ARRAY['audio','video'] LOOP
    SELECT * INTO master FROM content_storage_upload WHERE id=(b->>kind)::uuid AND owner_party_id=actor_id
      AND destination='tdf' AND status='completed' AND deleted_at IS NULL AND visibility='public' AND media_type LIKE kind||'/%' FOR SHARE;
    IF NOT FOUND THEN RAISE EXCEPTION 'Se necesita audio y video de la cuenta responsable.'; END IF;
    suffix:=CASE master.media_type WHEN 'audio/wav' THEN 'wav' WHEN 'audio/x-wav' THEN 'wav' WHEN 'audio/mpeg' THEN 'mp3'
      WHEN 'audio/mp3' THEN 'mp3' WHEN 'audio/ogg' THEN 'ogg' WHEN 'audio/flac' THEN 'flac' WHEN 'audio/mp4' THEN 'm4a'
      WHEN 'audio/x-m4a' THEN 'm4a' WHEN 'video/mp4' THEN 'mp4' WHEN 'video/webm' THEN 'webm' END;
    IF suffix IS NULL THEN RAISE EXCEPTION 'Formato de máster no admitido.'; END IF;
    canonical:='https://api.tdfrecords.net/assets/serve/content/'||master.id||'.'||suffix;
    source:=jsonb_build_object('mediaType',master.media_type,'url',canonical);
    sources:=sources||jsonb_build_array(source);
  END LOOP;
  SELECT c.id,s.id INTO STRICT catalog_id_value,state_id FROM catalog_definition c JOIN workflow_state s ON s.workflow_id=c.workflow_id
    WHERE c.code='records-sessions' AND c.active AND s.code='published' AND s.active;
  SELECT * INTO STRICT collection FROM editorial_collection WHERE code='tdf-records-sessions' AND active AND workflow_state_id=state_id;
  SELECT id INTO STRICT session_type FROM recording_session_type WHERE code='recording' AND active;
  INSERT INTO external_provider(code,name_es,name_en,provider_kind,public_metadata)
    VALUES('tdf','TDF Records','TDF Records','streaming-platform',true) ON CONFLICT(code) DO NOTHING;
  SELECT id INTO STRICT provider FROM external_provider WHERE code='tdf' AND active;
  SELECT e.title||' · '||p.display_name INTO title_value FROM social_event e JOIN event_production_edition edition ON edition.event_id=e.id
    JOIN party p ON p.id=candidate.artist WHERE edition.slug=k;
  INSERT INTO recording_session(catalog_id,code,session_type_id,title_es,title_en,description_es,description_en,workflow_state_id,published_revision,created_by,approved_by)
    VALUES(catalog_id_value,'event-session-'||candidate.id,session_type,title_value,title_value,credits_value,credits_value,state_id,1,actor_id,actor_id) RETURNING id INTO session_key;
  INSERT INTO collection_session(collection_id,session_id,sort_order) VALUES(collection.id,session_key,0);
  INSERT INTO record_external_resource(provider_id,external_code,resource_kind,canonical_url,availability,provider_metadata)
    VALUES(provider,'event-session-'||candidate.id,'video',canonical,'available',jsonb_build_object('tdfNative',jsonb_build_object(
      'artistPartyIds',jsonb_build_array(candidate.artist),'state','ready','sources',sources,'songs',titles,'credits',credits_value,
      'contest',jsonb_build_object('edition',k,'entry',candidate.id)))) RETURNING id INTO resource;
  INSERT INTO session_external_resource(session_id,resource_id,relation_kind,primary_resource) VALUES(session_key,resource,'primary-video',true);
  INSERT INTO event_production_premiere VALUES(candidate.id,session_key,(b->>'audio')::uuid,(b->>'video')::uuid,titles,credits_value,rights.code,rights.version);
  PERFORM music_contest_act(k,actor_id,true,'publish',jsonb_build_object('entry',candidate.id,'path','/records?session='||session_key));
  RETURN jsonb_build_object('saved',true,'session',session_key);
END $$;

CREATE FUNCTION event_production_contest_act(k text, actor_id bigint, admin boolean, director boolean, op text, b jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE edition event_production_edition; producer boolean;
BEGIN
  SELECT * INTO edition FROM event_production_edition WHERE slug=k FOR UPDATE;
  producer:=admin OR director OR EXISTS(SELECT 1 FROM event_production_assignment WHERE actor=actor_id AND role='production' AND event_production_assignment.edition=k);
  IF op IN ('configure','winner') AND NOT director THEN RAISE EXCEPTION 'Decisión reservada a dirección.'; END IF;
  IF op='configure' AND (edition.slug IS NULL OR NOT edition.contest OR NOT EXISTS(SELECT 1 FROM event_production_item i WHERE i.edition=k AND i.kind='terms' AND i.done AND i.detail=b->>'terms')) THEN
    RAISE EXCEPTION 'Se requiere una edición con concurso y la versión aprobada de estas bases.';
  END IF;
  IF op='winner' AND NOT EXISTS(SELECT 1 FROM music_contest_observation o WHERE o.edition=k AND o.resolution IS NULL)
     AND 1<(SELECT count(*) FROM music_contest_ranking r WHERE r.edition=k AND r.position=1 AND r.genre=(SELECT entry.genre FROM music_contest_entry entry WHERE entry.edition=k AND entry.id=(b->>'entry')::bigint))
     AND NOT EXISTS(SELECT 1 FROM event_production_item i JOIN event_production_assignment a ON a.edition=i.edition AND a.actor::text=i.responsible AND a.role='jury'
        JOIN event_production_change h ON h.edition=i.edition AND h.actor=a.actor AND h.action='studio-item' AND h.current_value->>'code'=i.code
          AND (h.current_value->>'version')::integer=i.version
        WHERE i.edition=k AND i.kind='jury' AND i.candidate=(b->>'entry')::bigint AND i.done AND length(trim(i.detail))>=4) THEN
    RAISE EXCEPTION 'En empate se requiere un acta final del jurado asignado a la candidatura.';
  END IF;
  IF op='publish' THEN
    IF NOT producer THEN RAISE EXCEPTION 'Se requiere producción de esta edición.'; END IF;
    RETURN event_production_premiere_save(k,actor_id,b);
  END IF;
  RETURN music_contest_act(k,actor_id,producer,op,b);
END $$;

CREATE FUNCTION event_production_file_shared(file_id uuid, viewer bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS (SELECT 1 FROM event_production_sponsor s JOIN event_production_assignment a ON a.edition=s.edition
      WHERE s.agreement=file_id AND a.actor=viewer AND a.role='finance')
    OR EXISTS (SELECT 1 FROM event_production_item i JOIN event_production_assignment a ON a.edition=i.edition
      WHERE i.asset=file_id AND a.actor=viewer AND (a.role IN ('production','finance') OR
        (a.role='jury' AND i.kind='jury' AND i.responsible=viewer::text)))
$$;
CREATE FUNCTION event_production_file_bound(file_id uuid) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM event_production_premiere WHERE audio_id=file_id OR video_id=file_id)
    OR EXISTS(SELECT 1 FROM event_production_sponsor WHERE agreement=file_id)
    OR EXISTS(SELECT 1 FROM event_production_item WHERE asset=file_id)
    OR EXISTS(SELECT 1 FROM event_production_change WHERE previous->>'asset'=file_id::text OR current_value->>'asset'=file_id::text)
$$;

CREATE TABLE event_production_import (
  edition text NOT NULL REFERENCES event_production_edition, digest text NOT NULL CHECK(digest ~ '^[0-9a-f]{64}$'),
  imported_by bigint NOT NULL REFERENCES party(id), imported_at timestamptz NOT NULL DEFAULT now(), rows integer NOT NULL,
  PRIMARY KEY(edition,digest)
);
CREATE FUNCTION event_production_import_kit(k text, actor_id bigint, admin boolean, director boolean, b jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE row jsonb; n integer; existing event_production_edition;
BEGIN
  IF NOT director THEN RAISE EXCEPTION 'La importación integral requiere dirección.'; END IF;
  SELECT * INTO STRICT existing FROM event_production_edition WHERE slug=k FOR UPDATE;
  n:=jsonb_array_length(b->'rows');
  IF n IS NULL OR n NOT BETWEEN 1 AND 1500 THEN RAISE EXCEPTION 'Kit sin registros válidos.'; END IF;
  INSERT INTO event_production_import VALUES(k,b->>'digest',actor_id,clock_timestamp(),n) ON CONFLICT DO NOTHING;
  IF NOT FOUND THEN RETURN '{"saved":true,"alreadyImported":true}'; END IF;
  FOR row IN SELECT value FROM jsonb_array_elements(b->'rows') LOOP
    IF row->>'op'='studio-scenario' THEN
      IF EXISTS(SELECT 1 FROM event_production_scenario x WHERE x.edition=k AND x.name=row->>'name') THEN RAISE EXCEPTION 'El escenario ya existe.'; END IF;
    ELSIF row->>'op'='studio-budget' THEN
      IF EXISTS(SELECT 1 FROM event_budget_line WHERE event_id=existing.event_id AND code=row->>'code') THEN RAISE EXCEPTION 'El rubro importado ya existe; conserva su versión.'; END IF;
    ELSIF row->>'op'='studio-item' THEN
      IF row->>'kind' NOT IN ('history','stage','task','risk','campaign','deliverable','terms') OR coalesce((row->>'done')::boolean,false) OR (row->>'version') IS NOT NULL THEN
        RAISE EXCEPTION 'El kit solo admite registros nuevos en preparación.'; END IF;
    ELSE RAISE EXCEPTION 'Operación de importación desconocida.'; END IF;
    PERFORM event_production_act(k,actor_id,admin,director,row->>'op',row);
  END LOOP;
  RETURN jsonb_build_object('saved',true,'rows',n);
END $$;
