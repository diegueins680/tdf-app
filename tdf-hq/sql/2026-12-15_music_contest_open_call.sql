-- Free open-call editions beside the paid ones. Paid editions keep their functions and rules.
-- Contract and bounded model: formal/contests/README.md.
DO $$ DECLARE r record; BEGIN
  FOR r IN SELECT conname FROM pg_constraint WHERE conrelid='music_contest'::regclass AND contype='c'
    AND (pg_get_constraintdef(oid) ~ 'fee_minor' OR pg_get_constraintdef(oid) ~ 'cardinality\(genres\)' OR pg_get_constraintdef(oid) ~ 'registration_event')
  LOOP EXECUTE format('ALTER TABLE music_contest DROP CONSTRAINT %I', r.conname); END LOOP;
END $$;
ALTER TABLE music_contest
  ADD COLUMN format text NOT NULL DEFAULT 'paid-support',
  ADD CONSTRAINT music_contest_format CHECK (
    (format='paid-support' AND fee_minor>0 AND cardinality(genres) BETWEEN 1 AND 32
      AND (NOT enabled OR (registration_event IS NOT NULL AND tier IS NOT NULL)))
    OR (format='open-call' AND fee_minor=0 AND cardinality(genres)=0 AND registration_event IS NULL AND tier IS NULL)),
  ADD CONSTRAINT music_contest_open_terms CHECK (NOT enabled OR length(trim(terms))>=40);

CREATE TABLE music_contest_open_call (
  edition text PRIMARY KEY REFERENCES music_contest(slug),
  recording_starts date NOT NULL, recording_ends date NOT NULL,
  finalist_limit integer NOT NULL CHECK (finalist_limit BETWEEN 1 AND 50),
  opened_by bigint REFERENCES party(id), opened_at timestamptz,
  CHECK (recording_starts<=recording_ends), CHECK ((opened_by IS NULL)=(opened_at IS NULL))
);

-- Contact details are visible to the applicant and the organizers only.
CREATE TABLE music_contest_application (
  entry bigint PRIMARY KEY REFERENCES music_contest_entry(id),
  contact_name text NOT NULL CHECK (length(trim(contact_name)) BETWEEN 2 AND 160),
  contact_phone text NOT NULL CHECK (contact_phone ~ '^[+]?[0-9][0-9 ()-]{6,19}$'),
  city text NOT NULL CHECK (length(trim(city)) BETWEEN 2 AND 120),
  links text[] NOT NULL CHECK (cardinality(links)<=5),
  lineup text[] NOT NULL CHECK (cardinality(lineup) BETWEEN 1 AND 30),
  has_minors boolean NOT NULL, guardian_consent boolean NOT NULL,
  is_adult boolean NOT NULL CHECK (is_adult),
  is_original boolean NOT NULL CHECK (is_original),
  is_available boolean NOT NULL CHECK (is_available),
  covers_travel boolean NOT NULL CHECK (covers_travel),
  submitted_at timestamptz NOT NULL DEFAULT now(), updated_at timestamptz NOT NULL DEFAULT now(),
  shortlisted boolean NOT NULL DEFAULT false, review_note text NOT NULL DEFAULT '' CHECK (length(review_note)<=1200),
  CHECK (NOT has_minors OR guardian_consent)
);

INSERT INTO music_contest(slug,title,venue,show_date,genres,registration_starts,registration_ends,opens_at,closes_at,fee_minor,format)
VALUES ('batalla-de-bandas-2027','Batalla de Bandas','Estudios de TDF Records','2027-02-11','{}',
  '2026-12-16 00:00-05','2027-02-01 00:00-05','2027-02-03 00:00-05','2027-02-08 00:00-05',0,'open-call');
INSERT INTO music_contest_open_call(edition,recording_starts,recording_ends,finalist_limit)
VALUES ('batalla-de-bandas-2027','2027-02-15','2027-02-21',10);

-- Whether any of these people sits on, or has accepted a seat in, the edition's jury.
-- The jury migration (2026-12-18) replaces this placeholder with the real check.
CREATE FUNCTION music_contest_open_jury_holds(key text, people bigint[]) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT false
$$;

-- Unapproved terms stay private; applicants are never listed here.
CREATE FUNCTION music_contest_public(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT CASE WHEN o.edition IS NULL THEN music_contest_page(key) ELSE
    music_contest_page(key) || jsonb_build_object('ranking','[]'::jsonb,
      'terms',CASE WHEN c.enabled THEN c.terms ELSE '' END,
      'openCall',jsonb_build_object('announcement',c.show_date,'recordingStarts',o.recording_starts,
        'recordingEnds',o.recording_ends,'finalistLimit',o.finalist_limit)) END
  FROM music_contest c LEFT JOIN music_contest_open_call o ON o.edition=c.slug WHERE c.slug=key
$$;

CREATE FUNCTION music_contest_open_desk(key text, actor_id bigint, staff boolean, director boolean)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('staff',staff,'director',director,
    'draftTerms',CASE WHEN staff THEN c.terms END,
    'applications',coalesce((SELECT jsonb_agg(jsonb_build_object(
      'id',e.id,'artist',e.artist,'mine',e.artist=actor_id,'name',p.display_name,'genre',e.genre,'song',e.song,'credits',e.credits,
      'media',e.media,'media_type',u.media_type,'withdrawn',e.withdrawn,
      'contactName',a.contact_name,'contactPhone',a.contact_phone,'city',a.city,'links',a.links,'lineup',a.lineup,
      'hasMinors',a.has_minors,'submittedAt',a.submitted_at,'updatedAt',a.updated_at)
      || CASE WHEN staff THEN jsonb_build_object('shortlisted',a.shortlisted,'reviewNote',a.review_note) ELSE '{}'::jsonb END
      ORDER BY e.id)
      FROM music_contest_entry e JOIN music_contest_application a ON a.entry=e.id JOIN party p ON p.id=e.artist
      JOIN content_storage_upload u ON u.id=e.media
      WHERE e.edition=key AND (staff OR e.artist=actor_id)),'[]'::jsonb))
  FROM music_contest c JOIN music_contest_open_call o ON o.edition=c.slug WHERE c.slug=key
$$;

CREATE FUNCTION music_contest_open_act(key text, actor_id bigint, staff boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; call music_contest_open_call; e music_contest_entry; checked_at timestamptz; reason text;
  links text[]; lineup text[]; was_listed boolean; member_ids bigint[];
BEGIN
  IF op IN ('open-save','open-publish','open-review') THEN
    IF NOT staff THEN RAISE EXCEPTION 'Se requiere gestión del concurso.'; END IF;
    SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  ELSIF op IN ('open-apply','open-withdraw') THEN
    -- Applications run in parallel; opening and shortlisting wait for them.
    SELECT * INTO c FROM music_contest WHERE slug=key FOR SHARE;
  ELSE RAISE EXCEPTION 'Operación desconocida.'; END IF;
  SELECT * INTO call FROM music_contest_open_call WHERE edition=key;
  IF call.edition IS NULL THEN RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  checked_at:=clock_timestamp();

  IF op='open-save' THEN
    IF c.enabled THEN RAISE EXCEPTION 'La convocatoria ya está abierta y sus bases no cambian.'; END IF;
    UPDATE music_contest SET terms=trim(coalesce(body->>'terms','')) WHERE slug=key;
  ELSIF op='open-publish' THEN
    IF NOT director THEN RAISE EXCEPTION 'Decisión reservada a dirección.'; END IF;
    IF c.enabled THEN RETURN jsonb_build_object('saved',true); END IF;
    IF length(c.terms)<40 OR (body->>'terms') IS DISTINCT FROM c.terms THEN
      RAISE EXCEPTION 'Revisa y confirma la versión vigente de las bases.'; END IF;
    IF checked_at>=c.registration_ends THEN RAISE EXCEPTION 'El plazo de postulación ya terminó.'; END IF;
    -- Fan support is read from the canonical interactions only.
    IF NOT EXISTS(SELECT 1 FROM interaction_runtime WHERE activated_once) THEN
      RAISE EXCEPTION 'Activa primero las interacciones de TDF: el apoyo de fans se cuenta con ellas.'; END IF;
    UPDATE music_contest SET enabled=true WHERE slug=key;
    UPDATE music_contest_open_call SET opened_by=actor_id,opened_at=checked_at WHERE edition=key;
  ELSIF op='open-review' THEN
    IF NOT c.enabled OR checked_at>=c.opens_at THEN RAISE EXCEPTION 'La preselección está cerrada.'; END IF;
    reason:=trim(coalesce(body->>'note',''));
    IF jsonb_typeof(body->'shortlisted') IS DISTINCT FROM 'boolean' THEN RAISE EXCEPTION 'Indica si la postulación queda preseleccionada.'; END IF;
    SELECT * INTO e FROM music_contest_entry WHERE edition=key AND id=(body->>'entry')::bigint FOR UPDATE;
    IF e.id IS NULL OR e.withdrawn THEN RAISE EXCEPTION 'Postulación no disponible.'; END IF;
    -- The mark belongs to the version the reviewer had on screen.
    IF NOT EXISTS(SELECT 1 FROM music_contest_application WHERE entry=e.id AND updated_at=(body->>'updatedAt')::timestamptz) THEN
      RAISE EXCEPTION 'La banda cambió su postulación. Revísala otra vez.'; END IF;
    IF (body->>'shortlisted')::boolean AND music_contest_open_jury_holds(key,e.artist||e.members) THEN
      RAISE EXCEPTION 'Esta banda tiene un integrante en el jurado.'; END IF;
    IF (body->>'shortlisted')::boolean AND call.finalist_limit<=(SELECT count(*) FROM music_contest_application a
      JOIN music_contest_entry x ON x.id=a.entry WHERE x.edition=key AND x.id<>e.id AND a.shortlisted) THEN
      RAISE EXCEPTION 'Ya hay % preseleccionadas.', call.finalist_limit; END IF;
    UPDATE music_contest_application SET shortlisted=(body->>'shortlisted')::boolean,review_note=reason WHERE entry=e.id;
  ELSE
    IF NOT c.enabled OR checked_at<c.registration_starts OR checked_at>=c.registration_ends THEN
      RAISE EXCEPTION 'La convocatoria está cerrada.'; END IF;
    SELECT * INTO e FROM music_contest_entry WHERE edition=key AND artist=actor_id FOR UPDATE;
    IF op='open-withdraw' THEN
      IF e.id IS NULL THEN RAISE EXCEPTION 'No tienes una postulación en esta edición.'; END IF;
      UPDATE music_contest_entry SET withdrawn=true WHERE id=e.id;
      UPDATE music_contest_application SET shortlisted=false,updated_at=checked_at WHERE entry=e.id;
    ELSE
      IF (body->>'terms') IS DISTINCT FROM c.terms OR body->'accepted' IS DISTINCT FROM 'true'::jsonb THEN
        RAISE EXCEPTION 'Lee y acepta las bases vigentes.'; END IF;
      IF body->'adult' IS DISTINCT FROM 'true'::jsonb OR body->'original' IS DISTINCT FROM 'true'::jsonb
        OR body->'available' IS DISTINCT FROM 'true'::jsonb OR body->'travel' IS DISTINCT FROM 'true'::jsonb THEN
        RAISE EXCEPTION 'Confirma todas las declaraciones para postular.'; END IF;
      IF coalesce((body->>'minors')::boolean,false) AND body->'guardian' IS DISTINCT FROM 'true'::jsonb THEN
        RAISE EXCEPTION 'Los integrantes menores de edad necesitan autorización de su representante legal.'; END IF;
      IF NOT EXISTS(SELECT 1 FROM artist_profile WHERE artist_party_id=actor_id) THEN
        RAISE EXCEPTION 'Crea primero tu perfil de artista.'; END IF;
      -- FOR SHARE holds the upload until the application commits, so a concurrent deletion
      -- waits and then sees the entry that references it.
      PERFORM 1 FROM content_storage_upload u WHERE u.id=(body->>'media')::uuid
        AND u.owner_party_id=actor_id AND u.visibility='public' AND u.destination='tdf' AND u.status='completed'
        AND (u.media_type LIKE 'audio/%' OR u.media_type LIKE 'video/%') FOR SHARE;
      IF NOT FOUND THEN RAISE EXCEPTION 'Sube un archivo de audio o video desde tu cuenta.'; END IF;
      IF length(trim(coalesce(body->>'genre',''))) NOT BETWEEN 2 AND 60 THEN RAISE EXCEPTION 'Escribe tu género musical.'; END IF;
      SELECT coalesce(array_agg(trim(v) ORDER BY n),'{}') INTO links FROM jsonb_array_elements_text(coalesce(body->'links','[]')) WITH ORDINALITY t(v,n) WHERE trim(v)<>'';
      IF cardinality(links)>5 OR EXISTS(SELECT 1 FROM unnest(links) l WHERE length(l)>300 OR l !~* '^https://[a-z0-9.-]+[.][a-z]{2,}([/?#][^[:space:]<>"]*)?$') THEN
        RAISE EXCEPTION 'Revisa los enlaces: hasta 5, cada uno con https://.'; END IF;
      SELECT coalesce(array_agg(trim(v) ORDER BY n),'{}') INTO lineup FROM jsonb_array_elements_text(coalesce(body->'lineup','[]')) WITH ORDINALITY t(v,n) WHERE trim(v)<>'';
      IF cardinality(lineup) NOT BETWEEN 1 AND 30 OR EXISTS(SELECT 1 FROM unnest(lineup) l WHERE length(l)>160) THEN
        RAISE EXCEPTION 'Escribe entre 1 y 30 integrantes.'; END IF;
      -- The band's accounts: the applicant and the members linked to the applicant's band in TDF.
      -- Their own support never counts for the band, and none of them may hold a jury seat.
      SELECT array_agg(DISTINCT n ORDER BY n) INTO member_ids FROM (SELECT actor_id AS n
        UNION ALL SELECT m.party_id FROM band b JOIN band_member m ON m.band_id=b.id WHERE b.party_id=actor_id) x;
      IF music_contest_open_jury_holds(key,member_ids) THEN
        RAISE EXCEPTION 'Formas parte del jurado de esta edición, o alguien de tu banda: no puedes postular.'; END IF;
      SELECT a.shortlisted INTO was_listed FROM music_contest_application a WHERE a.entry=e.id;
      INSERT INTO music_contest_entry(edition,artist,genre,song,media,credits,members,accepted_terms)
      VALUES(key,actor_id,trim(body->>'genre'),trim(body->>'song'),(body->>'media')::uuid,trim(body->>'credits'),member_ids,c.terms)
      ON CONFLICT(edition,artist) DO UPDATE SET genre=excluded.genre,song=excluded.song,media=excluded.media,
        credits=excluded.credits,members=excluded.members,accepted_terms=excluded.accepted_terms,accepted_at=checked_at,withdrawn=false
      RETURNING * INTO e;
      -- A changed application has to be reviewed again.
      INSERT INTO music_contest_application(entry,contact_name,contact_phone,city,links,lineup,has_minors,guardian_consent,
        is_adult,is_original,is_available,covers_travel)
      VALUES(e.id,trim(body->>'contactName'),trim(body->>'contactPhone'),trim(body->>'city'),links,lineup,
        coalesce((body->>'minors')::boolean,false),coalesce((body->>'guardian')::boolean,false),true,true,true,true)
      ON CONFLICT(entry) DO UPDATE SET contact_name=excluded.contact_name,contact_phone=excluded.contact_phone,city=excluded.city,
        links=excluded.links,lineup=excluded.lineup,has_minors=excluded.has_minors,guardian_consent=excluded.guardian_consent,
        shortlisted=false,updated_at=checked_at;
      IF was_listed THEN INSERT INTO music_contest_review(edition,actor,action,detail)
        VALUES(key,actor_id,'open-reset',jsonb_build_object('entry',e.id)); END IF;
    END IF;
  END IF;
  IF op IN ('open-save','open-publish','open-review','open-withdraw') THEN
    INSERT INTO music_contest_review(edition,actor,action,detail)
    VALUES(key,actor_id,op,CASE op WHEN 'open-withdraw' THEN jsonb_build_object('entry',e.id) ELSE body END);
  END IF;
  RETURN jsonb_build_object('saved',true);
END $$;

-- One entry point keeps each action inside the edition format it was written for.
CREATE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
