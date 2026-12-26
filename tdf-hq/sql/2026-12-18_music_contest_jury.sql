-- EVENT-CONTEST-JURY-001: jury, final result and announcement for free open calls.
-- The jury (7 seats by default) forms by invitation; see music_contest_open_jury_fill.
-- Each juror gives every finalist a whole score from 0 to 100, or abstains with a reason
-- (a conflict of interest). The jury score is the average of the scores given. The final
-- score is 70 % fan score plus 30 % jury score. Ties go to the jury score, then to the
-- valid fan-club members, then to a reasoned decision of the director.
-- Marks stay sealed: each juror sees only their own, and they lock once the jury is complete.

CREATE TABLE music_contest_open_juror (
  edition text NOT NULL REFERENCES music_contest_open_call(edition), juror bigint NOT NULL REFERENCES party(id),
  appointed_by bigint NOT NULL REFERENCES party(id), appointed_at timestamptz NOT NULL, PRIMARY KEY(edition,juror)
);
-- A NULL score is an abstention, which needs its reason in the note.
CREATE TABLE music_contest_open_jury_mark (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), juror bigint NOT NULL REFERENCES party(id),
  score integer CHECK (score BETWEEN 0 AND 100), note text NOT NULL DEFAULT '' CHECK (length(note)<=600),
  marked_at timestamptz NOT NULL, PRIMARY KEY(entry,juror),
  CHECK (score IS NOT NULL OR length(trim(note))>=10)
);
-- Invitations: the token is shown once to staff and stored hashed.
CREATE TABLE music_contest_open_jury_invite (
  id bigserial PRIMARY KEY, edition text NOT NULL REFERENCES music_contest_open_call(edition),
  name text NOT NULL CHECK (length(trim(name)) BETWEEN 2 AND 160), handle text NOT NULL CHECK (handle ~ '^[a-z0-9._]{1,30}$'),
  token_hash text NOT NULL UNIQUE, created_by bigint NOT NULL REFERENCES party(id), created_at timestamptz NOT NULL,
  accepted_by bigint REFERENCES party(id), accepted_at timestamptz, ready_at timestamptz,
  declined_at timestamptz, revoked_at timestamptz, withdrawn_at timestamptz,
  UNIQUE(edition,handle), UNIQUE(edition,accepted_by),
  CHECK ((accepted_by IS NULL)=(accepted_at IS NULL)), CHECK (ready_at IS NULL OR accepted_by IS NOT NULL)
);
ALTER TABLE music_contest_open_juror ADD COLUMN invite bigint UNIQUE REFERENCES music_contest_open_jury_invite(id);
ALTER TABLE music_contest_open_call ADD COLUMN jury_size integer NOT NULL DEFAULT 7 CHECK (jury_size BETWEEN 1 AND 15);
REVOKE ALL ON music_contest_open_juror, music_contest_open_jury_mark, music_contest_open_jury_invite FROM PUBLIC;

-- Applicants and jurors are disjoint: nobody in a standing application sits on the jury,
-- and nobody seated or with an accepted invitation applies.
CREATE OR REPLACE FUNCTION music_contest_open_jury_holds(key text, people bigint[]) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM music_contest_open_juror WHERE edition=key AND juror=ANY(people))
    OR EXISTS(SELECT 1 FROM music_contest_open_jury_invite WHERE edition=key AND accepted_by=ANY(people)
      AND revoked_at IS NULL AND withdrawn_at IS NULL)
$$;
CREATE FUNCTION music_contest_open_applicant(key text, person bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM music_contest_entry WHERE edition=key AND NOT withdrawn AND (artist=person OR person=ANY(members)))
$$;

-- Jurors do not add fan support to any finalist; otherwise as EVENT-FAN-SCORE-001.
CREATE OR REPLACE FUNCTION music_contest_open_support(key text)
RETURNS TABLE(entry bigint, fan bigint, member boolean, reacted int, commented int, points int)
LANGUAGE sql STABLE AS $$
  WITH f AS (SELECT * FROM music_contest_open_finalists(key)),
  joined AS (
    SELECT f.entry,ff.fan_party_id AS fan FROM f JOIN fan_follow ff ON ff.artist_party_id=f.artist AND ff.created_at<f.closes_at
    UNION SELECT k.entry,k.fan FROM f JOIN music_contest_open_kept_member k ON k.entry=f.entry),
  reacts AS (
    SELECT f.entry,r.actor_id AS fan,r.target_id AS target FROM f
      JOIN LATERAL music_contest_open_posts(f.artist) p ON true
      JOIN interaction_reaction r ON r.target_id=p.target AND r.created_at>=f.opens_at AND r.created_at<f.closes_at
    -- Kept support counts only while its post still counts.
    UNION SELECT k.entry,k.fan,k.target FROM f JOIN music_contest_open_kept_reaction k ON k.entry=f.entry
      JOIN LATERAL music_contest_open_posts(f.artist) p ON p.target=k.target),
  -- Moderated comments never count; one the author deleted after the close while it was
  -- visible still does. Deleting a hidden comment never brings it back.
  comments AS (
    SELECT DISTINCT f.entry,c.author_id AS fan,c.target_id AS target FROM f
      JOIN LATERAL music_contest_open_posts(f.artist) p ON true
      JOIN interaction_comment c ON c.target_id=p.target AND c.author_id IS NOT NULL
        AND c.created_at>=f.opens_at AND c.created_at<f.closes_at
        AND (c.state='visible' OR (c.state='deleted' AND EXISTS(SELECT 1 FROM music_contest_open_kept_comment k WHERE k.comment=c.id)))),
  people AS (SELECT entry,fan FROM joined UNION SELECT entry,fan FROM reacts UNION SELECT entry,fan FROM comments),
  counted AS (
    SELECT p.entry,p.fan,
      EXISTS(SELECT 1 FROM joined j WHERE j.entry=p.entry AND j.fan=p.fan) AS member,
      (SELECT count(DISTINCT target)::int FROM reacts r WHERE r.entry=p.entry AND r.fan=p.fan) AS reacted,
      (SELECT count(DISTINCT target)::int FROM comments c WHERE c.entry=p.entry AND c.fan=p.fan) AS commented
    FROM people p JOIN f ON f.entry=p.entry
    -- Only people outside the band and the jury, not excluded by review, with both proofs
    -- before the close: a Google sign-in linked later, like a phone verified later, adds nothing.
    WHERE p.fan<>f.artist AND NOT (p.fan=ANY(f.members))
      AND EXISTS(SELECT 1 FROM auth_provider_identity i JOIN user_credential c ON c.id=i.credential_id
        WHERE c.party_id=p.fan AND c.active AND i.issuer='https://accounts.google.com' AND i.created_at<f.closes_at)
      AND EXISTS(SELECT 1 FROM fan_verified_phone v WHERE v.party=p.fan AND v.verified_at<f.closes_at)
      AND NOT EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.edition=key AND j.juror=p.fan)
      AND NOT EXISTS(SELECT 1 FROM music_contest_exclusion x WHERE x.entry=p.entry AND x.fan=p.fan))
  SELECT entry,fan,member,reacted,commented,
    (CASE WHEN member THEN 5 ELSE 0 END)+least(reacted,5)+2*least(commented,3) FROM counted
$$;

-- Marks of the current jurors on the current finalists.
CREATE FUNCTION music_contest_open_jury_scores(key text)
RETURNS TABLE(entry bigint, marks int, scored int, jury numeric) LANGUAGE sql STABLE AS $$
  SELECT f.entry,count(m.juror)::int,count(m.score)::int,round(avg(m.score),2)
  FROM music_contest_open_finalists(key) f
  LEFT JOIN music_contest_open_jury_mark m ON m.entry=f.entry
    AND EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.edition=key AND j.juror=m.juror)
  GROUP BY f.entry
$$;

-- Complete: every juror marked every finalist and every finalist has at least one score.
CREATE FUNCTION music_contest_open_jury_complete(key text) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM music_contest_open_juror WHERE edition=key)
    AND EXISTS(SELECT 1 FROM music_contest_open_finalists(key))
    AND NOT EXISTS(SELECT 1 FROM music_contest_open_jury_scores(key) s
      WHERE s.scored=0 OR s.marks<(SELECT count(*) FROM music_contest_open_juror WHERE edition=key))
$$;

-- Final table: equal final, jury and members share a position.
CREATE FUNCTION music_contest_open_ranking(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH b AS (SELECT (r->>'entry')::bigint AS entry,(r->>'artist')::bigint AS artist,r->>'name' AS name,
      (r->>'fanScore')::numeric AS fan,(r->>'members')::int AS members
    FROM jsonb_array_elements(music_contest_open_board(key)->'rows') r),
  s AS (SELECT b.*,coalesce(j.jury,0) AS jury,round(0.7*b.fan+0.3*coalesce(j.jury,0),2) AS final
    FROM b LEFT JOIN music_contest_open_jury_scores(key) j ON j.entry=b.entry),
  r AS (SELECT s.*,rank() OVER (ORDER BY final DESC,jury DESC,members DESC) AS position FROM s)
  SELECT coalesce(jsonb_agg(jsonb_build_object('entry',entry,'artist',artist,'name',name,'fanScore',fan,'juryScore',jury,
    'final',final,'members',members,'position',position) ORDER BY position,name,entry),'[]'::jsonb) FROM r
$$;

-- What a juror needs to mark, staff progress, and the director's preview once the jury is complete.
CREATE FUNCTION music_contest_open_jury_desk(key text, actor_id bigint, staff boolean, director boolean)
RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH me AS (SELECT EXISTS(SELECT 1 FROM music_contest_open_juror WHERE edition=key AND juror=actor_id) AS juror),
  done AS (SELECT music_contest_open_jury_complete(key) AS complete)
  SELECT jsonb_build_object('juror',me.juror,'complete',done.complete,
    'size',(SELECT jury_size FROM music_contest_open_call WHERE edition=key),
    'invitation',(SELECT jsonb_build_object('ready',i.ready_at IS NOT NULL,'withdrawn',i.withdrawn_at IS NOT NULL,
        'seated',EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.invite=i.id),
        'waiting',(SELECT count(*) FROM music_contest_open_jury_invite o WHERE o.edition=key AND o.ready_at IS NOT NULL
          AND o.revoked_at IS NULL AND o.withdrawn_at IS NULL AND (o.ready_at,o.id)<(i.ready_at,i.id)
          AND NOT EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.invite=o.id)))
      FROM music_contest_open_jury_invite i WHERE i.edition=key AND i.accepted_by=actor_id AND i.revoked_at IS NULL),
    'invites',CASE WHEN staff THEN coalesce((SELECT jsonb_agg(jsonb_build_object('id',i.id,'name',i.name,'handle',i.handle,
        'createdAt',i.created_at,'acceptedBy',i.accepted_by,'acceptedName',p.display_name,'acceptedAt',i.accepted_at,'readyAt',i.ready_at,
        'declinedAt',i.declined_at,'revokedAt',i.revoked_at,'withdrawnAt',i.withdrawn_at,
        'seated',EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.invite=i.id)) ORDER BY i.created_at,i.id)
      FROM music_contest_open_jury_invite i LEFT JOIN party p ON p.id=i.accepted_by WHERE i.edition=key),'[]'::jsonb) END,
    'announced',EXISTS(SELECT 1 FROM music_contest_winner WHERE edition=key AND genre='open-call'),
    'finalists',CASE WHEN me.juror OR staff THEN coalesce((SELECT jsonb_agg(jsonb_build_object(
        'entry',f.entry,'artist',f.artist,'name',p.display_name,'song',e.song,'media',e.media,'media_type',u.media_type,
        'links',a.links,'conflict',f.artist=actor_id OR actor_id=ANY(f.members),
        'mine',CASE WHEN me.juror THEN (SELECT jsonb_build_object('score',m.score,'abstained',m.score IS NULL,'note',m.note)
          FROM music_contest_open_jury_mark m WHERE m.entry=f.entry AND m.juror=actor_id) END) ORDER BY p.display_name,f.entry)
      FROM music_contest_open_finalists(key) f JOIN music_contest_entry e ON e.id=f.entry
      JOIN music_contest_application a ON a.entry=f.entry JOIN party p ON p.id=f.artist
      JOIN content_storage_upload u ON u.id=e.media),'[]'::jsonb) END,
    'jurors',CASE WHEN staff THEN coalesce((SELECT jsonb_agg(jsonb_build_object('party',j.juror,'name',p.display_name,
        'marked',(SELECT count(*) FROM music_contest_open_jury_mark m JOIN music_contest_open_finalists(key) f ON f.entry=m.entry
          WHERE m.juror=j.juror)) ORDER BY p.display_name,j.juror)
      FROM music_contest_open_juror j JOIN party p ON p.id=j.juror WHERE j.edition=key),'[]'::jsonb) END,
    'preview',CASE WHEN director AND done.complete THEN music_contest_open_ranking(key) END)
  FROM me,done WHERE EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key)
$$;

-- Jury seats are filled by invitation: an invited person accepts with a personal link, signs in
-- and completes an artist profile with a photo. The first to be ready take the seats, in that order;
-- later ones wait as substitutes and fill any seat that is vacated before the first mark.
-- Invitations are accepted until the competition opens. The director may also appoint.
-- Seats stay fixed once anyone marks. Applicants never take a seat.
CREATE FUNCTION music_contest_open_jury_ready(party_id bigint) RETURNS boolean LANGUAGE sql STABLE AS $$
  SELECT EXISTS(SELECT 1 FROM artist_profile WHERE artist_party_id=party_id AND nullif(trim(hero_image_url),'') IS NOT NULL)
$$;

-- Callers hold the edition row FOR UPDATE.
CREATE FUNCTION music_contest_open_jury_fill(key text) RETURNS void LANGUAGE plpgsql AS $$
DECLARE c music_contest; size int;
BEGIN
  SELECT * INTO c FROM music_contest WHERE slug=key;
  SELECT jury_size INTO size FROM music_contest_open_call WHERE edition=key;
  IF EXISTS(SELECT 1 FROM music_contest_winner WHERE edition=key)
    OR EXISTS(SELECT 1 FROM music_contest_open_jury_mark m JOIN music_contest_entry e ON e.id=m.entry WHERE e.edition=key) THEN RETURN; END IF;
  WITH seated AS (INSERT INTO music_contest_open_juror(edition,juror,appointed_by,appointed_at,invite)
    SELECT key,i.accepted_by,i.created_by,clock_timestamp(),i.id FROM music_contest_open_jury_invite i
    WHERE i.edition=key AND i.ready_at IS NOT NULL AND i.revoked_at IS NULL AND i.withdrawn_at IS NULL
      AND NOT EXISTS(SELECT 1 FROM music_contest_open_juror j WHERE j.edition=key AND j.juror=i.accepted_by)
      AND NOT music_contest_open_applicant(key,i.accepted_by)
    ORDER BY i.ready_at,i.id
    LIMIT greatest(0,size-(SELECT count(*) FROM music_contest_open_juror WHERE edition=key))
    RETURNING juror,invite)
  INSERT INTO music_contest_review(edition,actor,action,detail)
  SELECT key,juror,'jury-seated',jsonb_build_object('party',juror,'invite',invite) FROM seated;
END $$;

-- An accepted invitee becomes ready the moment the artist profile has a photo.
CREATE FUNCTION music_contest_open_jury_profile() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE i record;
BEGIN
  IF NOT music_contest_open_jury_ready(NEW.artist_party_id) THEN RETURN NULL; END IF;
  FOR i IN SELECT id,edition FROM music_contest_open_jury_invite WHERE accepted_by=NEW.artist_party_id AND ready_at IS NULL
    AND revoked_at IS NULL AND withdrawn_at IS NULL ORDER BY id LOOP
    PERFORM 1 FROM music_contest WHERE slug=i.edition FOR UPDATE;
    UPDATE music_contest_open_jury_invite SET ready_at=clock_timestamp() WHERE id=i.id;
    PERFORM music_contest_open_jury_fill(i.edition);
  END LOOP;
  RETURN NULL;
END $$;
CREATE TRIGGER music_contest_open_jury_profile AFTER INSERT OR UPDATE OF hero_image_url ON artist_profile
FOR EACH ROW EXECUTE FUNCTION music_contest_open_jury_profile();

CREATE FUNCTION music_contest_open_jury_act(key text, actor_id bigint, staff boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; call music_contest_open_call; f record; inv music_contest_open_jury_invite; target bigint;
  given jsonb; why text; abstain boolean; checked_at timestamptz; token text; jury_handle text; label text; marked boolean;
BEGIN
  IF op IN ('jury-appoint','jury-remove') AND NOT director THEN RAISE EXCEPTION 'Decisión reservada a dirección.'; END IF;
  IF op IN ('jury-invite','jury-invite-renew','jury-revoke') AND NOT staff THEN RAISE EXCEPTION 'Se requiere gestión del concurso.'; END IF;
  IF op='jury-mark' THEN
    -- The announcement waits for marking, and marks queue behind each other on the open-call
    -- row, so no mark can change after another one has completed the jury.
    SELECT * INTO c FROM music_contest WHERE slug=key FOR SHARE;
    PERFORM 1 FROM music_contest_open_call WHERE edition=key FOR NO KEY UPDATE;
  ELSIF op IN ('jury-appoint','jury-remove','jury-invite','jury-invite-renew','jury-revoke','jury-accept','jury-decline','jury-leave') THEN
    SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  ELSE RAISE EXCEPTION 'Operación desconocida.'; END IF;
  SELECT * INTO call FROM music_contest_open_call WHERE edition=key;
  IF call.edition IS NULL THEN RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  checked_at:=clock_timestamp();
  IF EXISTS(SELECT 1 FROM music_contest_winner WHERE edition=key) THEN RAISE EXCEPTION 'El ganador ya fue anunciado.'; END IF;
  marked:=EXISTS(SELECT 1 FROM music_contest_open_jury_mark m JOIN music_contest_entry e ON e.id=m.entry WHERE e.edition=key);

  IF op<>'jury-mark' THEN
    IF marked THEN RAISE EXCEPTION 'El jurado ya empezó a calificar y no cambia.'; END IF;
    IF op IN ('jury-invite','jury-invite-renew','jury-accept') AND checked_at>=c.opens_at THEN
      RAISE EXCEPTION 'El plazo para formar el jurado terminó.'; END IF;
    IF op IN ('jury-invite-renew','jury-revoke') THEN
      SELECT * INTO inv FROM music_contest_open_jury_invite WHERE edition=key AND id=(body->>'invite')::bigint;
      IF inv.id IS NULL THEN RAISE EXCEPTION 'Invitación no encontrada.'; END IF;
    ELSIF op IN ('jury-accept','jury-decline') THEN
      SELECT * INTO inv FROM music_contest_open_jury_invite WHERE edition=key
        AND token_hash=encode(digest('tdf-jury:'||coalesce(body->>'token',''),'sha256'),'hex');
      IF inv.id IS NULL OR inv.revoked_at IS NOT NULL THEN RAISE EXCEPTION 'Esta invitación no es válida.'; END IF;
    END IF;

    IF op IN ('jury-invite','jury-invite-renew') THEN
      token:=translate(encode(gen_random_bytes(18),'base64'),'+/','-_');
      IF op='jury-invite' THEN
        label:=trim(coalesce(body->>'name','')); jury_handle:=lower(ltrim(trim(coalesce(body->>'handle','')),'@'));
        IF length(label) NOT BETWEEN 2 AND 160 THEN RAISE EXCEPTION 'Escribe el nombre de la persona invitada.'; END IF;
        IF jury_handle !~ '^[a-z0-9._]{1,30}$' THEN RAISE EXCEPTION 'Escribe su usuario de Instagram.'; END IF;
        IF EXISTS(SELECT 1 FROM music_contest_open_jury_invite WHERE edition=key AND handle=jury_handle) THEN
          RAISE EXCEPTION 'Ya invitaste a @%.', jury_handle; END IF;
        INSERT INTO music_contest_open_jury_invite(edition,name,handle,token_hash,created_by,created_at)
        VALUES(key,label,jury_handle,encode(digest('tdf-jury:'||token,'sha256'),'hex'),actor_id,checked_at) RETURNING * INTO inv;
      ELSE
        IF inv.accepted_by IS NOT NULL THEN RAISE EXCEPTION 'La invitación ya fue aceptada.'; END IF;
        UPDATE music_contest_open_jury_invite SET token_hash=encode(digest('tdf-jury:'||token,'sha256'),'hex'),
          revoked_at=NULL,declined_at=NULL WHERE id=inv.id;
      END IF;
      INSERT INTO music_contest_review(edition,actor,action,detail) VALUES(key,actor_id,op,jsonb_build_object('invite',inv.id));
      RETURN jsonb_build_object('saved',true,'invite',inv.id,'token',token);
    ELSIF op='jury-revoke' THEN
      UPDATE music_contest_open_jury_invite SET revoked_at=checked_at WHERE id=inv.id;
      DELETE FROM music_contest_open_juror WHERE edition=key AND invite=inv.id;
      target:=inv.id;
    ELSIF op='jury-accept' THEN
      IF inv.accepted_by IS NOT NULL AND inv.accepted_by<>actor_id THEN RAISE EXCEPTION 'Esta invitación ya fue aceptada.'; END IF;
      IF inv.withdrawn_at IS NOT NULL THEN RAISE EXCEPTION 'Ya dejaste el jurado de esta edición.'; END IF;
      IF EXISTS(SELECT 1 FROM music_contest_open_jury_invite WHERE edition=key AND accepted_by=actor_id AND id<>inv.id) THEN
        RAISE EXCEPTION 'Ya aceptaste otra invitación para este jurado.'; END IF;
      IF music_contest_open_applicant(key,actor_id) THEN
        RAISE EXCEPTION 'Postulaste a esta edición: no puedes ser jurado.'; END IF;
      UPDATE music_contest_open_jury_invite SET accepted_by=actor_id,accepted_at=coalesce(accepted_at,checked_at),declined_at=NULL,
        ready_at=CASE WHEN ready_at IS NULL AND music_contest_open_jury_ready(actor_id) THEN checked_at ELSE ready_at END
      WHERE id=inv.id;
      target:=inv.id;
    ELSIF op='jury-decline' THEN
      IF inv.accepted_by IS NOT NULL THEN RAISE EXCEPTION 'La invitación ya fue aceptada.'; END IF;
      UPDATE music_contest_open_jury_invite SET declined_at=checked_at WHERE id=inv.id;
      target:=inv.id;
    ELSIF op='jury-leave' THEN
      UPDATE music_contest_open_jury_invite SET withdrawn_at=checked_at WHERE edition=key AND accepted_by=actor_id AND withdrawn_at IS NULL
      RETURNING id INTO target;
      DELETE FROM music_contest_open_juror WHERE edition=key AND juror=actor_id;
      IF target IS NULL AND NOT FOUND THEN RAISE EXCEPTION 'No formas parte de este jurado.'; END IF;
    ELSE
      target:=(body->>'party')::bigint;
      IF target IS NULL OR NOT EXISTS(SELECT 1 FROM party WHERE id=target) THEN RAISE EXCEPTION 'Elige una persona.'; END IF;
      IF op='jury-appoint' THEN
        IF music_contest_open_applicant(key,target) THEN RAISE EXCEPTION 'Esta persona postuló a esta edición: no puede ser jurado.'; END IF;
        IF NOT EXISTS(SELECT 1 FROM music_contest_open_juror WHERE edition=key AND juror=target)
          AND call.jury_size<=(SELECT count(*) FROM music_contest_open_juror WHERE edition=key) THEN
          RAISE EXCEPTION 'El jurado ya tiene % integrantes.', call.jury_size; END IF;
        INSERT INTO music_contest_open_juror(edition,juror,appointed_by,appointed_at) VALUES(key,target,actor_id,checked_at) ON CONFLICT DO NOTHING;
      ELSE
        DELETE FROM music_contest_open_juror WHERE edition=key AND juror=target;
        UPDATE music_contest_open_jury_invite SET withdrawn_at=checked_at WHERE edition=key AND accepted_by=target AND withdrawn_at IS NULL;
      END IF;
    END IF;
    PERFORM music_contest_open_jury_fill(key);
    INSERT INTO music_contest_review(edition,actor,action,detail)
    VALUES(key,actor_id,op,jsonb_build_object(CASE WHEN op IN ('jury-appoint','jury-remove') THEN 'party' ELSE 'invite' END,target));
    RETURN jsonb_build_object('saved',true);
  END IF;

  IF NOT EXISTS(SELECT 1 FROM music_contest_open_juror WHERE edition=key AND juror=actor_id) THEN
    RAISE EXCEPTION 'Solo el jurado califica.'; END IF;
  IF NOT c.enabled OR checked_at<c.opens_at THEN RAISE EXCEPTION 'El jurado califica cuando empieza la competencia.'; END IF;
  IF music_contest_open_jury_complete(key) THEN RAISE EXCEPTION 'El jurado ya completó sus notas y están cerradas.'; END IF;
  SELECT * INTO f FROM music_contest_open_finalists(key) x WHERE x.entry=(body->>'entry')::bigint;
  IF f.entry IS NULL THEN RAISE EXCEPTION 'Elige una banda finalista.'; END IF;
  why:=trim(coalesce(body->>'note','')); abstain:=coalesce(body->'abstain'='true'::jsonb,false); given:=body->'score';
  IF abstain THEN
    IF length(why) NOT BETWEEN 10 AND 600 THEN RAISE EXCEPTION 'Explica la abstención en al menos 10 caracteres.'; END IF;
  ELSE
    IF f.artist=actor_id OR actor_id=ANY(f.members) THEN
      RAISE EXCEPTION 'Tienes conflicto de interés con esta banda: abstente.'; END IF;
    IF jsonb_typeof(given) IS DISTINCT FROM 'number' OR given::text !~ '^[0-9]{1,3}$' OR given::text::int>100 THEN
      RAISE EXCEPTION 'La nota es un número entero de 0 a 100.'; END IF;
    IF length(why)>600 THEN RAISE EXCEPTION 'El comentario admite hasta 600 caracteres.'; END IF;
  END IF;
  INSERT INTO music_contest_open_jury_mark(entry,juror,score,note,marked_at)
  VALUES(f.entry,actor_id,CASE WHEN abstain THEN NULL ELSE given::text::int END,why,checked_at)
  ON CONFLICT(entry,juror) DO UPDATE SET score=excluded.score,note=excluded.note,marked_at=excluded.marked_at;
  -- The log keeps the abstentions, never the sealed scores.
  INSERT INTO music_contest_review(edition,actor,action,detail)
  VALUES(key,actor_id,op,jsonb_build_object('entry',f.entry,'abstain',abstain) || CASE WHEN abstain THEN jsonb_build_object('reason',why) ELSE '{}'::jsonb END);
  RETURN jsonb_build_object('saved',true);
END $$;

-- The director announces the winner from the announcement day on, once the jury is complete.
-- The winner must be first in the table the director saw; a tie needs the director's reason.
-- If the winner cannot record, the prize passes to the best remaining place, with a reason.
CREATE FUNCTION music_contest_open_result_act(key text, actor_id bigint, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; call music_contest_open_call; w music_contest_winner; ranked jsonb; tops bigint[]; chosen bigint;
  why text; best int; checked_at timestamptz;
BEGIN
  IF NOT director THEN RAISE EXCEPTION 'Decisión reservada a dirección.'; END IF;
  SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  SELECT * INTO call FROM music_contest_open_call WHERE edition=key;
  IF call.edition IS NULL THEN RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  checked_at:=clock_timestamp();
  SELECT * INTO w FROM music_contest_winner WHERE edition=key AND genre='open-call';
  why:=trim(coalesce(body->>'reason','')); chosen:=(body->>'winner')::bigint;

  IF op='result-announce' THEN
    IF w.entry IS NOT NULL THEN RAISE EXCEPTION 'El ganador ya fue anunciado.'; END IF;
    IF checked_at<(c.show_date::timestamp AT TIME ZONE 'America/Guayaquil') OR checked_at<c.closes_at+interval '48 hours' THEN
      RAISE EXCEPTION 'El ganador se anuncia desde el %.', to_char(c.show_date,'DD/MM/YYYY'); END IF;
    IF NOT music_contest_open_jury_complete(key) THEN RAISE EXCEPTION 'Faltan notas del jurado.'; END IF;
    ranked:=music_contest_open_ranking(key);
    SELECT array_agg((r->>'entry')::bigint ORDER BY (r->>'entry')::bigint) INTO tops
    FROM jsonb_array_elements(ranked) r WHERE (r->>'position')::int=1;
    IF chosen IS NULL OR NOT chosen=ANY(tops) THEN RAISE EXCEPTION 'El resultado cambió. Revisa la vista previa.'; END IF;
    IF cardinality(tops)>1 AND length(why) NOT BETWEEN 10 AND 1200 THEN
      RAISE EXCEPTION 'Hay un empate: explica la decisión de dirección.'; END IF;
    INSERT INTO music_contest_winner(edition,genre,entry,reason,snapshot)
    VALUES(key,'open-call',chosen,CASE WHEN cardinality(tops)>1 THEN why ELSE '' END,
      jsonb_build_object('rows',ranked,'tied',to_jsonb(tops),'announcedAt',checked_at,'passed','[]'::jsonb,
        'jurors',(SELECT count(*) FROM music_contest_open_juror WHERE edition=key)));
  ELSIF op='result-pass' THEN
    IF w.entry IS NULL THEN RAISE EXCEPTION 'Primero anuncia el ganador.'; END IF;
    IF checked_at>=((call.recording_ends+1)::timestamp AT TIME ZONE 'America/Guayaquil') THEN
      RAISE EXCEPTION 'Las fechas de grabación ya terminaron.'; END IF;
    IF (body->>'from')::bigint IS DISTINCT FROM w.entry THEN RAISE EXCEPTION 'El ganador cambió. Revisa otra vez.'; END IF;
    IF length(why) NOT BETWEEN 10 AND 1200 THEN RAISE EXCEPTION 'Explica por qué el premio pasa al siguiente puesto.'; END IF;
    -- The best place among those who never held the prize.
    SELECT min((r->>'position')::int) INTO best FROM jsonb_array_elements(w.snapshot->'rows') r
    WHERE (r->>'entry')::bigint<>w.entry
      AND NOT EXISTS(SELECT 1 FROM jsonb_array_elements(w.snapshot->'passed') x WHERE (x->>'entry')::bigint=(r->>'entry')::bigint);
    IF best IS NULL THEN RAISE EXCEPTION 'No quedan finalistas.'; END IF;
    IF NOT EXISTS(SELECT 1 FROM jsonb_array_elements(w.snapshot->'rows') r WHERE (r->>'entry')::bigint=chosen
        AND (r->>'position')::int=best AND chosen<>w.entry
        AND NOT EXISTS(SELECT 1 FROM jsonb_array_elements(w.snapshot->'passed') x WHERE (x->>'entry')::bigint=chosen)) THEN
      RAISE EXCEPTION 'El premio pasa al siguiente puesto de la tabla.'; END IF;
    UPDATE music_contest_winner SET entry=chosen,reason=why,
      snapshot=jsonb_set(snapshot,'{passed}',(snapshot->'passed')||jsonb_build_array(jsonb_build_object('entry',w.entry,'reason',why,'at',checked_at)))
    WHERE edition=key AND genre='open-call';
  ELSE RAISE EXCEPTION 'Operación desconocida.'; END IF;
  INSERT INTO music_contest_review(edition,actor,action,detail)
  VALUES(key,actor_id,op,jsonb_build_object('winner',chosen,'reason',why));
  RETURN jsonb_build_object('saved',true);
END $$;

-- Seated jurors are public, with the photo of their artist profile.
CREATE FUNCTION music_contest_open_jury_public(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT coalesce(jsonb_agg(jsonb_build_object('artist',j.juror,'name',p.display_name,'photo',a.hero_image_url,'since',j.appointed_at)
    ORDER BY j.appointed_at,j.juror),'[]'::jsonb)
  FROM music_contest_open_juror j JOIN party p ON p.id=j.juror LEFT JOIN artist_profile a ON a.artist_party_id=j.juror
  WHERE j.edition=key
$$;

-- The announced table, frozen in the snapshot.
CREATE FUNCTION music_contest_open_result(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object('winner',w.entry,'name',p.display_name,'reason',w.reason,'rows',w.snapshot->'rows',
    'tied',w.snapshot->'tied',
    'passed',(SELECT coalesce(jsonb_agg(x-'at'),'[]'::jsonb) FROM jsonb_array_elements(w.snapshot->'passed') x),
    'announcedAt',w.snapshot->'announcedAt')
  FROM music_contest_winner w JOIN music_contest_entry e ON e.id=w.entry JOIN party p ON p.id=e.artist
  WHERE w.edition=key AND w.genre='open-call'
$$;

CREATE OR REPLACE FUNCTION music_contest_public(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT CASE WHEN o.edition IS NULL THEN music_contest_page(key) ELSE
    music_contest_page(key) || jsonb_build_object('ranking','[]'::jsonb,
      'terms',CASE WHEN c.enabled THEN c.terms ELSE '' END,
      'openCall',jsonb_build_object('announcement',c.show_date,'recordingStarts',o.recording_starts,
        'recordingEnds',o.recording_ends,'finalistLimit',o.finalist_limit,'board',music_contest_open_board(key),
        'jury',music_contest_open_jury_public(key),'jurySize',o.jury_size,'result',music_contest_open_result(key))) END
  FROM music_contest c LEFT JOIN music_contest_open_call o ON o.edition=c.slug WHERE c.slug=key
$$;

CREATE OR REPLACE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op='identity-start' THEN RETURN fan_identity_start(actor_id); END IF;
  IF op IN ('fan-exclude','fan-include') THEN RETURN music_contest_open_exclude(key,actor_id,admin OR director,op,body); END IF;
  IF op LIKE 'jury-%' THEN RETURN music_contest_open_jury_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF op LIKE 'result-%' THEN RETURN music_contest_open_result_act(key,actor_id,director,op,body); END IF;
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
