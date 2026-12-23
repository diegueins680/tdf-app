BEGIN;
SET LOCAL lock_timeout='10s';
-- General projects (PM-PROJECT-001): events, contests and other projects reuse the production
-- workspace. Music formats still require songs; the others may have none. Two roles are added:
-- staff acts like an engineer, and a guest sees and updates only the tasks assigned to them.
ALTER TABLE production_project DROP CONSTRAINT IF EXISTS production_project_format_check;
ALTER TABLE production_project ADD CONSTRAINT production_project_format_check
  CHECK (format IN ('Sencillo','EP','Álbum','Evento','Concurso','Otro'));
ALTER TABLE production_member DROP CONSTRAINT IF EXISTS production_member_role_check;
ALTER TABLE production_member ADD CONSTRAINT production_member_role_check
  CHECK (role IN ('producer','engineer','client','staff','guest'));

CREATE OR REPLACE FUNCTION production_visible_version(who bigint, v uuid) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT EXISTS (SELECT FROM production_version r JOIN production_task t ON t.id=r.task
    JOIN production_member m ON m.project=t.project AND m.person=who WHERE r.id=v
    AND (m.role NOT IN ('client','guest') OR EXISTS(SELECT FROM production_share s WHERE s.version=v AND s.person=who)
      OR (m.role='guest' AND (who IN (t.owner,t.approver) OR EXISTS(SELECT FROM production_collaborator c WHERE c.task=t.id AND c.person=who)))))
$$;

CREATE OR REPLACE FUNCTION production_create(who bigint, body jsonb) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE p production_project; song_id uuid; song jsonb; stage jsonb; following uuid; task_id uuid;
        finish date; track uuid; song_title text;
BEGIN
  IF jsonb_typeof(body->'songs') IS DISTINCT FROM 'array' OR jsonb_typeof(body->'template') IS DISTINCT FROM 'array' THEN
    RETURN production_fail(400,'Indica las canciones y las etapas.');
  END IF;
  -- Music formats need at least one song; PL/pgSQL ends an IF condition at its first THEN.
  IF jsonb_array_length(body->'songs')>100 OR (body->>'format' IN ('Sencillo','EP','Álbum') AND jsonb_array_length(body->'songs')<1) OR jsonb_array_length(body->'template') NOT BETWEEN 1 AND 32 THEN
    RETURN production_fail(400,'Revisa el número de canciones y etapas.');
  END IF;
  INSERT INTO production_project(title,format,delivery) VALUES(trim(body->>'title'),body->>'format',(body->>'delivery')::date) RETURNING * INTO p;
  INSERT INTO production_member VALUES(p.id,who,'producer');
  -- A project without songs gets one project-level chain of stages.
  FOR song IN SELECT value FROM jsonb_array_elements(body->'songs') UNION ALL SELECT NULL::jsonb WHERE jsonb_array_length(body->'songs')=0 LOOP
    song_id := NULL;
    IF song IS NOT NULL THEN
      track := (song->>'track')::uuid;
      song_title := trim(song->>'title');
      IF track IS NOT NULL THEN
        SELECT title INTO STRICT song_title FROM label_track WHERE id=track AND owner_party_id=who;
      END IF;
      INSERT INTO production_song(project,title,label_track_id) VALUES(p.id,song_title,track) RETURNING id INTO song_id;
    END IF;
    finish := p.delivery;
    following := NULL;
    FOR stage IN SELECT value FROM jsonb_array_elements(body->'template') WITH ORDINALITY ORDER BY ordinality DESC LOOP
      INSERT INTO production_task(project,title,stage,owner,due,duration)
        VALUES(p.id,stage->>'name',stage->>'name',who,finish,(stage->>'days')::integer) RETURNING id INTO task_id;
      IF song_id IS NOT NULL THEN INSERT INTO production_task_song VALUES(p.id,task_id,song_id); END IF;
      IF following IS NOT NULL THEN INSERT INTO production_dependency VALUES(p.id,following,task_id); END IF;
      following := task_id;
      finish := finish - (stage->>'days')::integer;
    END LOOP;
  END LOOP;
  RETURN jsonb_build_object('id',p.id);
EXCEPTION WHEN data_exception OR integrity_constraint_violation OR no_data_found THEN
  RETURN production_fail(400,'Revisa los datos del proyecto y de la plantilla.');
END $$;

CREATE OR REPLACE FUNCTION production_command(who bigint, studio boolean, p uuid, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE
  project_row production_project; member_role text; op text := body->>'op';
  t production_task; v production_version; f production_feedback; proposal production_proposal;
  task_id uuid; version_id uuid;
  person_id bigint; file_id_input uuid; booking_input bigint; choice text; previous uuid;
  changes jsonb; item jsonb; note_text text := coalesce(body->>'note','');
BEGIN
  -- Every writer takes the same project lock BEFORE reading any mutable state.
  SELECT q.* INTO project_row FROM production_project q JOIN production_member m ON m.project=q.id
    WHERE q.id=p AND m.person=who FOR UPDATE OF q;
  IF NOT FOUND THEN RETURN production_fail(404,'Proyecto no disponible.'); END IF;
  SELECT role INTO member_role FROM production_member WHERE project=p AND person=who;
  task_id := (body->>'task')::uuid;
  version_id := (body->>'version')::uuid;
  IF op='feedback' THEN
    SELECT * INTO v FROM production_version WHERE id=version_id;
    SELECT * INTO t FROM production_task WHERE id=v.task AND project=p;
    IF NOT FOUND OR NOT production_visible_version(who,version_id) THEN RETURN production_fail(404,'Entrega no disponible.'); END IF;
    choice := body->>'kind';
    SELECT * INTO f FROM production_feedback WHERE actor=who AND request_id=(body->>'request')::uuid;
    IF FOUND THEN
      IF (f.version,f.kind,f.note) IS DISTINCT FROM (v.id,choice,note_text) THEN RETURN production_fail(409,'El identificador ya corresponde a otra operación.'); END IF;
      RETURN jsonb_build_object('id',f.id,'kind',f.kind);
    END IF;
    IF choice IN ('changes','approve') THEN
      IF t.approver IS DISTINCT FROM who AND (choice='approve' OR member_role<>'client') THEN
        RETURN production_fail(403,'Esta decisión corresponde al aprobador designado.');
      END IF;
      IF t.status<>'En revisión' OR EXISTS(SELECT FROM production_version WHERE task=t.id AND number>v.number)
        OR EXISTS(SELECT FROM production_feedback WHERE version=v.id AND kind<>'comment') THEN
        RETURN production_fail(409,'La revisión ya cambió. Consulta la versión y su decisión en el historial.');
      END IF;
      IF choice='approve' AND (t.blockage IS NOT NULL OR EXISTS(SELECT FROM production_dependency d JOIN production_task n ON n.id=d.needs WHERE d.task=t.id AND n.status<>'Completada')) THEN
        RETURN production_fail(409,'Resuelve los bloqueos y dependencias antes de completar la tarea.');
      END IF;
      UPDATE production_task SET status=CASE choice WHEN 'approve' THEN 'Completada' ELSE 'Cambios solicitados' END WHERE id=t.id;
      UPDATE production_project SET revision=revision+1 WHERE id=p;
    END IF;
    INSERT INTO production_feedback(version,actor,kind,note,request_id)
      VALUES(v.id,who,choice,note_text,(body->>'request')::uuid) RETURNING * INTO f;
    RETURN jsonb_build_object('id',f.id,'kind',f.kind);
  END IF;

  IF member_role='client' THEN RETURN production_fail(403,'Esta acción requiere un integrante del equipo de producción.'); END IF;
  IF member_role='guest' AND op NOT IN ('progress','block','publish') THEN
    RETURN production_fail(403,'Como invitado solo actualizas las tareas que te asignaron.');
  END IF;
  IF op IN ('invite','task','edit','confirm','dependency','backplan') AND member_role<>'producer' THEN RETURN production_fail(403,'Solo el productor puede modificar el plan.'); END IF;
  IF op IN ('progress','block','publish','propose','edit','dependency') THEN
    SELECT * INTO t FROM production_task WHERE id=task_id AND project=p;
    IF NOT FOUND THEN RETURN production_fail(404,'Tarea no disponible.'); END IF;
  END IF;

  IF op='confirm' THEN
    SELECT * INTO proposal FROM production_proposal WHERE id=(body->>'proposal')::uuid AND project=p;
    IF NOT FOUND THEN RETURN production_fail(404,'Propuesta no disponible.'); END IF;
    IF proposal.confirmed THEN RETURN jsonb_build_object('id',proposal.id); END IF;
    IF proposal.base_revision<>project_row.revision THEN RETURN production_fail(409,'El plan cambió. Revisa las fechas y dependencias actuales y calcula otra propuesta.'); END IF;
    FOR item IN SELECT value FROM jsonb_array_elements(proposal.changes) LOOP
      IF item->>'booking' IS NOT NULL THEN
        PERFORM 1 FROM booking WHERE id=(item->>'booking')::bigint AND status NOT IN ('Cancelled','NoShow')
          AND (ends_at AT TIME ZONE 'America/Guayaquil')::date=(item->>'suggested')::date FOR SHARE;
        IF NOT FOUND THEN RETURN production_fail(409,'Verifica disponibilidad y cambia la reserva en el calendario del estudio antes de confirmar.'); END IF;
      END IF;
    END LOOP;
    UPDATE production_task a SET due=(j->>'suggested')::date FROM jsonb_array_elements(proposal.changes) j WHERE a.id=(j->>'task')::uuid;
    UPDATE production_project SET delivery=proposal.delivery WHERE id=p;
    UPDATE production_proposal SET confirmed=true WHERE id=proposal.id;
  ELSIF (body->>'revision')::bigint IS DISTINCT FROM project_row.revision THEN
    RETURN production_fail(409,'El proyecto cambió. Actualiza antes de guardar.');
  ELSIF op='invite' THEN
    SELECT party_id INTO person_id FROM user_credential WHERE username=trim(body->>'username') AND active;
    IF person_id IS NULL OR body->>'role' NOT IN ('engineer','client','producer','staff','guest') THEN RETURN production_fail(400,'Comprueba el usuario TDF y su rol.'); END IF;
    INSERT INTO production_member VALUES(p,person_id,body->>'role');
  ELSIF op IN ('task','edit') THEN
    IF op='edit' AND EXISTS(SELECT FROM production_version WHERE task=t.id) AND t.approver IS DISTINCT FROM (body->>'approver')::bigint THEN
      RETURN production_fail(409,'La revisión ya tiene un aprobador designado.');
    END IF;
    IF NOT EXISTS(SELECT FROM production_member WHERE project=p AND person=(body->>'owner')::bigint AND role<>'client') THEN
      RETURN production_fail(400,'Elige un responsable del equipo de producción.');
    END IF;
    booking_input := (body->>'booking')::bigint;
    IF booking_input IS NOT NULL THEN
      PERFORM 1 FROM booking WHERE id=booking_input AND (studio OR party_id=who OR engineer_party_id=who)
        AND status NOT IN ('Cancelled','NoShow') AND (ends_at AT TIME ZONE 'America/Guayaquil')::date=(body->>'due')::date FOR SHARE;
      IF NOT FOUND THEN RETURN production_fail(409,'Elige una reserva accesible y su fecha actual en el calendario del estudio.'); END IF;
    END IF;
    IF op='task' THEN
      INSERT INTO production_task(project,title,stage,owner,approver,due,duration,booking_id)
        VALUES(p,body->>'title',body->>'stage',(body->>'owner')::bigint,(body->>'approver')::bigint,(body->>'due')::date,(body->>'duration')::int,booking_input)
        RETURNING id INTO task_id;
    ELSE
      IF t.status='Completada' AND t.approver IS DISTINCT FROM (body->>'approver')::bigint THEN RETURN production_fail(409,'La tarea ya está completada.'); END IF;
      UPDATE production_task SET title=body->>'title',stage=body->>'stage',owner=(body->>'owner')::bigint,approver=(body->>'approver')::bigint,
        due=(body->>'due')::date,duration=(body->>'duration')::integer,booking_id=booking_input WHERE id=task_id;
      DELETE FROM production_task_song WHERE task=task_id;
      DELETE FROM production_collaborator WHERE task=task_id;
    END IF;
    INSERT INTO production_task_song SELECT p,task_id,value::uuid FROM jsonb_array_elements_text(body->'songs');
    INSERT INTO production_collaborator SELECT p,task_id,value::bigint FROM jsonb_array_elements_text(body->'collaborators');
    IF EXISTS(SELECT FROM production_collaborator c JOIN production_member m USING(project,person) WHERE c.task=task_id AND m.role='client') THEN
      RAISE check_violation;
    END IF;
  ELSIF op='dependency' THEN
    previous := (body->>'needs')::uuid;
    IF t.status='Completada' THEN RETURN production_fail(409,'La tarea ya está completada.'); END IF;
    IF EXISTS(WITH RECURSIVE ancestors(id) AS (SELECT previous UNION SELECT d.needs FROM production_dependency d JOIN ancestors a ON d.task=a.id)
      SELECT FROM ancestors WHERE id=t.id) THEN RETURN production_fail(409,'Esta dependencia formaría un ciclo.'); END IF;
    INSERT INTO production_dependency VALUES(p,t.id,previous) ON CONFLICT DO NOTHING;
  ELSIF op='backplan' THEN
    IF (body->>'finish')::date IS NULL THEN RETURN production_fail(400,'Indica la entrega final.'); END IF;
    changes := production_backward(p,(body->>'finish')::date);
    INSERT INTO production_proposal(project,base_revision,changes,delivery)
      VALUES(p,project_row.revision,changes,(body->>'finish')::date) RETURNING * INTO proposal;
    RETURN jsonb_build_object('id',proposal.id);
  ELSIF op='propose' THEN
    changes := production_forecast(p,t.id,(body->>'finish')::date);
    IF changes='[]' THEN RETURN production_fail(400,'Indica una fecha posterior para una tarea pendiente.'); END IF;
    INSERT INTO production_proposal(project,source,base_revision,changes,delivery)
      SELECT p,t.id,project_row.revision,changes,greatest(project_row.delivery,max((j->>'suggested')::date)) FROM jsonb_array_elements(changes) j
      RETURNING * INTO proposal;
    RETURN jsonb_build_object('id',proposal.id);
  ELSIF op IN ('block','progress','publish') THEN
    IF member_role<>'producer' AND t.owner<>who AND NOT EXISTS(SELECT FROM production_collaborator WHERE task=t.id AND person=who) THEN
      RETURN production_fail(403,'La tarea está asignada a otra persona.');
    END IF;
    IF op='block' THEN
      UPDATE production_task SET blockage=nullif(trim(note_text),'') WHERE id=t.id;
    ELSIF op='progress' THEN
      choice := body->>'status';
      IF t.status IN ('Completada','En revisión') OR choice NOT IN ('Pendiente','En curso','Completada') OR
        (choice='Completada' AND (t.approver IS NOT NULL OR t.blockage IS NOT NULL OR EXISTS(
            SELECT FROM production_dependency d JOIN production_task n ON n.id=d.needs WHERE d.task=t.id AND n.status<>'Completada'))) THEN
        RETURN production_fail(409,'La tarea requiere resolver sus dependencias, bloqueo o revisión.');
      END IF;
      UPDATE production_task SET status=choice WHERE id=t.id;
    ELSE
      IF t.approver IS NULL OR t.status='Completada' THEN RETURN production_fail(409,'Revisa el aprobador y el estado de la tarea.'); END IF;
      file_id_input := (body->>'file')::uuid;
      PERFORM 1 FROM content_storage_upload WHERE id=file_id_input AND owner_party_id=who AND visibility='private'
        AND destination='tdf' AND status='completed' AND media_type LIKE 'audio/%' FOR UPDATE;
      IF NOT FOUND THEN RETURN production_fail(400,'Selecciona un audio privado de tu almacenamiento TDF.'); END IF;
      IF EXISTS(SELECT FROM production_version WHERE task=t.id AND number>=(body->>'number')::integer) THEN RETURN production_fail(409,'Usa un número de versión posterior.'); END IF;
      INSERT INTO production_version(task,number,file_id) VALUES(t.id,(body->>'number')::integer,file_id_input) RETURNING * INTO v;
      INSERT INTO production_share SELECT v.id,person FROM production_member WHERE project=p AND person=t.approver;
      FOR person_id IN SELECT value::bigint FROM jsonb_array_elements_text(body->'recipients') LOOP
        IF NOT EXISTS(SELECT FROM production_member WHERE project=p AND person=person_id) THEN RAISE check_violation; END IF;
        INSERT INTO production_share VALUES(v.id,person_id) ON CONFLICT DO NOTHING;
      END LOOP;
      UPDATE production_task SET status='En revisión' WHERE id=t.id;
    END IF;
  ELSE RETURN production_fail(400,'Operación desconocida.');
  END IF;
  UPDATE production_project SET revision=revision+1 WHERE id=p;
  RETURN jsonb_build_object('id',coalesce(v.id,task_id,p));
EXCEPTION WHEN data_exception OR integrity_constraint_violation THEN
  RETURN production_fail(400,'Comprueba los datos, fechas, destinatarios y vínculos del proyecto.');
END $$;

CREATE OR REPLACE FUNCTION production_workspace(who bigint) RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH mine AS (SELECT p.*,m.role FROM production_project p JOIN production_member m ON m.project=p.id WHERE m.person=who),
  revisions AS (
    SELECT v.id,v.task,v.number,u.media_type,t.project,
      (NOT EXISTS(SELECT FROM production_version newer WHERE newer.task=v.task AND newer.number>v.number)) AS current,
      coalesce((SELECT jsonb_agg(jsonb_build_object('kind',f.kind,'note',f.note,'actor',a.display_name,'at',f.created_at) ORDER BY f.created_at,f.id)
        FROM production_feedback f JOIN party a ON a.id=f.actor WHERE f.version=v.id),'[]') AS feedback
    FROM production_version v JOIN production_task t ON t.id=v.task JOIN mine ON mine.id=t.project
    JOIN content_storage_upload u ON u.id=v.file_id WHERE production_visible_version(who,v.id)
  ), visible AS (
    SELECT t.*,m.role FROM production_task t JOIN mine m ON m.id=t.project
    WHERE m.role NOT IN ('client','guest') OR EXISTS(SELECT FROM revisions r WHERE r.task=t.id)
      OR (m.role='guest' AND (who IN (t.owner,t.approver) OR EXISTS(SELECT FROM production_collaborator c WHERE c.task=t.id AND c.person=who)))
  )
  SELECT coalesce(jsonb_agg(jsonb_build_object(
    'id',m.id,'title',m.title,'format',m.format,'delivery',m.delivery,'revision',m.revision,'role',m.role,
    'people',coalesce((SELECT jsonb_agg(jsonb_build_object('id',a.id,'name',a.display_name,'role',mbr.role) ORDER BY a.display_name,a.id)
      FROM production_member mbr JOIN party a ON a.id=mbr.person WHERE mbr.project=m.id AND (m.role NOT IN ('client','guest') OR a.id=who
      OR EXISTS(SELECT FROM visible t WHERE t.project=m.id AND (a.id IN(t.owner,t.approver)
        OR (m.role='guest' AND EXISTS(SELECT FROM production_collaborator c WHERE c.task=t.id AND c.person=a.id)))))),'[]'),
    'songs',coalesce((SELECT jsonb_agg(jsonb_build_object('id',s.id,'title',s.title) ORDER BY s.title,s.id) FROM production_song s
      WHERE s.project=m.id AND (m.role NOT IN ('client','guest') OR EXISTS(SELECT FROM visible t JOIN production_task_song j ON j.task=t.id WHERE j.song=s.id))),'[]'),
    'tasks',coalesce((SELECT jsonb_agg(jsonb_build_object(
      'id',t.id,'title',t.title,'stage',t.stage,'owner',t.owner,'approver',t.approver,'due',t.due,'duration',t.duration,
      'status',CASE WHEN m.role='client' AND NOT EXISTS(SELECT FROM revisions r WHERE r.task=t.id AND r.current) THEN 'Historial' ELSE t.status END,
      'blockage',CASE WHEN m.role<>'client' THEN t.blockage END,
      'songs',coalesce((SELECT jsonb_agg(s.song) FROM production_task_song s WHERE s.task=t.id),'[]'),
      'collaborators',coalesce((SELECT jsonb_agg(c.person) FROM production_collaborator c WHERE c.task=t.id AND m.role<>'client'),'[]'),
      'needs',coalesce((SELECT jsonb_agg(d.needs) FROM production_dependency d WHERE d.task=t.id AND m.role<>'client'),'[]'),
      'booking',(SELECT jsonb_build_object('id',b.id,'start',b.starts_at,'end',b.ends_at,'status',b.status,
        'resources',coalesce((SELECT jsonb_agg(DISTINCT resource_id) FROM booking_resource WHERE booking_id=b.id),'[]'),
        'engineer',b.engineer_party_id) FROM booking b WHERE b.id=t.booking_id AND m.role<>'client'),
      'versions',coalesce((SELECT jsonb_agg(to_jsonb(r)-'task'-'project' ORDER BY r.number DESC) FROM revisions r WHERE r.task=t.id),'[]')
    ) ORDER BY t.due,t.title,t.id) FROM visible t WHERE t.project=m.id),'[]'),
    'proposals',coalesce((SELECT jsonb_agg(jsonb_build_object('id',pr.id,'base',pr.base_revision,'changes',pr.changes,'delivery',pr.delivery,'confirmed',pr.confirmed,'backward',pr.source IS NULL)
      ORDER BY pr.base_revision DESC,pr.id) FROM production_proposal pr WHERE pr.project=m.id AND m.role NOT IN ('client','guest')),'[]')
  ) ORDER BY m.delivery,m.title,m.id),'[]') FROM mine m
$$;
COMMIT;
