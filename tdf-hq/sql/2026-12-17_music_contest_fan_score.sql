-- EVENT-FAN-SCORE-001: weighted fan support for free open calls.
-- Per verified person and finalist: 5 points for being in the artist's fan club
-- at the close, 1 per artist post reacted to (up to 5) and 2 per artist post
-- commented (up to 3), counting only reactions and comments made inside TDF
-- during the competition. The fan score is 100 x points / highest points.

-- What existed at the close survives later unfollows and removed reactions.
CREATE TABLE music_contest_open_kept_member (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), fan bigint NOT NULL REFERENCES party(id),
  kept_at timestamptz NOT NULL, PRIMARY KEY(entry,fan)
);
CREATE TABLE music_contest_open_kept_reaction (
  entry bigint NOT NULL REFERENCES music_contest_entry(id), fan bigint NOT NULL REFERENCES party(id),
  target uuid NOT NULL REFERENCES interaction_target(id), kept_at timestamptz NOT NULL, PRIMARY KEY(entry,fan,target)
);
-- Comments their authors deleted after the close while they were visible. A comment that was
-- hidden when deleted is never listed, so deleting it cannot undo the moderation.
CREATE TABLE music_contest_open_kept_comment (
  comment uuid PRIMARY KEY REFERENCES interaction_comment(id), kept_at timestamptz NOT NULL
);
REVOKE ALL ON music_contest_open_kept_member, music_contest_open_kept_reaction, music_contest_open_kept_comment FROM PUBLIC;

-- Finalists of an enabled open call, with the competition window.
CREATE FUNCTION music_contest_open_finalists(key text)
RETURNS TABLE(entry bigint, artist bigint, members bigint[], opens_at timestamptz, closes_at timestamptz)
LANGUAGE sql STABLE AS $$
  SELECT e.id,e.artist,e.members,c.opens_at,c.closes_at
  FROM music_contest c JOIN music_contest_open_call o ON o.edition=c.slug
  JOIN music_contest_entry e ON e.edition=c.slug JOIN music_contest_application a ON a.entry=e.id
  WHERE c.slug=key AND c.enabled AND a.shortlisted AND NOT e.withdrawn
$$;

-- The artist's own top-level posts in the artist's own club.
CREATE FUNCTION music_contest_open_posts(artist_id bigint) RETURNS TABLE(target uuid) LANGUAGE sql STABLE AS $$
  SELECT t.id FROM fan_club cl JOIN fan_club_post p ON p.club_id=cl.id
  JOIN interaction_target t ON t.entity_kind='club_post' AND t.entity_key=p.id::text
  WHERE cl.artist_party_id=artist_id AND p.fan_party_id=artist_id AND p.parent_id IS NULL AND NOT p.is_hidden
$$;

-- One row per finalist and person with any countable support.
CREATE FUNCTION music_contest_open_support(key text)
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
    -- Only people outside the band, not excluded by review, with both proofs before the close:
    -- a Google sign-in linked later, like a phone verified later, adds nothing.
    WHERE p.fan<>f.artist AND NOT (p.fan=ANY(f.members))
      AND EXISTS(SELECT 1 FROM auth_provider_identity i JOIN user_credential c ON c.id=i.credential_id
        WHERE c.party_id=p.fan AND c.active AND i.issuer='https://accounts.google.com' AND i.created_at<f.closes_at)
      AND EXISTS(SELECT 1 FROM fan_verified_phone v WHERE v.party=p.fan AND v.verified_at<f.closes_at)
      AND NOT EXISTS(SELECT 1 FROM music_contest_exclusion x WHERE x.entry=p.entry AND x.fan=p.fan))
  SELECT entry,fan,member,reacted,commented,
    (CASE WHEN member THEN 5 ELSE 0 END)+least(reacted,5)+2*least(commented,3) FROM counted
$$;

-- Public table: totals only, provisional until the close.
CREATE FUNCTION music_contest_open_board(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  WITH s AS (SELECT entry,sum(points)::int AS points,count(*) FILTER (WHERE points>0)::int AS supporters,
      count(*) FILTER (WHERE member)::int AS members FROM music_contest_open_support(key) GROUP BY entry),
  b AS (SELECT f.entry,f.artist,p.display_name AS name,coalesce(s.points,0) AS points,
      coalesce(s.supporters,0) AS supporters,coalesce(s.members,0) AS members
    FROM music_contest_open_finalists(key) f JOIN party p ON p.id=f.artist LEFT JOIN s ON s.entry=f.entry),
  m AS (SELECT max(points) AS top FROM b)
  SELECT jsonb_build_object('provisional',clock_timestamp()<c.closes_at,'opensAt',c.opens_at,'closesAt',c.closes_at,
    'rows',coalesce((SELECT jsonb_agg(jsonb_build_object('entry',b.entry,'artist',b.artist,'name',b.name,
      'points',b.points,'supporters',b.supporters,'members',b.members,
      'fanScore',CASE WHEN m.top>0 THEN round(100.0*b.points/m.top,2) ELSE 0 END)
      ORDER BY b.points DESC,b.name,b.entry) FROM b,m),'[]'::jsonb))
  FROM music_contest c WHERE c.slug=key AND c.enabled AND clock_timestamp()>=c.opens_at
$$;

-- What the signed-in person adds to each finalist, and for staff the people behind each total.
CREATE FUNCTION music_contest_open_fan_desk(key text, actor_id bigint, staff boolean) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT jsonb_build_object(
    'mine',coalesce((SELECT jsonb_agg(jsonb_build_object('entry',f.entry,'member',coalesce(s.member,false),
        'reacted',coalesce(s.reacted,0),'commented',coalesce(s.commented,0),'points',coalesce(s.points,0)) ORDER BY f.entry)
      FROM music_contest_open_finalists(key) f LEFT JOIN music_contest_open_support(key) s ON s.entry=f.entry AND s.fan=actor_id),'[]'::jsonb),
    'supporters',CASE WHEN staff THEN coalesce((SELECT jsonb_agg(jsonb_build_object('entry',s.entry,'fan',s.fan,'name',p.display_name,
        'member',s.member,'reacted',s.reacted,'commented',s.commented,'points',s.points) ORDER BY s.entry,s.points DESC,s.fan)
      FROM music_contest_open_support(key) s JOIN party p ON p.id=s.fan),'[]'::jsonb) END,
    'excluded',CASE WHEN staff THEN coalesce((SELECT jsonb_agg(jsonb_build_object('entry',x.entry,'fan',x.fan,'name',p.display_name)
        ORDER BY x.entry,x.fan)
      FROM music_contest_exclusion x JOIN music_contest_entry e ON e.id=x.entry JOIN party p ON p.id=x.fan WHERE e.edition=key),'[]'::jsonb) END)
  WHERE EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key)
$$;

-- Staff exclude or restore one person for one finalist, with a recorded reason,
-- until the announcement day starts.
CREATE FUNCTION music_contest_open_exclude(key text, actor_id bigint, staff boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE c music_contest; target_entry bigint; target_fan bigint; reason text;
BEGIN
  IF NOT staff THEN RAISE EXCEPTION 'Se requiere gestión del concurso.'; END IF;
  SELECT * INTO c FROM music_contest WHERE slug=key FOR UPDATE;
  IF NOT EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta edición no es una convocatoria abierta.'; END IF;
  IF clock_timestamp()>=(c.show_date::timestamp AT TIME ZONE 'America/Guayaquil') THEN
    RAISE EXCEPTION 'Los resultados ya se anuncian; las exclusiones están cerradas.'; END IF;
  target_entry:=(body->>'entry')::bigint; target_fan:=(body->>'fan')::bigint; reason:=trim(coalesce(body->>'reason',''));
  IF NOT EXISTS(SELECT 1 FROM music_contest_open_finalists(key) f WHERE f.entry=target_entry) THEN
    RAISE EXCEPTION 'Elige una banda finalista.'; END IF;
  IF target_fan IS NULL OR NOT EXISTS(SELECT 1 FROM party WHERE id=target_fan) THEN RAISE EXCEPTION 'Elige una persona.'; END IF;
  IF length(reason) NOT BETWEEN 10 AND 600 THEN RAISE EXCEPTION 'Explica el motivo en al menos 10 caracteres.'; END IF;
  IF op='fan-exclude' THEN
    INSERT INTO music_contest_exclusion VALUES(target_entry,target_fan) ON CONFLICT DO NOTHING;
  ELSE
    DELETE FROM music_contest_exclusion WHERE entry=target_entry AND fan=target_fan;
  END IF;
  INSERT INTO music_contest_review(edition,actor,action,detail)
  VALUES(key,actor_id,op,jsonb_build_object('entry',target_entry,'fan',target_fan,'reason',reason));
  RETURN jsonb_build_object('saved',true);
END $$;

-- After the close, keep the membership and reactions that counted at the close.
CREATE FUNCTION music_contest_open_keep_member() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  INSERT INTO music_contest_open_kept_member(entry,fan,kept_at)
  SELECT e.id,OLD.fan_party_id,clock_timestamp()
  FROM music_contest_open_call o JOIN music_contest c ON c.slug=o.edition
  JOIN music_contest_entry e ON e.edition=c.slug JOIN music_contest_application a ON a.entry=e.id
  WHERE e.artist=OLD.artist_party_id AND c.enabled AND a.shortlisted AND NOT e.withdrawn
    AND OLD.created_at<c.closes_at AND clock_timestamp()>=c.closes_at
  ON CONFLICT DO NOTHING;
  RETURN NULL;
END $$;
CREATE TRIGGER music_contest_open_keep_member AFTER DELETE ON fan_follow
FOR EACH ROW EXECUTE FUNCTION music_contest_open_keep_member();

CREATE FUNCTION music_contest_open_keep_reaction() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  INSERT INTO music_contest_open_kept_reaction(entry,fan,target,kept_at)
  SELECT e.id,OLD.actor_id,OLD.target_id,clock_timestamp()
  FROM interaction_target t JOIN fan_club_post p ON t.entity_kind='club_post'
    AND p.id=CASE WHEN t.entity_key ~ '^[0-9]{1,18}$' THEN t.entity_key::bigint END
  JOIN fan_club cl ON cl.id=p.club_id
  JOIN music_contest_entry e ON e.artist=cl.artist_party_id AND e.artist=p.fan_party_id
  JOIN music_contest c ON c.slug=e.edition JOIN music_contest_open_call o ON o.edition=c.slug
  JOIN music_contest_application a ON a.entry=e.id
  WHERE t.id=OLD.target_id AND p.parent_id IS NULL AND c.enabled AND a.shortlisted AND NOT e.withdrawn
    AND OLD.created_at>=c.opens_at AND OLD.created_at<c.closes_at AND clock_timestamp()>=c.closes_at
  ON CONFLICT DO NOTHING;
  RETURN NULL;
END $$;
CREATE TRIGGER music_contest_open_keep_reaction AFTER DELETE ON interaction_reaction
FOR EACH ROW EXECUTE FUNCTION music_contest_open_keep_reaction();

CREATE FUNCTION music_contest_open_keep_comment() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  INSERT INTO music_contest_open_kept_comment(comment,kept_at)
  SELECT DISTINCT OLD.id,clock_timestamp()
  FROM interaction_target t JOIN fan_club_post p ON t.entity_kind='club_post'
    AND p.id=CASE WHEN t.entity_key ~ '^[0-9]{1,18}$' THEN t.entity_key::bigint END
  JOIN fan_club cl ON cl.id=p.club_id
  JOIN music_contest_entry e ON e.artist=cl.artist_party_id AND e.artist=p.fan_party_id
  JOIN music_contest c ON c.slug=e.edition JOIN music_contest_open_call o ON o.edition=c.slug
  JOIN music_contest_application a ON a.entry=e.id
  WHERE t.id=OLD.target_id AND OLD.author_id IS NOT NULL AND p.parent_id IS NULL AND c.enabled AND a.shortlisted AND NOT e.withdrawn
    AND OLD.created_at>=c.opens_at AND OLD.created_at<c.closes_at AND clock_timestamp()>=c.closes_at
  ON CONFLICT DO NOTHING;
  RETURN NULL;
END $$;
CREATE TRIGGER music_contest_open_keep_comment AFTER UPDATE OF state ON interaction_comment
FOR EACH ROW WHEN (OLD.state='visible' AND NEW.state='deleted') EXECUTE FUNCTION music_contest_open_keep_comment();

CREATE OR REPLACE FUNCTION music_contest_public(key text) RETURNS jsonb LANGUAGE sql STABLE AS $$
  SELECT CASE WHEN o.edition IS NULL THEN music_contest_page(key) ELSE
    music_contest_page(key) || jsonb_build_object('ranking','[]'::jsonb,
      'terms',CASE WHEN c.enabled THEN c.terms ELSE '' END,
      'openCall',jsonb_build_object('announcement',c.show_date,'recordingStarts',o.recording_starts,
        'recordingEnds',o.recording_ends,'finalistLimit',o.finalist_limit,'board',music_contest_open_board(key))) END
  FROM music_contest c LEFT JOIN music_contest_open_call o ON o.edition=c.slug WHERE c.slug=key
$$;

CREATE OR REPLACE FUNCTION music_contest_change(key text, actor_id bigint, admin boolean, director boolean, op text, body jsonb)
RETURNS jsonb LANGUAGE plpgsql AS $$
BEGIN
  IF op='identity-start' THEN RETURN fan_identity_start(actor_id); END IF;
  IF op IN ('fan-exclude','fan-include') THEN RETURN music_contest_open_exclude(key,actor_id,admin OR director,op,body); END IF;
  IF op LIKE 'open-%' THEN RETURN music_contest_open_act(key,actor_id,admin OR director,director,op,body); END IF;
  IF EXISTS(SELECT 1 FROM music_contest_open_call WHERE edition=key) THEN
    RAISE EXCEPTION 'Esta operación no corresponde a una convocatoria abierta.'; END IF;
  IF op='studio-import' THEN RETURN event_production_import_kit(key,actor_id,admin,director,body); END IF;
  IF op LIKE 'studio-%' THEN RETURN event_production_act(key,actor_id,admin,director,op,body); END IF;
  RETURN event_production_contest_act(key,actor_id,admin,director,op,body);
END $$;
