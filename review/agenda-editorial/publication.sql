-- Review only. No mandates are provisioned by this migration.
BEGIN;
CREATE TABLE agenda_editorial_mandate (
  event_id bigint REFERENCES social_event, issuer bigint REFERENCES party,
  expires_at timestamptz NOT NULL, evidence text NOT NULL CHECK (btrim(evidence) <> ''),
  PRIMARY KEY(event_id,issuer)
);
CREATE TABLE agenda_editorial_grant (
  event_id bigint, reviewer bigint REFERENCES party, issuer bigint NOT NULL,
  ref_id bigint NOT NULL REFERENCES external_event_ref, event_version timestamptz NOT NULL,
  source_url text NOT NULL, expires_at timestamptz NOT NULL, evidence text NOT NULL,
  PRIMARY KEY(event_id, reviewer), FOREIGN KEY(event_id,issuer) REFERENCES agenda_editorial_mandate,
  CHECK (issuer <> reviewer AND btrim(evidence) <> '')
);
CREATE TABLE agenda_editorial_history (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  event_id bigint NOT NULL REFERENCES social_event, actor bigint NOT NULL REFERENCES party,
  reviewer bigint NOT NULL REFERENCES party, ref_id bigint NOT NULL REFERENCES external_event_ref,
  source_url text NOT NULL, action text NOT NULL CHECK(action IN ('grant','revoke','publish')), evidence text NOT NULL,
  transaction_id xid8 NOT NULL DEFAULT pg_current_xact_id(), created_at timestamptz NOT NULL DEFAULT now()
);
CREATE UNIQUE INDEX agenda_editorial_once ON agenda_editorial_history(event_id) WHERE action='publish';
CREATE FUNCTION agenda_editorial_immutable() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN RAISE EXCEPTION 'Editorial audit is append-only'; END $$;
CREATE TRIGGER agenda_editorial_immutable BEFORE DELETE OR UPDATE ON agenda_editorial_history
  FOR EACH ROW EXECUTE FUNCTION agenda_editorial_immutable();

INSERT INTO workflow_state(id,workflow_id,code,name_es,name_en,sort_order,terminal,active,created_at,updated_at,version)
SELECT '35fd39a1-16f9-4131-9a18-be6c589b5851',id,'editorially_announced','Anuncio editorial','Editorial listing',25,false,true,now(),now(),1
FROM workflow_definition WHERE code='social-event-lifecycle' AND active;
INSERT INTO workflow_state_capability(id,state_id,capability_code,enabled,created_at,updated_at,version)
VALUES(gen_random_uuid(),'35fd39a1-16f9-4131-9a18-be6c589b5851','public-listable',true,now(),now(),1);
CREATE FUNCTION agenda_editorial_capability() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.state_id='35fd39a1-16f9-4131-9a18-be6c589b5851' AND NEW.enabled AND NEW.capability_code<>'public-listable'
  THEN RAISE EXCEPTION 'Only public listing is supported for editorial announcements'; END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER agenda_editorial_capability BEFORE INSERT OR UPDATE ON workflow_state_capability
FOR EACH ROW EXECUTE FUNCTION agenda_editorial_capability();
INSERT INTO workflow_transition(id,workflow_id,from_state_id,to_state_id,requires_review,requires_distinct_approver,active,created_at,version)
SELECT gen_random_uuid(),e.workflow_id,s.id,e.id,false,false,true,now(),1 FROM workflow_state e
JOIN workflow_state s ON s.workflow_id=e.workflow_id AND s.code='planning' AND s.active
WHERE e.code='editorially_announced' AND e.id='35fd39a1-16f9-4131-9a18-be6c589b5851';

CREATE FUNCTION agenda_editorial_entry() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.workflow_state_id='35fd39a1-16f9-4131-9a18-be6c589b5851' AND
    (TG_OP='INSERT' OR OLD.workflow_state_id IS DISTINCT FROM NEW.workflow_state_id
     OR (directory_social_event_metadata_is_public(NEW.metadata)
         AND (NOT directory_social_event_metadata_is_public(OLD.metadata)
              OR OLD.organizer_party_id IS DISTINCT FROM NEW.organizer_party_id))) THEN
    IF TG_OP='INSERT' OR NEW.organizer_party_id IS DISTINCT FROM 'system:event-discovery' OR NOT EXISTS
      (SELECT FROM agenda_editorial_history h JOIN external_event_ref r ON r.id=h.ref_id AND r.event_id=h.event_id
       WHERE h.event_id=NEW.id AND h.action='publish' AND h.transaction_id=pg_current_xact_id())
    THEN RAISE EXCEPTION 'An approved original is required'; END IF;
  END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER agenda_editorial_entry BEFORE INSERT OR UPDATE OF workflow_state_id, metadata, organizer_party_id ON social_event
  FOR EACH ROW EXECUTE FUNCTION agenda_editorial_entry();

CREATE FUNCTION agenda_editorial_source(target bigint) RETURNS SETOF external_event_ref LANGUAGE sql STABLE AS $$
 SELECT r.* FROM external_event_ref r JOIN social_event e ON e.id=r.event_id
 WHERE e.id=target AND e.organizer_party_id='system:event-discovery' AND e.start_time>now()
 AND (e.end_time IS NULL OR e.end_time>now()) AND lower(trim(r.city))='quito'
 AND (r.country_code IS NULL OR upper(r.country_code)='EC') AND r.missing_runs=0
 AND r.source_status IN ('draft:active','draft:announced','draft:on_sale') AND r.source_url LIKE 'https://%'
 AND NOT EXISTS(SELECT FROM external_event_ref other WHERE other.event_id=target AND other.id<>r.id)
$$;

CREATE FUNCTION agenda_editorial_review(target bigint, actor_id bigint, reviewer_id bigint, operation text, reason text)
RETURNS boolean LANGUAGE plpgsql AS $$
DECLARE
  ev social_event%ROWTYPE;
  src external_event_ref%ROWTYPE;
  permission agenda_editorial_grant%ROWTYPE;
  mandate agenda_editorial_mandate%ROWTYPE;
  proposed jsonb;
BEGIN
  IF operation NOT IN ('grant','revoke','preview','publish') OR operation IS NULL THEN RETURN false; END IF;
  SELECT * INTO STRICT ev FROM social_event WHERE id=target FOR UPDATE;
  PERFORM id FROM external_event_ref WHERE event_id=target ORDER BY id FOR UPDATE;
  IF operation IN ('grant','revoke') THEN
    IF actor_id=reviewer_id OR coalesce(btrim(reason),'')='' OR NOT EXISTS(SELECT FROM party WHERE id=reviewer_id)
    THEN RETURN false; END IF;
    SELECT * INTO mandate FROM agenda_editorial_mandate WHERE event_id=target AND issuer=actor_id AND expires_at>clock_timestamp() FOR SHARE;
    IF NOT FOUND THEN RETURN false; END IF;
  ELSE
    IF actor_id<>reviewer_id THEN RETURN false; END IF;
    SELECT m.* INTO mandate FROM agenda_editorial_mandate m JOIN agenda_editorial_grant g USING(event_id,issuer)
      WHERE g.event_id=target AND g.reviewer=actor_id AND m.expires_at>clock_timestamp() FOR SHARE OF m;
    IF NOT FOUND THEN RETURN false; END IF;
  END IF;
  SELECT * INTO permission FROM agenda_editorial_grant WHERE event_id=target AND reviewer=reviewer_id FOR UPDATE;
  IF operation='revoke' THEN
    IF permission.issuer IS DISTINCT FROM actor_id THEN RETURN false; END IF;
    DELETE FROM agenda_editorial_grant WHERE event_id=target AND reviewer=reviewer_id;
    INSERT INTO agenda_editorial_history(event_id,actor,reviewer,ref_id,source_url,action,evidence)
      VALUES(target,actor_id,reviewer_id,permission.ref_id,permission.source_url,operation,reason);
    RETURN true;
  END IF;
  SELECT * INTO src FROM agenda_editorial_source(target);
  IF NOT FOUND THEN RETURN false; END IF;
  IF operation IN ('preview','publish') THEN
    IF permission.ref_id IS DISTINCT FROM src.id OR permission.source_url IS DISTINCT FROM src.source_url
      OR permission.expires_at<=clock_timestamp() THEN RETURN false; END IF;
    IF EXISTS(SELECT FROM agenda_editorial_history h JOIN directory_public_event d ON d.id=h.event_id
      WHERE h.event_id=target AND h.action='publish' AND h.actor=actor_id AND h.ref_id=src.id)
      THEN RETURN ev.workflow_state_id='35fd39a1-16f9-4131-9a18-be6c589b5851'; END IF;
    IF permission.event_version IS DISTINCT FROM ev.updated_at THEN RETURN false; END IF;
  END IF;
  IF NOT EXISTS(SELECT FROM workflow_state s JOIN workflow_definition w ON w.id=s.workflow_id
    WHERE s.id=ev.workflow_state_id AND s.code='planning' AND s.active AND w.code='social-event-lifecycle' AND w.active)
    OR ev.metadata IS NULL OR NOT pg_input_is_valid(ev.metadata,'jsonb') THEN RETURN false; END IF;
  IF jsonb_typeof(ev.metadata::jsonb)<>'object' THEN RETURN false; END IF;
  IF (SELECT count(*)<>count(DISTINCT key) FROM json_each(ev.metadata::json))
    OR (ev.metadata::jsonb->'isPublic') IS DISTINCT FROM 'false'::jsonb THEN RETURN false; END IF;
  proposed=jsonb_set(ev.metadata::jsonb,'{isPublic}','true');
  IF NOT directory_social_event_metadata_is_public(proposed::text) THEN RETURN false; END IF;
  IF operation='grant' THEN
    IF permission.issuer IS NOT NULL AND permission.issuer<>actor_id THEN RETURN false; END IF;
    INSERT INTO agenda_editorial_grant VALUES(target,reviewer_id,actor_id,src.id,ev.updated_at,src.source_url,mandate.expires_at,reason)
      ON CONFLICT(event_id,reviewer) DO UPDATE SET ref_id=excluded.ref_id,event_version=excluded.event_version,
      source_url=excluded.source_url,expires_at=excluded.expires_at,evidence=excluded.evidence;
  ELSIF operation='preview' THEN RETURN true;
  END IF;
  INSERT INTO agenda_editorial_history(event_id,actor,reviewer,ref_id,source_url,action,evidence)
    VALUES(target,actor_id,reviewer_id,src.id,src.source_url,operation,coalesce(nullif(reason,''),permission.evidence));
  IF operation='publish' THEN
    UPDATE social_event SET workflow_state_id='35fd39a1-16f9-4131-9a18-be6c589b5851',metadata=proposed::text,updated_at=now() WHERE id=target;
    IF NOT EXISTS(SELECT FROM directory_public_event WHERE id=target) THEN RAISE EXCEPTION 'Public projection rejected original'; END IF;
  END IF;
  RETURN true;
EXCEPTION WHEN NO_DATA_FOUND THEN RETURN false;
END $$;
COMMIT;
