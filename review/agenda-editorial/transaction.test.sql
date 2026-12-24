-- Only load on an owned disposable database after the canonical migration batch.
BEGIN;
INSERT INTO party(id,display_name,is_org,created_at) VALUES(919141,'Issuer',false,now()),(919142,'Reviewer',false,now());
INSERT INTO venue(name,city) VALUES('Review fixture venue','Quito') RETURNING id AS fixture_venue \gset
INSERT INTO social_event(id,organizer_party_id,title,start_time,venue_id,event_type_id,workflow_state_id,metadata)
SELECT 919143252,'system:event-discovery','Original',now()+interval '4 days',:fixture_venue,t.id,s.id,
'{"isPublic":false,"ticketUrl":"https://example.test/seller","imageUrl":"https://example.test/poster"}'
FROM event_type t CROSS JOIN workflow_state s JOIN workflow_definition w ON w.id=s.workflow_id
WHERE t.code='concert' AND s.code='planning' AND w.code='social-event-lifecycle';
INSERT INTO external_event_ref(event_id,provider,external_id,city,source_url,source_status,missing_runs,last_seen_at)
VALUES(919143252,'ticketmaster','fixture-original','Quito','https://example.test/seller','draft:on_sale',0,now());
DO $$
DECLARE ev bigint=919143252; a bigint=919141; b bigint=919142;
BEGIN
  ASSERT NOT agenda_editorial_review(ev,a,b,'grant','unappointed');
  INSERT INTO agenda_editorial_mandate VALUES(ev,a,now()+interval '1 hour','fixture mandate');
  ASSERT NOT agenda_editorial_review(ev,a,a,'grant','self');
  ASSERT NOT agenda_editorial_review(ev+1,a,b,'grant','other record');
  BEGIN
    UPDATE social_event SET workflow_state_id='35fd39a1-16f9-4131-9a18-be6c589b5851' WHERE id=ev;
    RAISE EXCEPTION USING ERRCODE='23514',MESSAGE='direct transition unexpectedly succeeded';
  EXCEPTION WHEN raise_exception THEN NULL;
  END;
  ASSERT agenda_editorial_review(ev,a,b,'grant','review');
  ASSERT agenda_editorial_review(ev,a,b,'revoke','withdrawn');
  ASSERT NOT agenda_editorial_review(ev,b,b,'publish','');
  ASSERT agenda_editorial_review(ev,a,b,'grant','renewed');
  UPDATE social_event SET updated_at=clock_timestamp() WHERE id=ev;
  ASSERT NOT agenda_editorial_review(ev,b,b,'publish','');
  ASSERT agenda_editorial_review(ev,a,b,'grant','new revision');
  UPDATE external_event_ref SET source_status='suppressed' WHERE event_id=ev;
  ASSERT NOT agenda_editorial_review(ev,b,b,'publish','');
  UPDATE external_event_ref SET source_status='draft:on_sale' WHERE event_id=ev;
  UPDATE social_event SET organizer_party_id='unrelated' WHERE id=ev;
  ASSERT NOT agenda_editorial_review(ev,b,b,'publish','');
  UPDATE social_event SET organizer_party_id='system:event-discovery' WHERE id=ev;
  ASSERT agenda_editorial_review(ev,b,b,'publish','');
  ASSERT agenda_editorial_review(ev,b,b,'publish','');
  ASSERT (SELECT count(*)=1 FROM directory_public_event WHERE id=ev);
  ASSERT (SELECT count(*)=1 FROM agenda_editorial_history WHERE event_id=ev AND action='publish');
  ASSERT (SELECT metadata::jsonb->>'ticketUrl'='https://example.test/seller' AND metadata::jsonb->>'imageUrl'='https://example.test/poster' FROM social_event WHERE id=ev);
  BEGIN
    INSERT INTO workflow_state_capability(id,state_id,capability_code,enabled,created_at,updated_at,version)
      VALUES(gen_random_uuid(),'35fd39a1-16f9-4131-9a18-be6c589b5851','ticket-purchase',true,now(),now(),1);
    RAISE EXCEPTION USING ERRCODE='23514',MESSAGE='native capability unexpectedly enabled';
  EXCEPTION WHEN raise_exception THEN NULL;
  END;
END $$;
ROLLBACK;
