BEGIN;
INSERT INTO social_event(id,title,start_time,end_time) VALUES(890,'Recording consent fixture',now()+interval '1 day',now()+interval '2 days');
INSERT INTO event_ticket_tier(id,event_id,code,name,price_cents,currency,quantity_total,quantity_sold,is_active,requires_recording_consent)
VALUES(890,890,'MUSICO','Musico',500,'USD',100,0,true,true),
      (891,890,'PUBLICO','Publico',1000,'USD',100,0,true,false);
INSERT INTO event_ticket_checkout_policy(id,event_id,policy_version,currency,buyer_fee_bps,organizer_fee_bps,tax_bps,terms_version,terms_summary,refund_policy,approval_status,active,approved_at,approved_by,max_tickets_per_order)
VALUES('89000000-0000-4000-8000-000000000001',890,'consent-v1','USD',0,0,0,'v1','Consent test','Refund test','approved',true,now(),'fixture',4);

CREATE FUNCTION pg_temp.consent_order(oid bigint,tier bigint,price bigint,consent text,accepted timestamptz) RETURNS void LANGUAGE plpgsql AS $$
DECLARE cid uuid:=gen_random_uuid(); h text:=encode(digest(oid::text,'sha256'),'hex');
BEGIN
 INSERT INTO event_ticket_order(id,event_id,tier_id,buyer_name,buyer_email,quantity,amount_cents,currency,status,original_amount_cents,payment_method)
 VALUES(oid,890,tier,'Fixture','fixture@example.invalid',1,price,'USD','pending',price,'paypal');
 INSERT INTO commerce_checkout_session(id,domain_type,domain_order_id,status,environment,currency,subtotal_minor,tax_minor,total_minor,customer_email,lookup_token_hash,idempotency_key,expires_at)
 VALUES(cid,'event_ticket_order',oid::text,'awaiting_payment','sandbox','USD',price,0,price,'fixture@example.invalid',h,'consent-checkout-idempotency-'||oid,now()+interval '10 minutes');
 INSERT INTO event_ticket_checkout_runtime(order_id,event_id,tier_id,checkout_id,policy_id,policy_version,lookup_token_hash,create_idempotency_key,create_request_sha256,quantity,currency,unit_price_minor,gross_face_value_minor,discount_minor,net_face_value_minor,buyer_fee_bps,buyer_fee_minor,organizer_fee_bps,organizer_fee_minor,tax_bps,tax_minor,checkout_total_minor,organizer_payable_minor,platform_fee_minor,terms_version,terms_accepted_at,hold_expires_at,recording_consent_version,recording_consent_accepted_at)
 VALUES(oid,890,tier,cid,'89000000-0000-4000-8000-000000000001','consent-v1',h,'consent-runtime-idempotency-'||oid,h,1,'USD',price,price,0,price,0,0,0,0,0,0,price,price,0,'v1',now(),now()+interval '10 minutes',consent,accepted);
END $$;
SELECT pg_temp.consent_order(891,890,500,'recording-consent-v1-2026-12-01',now());
SELECT pg_temp.consent_order(892,891,1000,NULL,NULL);
DO $$ BEGIN
 IF (SELECT count(*) FROM event_ticket_checkout_runtime WHERE event_id=890) <> 2 THEN RAISE EXCEPTION 'Consented and unrestricted orders were not both held'; END IF;
 BEGIN
  PERFORM pg_temp.consent_order(893,890,500,NULL,NULL);
  RAISE EXCEPTION 'Old writer held a consent tier without consent';
 EXCEPTION WHEN check_violation THEN
  IF SQLERRM NOT LIKE '%requires recording consent%' THEN RAISE; END IF;
 END;
 BEGIN
  PERFORM pg_temp.consent_order(894,890,500,'recording-consent-v1-2026-12-01',NULL);
  RAISE EXCEPTION 'Consent without acceptance time was accepted';
 EXCEPTION WHEN check_violation THEN
  IF SQLERRM NOT LIKE '%event_ticket_recording_consent_evidence%' THEN RAISE; END IF;
 END;
 BEGIN
  UPDATE event_ticket_checkout_runtime SET recording_consent_version=NULL, recording_consent_accepted_at=NULL WHERE order_id=891;
  RAISE EXCEPTION 'Recorded consent was mutable';
 EXCEPTION WHEN check_violation THEN
  IF SQLERRM NOT LIKE '%recording consent is immutable%' THEN RAISE; END IF;
 END;
END $$;
ROLLBACK;
