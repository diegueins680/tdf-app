"""Print a single rollback-only psql script comparing every bounded transition."""
import json
from finance_model import ACTIONS, Action, graph, step

def literal(v):
    return "'" + json.dumps(v, separators=(',', ':')).replace("'", "''") + "'::jsonb"

print("""\\set ON_ERROR_STOP on
BEGIN;
CREATE TEMP TABLE principals(actor bigint);
WITH a AS (INSERT INTO party(display_name,is_org,created_at) VALUES ('Synthetic studio principal',false,now()) RETURNING id)
INSERT INTO principals SELECT id FROM a;
INSERT INTO content_storage_account(party_id) SELECT actor FROM principals;
CREATE TEMP TABLE fixture(asset uuid,sponsor bigint);
INSERT INTO fixture VALUES(gen_random_uuid(),NULL);
INSERT INTO content_storage_upload(id,owner_party_id,request_key,fingerprint,byte_size,destination,visibility,file_name,media_type,sha256,status,lease_id,lease_until,completed_at)
SELECT asset,actor,repeat('a',64),repeat('b',64),1,'tdf','private','synthetic.txt','text/plain',repeat('c',64),'completed',gen_random_uuid(),now(),now() FROM fixture,principals;
SELECT event_production_new('refinement-fixture','Synthetic event','Test','2027-07-01',false,(SELECT actor FROM principals));
SELECT event_production_act('refinement-fixture',actor,true,false,'studio-sponsor','{"name":"Fixture","cashMinor":2,"kindMinor":0}') FROM principals;
UPDATE fixture SET sponsor=(SELECT id FROM event_production_sponsor WHERE edition='refinement-fixture');""")

def invocation(action):
    payload = {} if action.verb=='sign' else {'ref':action.reference,'minor':action.amount}
    return ("event_production_act('refinement-fixture',(SELECT actor FROM principals),"
            + str(action.finance).lower()+",false,'studio-"+action.verb+"',"+literal(payload)
            +" || (SELECT jsonb_build_object('sponsor',sponsor,'asset',asset) FROM fixture))")

for i,(prior,trace) in enumerate(graph().items()):
    print('SAVEPOINT state;')
    for action in trace: print('SELECT '+invocation(action)+';')
    for j,action in enumerate(ACTIONS):
        expected=step(prior,action)
        observed=prior if expected is None else expected
        print('SAVEPOINT edge;')
        print(f"""DO $$ DECLARE accepted boolean:=true; posted jsonb; signed boolean; BEGIN
          BEGIN PERFORM {invocation(action)}; EXCEPTION WHEN raise_exception THEN accepted:=false; END;
          IF accepted IS DISTINCT FROM {str(expected is not None).lower()} THEN RAISE EXCEPTION 'edge {i}/{j}: acceptance mismatch'; END IF;
          SELECT s.signed INTO signed FROM event_production_sponsor s WHERE s.id=(SELECT sponsor FROM fixture);
          SELECT coalesce(jsonb_object_agg(c.ref,f.amount_cents),'{{}}'::jsonb) INTO posted
            FROM event_production_credit c JOIN event_finance_entry f ON f.id=c.ledger WHERE c.edition='refinement-fixture';
          IF posted<>{literal(dict(observed.credits))} OR signed IS DISTINCT FROM {str(observed.signed).lower()} THEN
            RAISE EXCEPTION 'edge {i}/{j}: durable ledger mismatch'; END IF;
        END $$;
        ROLLBACK TO edge; RELEASE edge;""")
    print('ROLLBACK TO state; RELEASE state;')
# The ordinary finance editor can correct notes or void a reconciled receipt.
# Exercise that separate entry point after the bounded studio-action graph.
sign = invocation(Action(True, 'sign', '', 0))
original = invocation(Action(True, 'credit', 'original', 2))
replacement = invocation(Action(True, 'credit', 'replacement', 2))
print(f"""DO $$ DECLARE ledger_id bigint; desk jsonb; refused boolean:=false; BEGIN
  PERFORM {sign};
  PERFORM {original};
  SELECT ledger INTO STRICT ledger_id FROM event_production_credit WHERE edition='refinement-fixture' AND ref='original';
  UPDATE event_finance_entry SET concept='Receipt note corrected' WHERE id=ledger_id;
  BEGIN
    UPDATE event_finance_entry SET amount_cents=1 WHERE id=ledger_id;
    RAISE EXCEPTION 'A linked credit was repriced';
  EXCEPTION WHEN SQLSTATE 'PT409' THEN NULL; END;
  BEGIN
    UPDATE event_finance_entry SET direction='expense' WHERE id=ledger_id;
    RAISE EXCEPTION 'A linked credit changed direction';
  EXCEPTION WHEN SQLSTATE 'PT409' THEN NULL; END;
  UPDATE event_finance_entry SET status='void' WHERE id=ledger_id;
  SELECT event_production_desk('refinement-fixture',actor,true,false) INTO desk FROM principals;
  IF (desk#>>'{{sponsors,0,received}}')::bigint IS DISTINCT FROM 0 OR (desk->>'cashMinor')::bigint IS DISTINCT FROM 0
    THEN RAISE EXCEPTION 'Voided receipt still counted'; END IF;
  BEGIN PERFORM {original}; EXCEPTION WHEN raise_exception THEN refused:=true; END;
  IF NOT refused THEN RAISE EXCEPTION 'Voided reference accepted on retry'; END IF;
  PERFORM {replacement};
  PERFORM {replacement};
  SELECT event_production_desk('refinement-fixture',actor,true,false) INTO desk FROM principals;
  IF (desk#>>'{{sponsors,0,received}}')::bigint IS DISTINCT FROM 2 OR (desk->>'cashMinor')::bigint IS DISTINCT FROM 2
    THEN RAISE EXCEPTION 'Replacement receipt counted incorrectly'; END IF;
  BEGIN
    UPDATE event_finance_entry SET status='posted' WHERE id=ledger_id;
    RAISE EXCEPTION 'A voided credit was restored';
  EXCEPTION WHEN SQLSTATE 'PT409' THEN NULL; END;
END $$;""")
# Ticket money settles outside the manual ledger. The production cash balance
# must still match the event finance summary: paid orders count, refunds subtract,
# pending orders and other currencies do not count.
print("""DO $$ DECLARE desk jsonb; event_key bigint; tier_key bigint; BEGIN
  SELECT event_id INTO STRICT event_key FROM event_production_edition WHERE slug='refinement-fixture';
  INSERT INTO event_ticket_tier(event_id,code,name,price_cents,currency,quantity_total,quantity_sold,is_active)
    VALUES(event_key,'general','General',500,'USD',10,0,true) RETURNING id INTO tier_key;
  INSERT INTO event_ticket_order(event_id,tier_id,quantity,amount_cents,currency,status,purchased_at) VALUES
    (event_key,tier_key,1,500,'USD','paid',now()),(event_key,tier_key,1,500,'USD','paid',now()),
    (event_key,tier_key,1,300,'USD','refunded',now()),(event_key,tier_key,1,700,'USD','pending',now()),
    (event_key,tier_key,1,900,'EUR','paid',now());
  SELECT event_production_desk('refinement-fixture',actor,true,false) INTO desk FROM principals;
  IF (desk->>'cashMinor')::bigint IS DISTINCT FROM 2+500+500-300
    THEN RAISE EXCEPTION 'Ticket settlements counted incorrectly in the production cash balance: %',desk->>'cashMinor'; END IF;
END $$;""")
print("ROLLBACK; SELECT '7 states; all 70 concrete transitions match' AS result;")
