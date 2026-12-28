-- MKT-MERCH-DISCOUNT-001 database rules. Runs inside a transaction that the
-- caller rolls back. Expects one approved store to exist (the caller's).
DO $assertions$
DECLARE
  store_a UUID;
  owner_id BIGINT;
  code_id UUID;
BEGIN
  SELECT id, primary_owner_party_id INTO store_a, owner_id FROM merch_store ORDER BY created_at LIMIT 1;
  IF store_a IS NULL THEN RAISE EXCEPTION 'fixture: a store is required'; END IF;

  -- 1. Code text is stored upper case, 3 to 32 characters.
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,created_by) VALUES (store_a,'amigos',  'percent',1000,owner_id);
    RAISE EXCEPTION 'expected: lower-case code refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,created_by) VALUES (store_a,'AB','percent',1000,owner_id);
    RAISE EXCEPTION 'expected: short code refused';
  EXCEPTION WHEN check_violation THEN NULL; END;

  -- 2. A code is a percentage or a fixed amount, never both, never neither.
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,amount_minor,created_by) VALUES (store_a,'BOTH','percent',1000,500,owner_id);
    RAISE EXCEPTION 'expected: percent with amount refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,created_by) VALUES (store_a,'NONE','fixed',owner_id);
    RAISE EXCEPTION 'expected: fixed without amount refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,created_by) VALUES (store_a,'TOOMUCH','percent',10001,owner_id);
    RAISE EXCEPTION 'expected: more than 100 percent refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,starts_at,ends_at,created_by)
      VALUES (store_a,'BACKWARDS','percent',1000,now(),now()-interval '1 day',owner_id);
    RAISE EXCEPTION 'expected: end before start refused';
  EXCEPTION WHEN check_violation THEN NULL; END;

  -- 3. Unique within a store.
  INSERT INTO merch_discount_code(store_id,code,discount_kind,percent_bps,created_by)
    VALUES (store_a,'RULES10','percent',1000,owner_id) RETURNING id INTO code_id;
  BEGIN
    INSERT INTO merch_discount_code(store_id,code,discount_kind,amount_minor,created_by) VALUES (store_a,'RULES10','fixed',500,owner_id);
    RAISE EXCEPTION 'expected: duplicate code in one store refused';
  EXCEPTION WHEN unique_violation THEN NULL; END;

  -- 4. Terms are immutable; only the switch moves. Codes are never deleted.
  BEGIN
    UPDATE merch_discount_code SET percent_bps=9000 WHERE id=code_id;
    RAISE EXCEPTION 'expected: changing terms refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    UPDATE merch_discount_code SET max_redemptions=1 WHERE id=code_id;
    RAISE EXCEPTION 'expected: changing the cap refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  UPDATE merch_discount_code SET active=FALSE, updated_at=now(), version=version+1 WHERE id=code_id;
  IF (SELECT active FROM merch_discount_code WHERE id=code_id) THEN RAISE EXCEPTION 'switching a code off must work'; END IF;
  BEGIN
    DELETE FROM merch_discount_code WHERE id=code_id;
    RAISE EXCEPTION 'expected: deleting a code refused';
  EXCEPTION WHEN OTHERS THEN
    IF SQLERRM LIKE 'expected:%' THEN RAISE; END IF;
  END;

  -- 5. A redemption must belong to an order and repeat its discount.
  BEGIN
    INSERT INTO merch_discount_redemption(order_id,discount_code_id,store_id,code,discount_minor,terms_snapshot)
      VALUES (gen_random_uuid(),code_id,store_a,'RULES10',100,'{}'::jsonb);
    RAISE EXCEPTION 'expected: redemption without an order refused';
  EXCEPTION WHEN check_violation OR foreign_key_violation THEN NULL; END;

  -- 6. Lead time bounds.
  BEGIN
    UPDATE merch_product SET lead_time_days=0 WHERE id=(SELECT id FROM merch_product LIMIT 1);
    IF FOUND THEN RAISE EXCEPTION 'expected: lead time of zero days refused'; END IF;
  EXCEPTION WHEN check_violation THEN NULL; END;

  -- 7. A new code starts with no uses.
  IF merch_discount_code_uses(code_id) <> 0 THEN RAISE EXCEPTION 'a new code has no uses'; END IF;
END
$assertions$;
