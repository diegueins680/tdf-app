-- psql -X -v ON_ERROR_STOP=1 -f party_social_metrics.sql against a disposable PostgreSQL.
-- A narrow copy of the contact table; synthetic contacts only. Everything rolls back.
BEGIN;
CREATE SCHEMA party_social_metric_rehearsal;
SET LOCAL search_path=party_social_metric_rehearsal,public;
CREATE TABLE party(id bigint PRIMARY KEY, display_name text);
INSERT INTO party VALUES (1,'Banda de prueba'),(2,'Espacio de prueba');
\ir ../../sql/2027-01-02_party_social_metrics.sql
BEGIN;
SET LOCAL search_path=party_social_metric_rehearsal,public;
SELECT party_social_metric_record(1,'Instagram','2027-01-02',312,16,20,'Musician/band',false);
SELECT party_social_metric_record(1,'instagram','2027-02-01',400);
SELECT party_social_metric_record(2,'instagram','2027-01-02',1579,110,94,'  ',NULL);
-- The same day again replaces the figures instead of adding a row.
SELECT party_social_metric_record(2,'instagram','2027-01-02',1600,110,95);
DO $$
DECLARE n integer;
BEGIN
  SELECT count(*) INTO n FROM party_social_metric;
  IF n <> 3 THEN RAISE EXCEPTION 'expected 3 rows, found %', n; END IF;
  IF (SELECT follower_count FROM party_social_metric_latest WHERE party_id=1 AND platform='instagram') <> 400 THEN
    RAISE EXCEPTION 'latest view must return the newest day'; END IF;
  IF (SELECT follower_count FROM party_social_metric_latest WHERE party_id=2) <> 1600 THEN
    RAISE EXCEPTION 'same-day record must replace the figures'; END IF;
  IF (SELECT category FROM party_social_metric WHERE party_id=2) IS NOT NULL THEN
    RAISE EXCEPTION 'blank category must be stored as null'; END IF;
  IF (SELECT array_agg(party_id ORDER BY follower_count DESC) FROM party_social_metric_latest WHERE platform='instagram') <> ARRAY[2,1]::bigint[] THEN
    RAISE EXCEPTION 'contacts must sort by followers'; END IF;
  BEGIN
    PERFORM party_social_metric_record(1,'instagram','2027-03-01',-1);
    RAISE EXCEPTION 'negative followers must be refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    PERFORM party_social_metric_record(1,'my space','2027-03-01',5);
    RAISE EXCEPTION 'malformed network name must be refused';
  EXCEPTION WHEN check_violation THEN NULL; END;
  BEGIN
    PERFORM party_social_metric_record(99,'instagram','2027-03-01',5);
    RAISE EXCEPTION 'unknown contact must be refused';
  EXCEPTION WHEN foreign_key_violation THEN NULL; END;
  DELETE FROM party WHERE id=1;
  IF EXISTS (SELECT FROM party_social_metric WHERE party_id=1) THEN
    RAISE EXCEPTION 'deleting a contact must remove its figures'; END IF;
END $$;
ROLLBACK;
DROP SCHEMA party_social_metric_rehearsal CASCADE;
SELECT 'party social metrics OK' AS result;
