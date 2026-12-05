BEGIN;

-- Rollback de 2026-12-01_artist_tip_payphone (ADR 0137).
-- Se niega a ejecutarse si existe alguna propina pagada: ese dinero ya se
-- repartió y su evidencia (checkout, intento, recibo) no se reescribe. Los
-- checkouts canónicos de las propinas pendientes se conservan como historial.

DO $$ DECLARE paid_exists BOOLEAN := FALSE; BEGIN
  IF to_regclass('artist_tip_charge') IS NOT NULL THEN
    EXECUTE 'SELECT EXISTS (SELECT 1 FROM artist_tip_charge WHERE status = ''paid'')' INTO paid_exists;
  END IF;
  IF paid_exists THEN
    RAISE EXCEPTION 'artist tip payphone rollback refused: paid artist tips exist';
  END IF;
END $$;

DROP TRIGGER IF EXISTS trg_artist_tip_sync_verified_checkout ON commerce_checkout_session;
DROP TRIGGER IF EXISTS trg_artist_tip_require_verified_payment ON commerce_checkout_session;
DROP FUNCTION IF EXISTS artist_tip_sync_verified_checkout();
DROP FUNCTION IF EXISTS artist_tip_checkout_require_verified_payment();

-- DROP TABLE elimina también sus triggers.
DROP TABLE IF EXISTS artist_tip_charge;
DROP FUNCTION IF EXISTS artist_tip_charge_guard_insert();
DROP FUNCTION IF EXISTS artist_tip_charge_guard();
DROP FUNCTION IF EXISTS artist_tip_charge_transition_allowed(TEXT, TEXT);

DELETE FROM revenue_feature_flag WHERE flag_key = 'fans.artist_tips_payphone';

COMMIT;
