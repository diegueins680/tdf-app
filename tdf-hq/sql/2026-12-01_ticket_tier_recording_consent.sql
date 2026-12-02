-- Explicit opt-in per ticket tier: a tier can require the buyer to accept that
-- the organizer records their participation (for example the musician tier of
-- a jam session). Existing tiers keep requiring nothing; no row is rewritten.
-- The public checkout runtime stores which consent wording was accepted and
-- when, next to the ticket terms it already records.
BEGIN;
ALTER TABLE event_ticket_tier
  ADD COLUMN IF NOT EXISTS requires_recording_consent BOOLEAN NOT NULL DEFAULT FALSE;
ALTER TABLE event_ticket_checkout_runtime
  ADD COLUMN IF NOT EXISTS recording_consent_version TEXT,
  ADD COLUMN IF NOT EXISTS recording_consent_accepted_at TIMESTAMPTZ;

DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM pg_constraint
    WHERE conrelid='event_ticket_checkout_runtime'::regclass
      AND conname='event_ticket_recording_consent_evidence') THEN
    ALTER TABLE event_ticket_checkout_runtime ADD CONSTRAINT event_ticket_recording_consent_evidence CHECK (
      (recording_consent_version IS NULL) = (recording_consent_accepted_at IS NULL)
      AND (recording_consent_version IS NULL
        OR length(btrim(recording_consent_version)) BETWEEN 1 AND 80));
  END IF;
END $$;

-- A separate trigger (not a change to event_ticket_checkout_validate_runtime) so
-- that re-applying the original runtime migration cannot drop this protection.
-- A writer that omits the consent cannot hold seats of a tier that requires it,
-- and the recorded acceptance never changes after creation.
CREATE OR REPLACE FUNCTION event_ticket_checkout_recording_consent_guard()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF TG_OP = 'UPDATE' THEN
    IF ROW(NEW.recording_consent_version, NEW.recording_consent_accepted_at)
       IS DISTINCT FROM ROW(OLD.recording_consent_version, OLD.recording_consent_accepted_at) THEN
      RAISE EXCEPTION 'Event ticket recording consent is immutable after creation'
        USING ERRCODE='23514';
    END IF;
  ELSIF NEW.recording_consent_version IS NULL AND EXISTS (
      SELECT 1 FROM event_ticket_tier
      WHERE id = NEW.tier_id AND requires_recording_consent) THEN
    RAISE EXCEPTION 'Ticket tier requires recording consent before seats can be held'
      USING ERRCODE='23514';
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS trg_event_ticket_checkout_recording_consent
  ON event_ticket_checkout_runtime;
CREATE TRIGGER trg_event_ticket_checkout_recording_consent
  BEFORE INSERT OR UPDATE ON event_ticket_checkout_runtime
  FOR EACH ROW EXECUTE FUNCTION event_ticket_checkout_recording_consent_guard();
COMMIT;
