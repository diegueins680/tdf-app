-- Adds the Jam event type (EVT-CREATE-ENTRY-001). Production starts with
-- RUN_MIGRATIONS=false, so the boot seed in TDF.Catalog.Seed never reaches it.
-- Insert-only and idempotent: an existing `jam` row is left as it is, and the
-- catalog revision moves only when the row is created.
BEGIN;
WITH inserted AS (
  INSERT INTO event_type
    (catalog_id, code, name_es, name_en, current_slug, sort_order, active, workflow_state_id, published_revision, version)
  SELECT catalog.id, 'jam', 'Jam', 'Jam', 'jam', 2, TRUE, state.id, 1, 1
  FROM catalog_definition catalog
  JOIN workflow_state state ON state.workflow_id = catalog.workflow_id AND state.code = 'published'
  WHERE catalog.code = 'event-types'
  ON CONFLICT (code) DO NOTHING
  RETURNING catalog_id
)
UPDATE catalog_definition catalog
SET cache_revision = catalog.cache_revision + 1, updated_at = CURRENT_TIMESTAMP
WHERE catalog.id IN (SELECT catalog_id FROM inserted);
COMMIT;
