#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
database_url="${TDF_AUTOMIG_TEST_DATABASE_URL:?Set TDF_AUTOMIG_TEST_DATABASE_URL to an isolated empty PostgreSQL database}"
server_bin="${TDF_AUTOMIG_SERVER_BIN:?Set TDF_AUTOMIG_SERVER_BIN to the candidate backend executable}"
server_port="${TDF_AUTOMIG_SERVER_PORT:-18881}"
server_log="${TMPDIR:-/tmp}/tdf-automatic-migrations-${$}.log"
migration_sql="${TMPDIR:-/tmp}/tdf-production-migrations-${$}.sql"
server_pid=""

stop_server() {
  if [ -z "${server_pid}" ]; then
    return
  fi
  kill "${server_pid}" >/dev/null 2>&1 || true
  wait "${server_pid}" >/dev/null 2>&1 || true
  server_pid=""
}
cleanup() {
  stop_server
  rm -f "${migration_sql}"
}
trap cleanup EXIT INT TERM

if [ ! -x "${server_bin}" ]; then
  echo "Candidate backend executable is missing or not executable: ${server_bin}" >&2
  exit 1
fi

existing_tables="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT count(*) FROM pg_class WHERE relnamespace='public'::regnamespace AND relkind IN ('r','p');")"
if [ "${existing_tables}" != "0" ]; then
  echo "Automatic migration test requires an empty isolated database; found ${existing_tables} tables" >&2
  exit 1
fi

psql "${database_url}" -X -v ON_ERROR_STOP=1 \
  -f "${repo_root}/scripts/__tests__/fixtures/production-schema-20260814.sql" >/dev/null
psql "${database_url}" -X -v ON_ERROR_STOP=1 \
  -f "${repo_root}/scripts/__tests__/fixtures/catalog-production-source-fixture.sql" >/dev/null
SOURCE_COMMIT="${GITHUB_SHA:-0000000000000000000000000000000000000000}" \
  node "${repo_root}/scripts/render-production-migration-batch.mjs" \
  > "${migration_sql}"

start_and_verify() {
  : > "${server_log}"
  DATABASE_URL="${database_url}" \
  APP_PORT="${server_port}" \
  RUN_MIGRATIONS=false \
  AUTO_APPLY_PRODUCTION_MIGRATIONS=true \
  RESET_DB=false \
  SEED_DB=false \
  DEFAULT_LOCALE=es \
  EVENT_DISCOVERY_ENABLED=false \
  TDF_SERVER_BIN="${server_bin}" \
  TDF_PRODUCTION_MIGRATIONS_SQL="${migration_sql}" \
  "${repo_root}/tdf-hq/production-entrypoint.sh" >"${server_log}" 2>&1 &
  server_pid=$!

  for _ in $(seq 1 180); do
    if curl -fsS "http://127.0.0.1:${server_port}/health" 2>/dev/null | grep -q '"db":"ok"'; then
      stop_server
      return
    fi
    if ! kill -0 "${server_pid}" >/dev/null 2>&1; then
      tail -160 "${server_log}" >&2
      echo "Backend exited during automatic migration verification" >&2
      exit 1
    fi
    sleep 1
  done

  tail -160 "${server_log}" >&2
  echo "Backend did not become healthy after automatic migration preflight" >&2
  exit 1
}

start_and_verify
expected_migrations="$(node -p "require('${repo_root}/scripts/production-migrations.json').migrations.length")"
applied_migrations="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c 'SELECT count(*) FROM public.tdf_schema_migration;')"
test "${applied_migrations}" = "${expected_migrations}"
echo "PASS complete ${expected_migrations}-migration application and initial startup"
psql "${database_url}" -X -v ON_ERROR_STOP=1 \
  -f "${repo_root}/tdf-hq/test/integration/contextual_reputation_preference_save_postgres.sql" >/dev/null
node "${repo_root}/scripts/render-production-schema-verification.mjs" \
  | psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null

# Production release 11 (2026-11-27) found venues created after the earlier city
# reference backfill, so the location migration updated them and then could not
# build its venue index: the updates had queued the deferred search sync trigger.
# An empty venue table hides this. Recreate that state and apply the migration.
psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null <<'SQL'
INSERT INTO venue (name, city, country_code)
VALUES ('Venue created after the city reference backfill', 'Quito', 'EC');
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM venue WHERE country_id IS NULL AND country_code = 'EC') THEN
    RAISE EXCEPTION 'Fixture venue no longer needs the country backfill';
  END IF;
END
$$;
DROP INDEX ix_venue_taxonomy_location;
SQL
for migration in 2026-11-21_location_genre_filters 2026-11-21_location_genre_filters \
  2026-11-24_unicode_genre_suggestion_keys 2026-11-24_preserve_selected_genre_ids; do
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${repo_root}/tdf-hq/sql/${migration}.sql" >/dev/null
done
test "$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT count(*) FROM venue WHERE country_id IS NULL AND country_code = 'EC';")" = "0"
test "$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT count(*) FROM pg_indexes WHERE schemaname = 'public' AND indexname = 'ix_venue_taxonomy_location';")" = "1"
node "${repo_root}/scripts/render-production-schema-verification.mjs" \
  | psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null
echo "PASS location migration builds its venue index after backfilling existing venues"

# A rolled-back migration keeps its ledger row and may restore an older object
# under the same name. Roll the registered music/invitation migrations back along
# their designed path, newest first; after each step the gate must reject the
# schema and name exactly that migration. Reapplying them must satisfy the gate.
music_migrations="2026-09-14_artist_invitation_auto_approval 2026-09-15_music_preview_ranges
2026-09-15_music_version_parties 2026-09-15_music_party_details
2026-09-16_music_correction_asset_graph 2026-09-16_music_correction_concurrency
2026-09-16_music_resource_graph_validation 2026-09-16_music_ddex_operations
2026-09-16_music_playback_identity 2026-10-07_artist_invitation_links"
for migration in $(printf '%s\n' ${music_migrations} | sed '1!G;h;$!d'); do
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${repo_root}/tdf-hq/sql/${migration}_rollback.sql" >/dev/null
  if gate_output="$(node "${repo_root}/scripts/render-production-schema-verification.mjs" \
    | psql "${database_url}" -X -v ON_ERROR_STOP=1 2>&1 >/dev/null)"; then
    echo "Schema gate accepted rolled-back migration ${migration}" >&2
    exit 1
  fi
  if ! printf '%s' "${gate_output}" | grep -Fq "Music migration ${migration} is not applied"; then
    printf '%s\n' "${gate_output}" >&2
    echo "Schema gate did not identify rolled-back migration ${migration}" >&2
    exit 1
  fi
done
for migration in ${music_migrations}; do
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${repo_root}/tdf-hq/sql/${migration}.sql" >/dev/null
done
# Reapplying the historical preview wrapper intentionally replaces the public
# access function. Restore the later health wrapper too; otherwise this fixture
# correctly remains in the rolled-back health state despite its retained ledger.
psql "${database_url}" -X -v ON_ERROR_STOP=1 \
  -f "${repo_root}/tdf-hq/sql/2026-11-06_music_media_health.sql" \
  -f "${repo_root}/tdf-hq/sql/2026-11-06_music_legacy_source_compatibility.sql" \
  -f "${repo_root}/tdf-hq/sql/2026-11-07_music_featured_source_health.sql" >/dev/null
node "${repo_root}/scripts/render-production-schema-verification.mjs" \
  | psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null
echo "PASS historical rollback detection and current media policy restoration"

# Both historical orders occurred: late registration can apply an older view
# after a newer privacy repair is already recorded in the immutable ledger.
privacy_repair="${repo_root}/tdf-hq/sql/2026-09-17_directory_event_privacy_composition.sql"
ownership_repair="${repo_root}/tdf-hq/sql/2026-10-03_discovery_ownership_metadata_boundary.sql"
# 2026-09-09 also replaces directory_public_search_document, and neither repair
# restores it: that file's version hides events whose start lies ahead, while
# the current one (2026-10-09) keeps upcoming events searchable. Later steps of
# this job share the database, so restore the definition it had before the
# loop after each repair, and check that the restore took effect.
search_view_sql="SELECT pg_get_viewdef('public.directory_public_search_document'::regclass, true)"
search_view_before="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "${search_view_sql}")"
for older_view in \
  2026-09-07_directory_event_visibility_and_favorite_evidence \
  2026-09-09_music_directory_suppressed_event_privacy; do
  psql "${database_url}" -X -v ON_ERROR_STOP=1 \
    -f "${repo_root}/tdf-hq/sql/${older_view}.sql" >/dev/null
  if node "${repo_root}/scripts/render-production-schema-verification.mjs" \
    | psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null 2>&1; then
    echo "Schema gate accepted a view missing one privacy boundary: ${older_view}" >&2
    exit 1
  fi
  # A fresh migration entry repairs either ledger history; retries are safe.
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${privacy_repair}" >/dev/null
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${privacy_repair}" >/dev/null
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${ownership_repair}" >/dev/null
  psql "${database_url}" -X -v ON_ERROR_STOP=1 -f "${ownership_repair}" >/dev/null
  printf 'CREATE OR REPLACE VIEW public.directory_public_search_document AS\n%s\n' "${search_view_before}" \
    | psql "${database_url}" -X -q -v ON_ERROR_STOP=1 >/dev/null
  test "$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "${search_view_sql}")" = "${search_view_before}"
  node "${repo_root}/scripts/render-production-schema-verification.mjs" \
    | psql "${database_url}" -X -v ON_ERROR_STOP=1 >/dev/null
  psql "${database_url}" -X -v ON_ERROR_STOP=1 \
    -f "${repo_root}/tdf-hq/test/integration/directory_event_privacy_composition_postgres.sql" >/dev/null
done

legacy_rows="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c 'SELECT count(*) FROM ddex_partner WHERE cardinality(allowed_versions) <> 0;')"
test "${legacy_rows}" = "0"

schema_before="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 <<'SQL'
SELECT md5(string_agg(definition, E'\n' ORDER BY definition))
FROM (
  SELECT 'column:' || table_schema || '.' || table_name || '.' || column_name || ':' || data_type || ':' || is_nullable || ':' || coalesce(column_default, '') AS definition
  FROM information_schema.columns
  WHERE table_schema = 'public'
  UNION ALL
  SELECT 'constraint:' || conrelid::regclass::text || '.' || conname || ':' || pg_get_constraintdef(oid, true)
  FROM pg_constraint
  WHERE connamespace = 'public'::regnamespace
  UNION ALL
  SELECT 'index:' || schemaname || '.' || indexname || ':' || indexdef
  FROM pg_indexes
  WHERE schemaname = 'public'
) schema_objects;
SQL
)"

# A reviewed rollout may already have enabled PayPal webhook intake and refunds.
# Restart both enabled flags without changing the AUTHORITY-050 provider policy.
psql "${database_url}" -X -v ON_ERROR_STOP=1 -c \
  "UPDATE revenue_feature_flag SET enabled = TRUE WHERE environment = 'production' AND flag_key IN ('checkout.paypal.webhooks', 'checkout.paypal.refunds');" >/dev/null
start_and_verify
test "$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT string_agg(enabled::text, ',' ORDER BY flag_key) FROM revenue_feature_flag WHERE environment = 'production' AND flag_key IN ('checkout.paypal.webhooks', 'checkout.paypal.refunds');")" = "true,true"

verification_sql="$(node "${repo_root}/scripts/render-production-schema-verification.mjs")"
assert_gate_rejected() {
  local mutation="$1"
  local expected_error="${2:-Production provider capability gates must exist; PlaceToPay must remain staged}"
  local output
  if output="$(psql "${database_url}" -X -v ON_ERROR_STOP=1 2>&1 <<SQL
BEGIN;
${mutation}
${verification_sql}
ROLLBACK;
SQL
)"; then
    echo "Schema verification unexpectedly accepted: ${mutation}" >&2
    exit 1
  fi
  if [[ "${output}" != *"${expected_error}"* ]]; then
    echo "${output}" >&2
    echo "Schema verification failed for an unexpected reason" >&2
    exit 1
  fi
}

assert_gate_rejected 'CREATE OR REPLACE FUNCTION music_public_asset_accessible(target_asset_id uuid,territory_code text) RETURNS boolean LANGUAGE sql AS $$ SELECT true $$;' "Music source health policy or schema is missing"
assert_gate_rejected 'CREATE OR REPLACE FUNCTION music_artist_featured_track_eligible(target_artist bigint,target_recording uuid,target_legacy bigint,territory text) RETURNS boolean LANGUAGE sql AS $$ SELECT true $$;' "Music source health policy or schema is missing"
assert_gate_rejected "ALTER TABLE google_calendar_config DROP COLUMN access_token;" "Calendar runtime columns or archived-owner guard are incompatible"
assert_gate_rejected "ALTER TABLE google_calendar_config DISABLE TRIGGER identity_archive_reference_guard;" "Calendar runtime columns or archived-owner guard are incompatible"
assert_gate_rejected "ALTER TABLE google_calendar_event DROP CONSTRAINT unique_calendar_event;" "Calendar runtime columns or archived-owner guard are incompatible"
# The 2026-10-11 rollback restores the UNIQUE constraints under the same names.
assert_gate_rejected "DROP INDEX index_whats_app_message_phone; ALTER TABLE whats_app_message ADD CONSTRAINT index_whats_app_message_phone UNIQUE (phone_e164, created_at);" "A declared index is unique, missing or invalid"
assert_gate_rejected "DROP INDEX index_chat_message_thread;" "A declared index is unique, missing or invalid"

assert_gate_accepted() {
  local mutation="$1"
  if ! psql "${database_url}" -X -q -v ON_ERROR_STOP=1 >/dev/null <<SQL
BEGIN;
${mutation}
${verification_sql}
ROLLBACK;
SQL
  then
    echo "Schema verification rejected an approved provider state: ${mutation}" >&2
    exit 1
  fi
}

for flag in checkout.paypal.webhooks checkout.paypal.refunds checkout.datafast.webhooks checkout.datafast.refunds checkout.placetopay.webhooks checkout.payphone.notifications; do
  assert_gate_rejected "DELETE FROM revenue_feature_flag WHERE environment = 'production' AND flag_key = '${flag}';"
done
# Approved production capabilities (AUTHORITY-050, AUTHORITY-101) must not block a restart.
for flag in checkout.paypal.refunds checkout.datafast.webhooks checkout.datafast.refunds checkout.payphone.notifications; do
  assert_gate_accepted "UPDATE revenue_feature_flag SET enabled = TRUE WHERE environment = 'production' AND flag_key = '${flag}';"
done
assert_gate_accepted "UPDATE revenue_feature_flag SET enabled = TRUE WHERE environment = 'production' AND flag_key IN ('checkout.paypal.webhooks', 'checkout.paypal.refunds', 'checkout.datafast.webhooks', 'checkout.datafast.refunds', 'checkout.payphone.notifications');"
assert_gate_rejected "UPDATE revenue_feature_flag SET enabled = TRUE WHERE environment = 'production' AND flag_key = 'checkout.placetopay.webhooks';"
psql "${database_url}" -X -v ON_ERROR_STOP=1 -c \
  "UPDATE revenue_feature_flag SET enabled = FALSE WHERE environment = 'production' AND flag_key IN ('checkout.paypal.webhooks', 'checkout.paypal.refunds');" >/dev/null

schema_after="$(psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 <<'SQL'
SELECT md5(string_agg(definition, E'\n' ORDER BY definition))
FROM (
  SELECT 'column:' || table_schema || '.' || table_name || '.' || column_name || ':' || data_type || ':' || is_nullable || ':' || coalesce(column_default, '') AS definition
  FROM information_schema.columns
  WHERE table_schema = 'public'
  UNION ALL
  SELECT 'constraint:' || conrelid::regclass::text || '.' || conname || ':' || pg_get_constraintdef(oid, true)
  FROM pg_constraint
  WHERE connamespace = 'public'::regnamespace
  UNION ALL
  SELECT 'index:' || schemaname || '.' || indexname || ':' || indexdef
  FROM pg_indexes
  WHERE schemaname = 'public'
) schema_objects;
SQL
)"

test -n "${schema_before}"
test "${schema_after}" = "${schema_before}"
echo "Automatic migrations passed against the fully cut-over production schema and were idempotent"
