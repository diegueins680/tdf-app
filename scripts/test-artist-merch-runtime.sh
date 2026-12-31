#!/bin/sh
set -eu

TDF_MERCH_RUNTIME_ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
TDF_MERCH_RUNTIME_CONTAINER=""
TDF_MERCH_RUNTIME_DATABASE="tdf_merch_runtime_test"
TDF_MERCH_RUNTIME_URL=${TDF_MERCH_RUNTIME_DATABASE_URL:-}

validate_runtime_url() {
  node --input-type=module - "$TDF_MERCH_RUNTIME_URL" "$TDF_MERCH_RUNTIME_ROOT/scripts/lib/disposable-postgres-url.mjs" <<'JS'
import { pathToFileURL } from 'node:url';
const { disposablePostgresUrl } = await import(pathToFileURL(process.argv[3]));
disposablePostgresUrl(process.argv[2], { ci: process.env.CI === 'true' });
JS
}
test -z "${PGHOSTADDR:-}${PGSERVICE:-}${PGSERVICEFILE:-}" || {
  echo 'Unset libpq routing overrides before merchandise fixture setup' >&2; exit 1;
}

cleanup() {
  if [ -n "$TDF_MERCH_RUNTIME_CONTAINER" ]; then
    docker rm -f "$TDF_MERCH_RUNTIME_CONTAINER" >/dev/null 2>&1 || true
  fi
}
trap cleanup EXIT INT TERM

if [ -n "$TDF_MERCH_RUNTIME_URL" ]; then
  validate_runtime_url
  runtime_database_name=$(psql "$TDF_MERCH_RUNTIME_URL" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT current_database()")
  case "$runtime_database_name" in
    *merch_runtime*) ;;
    *)
      echo "TDF_MERCH_RUNTIME_DATABASE_URL must connect to a disposable database whose actual name contains merch_runtime" >&2
      exit 1
      ;;
  esac
  if [ "$(psql "$TDF_MERCH_RUNTIME_URL" -X -qAt -v ON_ERROR_STOP=1 -c "SELECT count(*) FROM pg_class AS c JOIN pg_namespace AS n ON n.oid = c.relnamespace WHERE n.nspname NOT IN ('pg_catalog', 'information_schema') AND n.nspname !~ '^pg_toast' AND c.relkind IN ('r','p','v','m')")" != "0" ]; then
    echo "External merch runtime database must be empty and disposable" >&2
    exit 1
  fi
  apply_file() {
    psql "$TDF_MERCH_RUNTIME_URL" -X -q -v ON_ERROR_STOP=1 < "$1" >/dev/null
  }
else
  TDF_MERCH_RUNTIME_CONTAINER="tdf-merch-runtime-test-$$"
  docker run --rm -d \
    --name "$TDF_MERCH_RUNTIME_CONTAINER" \
    -p 127.0.0.1::5432 \
    -e POSTGRES_HOST_AUTH_METHOD=trust \
    -e POSTGRES_DB="$TDF_MERCH_RUNTIME_DATABASE" \
    postgres:16-alpine >/dev/null

  attempt=0
  until docker exec "$TDF_MERCH_RUNTIME_CONTAINER" pg_isready -U postgres -d "$TDF_MERCH_RUNTIME_DATABASE" >/dev/null 2>&1; do
    attempt=$((attempt + 1))
    if [ "$attempt" -ge 45 ]; then
      echo "Merch runtime test database did not become ready" >&2
      exit 1
    fi
    sleep 1
  done

  sleep 5
  until docker exec "$TDF_MERCH_RUNTIME_CONTAINER" pg_isready -U postgres -d "$TDF_MERCH_RUNTIME_DATABASE" >/dev/null 2>&1; do
    sleep 1
  done

  apply_file() {
    docker exec -i "$TDF_MERCH_RUNTIME_CONTAINER" psql -v ON_ERROR_STOP=1 -U postgres -d "$TDF_MERCH_RUNTIME_DATABASE" < "$1" >/dev/null
  }

  published_address=$(docker port "$TDF_MERCH_RUNTIME_CONTAINER" 5432/tcp | head -1)
  published_port=${published_address##*:}
  if [ -z "$published_port" ]; then
    echo "Could not resolve the isolated PostgreSQL port" >&2
    exit 1
  fi
  TDF_MERCH_RUNTIME_URL="postgresql://postgres@127.0.0.1:$published_port/$TDF_MERCH_RUNTIME_DATABASE"
fi

validate_runtime_url

apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/init_schema.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-08-14_catalog_canonical_schema.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-08-13_unified_checkout_core.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-08-14_checkout_event_refund_runtime.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-09_canonical_payment_lifecycle.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-10_payment_attempt_intent_binding.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-11_payment_intent_runtime_sync.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-11_manual_bank_provider_activation.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-11_provider_capability_catalog.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/test/integration/artist_merch_runtime_schema_fixture.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-07_artist_merch_storefronts.sql"
# A store application looks for a redeemed merchant invitation (MKT-BRAND-INVITE-001). The brand
# storefront migration also needs the classifieds schema, which this isolated database does not
# have, so only its invitation table is applied, cut from the migration itself so it cannot drift.
merch_invitation_table=$(mktemp "${TMPDIR:-/tmp}/tdf-merch-invitation-table.XXXXXX")
awk '/^CREATE TABLE IF NOT EXISTS merch_merchant_invitation \(/,/^\);/' \
  "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-12-22_brand_storefronts.sql" > "$merch_invitation_table"
grep -q '^);' "$merch_invitation_table" || { echo "Could not read the invitation table from the brand storefront migration" >&2; exit 1; }
apply_file "$merch_invitation_table"
rm -f "$merch_invitation_table"
# Reading a refund back from PayPal (MKT-MERCH-REFUND-EXEC-001) spends the shared provider query
# budget. Its migration also needs the provider execution schema, which this isolated database does
# not have, so only the budget table is applied, cut from the migration itself in the same way.
provider_query_budget_table=$(mktemp "${TMPDIR:-/tmp}/tdf-provider-query-budget-table.XXXXXX")
awk '/^CREATE TABLE IF NOT EXISTS commerce_provider_query_budget \(/,/^\);/' \
  "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-09-15_provider_query_recovery.sql" > "$provider_query_budget_table"
grep -q '^);' "$provider_query_budget_table" || { echo "Could not read the query budget table from the provider query recovery migration" >&2; exit 1; }
apply_file "$provider_query_budget_table"
rm -f "$provider_query_budget_table"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/test/integration/artist_merch_runtime_fixture.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-10-04_checkout_amount_correspondence.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-10-04_merch_commission_exact.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-12-22_merch_discount_codes.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-12-22_merch_order_payments.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-12-23_merch_order_bank_transfer.sql"
apply_file "$TDF_MERCH_RUNTIME_ROOT/tdf-hq/sql/2026-12-24_merch_processor_fee_and_refund_execution.sql"
TDF_MERCH_RUNTIME_DATABASE_URL="$TDF_MERCH_RUNTIME_URL" \
  node "$TDF_MERCH_RUNTIME_ROOT/scripts/__tests__/merch-commission-postgres.mjs"

cd "$TDF_MERCH_RUNTIME_ROOT/tdf-hq"
TDF_MERCH_RUNTIME_DATABASE_URL="$TDF_MERCH_RUNTIME_URL" \
DATABASE_URL="$TDF_MERCH_RUNTIME_URL" \
APP_ENV=sandbox \
RUN_MIGRATIONS=false \
RESET_DB=false \
SEED_DB=false \
MERCH_BANK_TRANSFER_INSTRUCTIONS="Synthetic runtime instructions; no funds or provider are involved." \
  stack test --fast --test-arguments=--match=artist-merch-runtime
