#!/usr/bin/env bash
# Verifies brand ("Marca") storefronts on the production schema: the forward
# migration (twice), the database rules for merchant invitations and the
# store-derived classified, and, when a backend binary is supplied, the whole
# arrival through the real API: staff issue a link, the merchant redeems it,
# creates a brand profile, opens a store that is approved at once, and the
# store's classified appears. Requires an isolated, empty PostgreSQL database.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
database_url="${TDF_BRAND_STOREFRONTS_TEST_DATABASE_URL:?Set TDF_BRAND_STOREFRONTS_TEST_DATABASE_URL to an isolated empty PostgreSQL database}"
work_dir="$(mktemp -d "${TMPDIR:-/tmp}/tdf-brand-storefronts.XXXXXX")"
trap 'rm -rf "${work_dir}"' EXIT INT TERM

migration="${repo_root}/tdf-hq/sql/2026-12-22_brand_storefronts.sql"
assertions="${repo_root}/tdf-hq/test/integration/brand_storefronts_postgres.sql"

run_sql() {
  psql "${database_url}" -X -q -v ON_ERROR_STOP=1 "$@" >/dev/null
}
query() {
  psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "$1"
}

existing_tables="$(query "SELECT count(*) FROM pg_class WHERE relnamespace='public'::regnamespace AND relkind IN ('r','p');")"
if [ "${existing_tables}" != "0" ]; then
  echo "Brand storefront test requires an empty isolated database; found ${existing_tables} tables" >&2
  exit 1
fi

# Production-shaped base: the 2026-08-14 production schema plus every
# registered production migration.
run_sql -f "${repo_root}/scripts/__tests__/fixtures/production-schema-20260814.sql"
run_sql -f "${repo_root}/scripts/__tests__/fixtures/catalog-production-source-fixture.sql"
SOURCE_COMMIT="0000000000000000000000000000000000000000" \
  node "${repo_root}/scripts/render-production-migration-batch.mjs" > "${work_dir}/batch.sql"
run_sql -f "${work_dir}/batch.sql"

# The manifest already includes this change; re-applying proves idempotence.
run_sql -f "${migration}"
run_sql -f "${migration}"

# Behavior assertions leave no rows behind.
{ echo 'BEGIN;'; cat "${assertions}"; echo 'ROLLBACK;'; } > "${work_dir}/assertions.sql"
run_sql -f "${work_dir}/assertions.sql"

# Two sessions race to open two different brand stores with one invitation:
# exactly one store exists afterwards.
query "INSERT INTO party(id,display_name,is_org,created_at) VALUES (940001,'Race Brand Owner',false,now()),(940002,'Race Issuer',false,now());
  INSERT INTO directory_profile (id, subject_party_id, profile_kind, public_name, slug, bio, profile_status, visibility, moderation_status, completeness_score, published_at)
    VALUES ('b9400000-0000-4000-8000-00000000000a',940001,'brand','Race Brand A','race-brand-a','Marca para la prueba de concurrencia real.','published','public','allowed',.8,now()),
           ('b9400000-0000-4000-8000-00000000000b',940001,'brand','Race Brand B','race-brand-b','Marca para la prueba de concurrencia real.','published','public','allowed',.8,now());
  INSERT INTO directory_profile_manager(profile_id,account_party_id,can_manage,can_edit,can_publish,active)
    VALUES ('b9400000-0000-4000-8000-00000000000a',940001,true,true,true,true),('b9400000-0000-4000-8000-00000000000b',940001,true,true,true,true);
  INSERT INTO merch_merchant_invitation(token_sha256,invitee_label,created_by_party_id,expires_at,redeemed_by_party_id,redeemed_at)
    VALUES (repeat('9',64),'Race Brand',940002,now()+interval '30 days',940001,now());" >/dev/null
open_store() {
  printf "BEGIN; WITH opened AS (INSERT INTO merch_store(directory_profile_id,seller_party_id,primary_owner_party_id,slug,display_name,application_note,application_idempotency_key,application_request_sha256) VALUES ('b9400000-0000-4000-8000-00000000000%s',940001,940001,'race-brand-%s','Race Brand %s','Synthetic concurrent application.','race-brand-store-%s',repeat('%s',64)) RETURNING id) UPDATE merch_merchant_invitation SET store_id=(SELECT id FROM opened), store_opened_at=now() WHERE redeemed_by_party_id=940001 AND store_id IS NULL; %s COMMIT;" "$1" "$1" "$1" "$1" "$1" "$2"
}
psql "${database_url}" -X -q -v ON_ERROR_STOP=1 -c "$(open_store a 'SELECT pg_sleep(2);')" >/dev/null 2>"${work_dir}/race-a.log" &
first_session=$!
sleep 0.5
psql "${database_url}" -X -q -v ON_ERROR_STOP=1 -c "$(open_store b '')" >/dev/null 2>"${work_dir}/race-b.log" && second_result=opened || second_result=refused
wait "${first_session}" && first_result=opened || first_result=refused
if [ "${first_result}${second_result}" != "openedrefused" ]; then
  echo "One invitation must open exactly one store (first ${first_result}, second ${second_result})" >&2
  cat "${work_dir}/race-a.log" "${work_dir}/race-b.log" >&2
  exit 1
fi
test "$(query "SELECT count(*) FROM merch_store WHERE primary_owner_party_id=940001;")" = "1"
test "$(query "SELECT count(*) FROM merch_merchant_invitation WHERE redeemed_by_party_id=940001 AND store_id IS NOT NULL;")" = "1"

# Optional arrival flow through the real API when a backend binary is supplied.
server_bin="${TDF_BRAND_STOREFRONTS_SERVER_BIN:-}"
if [ -n "${server_bin}" ]; then
  server_port="${TDF_BRAND_STOREFRONTS_SERVER_PORT:-18981}"
  api="http://127.0.0.1:${server_port}"
  query "INSERT INTO party(id,display_name,is_org,created_at) VALUES
      (950001,'HTTP Brand Owner',false,now()),(950002,'HTTP Strict Admin',false,now()),(950003,'HTTP Other Account',false,now());
    INSERT INTO party_security_role(party_id,role_id) SELECT 950002,id FROM security_role WHERE code='admin';
    INSERT INTO api_token(token,party_id,label,active) VALUES
      ('synthetic-brand-owner-token',950001,'brand storefront http test',true),
      ('synthetic-brand-admin-token',950002,'brand storefront http test',true),
      ('synthetic-brand-other-token',950003,'brand storefront http test',true);
    INSERT INTO directory_age_assurance(account_party_id,assurance_status,verified_at,updated_at) VALUES (950001,'adult_attested',now(),now());
    INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason) VALUES
      ('merch.storefronts',true,'sandbox','Synthetic brand storefront test'),
      ('merch.seller_applications',true,'sandbox','Synthetic brand storefront test'),
      ('merch.public_catalog',true,'sandbox','Synthetic brand storefront test')
      ON CONFLICT (flag_key,environment) DO UPDATE SET enabled=true;" >/dev/null
  node --input-type=module - "$database_url" <<'JS'
import { disposablePostgresUrl } from './scripts/lib/disposable-postgres-url.mjs';
disposablePostgresUrl(process.argv[2], {ci: process.env.CI === 'true'});
JS
  server_bin=$(realpath "$server_bin")
  mkdir -p "$work_dir/public"
  (cd "$work_dir" && exec env APP_ENV=sandbox HQ_ASSETS_DIR="$work_dir/public" HQ_ASSETS_BASE_URL="$api/assets/serve" DATABASE_URL="${database_url}" APP_PORT="${server_port}" RUN_MIGRATIONS=false AUTO_APPLY_PRODUCTION_MIGRATIONS=false \
    RESET_DB=false SEED_DB=false DEFAULT_LOCALE=es EVENT_DISCOVERY_ENABLED=false \
    "${server_bin}") > "${work_dir}/api.log" 2>&1 &
  server_pid=$!
  trap 'kill "${server_pid}" >/dev/null 2>&1 || true; rm -rf "${work_dir}"' EXIT INT TERM
  for _ in $(seq 1 120); do
    curl -fsS "${api}/health" 2>/dev/null | grep -q '"db":"ok"' && break
    kill -0 "${server_pid}" 2>/dev/null || { tail -40 "${work_dir}/api.log" >&2; exit 1; }
    sleep 1
  done
  owner="Authorization: Bearer synthetic-brand-owner-token"
  admin="Authorization: Bearer synthetic-brand-admin-token"
  other="Authorization: Bearer synthetic-brand-other-token"
  json() { curl -fsS -H 'Content-Type: application/json' "$@"; }
  status() { curl -s -o /dev/null -w '%{http_code}' -H 'Content-Type: application/json' "$@"; }
  field() { node -e 'let s="";process.stdin.on("data",c=>s+=c).on("end",()=>{const v=process.argv[1].split(".").reduce((o,k)=>o==null?o:o[k],JSON.parse(s));console.log(typeof v==="object"?JSON.stringify(v):String(v))})' "$1"; }

  # Only a strict administrator issues links; the token is returned once and
  # only its digest is stored.
  test "$(status -H "${owner}" -X POST "${api}/merch/admin/merchant-invitations" -d '{"inviteeLabel":"Marca HTTP"}')" = "403"
  created="$(json -H "${admin}" -X POST "${api}/merch/admin/merchant-invitations" -d '{"inviteeLabel":"Marca HTTP","pilotCommissionBps":0,"pilotDays":90}')"
  token="$(printf '%s' "${created}" | field token)"
  invitation_id="$(printf '%s' "${created}" | field invitation.id)"
  test "${#token}" = "64"
  test "$(printf '%s' "${created}" | field path)" = "/mi-tienda?invitacion=${token}"
  test "$(query "SELECT count(*) FROM merch_merchant_invitation WHERE id='${invitation_id}' AND token_sha256=encode(sha256(convert_to('${token}','UTF8')),'hex');")" = "1"
  test "$(json -H "${admin}" "${api}/merch/admin/merchant-invitations" | grep -c "${token}")" = "0"

  # Before redeeming, a brand cannot open a store and the account holds no grant.
  test "$(json -H "${owner}" "${api}/merch/seller/invitation" | field status)" = "none"
  test "$(status -H "${owner}" -X POST "${api}/merch/seller/invitation/redeem" -d '{"token":"not-a-token"}')" = "404"
  test "$(status -H "${owner}" -X POST "${api}/merch/seller/invitation/redeem" -d "{\"token\":\"$(printf 'f%.0s' $(seq 1 64))\"}")" = "404"

  # Redeeming binds the link to the first account; a replay by the same account
  # is harmless and another account is refused.
  test "$(json -H "${owner}" -X POST "${api}/merch/seller/invitation/redeem" -d "{\"token\":\"${token}\"}" | field status)" = "redeemed"
  test "$(json -H "${owner}" -X POST "${api}/merch/seller/invitation/redeem" -d "{\"token\":\"${token}\"}" | field status)" = "redeemed"
  test "$(status -H "${other}" -X POST "${api}/merch/seller/invitation/redeem" -d "{\"token\":\"${token}\"}")" = "404"
  test "$(json -H "${owner}" "${api}/merch/seller/invitation" | field pilotDays)" = "90"
  test "$(status -H "${admin}" -X POST "${api}/merch/admin/merchant-invitations/${invitation_id}/revoke" -d '{}')" = "409"

  # She creates and publishes her brand profile through the ordinary flow.
  body='{"profileKind":"brand","publicName":"Marca HTTP","slug":"marca-http","bio":"Marca creada mediante la API para verificar la tienda y su anuncio automático.","professionIds":[],"instrumentIds":[],"genreIds":[],"serviceOfferingIds":[],"countryId":"1cb3600a-c7e3-4f5f-8e67-55db001de6d5","cityId":"24000000-0000-4000-8000-000000000002","onsite":true,"remote":false,"availableToTravel":false}'
  profile_id="$(json -H "${owner}" -X POST "${api}/directory/profiles" -H 'Idempotency-Key: http-brand-create-0001' -d "${body}" | field id)"
  json -H "${owner}" -X PATCH "${api}/directory/profiles/${profile_id}/status" -d '{"status":"published"}' >/dev/null
  test "$(query "SELECT count(*) FROM classified WHERE source_profile_id='${profile_id}';")" = "0"

  # Her first brand store opens approved and active, with the pilot commission.
  application="{\"profileId\":\"${profile_id}\",\"slug\":\"marca-http\",\"displayName\":\"Marca HTTP\",\"description\":\"Camisetas personalizadas hechas a mano.\",\"applicationNote\":\"Tienda abierta con invitación.\"}"
  store="$(json -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: http-brand-store-0001' -d "${application}")"
  store_id="$(printf '%s' "${store}" | field id)"
  test "$(printf '%s' "${store}" | field applicationStatus)" = "approved"
  test "$(printf '%s' "${store}" | field operationalStatus)" = "active"
  test "$(json -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: http-brand-store-0001' -d "${application}" | field id)" = "${store_id}"
  test "$(query "SELECT commission_bps||'/'||(effective_until IS NOT NULL) FROM merch_commission_policy WHERE store_id='${store_id}';")" = "0/true"
  test "$(query "SELECT count(*) FROM merch_audit_event WHERE store_id='${store_id}' AND action='store.opened_by_invitation' AND actor_type='system';")" = "1"
  test "$(json -H "${owner}" "${api}/merch/seller/invitation" | field status)" = "store_opened"
  test "$(json -H "${owner}" "${api}/merch/seller/stores" | field 0.setup.products)" = "0"

  # The invitation is spent: a second store by the same account is refused.
  second="{\"profileId\":\"${profile_id}\",\"slug\":\"marca-http-dos\",\"displayName\":\"Marca HTTP Dos\",\"applicationNote\":\"Segunda tienda sin invitación.\"}"
  second_status="$(status -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: http-brand-store-0002' -d "${second}")"
  case "${second_status}" in 4*) ;; *) echo "A second invited store must be refused, got ${second_status}" >&2; exit 1 ;; esac
  test "$(query "SELECT count(*) FROM merch_store WHERE primary_owner_party_id=950001;")" = "1"

  # The store's classified exists once, links to the storefront and is not
  # editable by hand; the profile points at the store too.
  test "$(query "SELECT count(*) FROM classified WHERE source_profile_id='${profile_id}' AND status='published';")" = "1"
  test "$(curl -fsS "${api}/directory/classifieds/marca-http-tienda" | field sourceProfile.storefrontUrl)" = "/tienda/marca-http"
  test "$(curl -fsS "${api}/directory/classifieds/marca-http-tienda" | field title)" = "Marca HTTP"
  test "$(curl -fsS "${api}/directory/profiles/marca-http" | field storefrontUrl)" = "/tienda/marca-http"
  listing_id="$(query "SELECT id FROM classified WHERE source_profile_id='${profile_id}';")"
  test "$(status -H "${owner}" -X PATCH "${api}/directory/classifieds/${listing_id}/status" -d '{"status":"paused"}')" = "409"

  # Suspending the store hides the classified; reactivating restores the same one.
  json -H "${admin}" -X POST "${api}/merch/admin/stores/${store_id}/review" -d '{"decision":"suspend","reviewerNotes":"Synthetic suspension for the test."}' >/dev/null
  test "$(status "${api}/directory/classifieds/marca-http-tienda")" = "404"
  json -H "${admin}" -X POST "${api}/merch/admin/stores/${store_id}/review" -d '{"decision":"reactivate","reviewerNotes":"Synthetic reactivation for the test."}' >/dev/null
  test "$(query "SELECT id FROM classified WHERE source_profile_id='${profile_id}' AND status='published';")" = "${listing_id}"

  # An unused link can be revoked, after which it redeems for nobody.
  spare="$(json -H "${admin}" -X POST "${api}/merch/admin/merchant-invitations" -d '{"inviteeLabel":"Marca sin usar"}')"
  test "$(json -H "${admin}" -X POST "${api}/merch/admin/merchant-invitations/$(printf '%s' "${spare}" | field invitation.id)/revoke" -d '{}' | field status)" = "revoked"
  test "$(status -H "${other}" -X POST "${api}/merch/seller/invitation/redeem" -d "{\"token\":\"$(printf '%s' "${spare}" | field token)\"}")" = "404"
  kill "${server_pid}" >/dev/null 2>&1 || true
fi

echo "Brand storefronts: migration, invitation rules, store-derived classified and arrival flow verified"
