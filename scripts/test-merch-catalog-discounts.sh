#!/usr/bin/env bash
# Verifies, on the production schema and through the real API, what a store
# owner does after opening a store (MKT-MERCH-GALLERY-001, MKT-MERCH-EDIT-001,
# MKT-MERCH-DISCOUNT-001): size and colour options, made-to-order lead time,
# photo order and removal, editing only through review, the stock rule, and
# store discount codes from creation to a discounted order, including usage
# caps under concurrent checkouts. Requires an isolated, empty PostgreSQL
# database and a backend binary. No provider and no funds are involved.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
database_url="${TDF_MERCH_CATALOG_TEST_DATABASE_URL:?Set TDF_MERCH_CATALOG_TEST_DATABASE_URL to an isolated empty PostgreSQL database}"
server_bin="${TDF_MERCH_CATALOG_SERVER_BIN:?Set TDF_MERCH_CATALOG_SERVER_BIN to a built backend binary}"
server_port="${TDF_MERCH_CATALOG_SERVER_PORT:-18982}"
work_dir="$(mktemp -d "${TMPDIR:-/tmp}/tdf-merch-catalog.XXXXXX")"
server_pid=""
trap '[ -n "${server_pid}" ] && kill "${server_pid}" >/dev/null 2>&1 || true; rm -rf "${work_dir}"' EXIT INT TERM

migration="${repo_root}/tdf-hq/sql/2026-12-22_merch_discount_codes.sql"
assertions="${repo_root}/tdf-hq/test/integration/merch_discount_codes_postgres.sql"

run_sql() { psql "${database_url}" -X -q -v ON_ERROR_STOP=1 "$@" >/dev/null; }
query() { psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "$1"; }
expect() { # expect <description> <actual> <wanted>
  if [ "$2" != "$3" ]; then echo "FAILED: $1 — got '$2', wanted '$3'" >&2; exit 1; fi
}

node --input-type=module - "$database_url" "${repo_root}/scripts/lib/disposable-postgres-url.mjs" <<'JS'
import { pathToFileURL } from 'node:url';
const { disposablePostgresUrl } = await import(pathToFileURL(process.argv[3]));
disposablePostgresUrl(process.argv[2], { ci: process.env.CI === 'true' });
JS
existing_tables="$(query "SELECT count(*) FROM pg_class WHERE relnamespace='public'::regnamespace AND relkind IN ('r','p');")"
expect "the test database is empty" "${existing_tables}" "0"

# Production-shaped base, then this change twice to prove it can be re-applied.
run_sql -f "${repo_root}/scripts/__tests__/fixtures/production-schema-20260814.sql"
run_sql -f "${repo_root}/scripts/__tests__/fixtures/catalog-production-source-fixture.sql"
SOURCE_COMMIT="0000000000000000000000000000000000000000" \
  node "${repo_root}/scripts/render-production-migration-batch.mjs" > "${work_dir}/batch.sql"
run_sql -f "${work_dir}/batch.sql"
run_sql -f "${migration}"
run_sql -f "${migration}"

# Synthetic people, an invitation already redeemed by the owner, and the flags
# and manual rail a sandbox checkout needs. Nothing here exists outside this
# disposable database.
query "INSERT INTO party(id,display_name,is_org,created_at) VALUES
    (960001,'Catalog Brand Owner',false,now()),(960002,'Catalog Strict Admin',false,now()),(960003,'Catalog Outsider',false,now());
  INSERT INTO party_security_role(party_id,role_id) SELECT 960002,id FROM security_role WHERE code='admin';
  INSERT INTO api_token(token,party_id,label,active) VALUES
    ('synthetic-catalog-owner-token',960001,'merch catalog test',true),
    ('synthetic-catalog-admin-token',960002,'merch catalog test',true),
    ('synthetic-catalog-other-token',960003,'merch catalog test',true);
  INSERT INTO directory_age_assurance(account_party_id,assurance_status,verified_at,updated_at) VALUES (960001,'adult_attested',now(),now());
  INSERT INTO merch_merchant_invitation(token_sha256,invitee_label,created_by_party_id,expires_at,redeemed_by_party_id,redeemed_at,pilot_commission_bps,pilot_days)
    VALUES (repeat('6',64),'Catalog Brand',960002,now()+interval '30 days',960001,now(),0,90);
  INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason)
    SELECT key,true,'sandbox','Synthetic merch catalog test' FROM unnest(ARRAY['merch.storefronts','merch.seller_applications','merch.public_catalog','merch.checkout','merch.checkout.runtime_ready','merch.checkout.manual']) AS key
    ON CONFLICT (flag_key,environment) DO UPDATE SET enabled=true;
  UPDATE commerce_provider_account SET status='ready',contract_status='approved',credential_status='validated',
    merchant_account_ref='tdf-manual-settlement',enabled=TRUE,verified_at=now(),verified_by=960002,disabled_reason=NULL,updated_at=now()
    WHERE provider='bank_transfer' AND environment='sandbox';
  UPDATE commerce_provider_capability capability SET verification_status='sandbox_verified',verified_at=now(),updated_at=now()
    FROM commerce_provider_account account
    WHERE capability.provider_account_id=account.id AND account.provider='bank_transfer' AND account.environment='sandbox'
      AND capability.payment_method='manual_bank_transfer' AND capability.capability='one_time';" >/dev/null

server_bin="$(realpath "${server_bin}")"
api="http://127.0.0.1:${server_port}"
mkdir -p "${work_dir}/public"
(cd "${work_dir}" && exec env APP_ENV=sandbox COMMERCE_CHECKOUT_ENV=sandbox HQ_ASSETS_DIR="${work_dir}/public" HQ_ASSETS_BASE_URL="${api}/assets/serve" \
  DATABASE_URL="${database_url}" APP_PORT="${server_port}" RUN_MIGRATIONS=false AUTO_APPLY_PRODUCTION_MIGRATIONS=false \
  RESET_DB=false SEED_DB=false DEFAULT_LOCALE=es EVENT_DISCOVERY_ENABLED=false \
  MERCH_BANK_TRANSFER_INSTRUCTIONS="Synthetic instructions; no funds or provider are involved." \
  "${server_bin}") > "${work_dir}/api.log" 2>&1 &
server_pid=$!
for _ in $(seq 1 120); do
  curl -fsS "${api}/health" 2>/dev/null | grep -q '"db":"ok"' && break
  kill -0 "${server_pid}" 2>/dev/null || { tail -40 "${work_dir}/api.log" >&2; exit 1; }
  sleep 1
done

owner="Authorization: Bearer synthetic-catalog-owner-token"
admin="Authorization: Bearer synthetic-catalog-admin-token"
other="Authorization: Bearer synthetic-catalog-other-token"
json() { curl -fsS -H 'Content-Type: application/json' "$@" || { echo "Request failed: $*" >&2; tail -5 "${work_dir}/api.log" >&2; exit 1; }; }
status() { curl -s -o /dev/null -w '%{http_code}' -H 'Content-Type: application/json' "$@"; }
field() { node -e 'let s="";process.stdin.on("data",c=>s+=c).on("end",()=>{const v=process.argv[1].split(".").reduce((o,k)=>o==null?o:o[k],JSON.parse(s));console.log(v!==null&&typeof v==="object"?JSON.stringify(v):String(v))})' "$1"; }

# --- The store ---------------------------------------------------------------
body='{"profileKind":"brand","publicName":"Marca Catálogo","slug":"marca-catalogo","bio":"Marca creada mediante la API para verificar catálogo, fotos y códigos de descuento.","professionIds":[],"instrumentIds":[],"genreIds":[],"serviceOfferingIds":[],"countryId":"1cb3600a-c7e3-4f5f-8e67-55db001de6d5","cityId":"24000000-0000-4000-8000-000000000002","onsite":true,"remote":false,"availableToTravel":false}'
profile_id="$(json -H "${owner}" -X POST "${api}/directory/profiles" -H 'Idempotency-Key: merch-catalog-profile-0001' -d "${body}" | field id)"
json -H "${owner}" -X PATCH "${api}/directory/profiles/${profile_id}/status" -d '{"status":"published"}' >/dev/null
store="$(json -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: merch-catalog-store-0001' \
  -d "{\"profileId\":\"${profile_id}\",\"slug\":\"marca-catalogo\",\"displayName\":\"Marca Catálogo\",\"applicationNote\":\"Tienda abierta con invitación.\"}")"
store_id="$(printf '%s' "${store}" | field id)"
expect "the invited store opens approved" "$(printf '%s' "${store}" | field applicationStatus)" "approved"
seller="${api}/merch/seller/stores/${store_id}"
json -H "${owner}" -X POST "${seller}/policies" -d '{"shippingPolicy":"Enviamos a todo el país en dos a siete días hábiles.","returnPolicy":"Aceptamos cambios por defectos durante siete días.","preorderPolicy":null,"supportEmail":null}' >/dev/null
zone_id="$(json -H "${owner}" -X POST "${seller}/shipping-zones" -d '{"name":"Envío nacional","countryCode":"EC","subdivisionCodes":[],"deliveryMethod":"national_shipping","rateMinor":500,"freeShippingMinMinor":null,"estimatedMinDays":2,"estimatedMaxDays":7,"active":true}' | field id)"

# Database rules, checked against this store and rolled back.
{ echo 'BEGIN;'; cat "${assertions}"; echo 'ROLLBACK;'; } > "${work_dir}/assertions.sql"
run_sql -f "${work_dir}/assertions.sql"

# --- Products: options, lead time -------------------------------------------
variant() { # variant <sku> <size> <stockMode> <stock>
  printf '{"sku":"%s","name":"%s / Negro","optionValues":{"Talla":"%s","Color":"Negro"},"priceMinor":2550,"currency":"USD","weightGrams":200,"stockMode":"%s","stockOnHand":%s,"reorderThreshold":0,"active":true}' "$1" "$2" "$2" "$3" "$4"
}
product_body() { # product_body <slug> <availability> <leadTime|null> <variants json>
  printf '{"slug":"%s","name":"Camiseta %s","description":"Camiseta de algodón estampada a mano.","category":"apparel","visibility":"public","availabilityMode":"%s","leadTimeDays":%s,"variants":[%s]}' "$1" "$1" "$2" "$3" "$4"
}
bad_options='{"sku":"BAD","name":"Mala","optionValues":{"Talla":{"anidado":true}},"priceMinor":100,"currency":"USD","weightGrams":1,"stockMode":"finite","stockOnHand":1,"reorderThreshold":0,"active":true}'
expect "nested option values are refused" "$(status -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-catalog-product-bad1' -d "$(product_body mala in_stock null "${bad_options}")")" "400"
expect "a lead time over 180 days is refused" "$(status -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-catalog-product-bad2' -d "$(product_body lenta made_to_order 400 "$(variant LENTA-M M made_to_order 0)")")" "400"

product="$(json -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-catalog-product-0001' -d "$(product_body stock in_stock 9 "$(variant STOCK-M M finite 5),$(variant STOCK-L L finite 5)")")"
product_id="$(printf '%s' "${product}" | field id)"
variant_m="$(printf '%s' "${product}" | field variants.0.id)"
variant_l="$(printf '%s' "${product}" | field variants.1.id)"
expect "a lead time is kept only for made-to-order products" "$(printf '%s' "${product}" | field leadTimeDays)" "null"
expect "variants keep the order the seller wrote them in" "$(printf '%s' "${product}" | field variants.0.optionValues.Talla)/$(printf '%s' "${product}" | field variants.1.optionValues.Talla)" "M/L"
custom="$(json -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-catalog-product-0002' -d "$(product_body encargo made_to_order 7 "$(variant ENCARGO-M M made_to_order 0)")")"
custom_id="$(printf '%s' "${custom}" | field id)"
expect "a made-to-order product keeps its lead time" "$(printf '%s' "${custom}" | field leadTimeDays)" "7"

# --- Photos: order and removal ----------------------------------------------
photo() { # photo <product id> <letter> <position>
  query "INSERT INTO merch_product_image(product_id,object_key,original_filename,mime_type,byte_size,width_px,height_px,checksum_sha256,alt_text,sort_order,scan_status,moderation_status,created_by)
    VALUES ('$1','merch/${store_id}/$1/foto-$2.jpg','foto-$2.jpg','image/jpeg',1000,800,800,repeat('$2',64),'Foto $2',$3,'clean','allowed',960001) RETURNING id;" | head -1
}
photo_a="$(photo "${product_id}" a 0)"; photo_b="$(photo "${product_id}" b 1)"; photo_c="$(photo "${product_id}" c 2)"
photo "${custom_id}" d 0 >/dev/null
images="${seller}/products/${product_id}/images"
reordered="$(json -H "${owner}" -X PUT "${images}/order" -d "{\"imageIds\":[\"${photo_c}\",\"${photo_a}\",\"${photo_b}\"]}")"
expect "the first photo in the new order is the cover" "$(printf '%s' "${reordered}" | field images.0.id)" "${photo_c}"
expect "the order is stored without gaps" "$(query "SELECT string_agg(sort_order::text, ',' ORDER BY sort_order) FROM merch_product_image WHERE product_id='${product_id}' AND deleted_at IS NULL;")" "0,1,2"
expect "a partial photo list is refused" "$(status -H "${owner}" -X PUT "${images}/order" -d "{\"imageIds\":[\"${photo_a}\",\"${photo_b}\"]}")" "409"
expect "a repeated photo is refused" "$(status -H "${owner}" -X PUT "${images}/order" -d "{\"imageIds\":[\"${photo_a}\",\"${photo_a}\",\"${photo_b}\"]}")" "400"
expect "another account cannot reorder photos" "$(status -H "${other}" -X PUT "${images}/order" -d "{\"imageIds\":[\"${photo_c}\",\"${photo_a}\",\"${photo_b}\"]}")" "403"
after_delete="$(json -H "${owner}" -X DELETE "${images}/${photo_b}")"
expect "a removed photo leaves the gallery" "$(printf '%s' "${after_delete}" | field images.length)" "2"
expect "a removed photo is kept in storage records" "$(query "SELECT count(*) FROM merch_product_image WHERE id='${photo_b}' AND deleted_at IS NOT NULL;")" "1"
expect "a removed photo cannot be removed twice" "$(status -H "${owner}" -X DELETE "${images}/${photo_b}")" "404"

# --- Review, and editing only through review ---------------------------------
for id in "${product_id}" "${custom_id}"; do
  json -H "${owner}" -X PATCH "${seller}/products/${id}/status" -d '{"status":"pending_review"}' >/dev/null
done
expect "photos are locked while TDF reviews" "$(status -H "${owner}" -X PUT "${images}/order" -d "{\"imageIds\":[\"${photo_a}\",\"${photo_c}\"]}")" "404"
for id in "${product_id}" "${custom_id}"; do
  json -H "${admin}" -X POST "${api}/merch/admin/products/${id}/review" -d '{"status":"published"}' >/dev/null
done
public="$(json "${api}/merch/storefronts/marca-catalogo/products/encargo")"
expect "buyers see the lead time" "$(printf '%s' "${public}" | field leadTimeDays)" "7"
expect "buyers see the photos in the seller's order" "$(json "${api}/merch/storefronts/marca-catalogo/products/stock" | field images.0.id)" "${photo_c}"
edit="$(product_body stock in_stock null "$(variant STOCK-M M finite 5),$(variant STOCK-L L finite 5)")"
expect "a product on sale cannot be edited" "$(status -H "${owner}" -X PUT "${seller}/products/${product_id}" -d "${edit}")" "409"
json -H "${owner}" -X DELETE "${images}/${photo_a}" >/dev/null
expect "a product on sale keeps its last approved photo" "$(status -H "${owner}" -X DELETE "${images}/${photo_c}")" "409"

# --- Discount codes ----------------------------------------------------------
codes="${seller}/discount-codes"
expect "another account cannot create codes" "$(status -H "${other}" -X POST "${codes}" -d '{"code":"AJENO10","kind":"percent","percentBps":1000}')" "403"
amigos="$(json -H "${owner}" -X POST "${codes}" -d '{"code":"amigos10","kind":"percent","percentBps":1000}')"
expect "codes are stored in upper case" "$(printf '%s' "${amigos}" | field code)" "AMIGOS10"
expect "a code is unique within its store" "$(status -H "${owner}" -X POST "${codes}" -d '{"code":"AMIGOS10","kind":"fixed","amountMinor":100}')" "409"
expect "a percentage needs its value" "$(status -H "${owner}" -X POST "${codes}" -d '{"code":"SINVALOR","kind":"percent"}')" "400"
expect "a code cannot be both kinds" "$(status -H "${owner}" -X POST "${codes}" -d '{"code":"DOBLE","kind":"percent","percentBps":1000,"amountMinor":100}')" "400"
expect "an end before the start is refused" "$(status -H "${owner}" -X POST "${codes}" -d '{"code":"ALREVES","kind":"percent","percentBps":1000,"startsAt":"2030-01-02T00:00:00Z","endsAt":"2030-01-01T00:00:00Z"}')" "400"
json -H "${owner}" -X POST "${codes}" -d '{"code":"CINCO","kind":"fixed","amountMinor":500,"maxRedemptions":1,"minSubtotalMinor":3000}' >/dev/null
json -H "${owner}" -X POST "${codes}" -d '{"code":"UNAVEZ","kind":"fixed","amountMinor":100,"maxRedemptions":1}' >/dev/null
json -H "${owner}" -X POST "${codes}" -d '{"code":"FUTURO","kind":"percent","percentBps":5000,"startsAt":"2090-01-01T00:00:00Z"}' >/dev/null
json -H "${owner}" -X POST "${codes}" -d '{"code":"PASADO","kind":"percent","percentBps":5000,"endsAt":"2020-01-01T00:00:00Z"}' >/dev/null
apagado_id="$(json -H "${owner}" -X POST "${codes}" -d '{"code":"APAGADO","kind":"percent","percentBps":5000}' | field id)"
expect "a code can be switched off" "$(json -H "${owner}" -X PATCH "${codes}/${apagado_id}" -d '{"active":false}' | field active)" "false"
expect "the store lists its codes" "$(json -H "${owner}" "${codes}" | field length)" "6"
expect "the setup guide sees the codes" "$(json -H "${owner}" "${api}/merch/seller/stores" | field 0.setup.discountCodes)" "6"

new_cart() { # new_cart <variant> <quantity> -> "<cart id> <token>"
  local created id token
  created="$(json -X POST "${api}/merch/carts" -d '{"storeSlug":"marca-catalogo"}')"
  id="$(printf '%s' "${created}" | field id)"; token="$(printf '%s' "${created}" | field lookupToken)"
  json -X PUT "${api}/merch/carts/${id}/items" -H "X-Cart-Lookup-Token: ${token}" -d "{\"variantId\":\"$1\",\"quantity\":$2}" >/dev/null
  printf '%s %s' "${id}" "${token}"
}
preview_status() { status -X POST "${api}/merch/carts/$1/discount-preview" -H "X-Cart-Lookup-Token: $2" -d "{\"code\":\"$3\"}"; }
checkout_body() { # checkout_body [code]
  printf '{"recipient":{"name":"Compradora Sintética","email":"compradora@example.test","countryCode":"EC","city":"Quito","addressLine1":"Calle Sintética 123"},"shippingZoneId":"%s","locale":"es"%s}' "${zone_id}" "${1:+,\"discountCode\":\"$1\"}"
}
checkout() { # checkout <cart id> <token> <key> [code]
  curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' -X POST "${api}/merch/carts/$1/checkout" -H "X-Cart-Lookup-Token: $2" -H "Idempotency-Key: $3" -d "$(checkout_body "${4:-}")"
}

read -r cart token <<<"$(new_cart "${variant_m}" 2)"
preview="$(json -X POST "${api}/merch/carts/${cart}/discount-preview" -H "X-Cart-Lookup-Token: ${token}" -d '{"code":" amigos10 "}')"
expect "ten percent of USD 51.00" "$(printf '%s' "${preview}" | field discountMinor)" "510"
expect "the preview names the stored code" "$(printf '%s' "${preview}" | field code)" "AMIGOS10"
for refused in NOEXISTE FUTURO PASADO APAGADO; do
  expect "code ${refused} does not apply" "$(preview_status "${cart}" "${token}" "${refused}")" "409"
done
expect "a preview needs the cart's own token" "$(preview_status "${cart}" "$(printf 'x%.0s' $(seq 1 48))" AMIGOS10)" "404"
expect "a preview reserves no use" "$(json -H "${owner}" "${codes}" | field 5.uses)" "0"

# A discounted order: the discount comes off the products, never off delivery.
expect "an invalid code stops the checkout" "$(checkout "${cart}" "${token}" merch-catalog-checkout-bad1 NOEXISTE | tail -1)" "409"
expect "a refused checkout creates no order" "$(query "SELECT count(*) FROM merch_order WHERE store_id='${store_id}';")" "0"
order="$(checkout "${cart}" "${token}" merch-catalog-checkout-0001 amigos10)"
expect "the discounted checkout succeeds" "$(printf '%s' "${order}" | tail -1)" "200"
order="$(printf '%s' "${order}" | sed '$d')"
order_id="$(printf '%s' "${order}" | field id)"
expect "order discount" "$(printf '%s' "${order}" | field discountMinor)" "510"
expect "order total = products - discount + delivery" "$(printf '%s' "${order}" | field totalMinor)" "5090"
expect "the order names its code" "$(printf '%s' "${order}" | field discountCode)" "AMIGOS10"
expect "the line carries the discount" "$(printf '%s' "${order}" | field lines.0.discountMinor)" "510"
expect "the line keeps the buyer's options" "$(printf '%s' "${order}" | field lines.0.variant.optionValues.Talla)" "M"
expect "the checkout and its lines agree with the order" "$(query "SELECT c.discount_minor||'/'||c.total_minor||'/'||(SELECT sum(total_minor) FROM commerce_checkout_line_item WHERE checkout_id=c.id) FROM commerce_checkout_session c JOIN merch_order o ON o.checkout_id=c.id WHERE o.id='${order_id}';")" "510/5090/5090"
expect "the seller absorbs the discount; pilot commission is zero" "$(query "SELECT tdf_commission_minor||'/'||seller_net_minor FROM merch_order WHERE id='${order_id}';")" "0/5090"
expect "the redemption repeats the order's discount" "$(query "SELECT code||'/'||discount_minor FROM merch_discount_redemption WHERE order_id='${order_id}';")" "AMIGOS10/510"
expect "replaying the checkout returns the same order" "$(checkout "${cart}" "${token}" merch-catalog-checkout-0001 amigos10 | sed '$d' | field id)" "${order_id}"
expect "a replay does not use the code twice" "$(query "SELECT count(*) FROM merch_discount_redemption r JOIN merch_discount_code c ON c.id=r.discount_code_id WHERE c.code='AMIGOS10';")" "1"

# Commission is charged on what is left after the discount.
query "UPDATE merch_commission_policy SET effective_until=now()-interval '1 second' WHERE store_id='${store_id}' AND effective_until IS NOT NULL;" >/dev/null 2>&1 || true
read -r cart token <<<"$(new_cart "${variant_l}" 2)"
commissioned="$(checkout "${cart}" "${token}" merch-catalog-checkout-0002 AMIGOS10 | sed '$d' | field id)"
commission_bps="$(query "SELECT tdf_commission_bps FROM merch_order WHERE id='${commissioned}';")"
expect "commission base is the discounted product subtotal" "$(query "SELECT tdf_commission_minor = (product_subtotal_minor - discount_minor) * tdf_commission_bps / 10000 AND tdf_commission_minor > 0 FROM merch_order WHERE id='${commissioned}';")" "t"
echo "  commission after the pilot window in this fixture: ${commission_bps} bps on USD 45.90"

# Minimum purchase, and a cap of one use that a cancelled order gives back.
read -r cart token <<<"$(new_cart "${variant_l}" 1)"
expect "below the minimum purchase the code does not apply" "$(preview_status "${cart}" "${token}" CINCO)" "409"
read -r cart token <<<"$(new_cart "${variant_l}" 2)"
capped="$(checkout "${cart}" "${token}" merch-catalog-checkout-0003 CINCO)"
expect "the first use of a single-use code succeeds" "$(printf '%s' "${capped}" | tail -1)" "200"
capped_id="$(printf '%s' "${capped}" | sed '$d' | field id)"; capped_token="$(printf '%s' "${capped}" | sed '$d' | field lookupToken)"
expect "a fixed discount is the amount itself" "$(printf '%s' "${capped}" | sed '$d' | field discountMinor)" "500"
read -r cart token <<<"$(new_cart "${variant_m}" 2)"
expect "an exhausted code does not preview" "$(preview_status "${cart}" "${token}" CINCO)" "409"
expect "an exhausted code stops the checkout" "$(checkout "${cart}" "${token}" merch-catalog-checkout-0004 CINCO | tail -1)" "409"
json -X POST "${api}/merch/orders/${capped_id}/cancel" -H "X-Order-Lookup-Token: ${capped_token}" -H 'Idempotency-Key: merch-catalog-cancel-0001' -d '{"reason":"Cancelación sintética para devolver el uso del código."}' >/dev/null
expect "a cancelled order gives its use back" "$(checkout "${cart}" "${token}" merch-catalog-checkout-0005 CINCO | tail -1)" "200"

# A failed payment can be retried until its checkout expires, and the retry
# keeps the order's discount. The use is therefore held until then: nobody else
# can take it in between, and it comes back once the order can no longer be paid.
custom_variant="$(printf '%s' "${custom}" | field variants.0.id)"
uses_of() { query "SELECT merch_discount_code_uses(id) FROM merch_discount_code WHERE store_id='${store_id}' AND code='$1';"; }
json -H "${owner}" -X POST "${codes}" -d '{"code":"REINTENTO","kind":"fixed","amountMinor":100,"maxRedemptions":1}' >/dev/null
read -r cart token <<<"$(new_cart "${custom_variant}" 1)"
retry_id="$(checkout "${cart}" "${token}" merch-catalog-retry-0001 REINTENTO | sed '$d' | field id)"
query "UPDATE commerce_checkout_session SET status='failed',updated_at=now() WHERE id=(SELECT checkout_id FROM merch_order WHERE id='${retry_id}');" >/dev/null
expect "the payment failed and its checkout can still be retried" "$(query "SELECT o.payment_status||'/'||c.status||'/'||(c.expires_at>now()) FROM merch_order o JOIN commerce_checkout_session c ON c.id=o.checkout_id WHERE o.id='${retry_id}';")" "failed/failed/true"
expect "a failed payment that can be retried keeps its use" "$(uses_of REINTENTO)" "1"
read -r cart token <<<"$(new_cart "${custom_variant}" 1)"
expect "nobody takes the use of an order that can still be paid" "$(checkout "${cart}" "${token}" merch-catalog-retry-0002 REINTENTO | tail -1)" "409"
query "UPDATE commerce_checkout_session SET status='processing',updated_at=now() WHERE id=(SELECT checkout_id FROM merch_order WHERE id='${retry_id}');" >/dev/null
expect "a retry in progress keeps the use" "$(query "SELECT payment_status FROM merch_order WHERE id='${retry_id}';")/$(uses_of REINTENTO)" "failed/1"
query "UPDATE commerce_checkout_session SET status='failed',expires_at=now()-interval '1 minute',updated_at=now() WHERE id=(SELECT checkout_id FROM merch_order WHERE id='${retry_id}');" >/dev/null
expect "a failed payment gives its use back once its checkout expired" "$(uses_of REINTENTO)" "0"
expect "the freed use can then be taken" "$(checkout "${cart}" "${token}" merch-catalog-retry-0003 REINTENTO | tail -1)" "200"

# A code that covers every product: delivery is not discounted, so the order is
# payable only when delivery has a cost. There is no zero-total order.
free_zone_id="$(json -H "${owner}" -X POST "${seller}/shipping-zones" -d '{"name":"Retiro coordinado","countryCode":"EC","subdivisionCodes":[],"deliveryMethod":"coordinated_pickup","rateMinor":0,"freeShippingMinMinor":null,"estimatedMinDays":1,"estimatedMaxDays":3,"active":true}' | field id)"
json -H "${owner}" -X POST "${codes}" -d '{"code":"REGALO","kind":"percent","percentBps":10000}' >/dev/null
read -r cart token <<<"$(new_cart "${custom_variant}" 1)"
paid_zone_id="${zone_id}"; zone_id="${free_zone_id}"
nothing="$(checkout "${cart}" "${token}" merch-catalog-gift-0001 REGALO)"
expect "a code that leaves nothing to pay stops the checkout" "$(printf '%s' "${nothing}" | tail -1)" "409"
case "${nothing}" in *"an order needs an amount to pay"*) ;; *) echo "FAILED: the refusal says why — got '${nothing}'" >&2; exit 1 ;; esac
expect "a refused checkout uses no code" "$(uses_of REGALO)" "0"
zone_id="${paid_zone_id}"
gift="$(checkout "${cart}" "${token}" merch-catalog-gift-0002 REGALO)"
expect "the same code works when delivery has a cost" "$(printf '%s' "${gift}" | tail -1)" "200"
expect "the buyer then pays delivery only" "$(printf '%s' "${gift}" | sed '$d' | field discountMinor)/$(printf '%s' "${gift}" | sed '$d' | field totalMinor)" "2550/500"

# Two buyers race for the last use of a code: exactly one gets it.
read -r cart_a token_a <<<"$(new_cart "${custom_variant}" 1)"
read -r cart_b token_b <<<"$(new_cart "${custom_variant}" 1)"
checkout "${cart_a}" "${token_a}" merch-catalog-race-000a UNAVEZ | tail -1 > "${work_dir}/race-a" &
race_pid=$!
checkout "${cart_b}" "${token_b}" merch-catalog-race-000b UNAVEZ | tail -1 > "${work_dir}/race-b"
wait "${race_pid}"
expect "one of two simultaneous buyers gets the last use" "$(printf '%s\n%s\n' "$(cat "${work_dir}/race-a")" "$(cat "${work_dir}/race-b")" | sort | tr '\n' ' ')" "200 409 "
expect "the cap holds under concurrency" "$(query "SELECT merch_discount_code_uses(id) FROM merch_discount_code WHERE store_id='${store_id}' AND code='UNAVEZ';")" "1"

# --- Stock rule and edit-through-review --------------------------------------
# Variant M now has units reserved by orders; variant L of the second product has none.
json -H "${owner}" -X PATCH "${seller}/products/${product_id}/status" -d '{"status":"paused"}' >/dev/null
reserved_before="$(query "SELECT stock_mode||'/'||stock_on_hand||'/'||(stock_reserved>0) FROM merch_product_variant WHERE id='${variant_m}';")"
expect "variant M has reserved units" "${reserved_before}" "finite/5/true"
with_ids="$(printf '{"id":"%s",%s' "${variant_m}" "$(variant STOCK-M M made_to_order 0 | cut -c2-)"),$(printf '{"id":"%s",%s' "${variant_l}" "$(variant STOCK-L L finite 5 | cut -c2-)")"
edited="$(json -H "${owner}" -X PUT "${seller}/products/${product_id}" -d "$(product_body stock in_stock null "${with_ids}" | sed 's/Camiseta stock/Camiseta corregida/')")"
expect "a paused product can be corrected" "$(printf '%s' "${edited}" | field name)" "Camiseta corregida"
expect "an edit cannot rewrite stock that orders depend on" "$(query "SELECT stock_mode||'/'||stock_on_hand||'/'||(stock_reserved>0) FROM merch_product_variant WHERE id='${variant_m}';")" "${reserved_before}"
expect "a paused product is not public" "$(status "${api}/merch/storefronts/marca-catalogo/products/stock")" "404"
expect "a seller cannot put an edited product back on sale" "$(status -H "${owner}" -X PATCH "${seller}/products/${product_id}/status" -d '{"status":"published"}')" "409"
expect "an edited product goes back to review" "$(json -H "${owner}" -X PATCH "${seller}/products/${product_id}/status" -d '{"status":"pending_review"}' | field status)" "pending_review"
json -H "${admin}" -X POST "${api}/merch/admin/products/${product_id}/review" -d '{"status":"published"}' >/dev/null
expect "buyers see the correction only after review" "$(json "${api}/merch/storefronts/marca-catalogo/products/stock" | field name)" "Camiseta corregida"

kill "${server_pid}" >/dev/null 2>&1 || true
server_pid=""
echo "Merch catalog and discount codes: options, lead time, photo order, edit-through-review, stock rule and discount codes verified"
