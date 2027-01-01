#!/usr/bin/env bash
# Verifies, on the production schema and through the real API, the processor's
# cost of a store order (MKT-MERCH-FEE-001) and the execution of an approved
# refund outside TDF (MKT-MERCH-REFUND-EXEC-001):
#
# * a bank transfer is recorded as having no processor cost; an order paid by
#   card stays "unknown" until staff record the cost from the statement;
# * an order whose cost is unknown cannot enter a settlement, through the API
#   or directly in the database; the recorded cost comes out of the seller's
#   net, and only a seller with the finance permission sees it;
# * a refund is requested by one person, approved by another, and completed
#   with the receipt of a refund made outside TDF by someone who did not
#   request it: once, idempotently, in parts, never above the paid balance,
#   and also after the server stopped half way;
# * a refund of an order already paid to its seller marks it adjusted and
#   returns the commission of the refunded goods.
# * a refund that completes before the seller is paid reaches the settlement:
#   approval and payment are refused while it is open, and its completion
#   recalculates the settlement and puts it on hold;
# * a delivered order refunded in full still carries its processor cost into
#   the seller's next settlement.
#
# The PayPal side (the fee PayPal reports on capture, one refund request, no
# second request after a crash or a lost answer, readback) needs PayPal's
# answers and runs in scripts/test-artist-merch-runtime.sh with canned bytes.
# Requires an isolated, empty PostgreSQL database and a backend binary. No
# provider is contacted and no funds move.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
database_url="${TDF_MERCH_REFUNDS_TEST_DATABASE_URL:?Set TDF_MERCH_REFUNDS_TEST_DATABASE_URL to an isolated empty PostgreSQL database}"
server_bin="${TDF_MERCH_REFUNDS_SERVER_BIN:?Set TDF_MERCH_REFUNDS_SERVER_BIN to a built backend binary}"
server_port="${TDF_MERCH_REFUNDS_SERVER_PORT:-18984}"
work_dir="$(mktemp -d "${TMPDIR:-/tmp}/tdf-merch-refunds.XXXXXX")"
server_pid=""
trap '[ -n "${server_pid}" ] && kill "${server_pid}" >/dev/null 2>&1 || true; rm -rf "${work_dir}"' EXIT INT TERM

migration="${repo_root}/tdf-hq/sql/2026-12-24_merch_processor_fee_and_refund_execution.sql"

run_sql() { psql "${database_url}" -X -q -v ON_ERROR_STOP=1 "$@" >/dev/null 2>&1; }
query() { psql "${database_url}" -X -qAt -v ON_ERROR_STOP=1 -c "$1"; }
refused() { # refused <statement> <text of the refusal> -> 1 when the database refuses it for that reason
  local said
  said="$(psql "${database_url}" -X -qAt -c "$1" 2>&1 || true)"
  case "${said}" in *"$2"*) echo 1;; *) echo 0;; esac
}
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

# Production-shaped base, then this change once more to prove it can be re-applied.
run_sql -f "${repo_root}/scripts/__tests__/fixtures/production-schema-20260814.sql"
run_sql -f "${repo_root}/scripts/__tests__/fixtures/catalog-production-source-fixture.sql"
SOURCE_COMMIT="0000000000000000000000000000000000000000" \
  node "${repo_root}/scripts/render-production-migration-batch.mjs" > "${work_dir}/batch.sql"
run_sql -f "${work_dir}/batch.sql"
expect "the migration batch brought the refund execution table" "$(query "SELECT count(*) FROM pg_class WHERE relname='merch_refund_execution';")" "1"
run_sql -f "${migration}"

# Synthetic people (two strict administrators: nobody approves or completes
# their own refund), an invitation already redeemed by the owner, and the flags
# a sandbox bank transfer needs. `merch.refunds` starts off, as everywhere.
query "INSERT INTO party(id,display_name,is_org,created_at) VALUES
    (962001,'Refunds Brand Owner',false,now()),(962002,'Refunds Requester Admin',false,now()),
    (962003,'Refunds Outsider',false,now()),(962004,'Refunds Second Admin',false,now());
  UPDATE party SET primary_email='staff.one@example.test' WHERE id=962002;
  UPDATE party SET primary_email='staff.two@example.test' WHERE id=962004;
  INSERT INTO party_security_role(party_id,role_id) SELECT party,id FROM security_role, unnest(ARRAY[962002,962004]) AS party WHERE code='admin';
  INSERT INTO api_token(token,party_id,label,active) VALUES
    ('synthetic-refunds-owner-token',962001,'merch refunds test',true),
    ('synthetic-refunds-admin-token',962002,'merch refunds test',true),
    ('synthetic-refunds-other-token',962003,'merch refunds test',true),
    ('synthetic-refunds-second-admin-token',962004,'merch refunds test',true);
  INSERT INTO directory_age_assurance(account_party_id,assurance_status,verified_at,updated_at) VALUES (962001,'adult_attested',now(),now());
  INSERT INTO merch_merchant_invitation(token_sha256,invitee_label,created_by_party_id,expires_at,redeemed_by_party_id,redeemed_at,pilot_commission_bps,pilot_days)
    VALUES (repeat('8',64),'Refunds Brand',962002,now()+interval '30 days',962001,now(),0,90);
  INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason)
    SELECT key,true,'sandbox','Synthetic merch refunds test' FROM unnest(ARRAY['merch.storefronts','merch.seller_applications','merch.public_catalog','merch.checkout','merch.checkout.runtime_ready','merch.checkout.manual']) AS key
    ON CONFLICT (flag_key,environment) DO UPDATE SET enabled=true;
  UPDATE commerce_provider_account SET status='ready',contract_status='approved',credential_status='validated',
    merchant_account_ref='tdf-manual-settlement',enabled=TRUE,verified_at=now(),verified_by=962002,disabled_reason=NULL,updated_at=now()
    WHERE provider='bank_transfer' AND environment='sandbox';
  UPDATE commerce_provider_capability capability SET verification_status='sandbox_verified',verified_at=now(),updated_at=now()
    FROM commerce_provider_account account
    WHERE capability.provider_account_id=account.id AND account.provider='bank_transfer' AND account.environment='sandbox'
      AND capability.payment_method='manual_bank_transfer' AND capability.capability='one_time';" >/dev/null
expect "refunds start switched off everywhere" "$(query "SELECT count(*) FROM revenue_feature_flag WHERE flag_key='merch.refunds' AND enabled;")" "0"

server_bin="$(realpath "${server_bin}")"
api="http://127.0.0.1:${server_port}"
evidence_dir="${work_dir}/private-evidence"
mkdir -p "${work_dir}/public" "${evidence_dir}"
(cd "${work_dir}" && exec env APP_ENV=sandbox COMMERCE_CHECKOUT_ENV=sandbox COMMERCE_EVENT_ENCRYPTION_KEY=synthetic-test-key-0123456789abcdefghij HQ_ASSETS_DIR="${work_dir}/public" HQ_ASSETS_BASE_URL="${api}/assets/serve" \
  DATABASE_URL="${database_url}" APP_PORT="${server_port}" RUN_MIGRATIONS=false AUTO_APPLY_PRODUCTION_MIGRATIONS=false \
  RESET_DB=false SEED_DB=false DEFAULT_LOCALE=es EVENT_DISCOVERY_ENABLED=false \
  MERCH_SETTLEMENT_EVIDENCE_DIR="${evidence_dir}" \
  MERCH_BANK_TRANSFER_INSTRUCTIONS="Synthetic instructions; no funds or provider are involved." \
  "${server_bin}") > "${work_dir}/api.log" 2>&1 &
server_pid=$!
for _ in $(seq 1 120); do
  curl -fsS "${api}/health" 2>/dev/null | grep -q '"db":"ok"' && break
  kill -0 "${server_pid}" 2>/dev/null || { tail -40 "${work_dir}/api.log" >&2; exit 1; }
  sleep 1
done

owner="Authorization: Bearer synthetic-refunds-owner-token"
admin="Authorization: Bearer synthetic-refunds-admin-token"
second="Authorization: Bearer synthetic-refunds-second-admin-token"
other="Authorization: Bearer synthetic-refunds-other-token"
json() { curl -fsS -H 'Content-Type: application/json' "$@" || { echo "Request failed: $*" >&2; tail -5 "${work_dir}/api.log" >&2; exit 1; }; }
status() { curl -s -o /dev/null -w '%{http_code}' -H 'Content-Type: application/json' "$@"; }
answer() { curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' "$@"; } # "<body>\n<status>"
code() { tail -1; }
body() { sed '$d'; }
field() { node -e 'let s="";process.stdin.on("data",c=>s+=c).on("end",()=>{const v=process.argv[1].split(".").reduce((o,k)=>o==null?o:o[k],JSON.parse(s));console.log(v!==null&&typeof v==="object"?JSON.stringify(v):String(v))})' "$1"; }
pick() { # pick <key> <value> <field> : the field of the array element whose key has that value
  node -e 'let s="";process.stdin.on("data",c=>s+=c).on("end",()=>{const row=JSON.parse(s).find(r=>String(r[process.argv[1]])===process.argv[2]);const v=row==null?undefined:row[process.argv[3]];console.log(v!==null&&typeof v==="object"?JSON.stringify(v):String(v))})' "$1" "$2" "$3"
}

# --- A store with one product on sale ----------------------------------------
profile_body='{"profileKind":"brand","publicName":"Marca Reembolsos","slug":"marca-reembolsos","bio":"Marca creada mediante la API para verificar reembolsos y costos del procesador de un pedido de tienda.","professionIds":[],"instrumentIds":[],"genreIds":[],"serviceOfferingIds":[],"countryId":"1cb3600a-c7e3-4f5f-8e67-55db001de6d5","cityId":"24000000-0000-4000-8000-000000000002","onsite":true,"remote":false,"availableToTravel":false}'
profile_id="$(json -H "${owner}" -X POST "${api}/directory/profiles" -H 'Idempotency-Key: merch-refunds-profile-0001' -d "${profile_body}" | field id)"
json -H "${owner}" -X PATCH "${api}/directory/profiles/${profile_id}/status" -d '{"status":"published"}' >/dev/null
store_id="$(json -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: merch-refunds-store-0001' \
  -d "{\"profileId\":\"${profile_id}\",\"slug\":\"marca-reembolsos\",\"displayName\":\"Marca Reembolsos\",\"applicationNote\":\"Tienda abierta con invitación.\"}" | field id)"
seller="${api}/merch/seller/stores/${store_id}"
json -H "${owner}" -X POST "${seller}/policies" -d '{"shippingPolicy":"Enviamos a todo el país en dos a siete días hábiles.","returnPolicy":"Aceptamos cambios por defectos durante siete días.","preorderPolicy":null,"supportEmail":null}' >/dev/null
zone_id="$(json -H "${owner}" -X POST "${seller}/shipping-zones" -d '{"name":"Envío nacional","countryCode":"EC","subdivisionCodes":[],"deliveryMethod":"national_shipping","rateMinor":500,"freeShippingMinMinor":null,"estimatedMinDays":2,"estimatedMaxDays":7,"active":true}' | field id)"
product="$(json -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-refunds-product-0001' -d '{"slug":"camiseta","name":"Camiseta","description":"Camiseta de algodón estampada a mano.","category":"apparel","visibility":"public","availabilityMode":"in_stock","leadTimeDays":null,"variants":[{"sku":"REEMB-M","name":"M / Negro","optionValues":{"Talla":"M","Color":"Negro"},"priceMinor":2500,"currency":"USD","weightGrams":200,"stockMode":"finite","stockOnHand":5,"reorderThreshold":0,"active":true}]}')"
product_id="$(printf '%s' "${product}" | field id)"
variant_id="$(printf '%s' "${product}" | field variants.0.id)"
query "INSERT INTO merch_product_image(product_id,object_key,original_filename,mime_type,byte_size,width_px,height_px,checksum_sha256,alt_text,sort_order,scan_status,moderation_status,created_by)
  VALUES ('${product_id}','merch/${store_id}/${product_id}/foto.jpg','foto.jpg','image/jpeg',1000,800,800,repeat('a',64),'Foto',0,'clean','allowed',962001);" >/dev/null
json -H "${owner}" -X PATCH "${seller}/products/${product_id}/status" -d '{"status":"pending_review"}' >/dev/null
json -H "${admin}" -X POST "${api}/merch/admin/products/${product_id}/review" -d '{"status":"published"}' >/dev/null

place_order() { # place_order <key> -> order JSON
  local created id token
  created="$(json -X POST "${api}/merch/carts" -d '{"storeSlug":"marca-reembolsos"}')"
  id="$(printf '%s' "${created}" | field id)"; token="$(printf '%s' "${created}" | field lookupToken)"
  json -X PUT "${api}/merch/carts/${id}/items" -H "X-Cart-Lookup-Token: ${token}" -d "{\"variantId\":\"${variant_id}\",\"quantity\":1}" >/dev/null
  json -X POST "${api}/merch/carts/${id}/checkout" -H "X-Cart-Lookup-Token: ${token}" -H "Idempotency-Key: $1" \
    -d "{\"recipient\":{\"name\":\"Compradora Sintética\",\"email\":\"compradora@example.test\",\"countryCode\":\"EC\",\"city\":\"Quito\",\"addressLine1\":\"Calle Sintética 123\"},\"shippingZoneId\":\"${zone_id}\",\"locale\":\"es\"}"
}
pay_by_transfer() { # pay_by_transfer <key> <reference> -> order id of an order paid by a confirmed bank transfer
  local order id token
  order="$(place_order "$1")"
  id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
  json -X POST "${api}/merch/orders/${id}/bank-transfer" -H "X-Order-Lookup-Token: ${token}" >/dev/null
  json -X POST "${api}/merch/orders/${id}/bank-transfer/evidence" -H "X-Order-Lookup-Token: ${token}" -d "{\"customerReference\":\"$2\"}" >/dev/null
  json -H "${admin}" -X POST "${api}/merch/admin/orders/${id}/bank-transfer/review" -d '{"action":"approve","notes":"Visto en el banco."}' >/dev/null
  printf '%s' "${id}"
}
deliver() { # deliver <order id> : the seller prepares, ships and delivers
  local step
  for step in preparing shipped delivered; do
    json -H "${owner}" -X PATCH "${seller}/orders/$1/fulfillment" \
      -d "{\"status\":\"${step}\",\"publicNote\":null,\"privateNote\":null,\"carrier\":\"Synthetic\",\"trackingNumber\":\"SYN-1\",\"trackingUrl\":null}" >/dev/null
  done
}
fee_state() { query "SELECT processor_fee_status||'/'||processor_fee_minor||'/'||seller_net_minor||'/'||(SELECT count(*) FROM merch_order_processor_fee entry WHERE entry.order_id=placed.id) FROM merch_order placed WHERE id='$1';"; }
record_fee() { # record_fee <auth header> <order id> <body> -> "<body>\n<status>"
  answer -H "$1" -X POST "${api}/merch/admin/orders/$2/processor-fee" -d "$3"
}

# --- A bank transfer has no processor cost ------------------------------------
transfer_order="$(pay_by_transfer merch-refunds-order-0001 REF-REEMBOLSOS-0001)"
expect "a confirmed bank transfer records that it had no processor cost" "$(fee_state "${transfer_order}")" "no_fee/0/3000/1"
expect "the record names the transfer as its source" "$(query "SELECT source||'/'||provider||'/'||previous_status FROM merch_order_processor_fee WHERE order_id='${transfer_order}';")" "no_fee/bank_transfer/unknown"
expect "staff cannot overwrite a cost its payment method settled" "$(record_fee "${admin}" "${transfer_order}" '{"amountMinor":50,"evidenceReference":"STATEMENT-2026-12"}' | code)" "409"

# --- An order paid by card: the cost is unknown until staff record it ---------
# Datafast does not report what it charges. The paid order a Datafast payment
# leaves is created directly: this server holds no Datafast credentials.
card_paid_order() { # card_paid_order <two hex digits> <number> : a delivered order paid by card, as a Datafast payment leaves it
  query "INSERT INTO merch_order(id,order_number,store_id,customer_email,customer_name,lookup_token_hash,currency,
      product_subtotal_minor,shipping_minor,tdf_commission_bps,tdf_commission_minor,seller_net_minor,total_minor,
      commercial_status,payment_status,fulfillment_status,settlement_status,shipping_method,
      shipping_zone_snapshot,recipient_snapshot,policy_snapshot,commission_snapshot,create_idempotency_key,create_request_sha256,confirmed_at,completed_at)
    VALUES('aa000000-0000-4000-8000-0000000000$1','TDF-MERCH-CARD$2','${store_id}','card.buyer@example.test','Synthetic Card Buyer',encode(digest('synthetic-card-order-token-$1','sha256'),'hex'),'USD',
      2500,500,1000,250,2750,3000,'completed','paid','delivered','ready','national_shipping',
      '{\"deliveryMethod\":\"national_shipping\",\"rateMinor\":500}','{\"name\":\"Synthetic Card Buyer\",\"countryCode\":\"EC\",\"city\":\"Quito\",\"addressLine1\":\"Synthetic address\"}',
      '{\"version\":1}','{\"commissionBps\":1000,\"basis\":\"product_subtotal_after_discount\"}','synthetic-card-order-$1',encode(digest('synthetic-card-order-request-$1','sha256'),'hex'),now(),now());
    INSERT INTO merch_order_line(order_id,line_number,product_id,variant_id,quantity,unit_price_minor,subtotal_minor,total_minor,product_snapshot,variant_snapshot,policy_snapshot)
      VALUES('aa000000-0000-4000-8000-0000000000$1',1,'${product_id}','${variant_id}',1,2500,2500,2500,'{\"name\":\"Camiseta\"}','{\"sku\":\"REEMB-M\",\"name\":\"M\"}','{\"version\":1}');
    INSERT INTO commerce_checkout_session(id,domain_type,domain_order_id,status,environment,currency,subtotal_minor,fee_minor,total_minor,paid_minor,customer_email,lookup_token_hash,idempotency_key,expires_at,paid_at)
      VALUES('ab000000-0000-4000-8000-0000000000$1','merch_order','aa000000-0000-4000-8000-0000000000$1','paid','sandbox','USD',2500,500,3000,3000,'card.buyer@example.test',encode(digest('synthetic-card-checkout-token-$1','sha256'),'hex'),'synthetic-card-checkout-$1',now()+interval '20 minutes',now());
    UPDATE merch_order SET checkout_id='ab000000-0000-4000-8000-0000000000$1' WHERE id='aa000000-0000-4000-8000-0000000000$1';
    INSERT INTO commerce_checkout_line_item(checkout_id,line_number,product_type,product_id,product_version,description,quantity,unit_amount_minor,subtotal_minor,total_minor,snapshot) VALUES
      ('ab000000-0000-4000-8000-0000000000$1',1,'merch_variant','${variant_id}','1','Camiseta — M',1,2500,2500,2500,'{\"storeId\":\"${store_id}\"}'),
      ('ab000000-0000-4000-8000-0000000000$1',2,'merch_shipping','${zone_id}','1','Envío nacional',1,500,500,500,'{\"storeId\":\"${store_id}\"}');
    INSERT INTO commerce_payment_attempt(checkout_id,provider,environment,operation,status,amount_minor,currency,merchant_account_ref,idempotency_key)
      VALUES('ab000000-0000-4000-8000-0000000000$1','datafast','sandbox','create','succeeded',3000,'USD','synthetic-datafast-merchant','synthetic-card-payment-$1');" >/dev/null
  printf 'aa000000-0000-4000-8000-0000000000%s' "$1"
}
card_order="$(card_paid_order d1 0001)"
expect "an order paid by card has an unknown processor cost" "$(fee_state "${card_order}")" "unknown/0/2750/0"

orders="$(json -H "${owner}" "${seller}/orders")"
expect "the seller sees that the cost is not recorded, and no amount" "$(printf '%s' "${orders}" | pick id "${card_order}" processorFeeStatus)/$(printf '%s' "${orders}" | pick id "${card_order}" processorFeeMinor)" "unknown/undefined"
expect "the seller sees a bank transfer cost nothing" "$(printf '%s' "${orders}" | pick id "${transfer_order}" processorFeeStatus)/$(printf '%s' "${orders}" | pick id "${transfer_order}" processorFeeMinor)" "no_fee/0"

eligible="${api}/merch/admin/stores/${store_id}/settlement-orders"
expect "staff see the order waiting with an unknown cost" "$(json -H "${admin}" "${eligible}" | pick id "${card_order}" processorFeeStatus)" "unknown"
settlement_body() { printf '{"storeId":"%s","periodStart":"2026-01-01","periodEnd":"2099-01-01","orderIds":["%s"],"reviewNotes":"Synthetic preparation; no funds move."}' "${store_id}" "$1"; }
blocked="$(answer -H "${admin}" -X POST "${api}/merch/admin/settlements" -d "$(settlement_body "${card_order}")")"
expect "a settlement cannot be prepared with an unknown cost" "$(printf '%s' "${blocked}" | code)" "409"
case "${blocked}" in *"TDF-MERCH-CARD0001"*) ;; *) echo "FAILED: the refusal does not name the order: ${blocked}" >&2; exit 1;; esac
expect "the database refuses it too, whatever prepares the settlement" "$(refused "BEGIN; INSERT INTO merch_settlement(id,store_id,period_start,period_end,currency,gross_product_minor,discounts_minor,taxes_minor,shipping_minor,processor_fees_minor,tdf_commission_minor,refunds_minor,adjustments_minor,seller_net_minor,status,prepared_by) VALUES('ac000000-0000-4000-8000-0000000000d1','${store_id}','2026-01-01','2099-01-01','USD',2500,0,0,500,0,250,0,0,2750,'under_review',962002); INSERT INTO merch_settlement_order(settlement_id,order_id,seller_net_minor,refund_minor,adjustment_minor) VALUES('ac000000-0000-4000-8000-0000000000d1','${card_order}',2750,0,0); ROLLBACK;" 'processor cost is unknown')" "1"
expect "nothing but its ledger changes an order's cost" "$(refused "UPDATE merch_order SET processor_fee_minor=1,processor_fee_status='staff_recorded' WHERE id='${card_order}';" 'audited adjustment')" "1"
expect "zero is not a cost until a source records it" "$(refused "UPDATE merch_order SET processor_fee_status='no_fee' WHERE id='${card_order}';" 'audited adjustment')" "1"

expect "a seller cannot record a processor cost" "$(record_fee "${owner}" "${card_order}" '{"amountMinor":107,"evidenceReference":"STATEMENT-2026-12"}' | code)" "403"
expect "a cost cannot be negative" "$(record_fee "${admin}" "${card_order}" '{"amountMinor":-1,"evidenceReference":"STATEMENT-2026-12"}' | code)" "400"
expect "a cost needs the reference of where it was read" "$(record_fee "${admin}" "${card_order}" '{"amountMinor":107,"evidenceReference":"x"}' | code)" "400"
expect "a cost cannot exceed what the seller is owed" "$(record_fee "${admin}" "${card_order}" '{"amountMinor":2751,"evidenceReference":"STATEMENT-2026-12"}' | code)" "409"
expect "an unknown order is refused" "$(record_fee "${admin}" "aa000000-0000-4000-8000-00000000ffff" '{"amountMinor":107,"evidenceReference":"STATEMENT-2026-12"}' | code)" "404"
recorded="$(record_fee "${admin}" "${card_order}" '{"amountMinor":107,"evidenceReference":"STATEMENT-2026-12","note":"Read from the December statement."}')"
expect "staff record the cost from the statement" "$(printf '%s' "${recorded}" | code)" "200"
expect "the cost comes out of what the seller is owed" "$(printf '%s' "${recorded}" | body | field processorFeeStatus)/$(printf '%s' "${recorded}" | body | field processorFeeMinor)/$(printf '%s' "${recorded}" | body | field sellerNetMinor)" "staff_recorded/107/2643"
expect "recording the same cost again changes nothing" "$(record_fee "${admin}" "${card_order}" '{"amountMinor":107,"evidenceReference":"STATEMENT-2026-12"}' | code)/$(fee_state "${card_order}")" "200/staff_recorded/107/2643/1"
expect "staff correct a cost they recorded" "$(record_fee "${second}" "${card_order}" '{"amountMinor":110,"evidenceReference":"STATEMENT-2026-12-B"}' | code)/$(fee_state "${card_order}")" "200/staff_recorded/110/2640/2"
expect "each record says who wrote it and what it replaced" "$(query "SELECT string_agg(recorded_by||':'||previous_status||':'||previous_amount_minor||':'||amount_minor,',' ORDER BY seq) FROM merch_order_processor_fee WHERE order_id='${card_order}';")" "962002:unknown:0:107,962004:staff_recorded:107:110"
expect "the record of a cost is never rewritten" "$(refused "UPDATE merch_order_processor_fee SET amount_minor=1 WHERE order_id='${card_order}';" 'immutable')" "1"
expect "recording a cost is audited" "$(query "SELECT count(*) FROM merch_audit_event WHERE action='order.processor_fee_recorded' AND entity_id='${card_order}';")" "2"
orders="$(json -H "${owner}" "${seller}/orders")"
expect "the seller sees the recorded cost and the net it leaves" "$(printf '%s' "${orders}" | pick id "${card_order}" processorFeeMinor)/$(printf '%s' "${orders}" | pick id "${card_order}" sellerNetMinor)" "110/2640"

settlement="$(json -H "${admin}" -X POST "${api}/merch/admin/settlements" -d "$(settlement_body "${card_order}")")"
settlement_id="$(printf '%s' "${settlement}" | field id)"
expect "with its cost known, the order enters a settlement net of commission and cost" "$(printf '%s' "${settlement}" | field status)/$(printf '%s' "${settlement}" | field processorFeesMinor)/$(printf '%s' "${settlement}" | field tdfCommissionMinor)/$(printf '%s' "${settlement}" | field sellerNetMinor)" "under_review/110/250/2640"
expect "a cost no longer changes once its order is in a settlement" "$(record_fee "${admin}" "${card_order}" '{"amountMinor":90,"evidenceReference":"STATEMENT-2026-12-C"}' | code)/$(fee_state "${card_order}")" "409/staff_recorded/110/2640/2"

# --- Refunds are switched off until `merch.refunds` is on ---------------------
none="ad000000-0000-4000-8000-0000000000d1"
node -e 'require("node:fs").writeFileSync(process.argv[1], Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==", "base64"))' "${work_dir}/receipt.png"
printf 'not an image' > "${work_dir}/fake.png"
moment() { node -e 'console.log(new Date(Date.now()+1000*Number(process.argv[1]||0)).toISOString().replace(/\.\d+Z$/,"Z"))' -- "${1:-1}"; } # UTC, whole seconds
receipt() { # receipt <auth header> <refund id> <key> <reference> [<file>] [<refunded at>] -> "<body>\n<status>"
  curl -s -w '\n%{http_code}' -H "$1" -H "Idempotency-Key: $3" -X POST "${api}/merch/admin/refunds/$2/manual-evidence" \
    -F "file=@${5:-${work_dir}/receipt.png};type=image/png" --form-string "refundedAt=${6:-$(moment)}" --form-string "externalReference=$4"
}
expect "every refund route answers 503 while refunds are off" \
  "$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${none}/execute")/$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${none}/reconcile")/$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${none}/provider-reference" -d '{"providerRefundId":"SYNTHETIC"}')/$(receipt "${second}" "${none}" merch-refunds-receipt-off-0001 TRX-OFF | code)/$(status -H "${admin}" "${api}/merch/admin/refunds")" \
  "503/503/503/503/503"
query "UPDATE revenue_feature_flag SET enabled=true WHERE flag_key='merch.refunds' AND environment='sandbox';" >/dev/null
expect "only strict administrators reach them" \
  "$(status -H "${owner}" -X POST "${api}/merch/admin/refunds/${none}/execute")/$(status -H "${owner}" -X POST "${api}/merch/admin/refunds/${none}/reconcile")/$(status -H "${owner}" -X POST "${api}/merch/admin/refunds/${none}/provider-reference" -d '{"providerRefundId":"SYNTHETIC"}')/$(receipt "${owner}" "${none}" merch-refunds-receipt-off-0002 TRX-OFF | code)/$(status -X POST "${api}/merch/admin/refunds/${none}/execute")" \
  "403/403/403/403/401"
expect "an unknown refund is not found" "$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${none}/execute")/$(receipt "${second}" "${none}" merch-refunds-receipt-off-0003 TRX-OFF | code)" "404/404"

# --- A refund made outside TDF, completed with its receipt --------------------
issue() { # issue <order id> <key> -> id of a refund case in staff review
  query "INSERT INTO merch_order_issue(order_id,opened_by_type,issue_type,status,public_message,idempotency_key,request_sha256)
    VALUES('$1','buyer','refund','staff_review','Synthetic refund case.','$2',encode(digest('$2','sha256'),'hex')) RETURNING id;" | head -1
}
request_refund() { # request_refund <order id> <key> <amount or null> -> "<body>\n<status>"
  local case_id
  case_id="$(issue "$1" "issue-$2")"
  answer -H "${admin}" -H "Idempotency-Key: $2" -X POST "${api}/merch/admin/orders/$1/refunds" \
    -d "{\"issueId\":\"${case_id}\",\"amountMinor\":$3,\"reasonCode\":\"customer_request\",\"note\":\"Synthetic refund for the execution checks.\"}"
}
approve() { # approve <auth header> <refund id> -> status
  status -H "$1" -X PATCH "${api}/merch/admin/refunds/$2/status" -d '{"decision":"approve","reviewNote":"Synthetic independent approval."}'
}
refund_view() { json -H "${admin}" "${api}/merch/admin/refunds" | pick id "$1" "$2"; }
refund_state() { query "SELECT refund.status||'/'||coalesce(execution.state,'-')||'/'||coalesce(refund.provider_refund_id,'-') FROM commerce_refund refund LEFT JOIN merch_refund_execution execution ON execution.refund_id=refund.id WHERE refund.id='$1';"; }
# The refunded amount is the checkout's; the order must carry the same (shown as "checkout<>order" otherwise).
order_money() { query "SELECT (CASE WHEN placed.refunded_minor=checkout.refunded_minor THEN checkout.refunded_minor::text ELSE checkout.refunded_minor||'<>'||placed.refunded_minor END)||'/'||checkout.status||'/'||placed.refund_status||'/'||placed.settlement_status||'/'||placed.adjusted_minor FROM merch_order placed JOIN commerce_checkout_session checkout ON checkout.id=placed.checkout_id WHERE placed.id='$1';"; }

first="$(request_refund "${transfer_order}" merch-refunds-request-0001 1000)"
expect "a partial refund is requested" "$(printf '%s' "${first}" | code)" "201"
first_id="$(printf '%s' "${first}" | body | field id)"
expect "a requested refund asks for nothing yet" "$(refund_view "${first_id}" rail)/$(refund_view "${first_id}" receiptRequired)/$(refund_view "${first_id}" executionAvailable)" "manual/false/false"
expect "a receipt is refused before the refund is approved" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0001 TRX-REEMBOLSO-0001 | code)" "409"
expect "the requester cannot approve their own refund" "$(approve "${admin}" "${first_id}")" "409"
expect "a different person approves it" "$(approve "${second}" "${first_id}")" "200"
expect "an approved refund of a bank transfer waits for its receipt" "$(refund_view "${first_id}" receiptRequired)/$(refund_view "${first_id}" executionAvailable)" "true/false"
manual_refusal="$(answer -H "${second}" -X POST "${api}/merch/admin/refunds/${first_id}/execute")"
expect "a bank transfer is never refunded by this system" "$(printf '%s' "${manual_refusal}" | code)" "409"
case "${manual_refusal}" in *"refunded outside TDF"*) ;; *) echo "FAILED: the refusal does not say the refund is made outside TDF: ${manual_refusal}" >&2; exit 1;; esac
expect "it has no provider record to read or to name" "$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${first_id}/reconcile")/$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${first_id}/provider-reference" -d '{"providerRefundId":"SYNTHETIC"}')" "409/409"
expect "the requester cannot record the receipt" "$(receipt "${admin}" "${first_id}" merch-refunds-receipt-0002 TRX-REEMBOLSO-0001 | code)" "409"
expect "a receipt needs a usable reference" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0003 'TRX 0001' | code)/$(receipt "${second}" "${first_id}" merch-refunds-receipt-0003 ab | code)" "400/400"
expect "a receipt needs a real image" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0003 TRX-REEMBOLSO-0001 "${work_dir}/fake.png" | code)" "400"
expect "a receipt cannot be dated in the future" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0003 TRX-REEMBOLSO-0001 "${work_dir}/receipt.png" 2099-01-01T00:00:00Z | code)" "400"
expect "a receipt cannot be dated before the refund was requested" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0003 TRX-REEMBOLSO-0001 "${work_dir}/receipt.png" "$(moment -3600)" | code)" "409"
expect "a receipt needs an idempotency key" "$(curl -s -o /dev/null -w '%{http_code}' -H "${second}" -X POST "${api}/merch/admin/refunds/${first_id}/manual-evidence" -F "file=@${work_dir}/receipt.png;type=image/png" --form-string "refundedAt=$(moment)" --form-string 'externalReference=TRX-REEMBOLSO-0001')" "400"
expect "nothing refused left a trace" "$(refund_state "${first_id}")/$(order_money "${transfer_order}")" "approved/-/-/0/paid/approved/not_ready/0"

refunded_at="$(moment)"
completed="$(receipt "${second}" "${first_id}" merch-refunds-receipt-0004 TRX-REEMBOLSO-0001 "${work_dir}/receipt.png" "${refunded_at}")"
expect "someone other than the requester records the receipt" "$(printf '%s' "${completed}" | code)" "200"
expect "the receipt completes the refund" "$(printf '%s' "${completed}" | body | field status)/$(printf '%s' "${completed}" | body | field executionState)/$(printf '%s' "${completed}" | body | field manualEvidence.externalReference)/$(printf '%s' "${completed}" | body | field manualEvidence.submittedBy)" "succeeded/succeeded/TRX-REEMBOLSO-0001/962004"
expect "the refund is on the order once" "$(refund_state "${first_id}")/$(order_money "${transfer_order}")" "succeeded/succeeded/TRX-REEMBOLSO-0001/1000/partially_refunded/partial/not_ready/0"
replayed="$(receipt "${second}" "${first_id}" merch-refunds-receipt-0004 TRX-REEMBOLSO-0001 "${work_dir}/receipt.png" "${refunded_at}")"
expect "sending the same receipt again changes nothing" "$(printf '%s' "${replayed}" | code)/$(order_money "${transfer_order}")/$(query "SELECT count(*) FROM merch_refund_manual_evidence WHERE refund_id='${first_id}';")" "200/1000/partially_refunded/partial/not_ready/0/1"
expect "the same key with another receipt is refused" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0004 TRX-REEMBOLSO-OTHER "${work_dir}/receipt.png" "${refunded_at}" | code)" "409"
expect "a completed refund takes no second receipt" "$(receipt "${second}" "${first_id}" merch-refunds-receipt-0005 TRX-REEMBOLSO-0002 | code)/$(order_money "${transfer_order}")" "409/1000/partially_refunded/partial/not_ready/0"
expect "repeating the execution of a completed refund moves nothing" "$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${first_id}/execute")/$(order_money "${transfer_order}")" "200/1000/partially_refunded/partial/not_ready/0"
object_key="$(query "SELECT evidence_object_key FROM merch_refund_manual_evidence WHERE refund_id='${first_id}';")"
stored="${evidence_dir}/refunds/${object_key#merch-refunds/}"
expect "the receipt is kept privately as a re-encoded JPEG with its checksum" "$(node -e 'console.log(require("node:fs").readFileSync(process.argv[1]).subarray(0,3).toString("hex"))' "${stored}")/$(node -e 'console.log(require("node:crypto").createHash("sha256").update(require("node:fs").readFileSync(process.argv[1])).digest("hex"))' "${stored}")" "ffd8ff/$(query "SELECT checksum_sha256 FROM merch_refund_manual_evidence WHERE refund_id='${first_id}';")"
expect "no rejected receipt left a file, and none is public" "$(find "${evidence_dir}/refunds" -type f | wc -l | tr -d ' ')/$(find "${work_dir}/public" -type f | wc -l | tr -d ' ')" "1/0"
expect "the receipt is never rewritten" "$(refused "UPDATE merch_refund_manual_evidence SET external_reference='TRX-OTHER' WHERE refund_id='${first_id}';" 'immutable')" "1"
expect "a completed execution never reopens" "$(refused "UPDATE merch_refund_execution SET state='executing',completed_at=NULL WHERE refund_id='${first_id}';" 'never changes')" "1"
expect "request, approval and receipt are audited" "$(query "SELECT string_agg(action,',' ORDER BY created_at,action) FROM merch_audit_event WHERE entity_type='refund' AND entity_id='${first_id}';")" "refund.requested,refund.approved,refund.manual_receipt_recorded"
expect "a refund does not change the order's processor cost" "$(fee_state "${transfer_order}")" "no_fee/0/3000/1"

# --- Partial refunds stay within the paid balance -----------------------------
expect "a refund above the remaining balance is refused" "$(request_refund "${transfer_order}" merch-refunds-request-0002 2001 | code)" "409"
second_refund="$(request_refund "${transfer_order}" merch-refunds-request-0003 1500)"
second_id="$(printf '%s' "${second_refund}" | body | field id)"
expect "a requested refund reserves its amount" "$(printf '%s' "${second_refund}" | code)/$(request_refund "${transfer_order}" merch-refunds-request-0004 501 | code)" "201/409"
expect "a different person approves the second refund" "$(approve "${second}" "${second_id}")" "200"
expect "a receipt already used for another refund is refused" "$(receipt "${second}" "${second_id}" merch-refunds-receipt-0006 TRX-REEMBOLSO-0001 | code)/$(refund_state "${second_id}")" "409/approved/-/-"

# The server stops after taking the refund's permit and before recording the
# receipt. The refund stays reserved; the receipt is recorded later, once.
query "UPDATE commerce_refund SET status='processing',updated_at=now() WHERE id='${second_id}' AND status='approved';
  INSERT INTO merch_refund_execution(refund_id,order_id,rail,state,claimed_by) VALUES('${second_id}','${transfer_order}','manual','executing',962004);" >/dev/null
expect "an interrupted refund keeps its amount reserved and waits for its receipt" "$(refund_state "${second_id}")/$(refund_view "${second_id}" receiptRequired)/$(request_refund "${transfer_order}" merch-refunds-request-0005 501 | code)" "processing/executing/-/true/409"
expect "an interrupted refund cannot be cancelled" "$(status -H "${second}" -X PATCH "${api}/merch/admin/refunds/${second_id}/status" -d '{"decision":"cancel","reviewNote":"Synthetic cancellation attempt."}')" "409"
expect "its receipt completes it once" "$(receipt "${second}" "${second_id}" merch-refunds-receipt-0007 TRX-REEMBOLSO-0002 | code)/$(receipt "${second}" "${second_id}" merch-refunds-receipt-0008 TRX-REEMBOLSO-0003 | code)/$(order_money "${transfer_order}")" "200/409/2500/partially_refunded/partial/not_ready/0"
third="$(request_refund "${transfer_order}" merch-refunds-request-0006 null)"
third_id="$(printf '%s' "${third}" | body | field id)"
expect "a refund without an amount takes the rest of the balance" "$(printf '%s' "${third}" | body | field amountMinor)/$(approve "${second}" "${third_id}")" "500/200"
last="$(receipt "${second}" "${third_id}" merch-refunds-receipt-0009 TRX-REEMBOLSO-0004)"
if [ "$(printf '%s' "${last}" | code)" != 200 ]; then grep 'merch-refunds' "${work_dir}/api.log" >&2 || true; fi
expect "its receipt completes the refund of the whole order: ${last}" "$(printf '%s' "${last}" | code)/$(order_money "${transfer_order}")" "200/3000/refunded/completed/not_ready/0"
expect "a fully refunded order has nothing left to refund" "$(request_refund "${transfer_order}" merch-refunds-request-0007 1 | code)" "409"
expect "three refunds were made, one receipt each" "$(query "SELECT count(*)||'/'||sum(amount_minor) FROM merch_refund_manual_evidence evidence JOIN merch_refund_case bound ON bound.refund_id=evidence.refund_id WHERE bound.order_id='${transfer_order}';")" "3/3000"
expect "each refund is posted once against store order revenue" "$(query "SELECT count(*)||'/'||count(DISTINCT posted.id) FROM commerce_ledger_entry entry JOIN commerce_ledger_transaction posted ON posted.id=entry.transaction_id WHERE posted.transaction_type='payment_refund' AND posted.source_id IN ('${first_id}','${second_id}','${third_id}') AND entry.account_code='revenue.merch_order';")" "3/3"

# --- A refund after the seller was paid ---------------------------------------
# The card order is settled and paid to the seller; then part of it is refunded.
payout="${seller}/payout-profile"; admin_payout="${api}/merch/admin/stores/${store_id}/payout-profile"
json -H "${owner}" -X PUT "${payout}" -d '{"taxRegime":"rimpe_emprendedor","taxId":"1790000000001","legalName":"Vendedora Sintética","bankName":"Banco Sintético","accountType":"savings","accountNumber":"2200123456","accountHolderName":"Vendedora Sintética","accountHolderId":"1790000000","sellerOfRecordAccepted":true}' >/dev/null
json -H "${admin}" -X POST "${admin_payout}/verify" -d "{\"expectedVersion\":$(json -H "${admin}" "${admin_payout}" | field version)}" >/dev/null
expect "a different person approves the settlement" "$(status -H "${second}" -X PATCH "${api}/merch/admin/settlements/${settlement_id}/status" -d '{"status":"approved","reason":null}')" "200"
expect "the payment to the seller is recorded" "$(curl -s -o /dev/null -w '%{http_code}' -H "${second}" -H 'Idempotency-Key: merch-refunds-settlement-payment-0001' -X POST "${api}/merch/admin/settlements/${settlement_id}/payment-evidence" -F "file=@${work_dir}/receipt.png;type=image/png" --form-string "paidAt=$(moment)" --form-string 'externalReference=PAGO-VENDEDORA-0001')/$(order_money "${card_order}")" "200/0/paid/none/paid/0"
card_refund="$(request_refund "${card_order}" merch-refunds-request-0008 1000)"
card_refund_id="$(printf '%s' "${card_refund}" | body | field id)"
expect "a card payment without a refund call here is refunded outside TDF" "$(printf '%s' "${card_refund}" | code)/$(printf '%s' "${card_refund}" | body | field rail)/$(approve "${second}" "${card_refund_id}")/$(status -H "${second}" -X POST "${api}/merch/admin/refunds/${card_refund_id}/execute")" "201/manual/200/409"
adjusted="$(receipt "${second}" "${card_refund_id}" merch-refunds-receipt-0010 DATAFAST-REVERSO-0001)"
expect "its receipt completes the refund" "$(printf '%s' "${adjusted}" | code)/$(printf '%s' "${adjusted}" | body | field status)" "200/succeeded"
# 1000 refunded: 1000 of goods at 10% commission returns 100 of commission.
expect "the paid order is marked adjusted and the commission of the refunded goods is returned" "$(order_money "${card_order}")/$(printf '%s' "${adjusted}" | body | field settlementStatus)/$(printf '%s' "${adjusted}" | body | field commissionReversedMinor)" "1000/partially_refunded/partial/adjusted/100/adjusted/100"
expect "the settlement already paid is not rewritten" "$(query "SELECT status||'/'||seller_net_minor||'/'||refunds_minor||'/'||adjustments_minor FROM merch_settlement WHERE id='${settlement_id}';")" "paid/2640/0/0"
expect "the processor cost of the order is not assumed returned" "$(fee_state "${card_order}")/$(printf '%s' "${adjusted}" | body | field providerFeeRefundedMinor)" "staff_recorded/110/2640/2/undefined"


# --- A refund while the settlement is not yet paid ----------------------------
# The settlement copied the order's amounts when it was prepared. A refund that
# completes before the seller is paid must reach that copy: otherwise the
# seller would be paid for goods whose price went back to the buyer.
settlement_state() { query "SELECT settlement.status||'/'||settlement.seller_net_minor||'/'||settlement.refunds_minor||'/'||settlement.adjustments_minor||'/'||(SELECT string_agg(linked.refund_minor||':'||linked.adjustment_minor||':'||placed.settlement_status,',') FROM merch_settlement_order linked JOIN merch_order placed ON placed.id=linked.order_id WHERE linked.settlement_id=settlement.id) FROM merch_settlement settlement WHERE id='$1';"; }
approve_settlement() { answer -H "$1" -X PATCH "${api}/merch/admin/settlements/$2/status" -d '{"status":"approved","reason":null}'; }
pay_settlement() { # pay_settlement <settlement id> <key> <reference> -> status
  curl -s -o /dev/null -w '%{http_code}' -H "${second}" -H "Idempotency-Key: $2" -X POST "${api}/merch/admin/settlements/$1/payment-evidence" -F "file=@${work_dir}/receipt.png;type=image/png" --form-string "paidAt=$(moment)" --form-string "externalReference=$3"
}
open_order="$(card_paid_order d2 0002)"
record_fee "${admin}" "${open_order}" '{"amountMinor":110,"evidenceReference":"STATEMENT-2027-01"}' >/dev/null
open_settlement="$(json -H "${admin}" -X POST "${api}/merch/admin/settlements" -d "$(settlement_body "${open_order}")" | field id)"
expect "a settlement is prepared and waits for review" "$(settlement_state "${open_settlement}")" "under_review/2640/0/0/0:0:under_review"
open_refund_id="$(request_refund "${open_order}" merch-refunds-request-0009 1000 | body | field id)"
held_approval="$(approve_settlement "${second}" "${open_settlement}")"
expect "a settlement is not approved while a refund of one of its orders is open" "$(printf '%s' "${held_approval}" | code)/$(settlement_state "${open_settlement}")" "409/under_review/2640/0/0/0:0:under_review"
case "${held_approval}" in *"TDF-MERCH-CARD0002"*) ;; *) echo "FAILED: the refusal does not name the order with the open refund: ${held_approval}" >&2; exit 1;; esac
expect "the database refuses that approval too" "$(refused "UPDATE merch_settlement SET status='approved',approved_by=962004,approved_at=now() WHERE id='${open_settlement}';" 'refund of one of its orders is open')" "1"
expect "the refund is approved and completed with its receipt" "$(approve "${second}" "${open_refund_id}")/$(receipt "${second}" "${open_refund_id}" merch-refunds-receipt-0011 DATAFAST-REVERSO-0002 | code)" "200/200"
# 2640 owed, 1000 refunded, 100 of commission returned: 1740.
expect "the unpaid settlement follows the refund and goes on hold" "$(settlement_state "${open_settlement}")" "held/1740/1000/100/1000:100:held"
expect "the hold says why and is audited" "$(query "SELECT (review_notes LIKE '%On hold: a refund of one of its orders completed%')::text||'/'||(SELECT count(*)>0 FROM merch_audit_event WHERE action='settlement.held_for_refund' AND entity_id='${open_settlement}') FROM merch_settlement WHERE id='${open_settlement}';")" "true/true"
expect "the preparer cannot approve the new total" "$(approve_settlement "${admin}" "${open_settlement}" | code)" "409"
expect "a different person approves the recalculated settlement" "$(approve_settlement "${second}" "${open_settlement}" | code)/$(settlement_state "${open_settlement}")" "200/approved/1740/1000/100/1000:100:approved"
late_refund_id="$(request_refund "${open_order}" merch-refunds-request-0010 500 | body | field id)"
expect "an approved settlement is not paid while a refund of one of its orders is open" "$(pay_settlement "${open_settlement}" merch-refunds-settlement-payment-0002 PAGO-VENDEDORA-0002)/$(settlement_state "${open_settlement}")" "409/approved/1740/1000/100/1000:100:approved"
expect "the database refuses that payment too" "$(refused "UPDATE merch_settlement SET status='paid',paid_by=962004,paid_at=now(),evidence_object_key='merch-settlements/x.jpg' WHERE id='${open_settlement}';" 'refund of one of its orders is open')" "1"
expect "the second refund completes" "$(approve "${second}" "${late_refund_id}")/$(receipt "${second}" "${late_refund_id}" merch-refunds-receipt-0012 DATAFAST-REVERSO-0003 | code)" "200/200"
# 2640 owed, 1500 refunded, 150 of commission returned: 1290.
expect "the approved settlement loses its approval and follows the refund" "$(settlement_state "${open_settlement}")/$(pay_settlement "${open_settlement}" merch-refunds-settlement-payment-0003 PAGO-VENDEDORA-0003)" "held/1290/1500/150/1500:150:held/409"
expect "a copy that differs from its order is never approved" "$(refused "BEGIN; ALTER TABLE merch_order DISABLE TRIGGER merch_order_amounts_reach_settlement_trigger; UPDATE merch_order SET adjusted_minor=adjusted_minor+1 WHERE id='${open_order}'; UPDATE merch_settlement SET status='approved',approved_by=962004,approved_at=now() WHERE id='${open_settlement}'; ROLLBACK;" 'amounts differ from its orders')" "1"
expect "approved again, the seller is paid what is owed after the refunds" "$(approve_settlement "${second}" "${open_settlement}" | code)/$(pay_settlement "${open_settlement}" merch-refunds-settlement-payment-0004 PAGO-VENDEDORA-0004)/$(settlement_state "${open_settlement}")" "200/200/paid/1290/1500/150/1500:150:paid"

# --- A fully refunded order still carries its processor cost ------------------
# The buyer got everything back and TDF returned its commission, but the card
# processor kept its cost. The order stays eligible so a settlement nets it.
whole_order="$(card_paid_order d3 0003)"
whole_refund_id="$(request_refund "${whole_order}" merch-refunds-request-0011 null | body | field id)"
expect "the whole order is refunded outside TDF" "$(approve "${second}" "${whole_refund_id}")/$(receipt "${second}" "${whole_refund_id}" merch-refunds-receipt-0013 DATAFAST-REVERSO-0004 | code)/$(order_money "${whole_order}")" "200/200/3000/refunded/completed/ready/250"
expect "an order with its refund case still open does not wait for a settlement" "$(json -H "${admin}" "${eligible}" | pick id "${whole_order}" paymentStatus)" "undefined"
expect "staff close the refund case" "$(status -H "${admin}" -X PATCH "${api}/merch/admin/issues/$(query "SELECT id FROM merch_order_issue WHERE order_id='${whole_order}';")" -d '{"status":"resolved","publicResponse":"Reembolso completado y registrado.","internalNotes":null}')" "200"
# Its cost is not recorded yet, so it nets to nothing for now. It stays in the
# staff queue, the only place where the cost can be recorded, and is refused
# by a settlement like any order with an unknown cost.
expect "a fully refunded order with an unknown cost waits in the queue for its cost" "$(json -H "${admin}" "${eligible}" | pick id "${whole_order}" paymentStatus)/$(json -H "${admin}" "${eligible}" | pick id "${whole_order}" processorFeeStatus)/$(answer -H "${admin}" -X POST "${api}/merch/admin/settlements" -d "$(settlement_body "${whole_order}")" | code)" "refunded/unknown/409"
expect "its processor cost can still be recorded" "$(record_fee "${admin}" "${whole_order}" '{"amountMinor":110,"evidenceReference":"STATEMENT-2027-01-B"}' | code)/$(fee_state "${whole_order}")" "200/staff_recorded/110/2640/1"
expect "the fully refunded order waits for a settlement with its cost" "$(json -H "${admin}" "${eligible}" | pick id "${whole_order}" paymentStatus)/$(json -H "${admin}" "${eligible}" | pick id "${whole_order}" processorFeeMinor)" "refunded/110"
# A fully refunded order whose recorded cost is zero owes nothing and leaves the queue.
even_order="$(card_paid_order d5 0005)"
even_refund_id="$(request_refund "${even_order}" merch-refunds-request-0012 null | body | field id)"
expect "another order is refunded in full and its case closed" "$(approve "${second}" "${even_refund_id}")/$(receipt "${second}" "${even_refund_id}" merch-refunds-receipt-0014 DATAFAST-REVERSO-0005 | code)/$(status -H "${admin}" -X PATCH "${api}/merch/admin/issues/$(query "SELECT id FROM merch_order_issue WHERE order_id='${even_order}';")" -d '{"status":"resolved","publicResponse":"Reembolso completado y registrado.","internalNotes":null}')" "200/200/200"
expect "with a recorded cost of zero it nets to nothing and leaves the queue" "$(json -H "${admin}" "${eligible}" | pick id "${even_order}" processorFeeStatus)/$(record_fee "${admin}" "${even_order}" '{"amountMinor":0,"evidenceReference":"STATEMENT-2027-01-D"}' | code)/$(json -H "${admin}" "${eligible}" | pick id "${even_order}" processorFeeStatus)" "unknown/200/undefined"
plain_order="$(card_paid_order d4 0004)"
record_fee "${admin}" "${plain_order}" '{"amountMinor":110,"evidenceReference":"STATEMENT-2027-01-C"}' >/dev/null
netted="$(answer -H "${admin}" -X POST "${api}/merch/admin/settlements" -d "{\"storeId\":\"${store_id}\",\"periodStart\":\"2026-01-01\",\"periodEnd\":\"2099-01-01\",\"orderIds\":[\"${whole_order}\",\"${plain_order}\"],\"reviewNotes\":\"Synthetic preparation; no funds move.\"}")"
# 2640 for the plain order; 2640 - 3000 + 250 = -110 for the refunded one.
expect "the next settlement nets the cost nobody gave back" "$(printf '%s' "${netted}" | code)/$(printf '%s' "${netted}" | body | field orderCount)/$(printf '%s' "${netted}" | body | field sellerNetMinor)/$(printf '%s' "${netted}" | body | field refundsMinor)/$(printf '%s' "${netted}" | body | field adjustmentsMinor)" "201/2/2530/3000/250"

kill "${server_pid}" >/dev/null 2>&1 || true
server_pid=""
echo "Merch refunds and processor costs: the bank transfer's recorded zero cost, the unknown cost of a card payment and how it blocks a settlement in the API and in the database, the staff record and its correction, the seller's view, refunds switched off and reserved to strict administrators, the receipt of a refund made outside TDF under the two-person rule, idempotent and partial refunds within the paid balance, an interrupted refund, a refund after the seller was paid, a refund while the settlement is still unpaid, and a fully refunded order's processor cost netted in the next settlement are verified."
