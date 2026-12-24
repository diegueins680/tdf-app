#!/usr/bin/env bash
# Verifies, on the production schema and through the real API, how a store
# order is paid online (MKT-MERCH-PAY-001): the order exposes its checkout, the
# shared payment route refuses a store order until its own switch is on, an
# order is payable once, and stock, expiry and cancellation stay consistent
# while a payment has no final answer. It also verifies the bank transfer
# journey (MKT-MERCH-TRANSFER-001: the buyer chooses and reports a transfer,
# staff confirm or refuse it, and the stock hold is bounded) and the store's tax
# and payout details (MKT-MERCH-PAYOUT-001), and what a store order decides
# before PayPal or Datafast is asked (MKT-MERCH-PAYPAL-001,
# MKT-MERCH-DATAFAST-001). Requires an isolated, empty PostgreSQL
# database and a backend binary. No provider is contacted and no funds move.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
database_url="${TDF_MERCH_PAYMENTS_TEST_DATABASE_URL:?Set TDF_MERCH_PAYMENTS_TEST_DATABASE_URL to an isolated empty PostgreSQL database}"
server_bin="${TDF_MERCH_PAYMENTS_SERVER_BIN:?Set TDF_MERCH_PAYMENTS_SERVER_BIN to a built backend binary}"
server_port="${TDF_MERCH_PAYMENTS_SERVER_PORT:-18983}"
work_dir="$(mktemp -d "${TMPDIR:-/tmp}/tdf-merch-payments.XXXXXX")"
server_pid=""
trap '[ -n "${server_pid}" ] && kill "${server_pid}" >/dev/null 2>&1 || true; rm -rf "${work_dir}"' EXIT INT TERM

migration="${repo_root}/tdf-hq/sql/2026-12-22_merch_order_payments.sql"
migration_transfer="${repo_root}/tdf-hq/sql/2026-12-23_merch_order_bank_transfer.sql"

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
run_sql -f "${migration_transfer}"
run_sql -f "${migration_transfer}"

# Synthetic people, an invitation already redeemed by the owner, and the flags
# and manual rail a sandbox checkout needs. Nothing here exists outside this
# disposable database.
query "INSERT INTO party(id,display_name,is_org,created_at) VALUES
    (961001,'Payments Brand Owner',false,now()),(961002,'Payments Strict Admin',false,now()),(961003,'Payments Outsider',false,now());
  INSERT INTO party_security_role(party_id,role_id) SELECT 961002,id FROM security_role WHERE code='admin';
  INSERT INTO api_token(token,party_id,label,active) VALUES
    ('synthetic-payments-owner-token',961001,'merch payments test',true),
    ('synthetic-payments-admin-token',961002,'merch payments test',true),
    ('synthetic-payments-other-token',961003,'merch payments test',true);
  INSERT INTO directory_age_assurance(account_party_id,assurance_status,verified_at,updated_at) VALUES (961001,'adult_attested',now(),now());
  INSERT INTO merch_merchant_invitation(token_sha256,invitee_label,created_by_party_id,expires_at,redeemed_by_party_id,redeemed_at,pilot_commission_bps,pilot_days)
    VALUES (repeat('7',64),'Payments Brand',961002,now()+interval '30 days',961001,now(),0,90);
  INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason)
    SELECT key,true,'sandbox','Synthetic merch payments test' FROM unnest(ARRAY['merch.storefronts','merch.seller_applications','merch.public_catalog','merch.checkout','merch.checkout.runtime_ready','merch.checkout.manual']) AS key
    ON CONFLICT (flag_key,environment) DO UPDATE SET enabled=true;
  UPDATE commerce_provider_account SET status='ready',contract_status='approved',credential_status='validated',
    merchant_account_ref='tdf-manual-settlement',enabled=TRUE,verified_at=now(),verified_by=961002,disabled_reason=NULL,updated_at=now()
    WHERE provider='bank_transfer' AND environment='sandbox';
  UPDATE commerce_provider_capability capability SET verification_status='sandbox_verified',verified_at=now(),updated_at=now()
    FROM commerce_provider_account account
    WHERE capability.provider_account_id=account.id AND account.provider='bank_transfer' AND account.environment='sandbox'
      AND capability.payment_method='manual_bank_transfer' AND capability.capability='one_time';" >/dev/null

server_bin="$(realpath "${server_bin}")"
api="http://127.0.0.1:${server_port}"
mkdir -p "${work_dir}/public"
(cd "${work_dir}" && exec env APP_ENV=sandbox COMMERCE_CHECKOUT_ENV=sandbox COMMERCE_EVENT_ENCRYPTION_KEY=synthetic-test-key-0123456789abcdefghij HQ_ASSETS_DIR="${work_dir}/public" HQ_ASSETS_BASE_URL="${api}/assets/serve" \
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

owner="Authorization: Bearer synthetic-payments-owner-token"
admin="Authorization: Bearer synthetic-payments-admin-token"
other="Authorization: Bearer synthetic-payments-other-token"
json() { curl -fsS -H 'Content-Type: application/json' "$@" || { echo "Request failed: $*" >&2; tail -5 "${work_dir}/api.log" >&2; exit 1; }; }
status() { curl -s -o /dev/null -w '%{http_code}' -H 'Content-Type: application/json' "$@"; }
field() { node -e 'let s="";process.stdin.on("data",c=>s+=c).on("end",()=>{const v=process.argv[1].split(".").reduce((o,k)=>o==null?o:o[k],JSON.parse(s));console.log(v!==null&&typeof v==="object"?JSON.stringify(v):String(v))})' "$1"; }

# --- A store with one product on sale ----------------------------------------
expect "the hosted switch starts off everywhere" "$(query "SELECT count(*) FROM revenue_feature_flag WHERE flag_key='merch.checkout.hosted' AND NOT enabled;")" "3"
body='{"profileKind":"brand","publicName":"Marca Pagos","slug":"marca-pagos","bio":"Marca creada mediante la API para verificar el pago en línea de un pedido de tienda.","professionIds":[],"instrumentIds":[],"genreIds":[],"serviceOfferingIds":[],"countryId":"1cb3600a-c7e3-4f5f-8e67-55db001de6d5","cityId":"24000000-0000-4000-8000-000000000002","onsite":true,"remote":false,"availableToTravel":false}'
profile_id="$(json -H "${owner}" -X POST "${api}/directory/profiles" -H 'Idempotency-Key: merch-payments-profile-0001' -d "${body}" | field id)"
json -H "${owner}" -X PATCH "${api}/directory/profiles/${profile_id}/status" -d '{"status":"published"}' >/dev/null
store_id="$(json -H "${owner}" -X POST "${api}/merch/seller/applications" -H 'Idempotency-Key: merch-payments-store-0001' \
  -d "{\"profileId\":\"${profile_id}\",\"slug\":\"marca-pagos\",\"displayName\":\"Marca Pagos\",\"applicationNote\":\"Tienda abierta con invitación.\"}" | field id)"
seller="${api}/merch/seller/stores/${store_id}"
json -H "${owner}" -X POST "${seller}/policies" -d '{"shippingPolicy":"Enviamos a todo el país en dos a siete días hábiles.","returnPolicy":"Aceptamos cambios por defectos durante siete días.","preorderPolicy":null,"supportEmail":null}' >/dev/null
zone_id="$(json -H "${owner}" -X POST "${seller}/shipping-zones" -d '{"name":"Envío nacional","countryCode":"EC","subdivisionCodes":[],"deliveryMethod":"national_shipping","rateMinor":500,"freeShippingMinMinor":null,"estimatedMinDays":2,"estimatedMaxDays":7,"active":true}' | field id)"
product="$(json -H "${owner}" -X POST "${seller}/products" -H 'Idempotency-Key: merch-payments-product-0001' -d '{"slug":"camiseta","name":"Camiseta","description":"Camiseta de algodón estampada a mano.","category":"apparel","visibility":"public","availabilityMode":"in_stock","leadTimeDays":null,"variants":[{"sku":"PAGO-M","name":"M / Negro","optionValues":{"Talla":"M","Color":"Negro"},"priceMinor":2500,"currency":"USD","weightGrams":200,"stockMode":"finite","stockOnHand":5,"reorderThreshold":0,"active":true}]}')"
product_id="$(printf '%s' "${product}" | field id)"
variant_id="$(printf '%s' "${product}" | field variants.0.id)"
query "INSERT INTO merch_product_image(product_id,object_key,original_filename,mime_type,byte_size,width_px,height_px,checksum_sha256,alt_text,sort_order,scan_status,moderation_status,created_by)
  VALUES ('${product_id}','merch/${store_id}/${product_id}/foto.jpg','foto.jpg','image/jpeg',1000,800,800,repeat('a',64),'Foto',0,'clean','allowed',961001);" >/dev/null
json -H "${owner}" -X PATCH "${seller}/products/${product_id}/status" -d '{"status":"pending_review"}' >/dev/null
json -H "${admin}" -X POST "${api}/merch/admin/products/${product_id}/review" -d '{"status":"published"}' >/dev/null

place_order() { # place_order <key> -> order JSON
  local created id token
  created="$(json -X POST "${api}/merch/carts" -d '{"storeSlug":"marca-pagos"}')"
  id="$(printf '%s' "${created}" | field id)"; token="$(printf '%s' "${created}" | field lookupToken)"
  json -X PUT "${api}/merch/carts/${id}/items" -H "X-Cart-Lookup-Token: ${token}" -d "{\"variantId\":\"${variant_id}\",\"quantity\":1}" >/dev/null
  json -X POST "${api}/merch/carts/${id}/checkout" -H "X-Cart-Lookup-Token: ${token}" -H "Idempotency-Key: $1" \
    -d "{\"recipient\":{\"name\":\"Compradora Sintética\",\"email\":\"compradora@example.test\",\"countryCode\":\"EC\",\"city\":\"Quito\",\"addressLine1\":\"Calle Sintética 123\"},\"shippingZoneId\":\"${zone_id}\",\"locale\":\"es\"}"
}
read_order() { json "${api}/merch/orders/$1" -H "X-Order-Lookup-Token: $2"; }
pay() { # pay <checkout id> <token> <key> -> "<status> <body>"
  curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' -H 'User-Agent: merch-payments-test' -X POST "${api}/commerce/checkouts/$1/payment-sessions" \
    -H "X-Checkout-Lookup-Token: $2" -H "Idempotency-Key: $3" -d '{"provider":"payphone","paymentMethod":"card"}'
}
pay_status() { pay "$@" | tail -1; }
reserved() { query "SELECT stock_reserved FROM merch_product_variant WHERE id='${variant_id}';"; }
cancel_status() { status -X POST "${api}/merch/orders/$1/cancel" -H "X-Order-Lookup-Token: $2" -H "Idempotency-Key: $3" -d '{"reason":"Ya no necesito este pedido, gracias."}'; }

# --- The order exposes its checkout -----------------------------------------
order="$(place_order merch-payments-order-0001)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "a new order waits for payment" "$(printf '%s' "${order}" | field payment.checkoutStatus)" "awaiting_payment"
expect "a new order is payable" "$(printf '%s' "${order}" | field payment.payable)/$(printf '%s' "${order}" | field payment.inProgress)" "true/false"
expect "the order holds its stock" "$(reserved)" "1"

# --- The shared payment route and the store switch ---------------------------
expect "a wrong token finds no checkout" "$(pay_status "${checkout_id}" wrong-token merch-payments-pay-0001)" "404"
refusal="$(pay "${checkout_id}" "${token}" merch-payments-pay-0002)"
expect "a store order is refused while its switch is off" "$(printf '%s' "${refusal}" | tail -1)" "409"
case "${refusal}" in *"not enabled"*) ;; *) echo "FAILED: the refusal does not name the switch: ${refusal}" >&2; exit 1;; esac
expect "a refusal records no payment attempt" "$(query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}';")" "0"
query "UPDATE revenue_feature_flag SET enabled=true WHERE flag_key='merch.checkout.hosted' AND environment='sandbox';" >/dev/null
expect "the capabilities stay closed without a ready provider" "$(json "${api}/merch/capabilities" | field paymentMethods.hosted)" "false"

# --- The payout pilot boundary (ADR 0140, decision 5) -------------------------
# TDF collects only for a store opened by a merchant invitation, while that
# invitation's pilot lasts. Each case below is refused before any provider is
# looked at, and records no attempt.
pilot_refusal() { # pilot_refusal <description> <key>
  local refusal
  refusal="$(pay "${checkout_id}" "${token}" "$2")"
  expect "$1" "$(printf '%s' "${refusal}" | tail -1)" "409"
  case "${refusal}" in *"not open for this store"*) ;; *) echo "FAILED: $1 — the refusal does not name the store: ${refusal}" >&2; exit 1;; esac
}
expect "the invitation opened the store with a pilot" "$(query "SELECT merch_store_payout_pilot_open('${store_id}', now());")" "t"
query "UPDATE merch_merchant_invitation SET store_opened_at=now()-interval '91 days' WHERE store_id='${store_id}';" >/dev/null
pilot_refusal "a store whose pilot has ended is refused" merch-payments-pilot-0001
query "UPDATE merch_merchant_invitation SET store_opened_at=now(),pilot_commission_bps=NULL,pilot_days=NULL WHERE store_id='${store_id}';" >/dev/null
pilot_refusal "a store invited without pilot terms is refused" merch-payments-pilot-0002
query "UPDATE merch_merchant_invitation SET store_id=NULL,store_opened_at=NULL,pilot_commission_bps=0,pilot_days=90 WHERE store_id='${store_id}';" >/dev/null
pilot_refusal "a store that no invitation opened is refused" merch-payments-pilot-0003
query "UPDATE merch_merchant_invitation SET store_id='${store_id}',store_opened_at=now() WHERE redeemed_by_party_id=961001;" >/dev/null
expect "a pilot refusal records no payment attempt" "$(query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}';")" "0"
expect "with the switch on, a provider that is not ready is still refused" "$(pay_status "${checkout_id}" "${token}" merch-payments-pay-0003)" "503"
expect "no attempt exists without a ready provider" "$(query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}';")" "0"

# --- A payment with no final answer ------------------------------------------
query "INSERT INTO commerce_payment_attempt(checkout_id,provider,environment,operation,status,amount_minor,currency,merchant_account_ref,idempotency_key)
  SELECT id,'bank_transfer',environment,'create','processing',total_minor,currency,'tdf-manual-settlement','merch-payments-attempt-0001' FROM commerce_checkout_session WHERE id='${checkout_id}';" >/dev/null
expect "the order reports a payment in progress" "$(read_order "${order_id}" "${token}" | field payment.inProgress)" "true"
expect "an order cannot be cancelled under a payment in progress" "$(cancel_status "${order_id}" "${token}" merch-payments-cancel-0001)" "409"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '10 minutes' WHERE id='${checkout_id}';" >/dev/null
expect "expiry waits for a payment in progress" "$(query "SELECT merch_release_expired_reservations(now());")/$(reserved)" "0/1"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '31 minutes' WHERE id='${checkout_id}';" >/dev/null
expect "the wait is bounded" "$(query "SELECT merch_release_expired_reservations(now());")/$(reserved)" "1/0"
expect "an expired order is no longer payable" "$(read_order "${order_id}" "${token}" | field payment.payable)" "false"
expect "an expired order finds no checkout to pay" "$(pay_status "${checkout_id}" "${token}" merch-payments-pay-0004)" "404"

# --- Expiry and a payment admitted at the deadline ---------------------------
# Admission locks the checkout and then records its attempt. Expiry that was
# waiting for that lock must see the attempt once it is committed.
order="$(place_order merch-payments-order-0008)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '1 minute' WHERE id='${checkout_id}';" >/dev/null
psql "${database_url}" -X -q -v ON_ERROR_STOP=1 >/dev/null <<SQL &
BEGIN;
SELECT 1 FROM commerce_checkout_session WHERE id='${checkout_id}' FOR UPDATE;
SELECT pg_sleep(3);
INSERT INTO commerce_payment_attempt(checkout_id,provider,environment,operation,status,amount_minor,currency,merchant_account_ref,idempotency_key)
  SELECT id,'bank_transfer',environment,'create','processing',total_minor,currency,'tdf-manual-settlement','merch-payments-attempt-0004' FROM commerce_checkout_session WHERE id='${checkout_id}';
COMMIT;
SQL
admission_pid=$!
for _ in $(seq 1 50); do
  [ "$(query "SELECT count(*) FROM pg_stat_activity WHERE datname=current_database() AND pid<>pg_backend_pid() AND wait_event='PgSleep';")" = "1" ] && break
  sleep 0.1
done
expect "the admission holds the checkout" "$(query "SELECT count(*) FROM pg_stat_activity WHERE datname=current_database() AND pid<>pg_backend_pid() AND wait_event='PgSleep';")" "1"
expect "expiry that waited for an admission sees its payment" "$(query "SELECT merch_release_expired_reservations(now());")/$(reserved)" "0/1"
wait "${admission_pid}"
expect "the admitted payment is recorded" "$(query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}';")" "1"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '31 minutes' WHERE id='${checkout_id}';" >/dev/null
expect "the admitted payment still expires after the bounded wait" "$(query "SELECT merch_release_expired_reservations(now());")/$(reserved)" "1/0"

# --- An order is payable once ------------------------------------------------
order="$(place_order merch-payments-order-0002)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "the second order holds its stock" "$(reserved)" "1"
query "UPDATE commerce_checkout_session SET status='failed',updated_at=now() WHERE id='${checkout_id}';" >/dev/null
expect "a failed payment releases the stock" "$(reserved)" "0"
failed="$(read_order "${order_id}" "${token}")"
expect "a failed order is not payable" "$(printf '%s' "${failed}" | field paymentStatus)/$(printf '%s' "${failed}" | field payment.payable)" "failed/false"
refusal="$(pay "${checkout_id}" "${token}" merch-payments-pay-0005)"
expect "a failed order cannot start another payment" "$(printf '%s' "${refusal}" | tail -1)" "409"
case "${refusal}" in *"Start a new order"*) ;; *) echo "FAILED: the refusal does not ask for a new order: ${refusal}" >&2; exit 1;; esac

# --- Cancelling before any payment still works -------------------------------
order="$(place_order merch-payments-order-0003)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
expect "an order without a payment can be cancelled" "$(cancel_status "${order_id}" "${token}" merch-payments-cancel-0002)" "200"
expect "a cancelled order releases its stock" "$(reserved)" "0"
expect "a cancelled order is not payable" "$(read_order "${order_id}" "${token}" | field payment.payable)" "false"

# --- Paying by bank transfer (MKT-MERCH-TRANSFER-001) -------------------------
transfer() { # transfer <order id> <token> [<path suffix> <body>] -> "<body>\n<status>"
  curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' -X POST "${api}/merch/orders/$1/bank-transfer${3:-}" -H "X-Order-Lookup-Token: $2" ${4:+-d "$4"}
}
transfer_status() { transfer "$@" | tail -1; }
review() { # review <auth header> <order id> <action> <notes> -> "<body>\n<status>"
  curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' -H "$1" -X POST "${api}/merch/admin/orders/$2/bank-transfer/review" -d "{\"action\":\"$3\",\"notes\":\"$4\"}"
}
review_status() { review "$@" | tail -1; }
sold() { query "SELECT stock_sold FROM merch_product_variant WHERE id='${variant_id}';"; }
sweep() { # sweep <order id> <interval from now> -> "<checkout status>/<reserved>" after the expiry run at that time
  query "SELECT merch_release_expired_reservations(now()+interval '$2');" >/dev/null
  echo "$(query "SELECT checkout.status FROM commerce_checkout_session checkout JOIN merch_order placed ON placed.checkout_id=checkout.id WHERE placed.id='$1';")/$(reserved)"
}
hold_minutes() { query "SELECT round(extract(epoch FROM hold_expires_at-now())/60) FROM merch_order_bank_transfer WHERE order_id='$1';"; }
reference='{"customerReference":"  REF-SINTETICA-0001  "}'

order="$(place_order merch-payments-order-0004)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "an order has no transfer until the buyer chooses one" "$(printf '%s' "${order}" | field bankTransfer)" "null"
expect "a wrong token finds no order to pay by transfer" "$(transfer_status "${order_id}" wrong-token)" "404"
expect "a transfer cannot be reported before it is chosen" "$(transfer_status "${order_id}" "${token}" /evidence "${reference}")" "409"
query "UPDATE revenue_feature_flag SET enabled=false WHERE flag_key='merch.checkout.manual' AND environment='sandbox';" >/dev/null
expect "the capabilities close the transfer with its switch" "$(json "${api}/merch/capabilities" | field paymentMethods.bankTransfer)" "false"
refusal="$(transfer "${order_id}" "${token}")"
expect "a transfer is refused while its switch is off" "$(printf '%s' "${refusal}" | tail -1)" "409"
case "${refusal}" in *"not enabled"*) ;; *) echo "FAILED: the refusal does not name the switch: ${refusal}" >&2; exit 1;; esac
expect "a refused choice records no payment attempt" "$(query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}';")" "0"
query "UPDATE revenue_feature_flag SET enabled=true WHERE flag_key='merch.checkout.manual' AND environment='sandbox';" >/dev/null
expect "the capabilities open the transfer with its switch" "$(json "${api}/merch/capabilities" | field paymentMethods.bankTransfer)" "true"

chosen="$(transfer "${order_id}" "${token}")"
expect "the buyer chooses a bank transfer" "$(printf '%s' "${chosen}" | tail -1)" "200"
chosen="$(printf '%s' "${chosen}" | sed '$d')"
expect "the order shows the instructions and waits for the transfer" "$(printf '%s' "${chosen}" | field bankTransfer.instructions)/$(printf '%s' "${chosen}" | field bankTransfer.evidenceStatus)" "Synthetic instructions; no funds or provider are involved./awaiting_evidence"
expect "the transfer is identified by the order number" "$(printf '%s' "${chosen}" | field bankTransfer.paymentReference)/$(printf '%s' "${chosen}" | field bankTransfer.amountMinor)" "$(printf '%s' "${order}" | field orderNumber)/3000"
expect "an order paid by transfer accepts no online payment" "$(printf '%s' "${chosen}" | field payment.payable)/$(printf '%s' "${chosen}" | field payment.inProgress)" "false/true"
expect "choosing a transfer holds the stock for two hours" "$(hold_minutes "${order_id}")/$(reserved)" "120/1"
expect "choosing again changes nothing" "$(transfer_status "${order_id}" "${token}")" "200"
expect "one attempt, one choice and one buyer contact exist" "$(query "SELECT (SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='${checkout_id}')||'/'||(SELECT count(*) FROM merch_order_bank_transfer WHERE order_id='${order_id}')||'/'||(SELECT count(*) FROM party WHERE notes LIKE 'Unverified guest store buyer%');")" "1/1/1"
refusal="$(pay "${checkout_id}" "${token}" merch-payments-pay-0006)"
expect "an online payment is refused once a transfer was chosen" "$(printf '%s' "${refusal}" | tail -1)" "409"
case "${refusal}" in *"bank transfer"*) ;; *) echo "FAILED: the refusal does not name the transfer: ${refusal}" >&2; exit 1;; esac
expect "an order paid by transfer cannot be cancelled by the buyer" "$(cancel_status "${order_id}" "${token}" merch-payments-cancel-0003)" "409"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '31 minutes' WHERE id='${checkout_id}';" >/dev/null
expect "the transfer hold outlasts the checkout's own expiry" "$(query "SELECT merch_release_expired_reservations(now());")/$(reserved)" "0/1"
expect "the database never shortens a transfer hold" "$(psql "${database_url}" -X -qAt -c "UPDATE merch_order_bank_transfer SET hold_expires_at=now() WHERE order_id='${order_id}';" 2>&1 | grep -c 'never shortened')" "1"
expect "staff cannot decide before the buyer reports a transfer" "$(review_status "${admin}" "${order_id}" approve "Visto en el banco.")" "409"

expect "a reference must have at least three characters" "$(transfer_status "${order_id}" "${token}" /evidence '{"customerReference":"x"}')" "400"
reported="$(transfer "${order_id}" "${token}" /evidence "${reference}")"
expect "the buyer reports the transfer" "$(printf '%s' "${reported}" | tail -1)" "200"
reported="$(printf '%s' "${reported}" | sed '$d')"
expect "a reported transfer waits for staff and pays nothing" "$(printf '%s' "${reported}" | field bankTransfer.evidenceStatus)/$(printf '%s' "${reported}" | field bankTransfer.customerReference)/$(printf '%s' "${reported}" | field paymentStatus)" "submitted/REF-SINTETICA-0001/pending"
expect "a reported transfer holds the stock for two days" "$(hold_minutes "${order_id}")/$(reserved)/$(sold)" "2880/1/0"
expect "reporting the same reference again changes nothing" "$(transfer_status "${order_id}" "${token}" /evidence "${reference}")" "200"
expect "a different reference is refused while one is reviewed" "$(transfer_status "${order_id}" "${token}" /evidence '{"customerReference":"OTRA-REFERENCIA"}')" "409"

transfers="${api}/merch/admin/bank-transfers"
expect "a seller cannot list or decide transfers" "$(status -H "${owner}" "${transfers}")/$(review_status "${owner}" "${order_id}" approve "Visto en el banco.")" "403/403"
expect "staff see the reported transfer" "$(json -H "${admin}" "${transfers}?status=submitted" | field 0.orderId)/$(json -H "${admin}" "${transfers}" | field 0.customerReference)" "${order_id}/REF-SINTETICA-0001"
expect "an unknown status filter is refused" "$(status -H "${admin}" "${transfers}?status=paid")" "400"
expect "a decision needs a known action and notes" "$(review_status "${admin}" "${order_id}" pay "Visto en el banco.")/$(review_status "${admin}" "${order_id}" approve "ok")" "400/400"
query "UPDATE party SET primary_email='COMPRADORA@example.test' WHERE id=961002;" >/dev/null
expect "staff cannot confirm an order bought with their own email" "$(review_status "${admin}" "${order_id}" approve "Visto en el banco.")" "409"
query "UPDATE party SET primary_email='staff@example.test' WHERE id=961002;" >/dev/null
approved="$(review "${admin}" "${order_id}" approve "Visto en el banco el 23.")"
expect "staff confirm the transfer" "$(printf '%s' "${approved}" | tail -1)" "200"
approved="$(printf '%s' "${approved}" | sed '$d')"
expect "a confirmed transfer pays the order" "$(printf '%s' "${approved}" | field evidenceStatus)/$(printf '%s' "${approved}" | field paymentStatus)/$(printf '%s' "${approved}" | field checkoutStatus)" "approved/paid/paid"
paid="$(read_order "${order_id}" "${token}")"
expect "the buyer sees a paid, confirmed order" "$(printf '%s' "${paid}" | field paymentStatus)/$(printf '%s' "${paid}" | field commercialStatus)/$(printf '%s' "${paid}" | field bankTransfer.evidenceStatus)" "paid/confirmed/approved"
expect "a paid order consumes its stock" "$(reserved)/$(sold)" "0/1"
expect "confirming again changes nothing" "$(review_status "${admin}" "${order_id}" approve "Visto en el banco el 23.")/$(sold)" "200/1"
expect "the confirmation is recorded once" "$(query "SELECT (SELECT count(*) FROM merch_audit_event WHERE action='order.bank_transfer_approved' AND entity_id='${order_id}')||'/'||(SELECT count(*) FROM merch_fulfillment_event WHERE order_id='${order_id}' AND event_type='payment_confirmed');")" "1/1"
expect "a confirmed transfer cannot be refused afterwards" "$(review_status "${admin}" "${order_id}" reject "Cambio de opinión.")" "409"
expect "a transfer order carries no processor cost" "$(query "SELECT processor_fee_minor FROM merch_order WHERE id='${order_id}';")" "0"

# A refused transfer closes the order: it is payable once.
order="$(place_order merch-payments-order-0005)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
expect "a second buyer chooses and reports a transfer" "$(transfer_status "${order_id}" "${token}")/$(transfer_status "${order_id}" "${token}" /evidence "${reference}")/$(reserved)" "200/200/1"
expect "staff refuse a transfer that did not arrive" "$(review "${admin}" "${order_id}" reject "No llegó el dinero." | sed '$d' | field evidenceStatus)" "rejected"
refused="$(read_order "${order_id}" "${token}")"
expect "a refused transfer fails the order and tells the buyer why" "$(printf '%s' "${refused}" | field paymentStatus)/$(printf '%s' "${refused}" | field bankTransfer.reviewNotes)" "failed/No llegó el dinero."
expect "a refused transfer releases the stock" "$(reserved)/$(sold)" "0/1"
expect "a refused order accepts no new report, choice or approval" "$(transfer_status "${order_id}" "${token}" /evidence "${reference}")/$(transfer_status "${order_id}" "${token}")/$(review_status "${admin}" "${order_id}" approve "Llegó después.")" "409/409/409"

# A transfer that is never reported frees the stock when its hold ends.
order="$(place_order merch-payments-order-0006)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
expect "a third buyer chooses a transfer" "$(transfer_status "${order_id}" "${token}")/$(reserved)" "200/1"
expect "the stock is kept inside the report window" "$(sweep "${order_id}" '119 minutes')" "awaiting_payment/1"
expect "the stock is released when the report window ends" "$(sweep "${order_id}" '121 minutes')" "expired/0"
expect "an expired order accepts no transfer report" "$(transfer_status "${order_id}" "${token}" /evidence "${reference}")" "409"

# A transfer reported at the end of the report window keeps its stock: the
# report holds the checkout while it extends the hold, and expiry that waited
# for that lock must see the longer hold once it is committed.
order="$(place_order merch-payments-order-0009)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "a buyer chooses a transfer and reports it at the deadline" "$(transfer_status "${order_id}" "${token}")/$(reserved)" "200/1"
psql "${database_url}" -X -q -v ON_ERROR_STOP=1 >/dev/null <<SQL &
BEGIN;
SELECT 1 FROM commerce_checkout_session WHERE id='${checkout_id}' FOR UPDATE;
SELECT pg_sleep(3);
UPDATE merch_order_bank_transfer SET hold_expires_at=now()+interval '48 hours' WHERE order_id='${order_id}';
COMMIT;
SQL
report_pid=$!
for _ in $(seq 1 50); do
  [ "$(query "SELECT count(*) FROM pg_stat_activity WHERE datname=current_database() AND pid<>pg_backend_pid() AND wait_event='PgSleep';")" = "1" ] && break
  sleep 0.1
done
expect "the report holds the checkout" "$(query "SELECT count(*) FROM pg_stat_activity WHERE datname=current_database() AND pid<>pg_backend_pid() AND wait_event='PgSleep';")" "1"
expect "expiry that waited for a report sees the longer hold" "$(sweep "${order_id}" '121 minutes')" "awaiting_payment/1"
wait "${report_pid}"
expect "the reported transfer still expires when its review window ends" "$(sweep "${order_id}" '49 hours')" "expired/0"

# Money confirmed after the hold ended is never turned into a paid order.
order="$(place_order merch-payments-order-0007)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
expect "a fourth buyer chooses and reports a transfer" "$(transfer_status "${order_id}" "${token}")/$(transfer_status "${order_id}" "${token}" /evidence "${reference}")" "200/200"
expect "the stock is kept inside the review window" "$(sweep "${order_id}" '47 hours')" "awaiting_payment/1"
expect "the review window ends and releases the stock" "$(sweep "${order_id}" '49 hours')" "expired/0"
refusal="$(review "${admin}" "${order_id}" approve "Visto en el banco, tarde.")"
expect "a transfer confirmed after its hold is refused" "$(printf '%s' "${refusal}" | tail -1)" "409"
case "${refusal}" in *"reconciliation"*) ;; *) echo "FAILED: the refusal does not ask for reconciliation: ${refusal}" >&2; exit 1;; esac
expect "the late transfer is left as a reconciliation case and the order stays unpaid" "$(query "SELECT (SELECT count(*) FROM commerce_reconciliation_exception WHERE exception_type='manual_payment_after_merch_hold_expiry')||'/'||(SELECT payment_status FROM merch_order WHERE id='${order_id}')||'/'||(SELECT stock_sold FROM merch_product_variant WHERE id='${variant_id}');")" "1/failed/1"

# --- Paying with PayPal or Datafast (MKT-MERCH-PAYPAL-001, MKT-MERCH-DATAFAST-001)
# This server has no PayPal or Datafast credentials and contacts no provider.
# What is verified here is everything a store order decides before a provider
# is asked: who may call, the switches, the payout pilot, one rail per order,
# and that a refusal leaves no trace on the order.
rail() { # rail <order id> <token> <path> [<body>] -> "<body>\n<status>"
  curl -s -w '\n%{http_code}' -H 'Content-Type: application/json' -X POST "${api}/merch/orders/$1/$3" -H "X-Order-Lookup-Token: $2" -d "${4:-{\}}"
}
rail_status() { rail "$@" | tail -1; }
datafast_return() { # datafast_return <order id> <token> <resource path> -> status
  status "${api}/merch/orders/$1/datafast/status?resourcePath=$3" -H "X-Order-Lookup-Token: $2"
}
refused_with() { # refused_with <description> <wanted text> <response>
  expect "$1" "$(printf '%s' "$3" | tail -1)" "409"
  case "$3" in *"$2"*) ;; *) echo "FAILED: $1 — the refusal does not say '$2': $3" >&2; exit 1;; esac
}
attempts() { query "SELECT count(*) FROM commerce_payment_attempt WHERE checkout_id='$1';"; }
switch() { # switch <flag> <true|false>
  query "INSERT INTO revenue_feature_flag(flag_key,enabled,environment,reason) VALUES ('$1',$2,'sandbox','Synthetic merch payments test')
    ON CONFLICT (flag_key,environment) DO UPDATE SET enabled=$2;" >/dev/null
}
buyer='{"buyer":{"documentType":"cedula","document":"1710034065","street":"Calle Sintética 123"}}'

order="$(place_order merch-payments-order-0010)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "a new order has no rail under way" "$(printf '%s' "${order}" | field payment.rail)" "null"
expect "an order with a delivery charge is not offered the Datafast card form" "$(printf '%s' "${order}" | field payment.datafastEligible)" "false"
expect "the capabilities keep PayPal and Datafast closed while their switches are off" "$(json "${api}/merch/capabilities" | field paymentMethods.paypal)/$(json "${api}/merch/capabilities" | field paymentMethods.datafast)" "false/false"
expect "a wrong token finds no order to pay with PayPal or Datafast" \
  "$(rail_status "${order_id}" wrong-token paypal/create)/$(rail_status "${order_id}" wrong-token paypal/capture '{"paypalOrderId":"SYNTHETIC-ORDER"}')/$(rail_status "${order_id}" wrong-token datafast/checkout "${buyer}")/$(datafast_return "${order_id}" wrong-token /v1/checkouts/SYNTHETIC/payment)" "404/404/404/404"
expect "the calls need the order's token" "$(status -X POST "${api}/merch/orders/${order_id}/paypal/create")/$(status "${api}/merch/orders/${order_id}/datafast/status?resourcePath=/v1/checkouts/SYNTHETIC/payment")" "400/400"
switch merch.checkout.paypal false; switch merch.checkout.datafast false
refused_with "PayPal is refused while its switch is off" "PayPal for store orders is not enabled" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "Datafast is refused while its switch is off" "Datafast for store orders is not enabled" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
switch merch.checkout.paypal true
refused_with "the PayPal switch does not open Datafast" "Datafast for store orders is not enabled" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
switch merch.checkout.datafast true
expect "the capabilities stay closed without a configured provider" "$(json "${api}/merch/capabilities" | field paymentMethods.paypal)/$(json "${api}/merch/capabilities" | field paymentMethods.datafast)" "false/false"

query "UPDATE merch_merchant_invitation SET store_opened_at=now()-interval '91 days' WHERE store_id='${store_id}';" >/dev/null
refused_with "PayPal is refused for a store whose pilot has ended" "not open for this store" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "Datafast is refused for a store whose pilot has ended" "not open for this store" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
query "UPDATE merch_merchant_invitation SET store_opened_at=now() WHERE store_id='${store_id}';" >/dev/null

expect "with the switches on, a provider that is not configured is still refused" "$(rail_status "${order_id}" "${token}" paypal/create)/$(rail_status "${order_id}" "${token}" datafast/checkout "${buyer}")" "503/503"
expect "a PayPal order ID that cannot be one is refused" "$(rail_status "${order_id}" "${token}" paypal/capture '{"paypalOrderId":"x"}')/$(rail_status "${order_id}" "${token}" paypal/capture '{"paypalOrderId":"../v2/other"}')/$(rail_status "${order_id}" "${token}" paypal/capture '{"paypalOrderId":"SYNTHETIC-ORDER","amount":"0.01"}')" "400/400/400"
expect "nothing is captured or confirmed without a configured provider" "$(rail_status "${order_id}" "${token}" paypal/capture '{"paypalOrderId":"SYNTHETIC-ORDER"}')/$(datafast_return "${order_id}" "${token}" /v1/checkouts/SYNTHETIC/payment)" "503/503"
expect "no refusal recorded a payment attempt or changed the order" "$(attempts "${checkout_id}")/$(read_order "${order_id}" "${token}" | field payment.payable)/$(reserved)" "0/true/1"

# One rail per order. A PayPal or Datafast request that never reached the
# provider ('created') holds nothing; one the buyer can pay holds the order.
attempt() { # attempt <provider> <status> <key>
  query "INSERT INTO commerce_payment_attempt(checkout_id,provider,environment,operation,status,amount_minor,currency,merchant_account_ref,idempotency_key)
    SELECT id,'$1',environment,'create','$2',total_minor,currency,'synthetic-merchant','$3' FROM commerce_checkout_session WHERE id='${checkout_id}';" >/dev/null
}
attempt paypal created merch-payments-attempt-0010
expect "a PayPal request that never reached PayPal is not a rail under way" "$(read_order "${order_id}" "${token}" | field payment.rail)" "null"
expect "it does not close the other ways to pay" "$(pay_status "${checkout_id}" "${token}" merch-payments-pay-0010)/$(rail_status "${order_id}" "${token}" datafast/checkout "${buyer}")" "503/503"
query "UPDATE commerce_payment_attempt SET status='requires_customer_action' WHERE idempotency_key='merch-payments-attempt-0010';" >/dev/null
expect "a PayPal order the buyer can approve is the order's rail" "$(read_order "${order_id}" "${token}" | field payment.rail)" "paypal"
refused_with "a card payment is refused while PayPal is under way" "Another payment for this order is in progress" "$(pay "${checkout_id}" "${token}" merch-payments-pay-0011)"
refused_with "Datafast is refused while PayPal is under way" "Another payment for this order is in progress" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
refused_with "a bank transfer is refused while PayPal is under way" "Another payment for this order is in progress" "$(transfer "${order_id}" "${token}")"
expect "PayPal itself is still admitted and stops at the missing provider" "$(rail_status "${order_id}" "${token}" paypal/create)" "503"
query "UPDATE commerce_payment_attempt SET provider='datafast' WHERE idempotency_key='merch-payments-attempt-0010';" >/dev/null
expect "a card form the buyer can pay is the order's rail" "$(read_order "${order_id}" "${token}" | field payment.rail)" "datafast"
refused_with "PayPal is refused while Datafast is under way" "Another payment for this order is in progress" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "a card payment is refused while Datafast is under way" "Another payment for this order is in progress" "$(pay "${checkout_id}" "${token}" merch-payments-pay-0012)"
query "UPDATE commerce_payment_attempt SET provider='payphone',status='processing' WHERE idempotency_key='merch-payments-attempt-0010';" >/dev/null
expect "a card payment on the provider's page is the hosted rail" "$(read_order "${order_id}" "${token}" | field payment.rail)" "hosted"
refused_with "PayPal is refused while a card payment is under way" "Another payment for this order is in progress" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "Datafast is refused while a card payment is under way" "Another payment for this order is in progress" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
expect "the refusals added no attempt" "$(attempts "${checkout_id}")" "1"

# An order that failed released its stock and is never paid by another rail.
query "UPDATE commerce_checkout_session SET status='failed',updated_at=now() WHERE id='${checkout_id}';" >/dev/null
refused_with "a failed order cannot start PayPal" "Start a new order" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "a failed order cannot start Datafast" "Start a new order" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
expect "a failed order reports no rail" "$(read_order "${order_id}" "${token}" | field payment.rail)/$(reserved)" "null/0"

# An order that chose a bank transfer is paid by that transfer.
order="$(place_order merch-payments-order-0011)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
expect "a buyer chooses a bank transfer first" "$(transfer_status "${order_id}" "${token}")" "200"
refused_with "PayPal is refused once a transfer was chosen" "bank transfer" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "Datafast is refused once a transfer was chosen" "bank transfer" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
expect "the transfer stays the order's only attempt" "$(attempts "${checkout_id}")/$(read_order "${order_id}" "${token}" | field payment.rail)" "1/null"

# An order past its hold starts no payment, and a paid order is not paid again.
order="$(place_order merch-payments-order-0012)"
order_id="$(printf '%s' "${order}" | field id)"; token="$(printf '%s' "${order}" | field lookupToken)"
checkout_id="$(printf '%s' "${order}" | field payment.checkoutId)"
query "UPDATE commerce_checkout_session SET expires_at=now()-interval '1 minute' WHERE id='${checkout_id}';" >/dev/null
refused_with "PayPal is refused after the hold ended" "Start a new order" "$(rail "${order_id}" "${token}" paypal/create)"
refused_with "Datafast is refused after the hold ended" "Start a new order" "$(rail "${order_id}" "${token}" datafast/checkout "${buyer}")"
expect "the expired hold recorded no attempt" "$(attempts "${checkout_id}")" "0"
switch merch.checkout.paypal false; switch merch.checkout.datafast false

# --- Tax and payout details ---------------------------------------------------
payout="${seller}/payout-profile"; admin_payout="${api}/merch/admin/stores/${store_id}/payout-profile"
payout_body() { # payout_body <account number> <accepted>
  printf '{"taxRegime":"rimpe_emprendedor","taxId":"1790000000001","legalName":"Vendedora Sintética","bankName":"Banco Sintético","accountType":"savings","accountNumber":"%s","accountHolderName":"Vendedora Sintética","accountHolderId":"1790000000","sellerOfRecordAccepted":%s}' "$1" "$2"
}
expect "a new store has no payout details" "$(json -H "${owner}" "${payout}" | field status)/$(json -H "${owner}" "${api}/merch/seller/stores" | field 0.setup.payoutDetails)" "missing/missing"
expect "another account cannot read payout details" "$(status -H "${other}" "${payout}")" "403"
expect "another account cannot write payout details" "$(status -H "${other}" -X PUT "${payout}" -d "$(payout_body 2200123456 true)")" "403"
expect "the seller must accept that she sells and invoices" "$(status -H "${owner}" -X PUT "${payout}" -d "$(payout_body 2200123456 false)")" "400"
expect "an account number must be digits" "$(status -H "${owner}" -X PUT "${payout}" -d "$(payout_body 22-AB true)")" "400"
saved="$(json -H "${owner}" -X PUT "${payout}" -d "$(payout_body 2200123456 true)")"
expect "saved details wait for verification" "$(printf '%s' "${saved}" | field status)" "submitted"
expect "the seller sees only the end of the account" "$(printf '%s' "${saved}" | field accountNumber)" "••••••3456"
expect "the setup guide sees the details" "$(json -H "${owner}" "${api}/merch/seller/stores" | field 0.setup.payoutDetails)" "submitted"
expect "a seller cannot read the staff view" "$(status -H "${owner}" "${admin_payout}")" "403"
expect "a seller cannot verify her own details" "$(status -H "${owner}" -X POST "${admin_payout}/verify" -d '{"expectedVersion":1}')" "403"
expect "staff see the whole account" "$(json -H "${admin}" "${admin_payout}" | field accountNumber)" "2200123456"
reviewed_version="$(json -H "${admin}" "${admin_payout}" | field version)"
verify_body() { printf '{"expectedVersion":%s}' "$1"; }
expect "verification needs the version that was read" "$(status -H "${admin}" -X POST "${admin_payout}/verify")" "400"
json -H "${owner}" -X PUT "${payout}" -d "$(payout_body 2200555555 true)" >/dev/null
expect "details replaced after the read are not verified" "$(status -H "${admin}" -X POST "${admin_payout}/verify" -d "$(verify_body "${reviewed_version}")")/$(json -H "${owner}" "${payout}" | field status)" "409/submitted"
reviewed="$(json -H "${admin}" "${admin_payout}")"
expect "staff read the replaced account" "$(printf '%s' "${reviewed}" | field accountNumber)" "2200555555"
reviewed_version="$(printf '%s' "${reviewed}" | field version)"
expect "staff verify the details they read" "$(json -H "${admin}" -X POST "${admin_payout}/verify" -d "$(verify_body "${reviewed_version}")" | field status)" "verified"
expect "verified details cannot be verified twice" "$(status -H "${admin}" -X POST "${admin_payout}/verify" -d "$(verify_body "$(json -H "${admin}" "${admin_payout}" | field version)")")" "409"
expect "a new account puts the details back to unverified" "$(json -H "${owner}" -X PUT "${payout}" -d "$(payout_body 2200999999 true)" | field status)" "submitted"
expect "the database refuses a verifier who wrote the details" "$(psql "${database_url}" -X -qAt -c "UPDATE merch_store_payout_profile SET status='verified',verified_by=updated_by,verified_at=now() WHERE store_id='${store_id}';" 2>&1 | grep -c 'second_person_check')" "1"
expect "the database refuses deleting the details" "$(psql "${database_url}" -X -qAt -c "DELETE FROM merch_store_payout_profile WHERE store_id='${store_id}';" 2>&1 | grep -c 'never deleted')" "1"
expect "the audit trail never holds the account number" "$(query "SELECT count(*) FROM merch_audit_event WHERE after_state::text LIKE '%2200%';")" "0"

echo "Merch order payments: checkout exposure, the hosted switch, the payout pilot boundary, single payment, bounded expiry and cancellation under a payment in progress, expiry against a concurrent admission, the bank transfer journey, the PayPal and Datafast admission rules, and payout details verified."
