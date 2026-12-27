# Payment operator runbooks

These procedures are safe defaults for sandbox and staging. They do not authorize production deployment, provider activation, a real charge, a refund or a payout.

Payment HTTP transport uses a shared no-implicit-retry TLS pool, no redirects, a
15-second total deadline and a one-MiB decompressed response limit. A timeout,
oversized/invalid response or HTTP error does not prove that no charge occurred.
Preserve the original attempt and reconcile; never switch providers based only on
an HTTP 502/503. See [ADR 0117](../adr/0117-shared-bounded-payment-transport.md) and
[transport verification](http-boundary-2026-09-14.md) for scope and rollout limits.

For per-request intent keys, legacy reference preservation, conflicting provider evidence and
the required old/new writer cutover, follow the [2026-09-14 retry safety supplement](retry-reconciliation-safety-2026-09-14.md).
For lost create responses after payment/expiry or account suspension, follow the
[exact-response recovery supplement](terminal-recovery-2026-09-14.md).
For bounded callback retention and compatibility with historical inbox rows, follow the
[notification minimization supplement](notification-minimization-2026-09-14.md) and
[ADR 0116](../adr/0116-minimized-provider-notification-evidence.md). Never export decrypted
callback bodies into support tickets, logs or test evidence.
For PlaceToPay signed identity and the bounded legacy-redelivery compatibility
rule, follow [ADR 0118](../adr/0118-signed-payment-notification-identity.md) and
[identity verification](notification-identity-2026-09-14.md). Never treat a newly
calculated callback ID as proof of a new payment or a verified signature.
For atomic query application and caller-owned transaction/lock requirements,
follow [ADR 0119](../adr/0119-atomic-provider-query-application.md) and
[reconciliation verification](reconciliation-atomicity-2026-09-14.md). The
independent missed-callback worker is implemented separately, disabled by default;
follow [ADR 0120](../adr/0120-durable-provider-query-recovery.md) and the
[query recovery runbook and evidence](query-recovery-2026-09-15.md). Apply its
budget schema before new callback binaries and drain old unmetered consumers
before activation. Never manufacture a signed inbox event or infer no charge
from a missing callback, expired lease or exhausted retry budget.
For terminal no-charge replay and PayPhone cancellation classification, follow
[ADR 0121](../adr/0121-history-preserving-no-charge-reconciliation.md) and the
[history-preserving reconciliation evidence](no-charge-replay-2026-09-15.md).
Never bulk relabel historical failed PayPhone records or let an old attempt's
no-charge result change a newer attempt's checkout. Drain old reconciliation
consumers before rollout; an image rollback reintroduces that replay defect.
For a PayPhone Button payment, review sandbox history in **PayPhone Developer → Probador → Transacciones**. PayPhone Support identified this view on 25 November 2026. Use the transaction ID returned by the Button and the original merchant reference for Button Confirm. Verify the response against the expected transaction ID, reference, amount and currency before settling the order or permitting another charge. The web return and the provider notification both enqueue the returned pair in the existing PayPhone inbox. Enable the inbox worker for the merchant and monitor its processing latency against PayPhone's five-minute confirmation window. A scheduled Button job without a returned ID waits locally and eventually opens a review. API Sale is reserved for wallet transactions. A 404, error 20, or a missing transaction in the merchant report leaves the interrupted attempt on hold. If the buyer left before submitting, ask PayPhone whether the original checkout can still be paid. The five-minute reversal window starts after payment. [PayPhone Button documentation](https://docs.payphone.app/boton-de-pago)

For the strict-admin read-only query-job report, follow
[ADR 0122](../adr/0122-read-only-payment-query-observability.md) and
[query observability evidence](query-observability-2026-09-15.md). The payment
operations screen defaults its query report to sandbox. Select production
explicitly for an authorized production read. Missing schema or a failed request
is not an empty queue; completed queries are not paid orders. The database flag
and next shared query slot do not establish worker liveness or merchant readiness.
This view cannot replay or reset a terminal job. Its offset pages may shift while
workers run and must not be used as an immutable financial export.
For capture/binding replay, follow
[ADR 0123](../adr/0123-idempotent-capture-evidence-and-binding.md) and the
[capture replay verification record](capture-replay-integrity-2026-09-15.md).
An original verified capture is not a new payment after a refund or dispute.
Do not replace a mismatched/voided receipt or reconstruct missing ledger evidence
to make a replay pass. Drain older binding writers before rollout, since they
can still regress a successful attempt to processing.
For matched approvals received after checkout expiry/cancellation, follow
[ADR 0124](../adr/0124-closed-checkout-approval-evidence.md) and the
[closed-checkout evidence runbook](closed-checkout-approval-2026-09-15.md).
These observations do not reopen inventory or post a capture. Keep the order on
hold; a changed exception status is not permission to release it or charge again.
For individual read-only reconciliation evidence, follow
[ADR 0125](../adr/0125-read-only-reconciliation-evidence.md) and the
[evidence-view procedure](reconciliation-evidence-2026-09-15.md). The new panel
defaults to sandbox/open; its environment is independent of legacy aggregates.
Use exact internal checkout UUIDs, treat missing schema/links/amounts explicitly,
and retain holds until separately approved remediation. It has no release,
refund, payout or provider-query controls. The mobile contract is generated;
there is no new native admin screen.
For the existing Fly staging URLs, verified access failures, dedicated credential names and
qualification procedure, see [staging access evidence](staging-access-2026-09-14.md).

## 1. Configuration and activation

For the merged Datafast/PayPal completion requirements and hosted-method status
lookup gates, follow [ADR 0126](../adr/0126-checkout-completion-capability-gates.md)
and the [integrated-stack evidence](stack-integration-2026-09-15.md). A create-only
capability is insufficient for a checkout that needs verified capture or query.
Keep original-attempt recovery available; hiding a method never proves no charge.

1. Identify the exact legal merchant, provider account, environment, USD settlement account and contracted capabilities.
2. Store provider credentials only in the environment's secret manager. Never put values in tracked configuration, `.env` examples, issue/PR text, logs, screenshots or the database.
3. Register provider redirect, return and webhook URLs for the same environment. Production URLs must never target a sandbox account and vice versa.
4. Apply the canonical lifecycle migration. Confirm all `commerce_provider_account` rows are disabled.
5. Validate credentials with a read-only/authentication request and record the provider request ID, environment and timestamp. Do not record tokens.
6. Update the provider-account metadata only after contract and credential evidence is reviewed. Production additionally requires the matching `revenue_feature_flag` and a separately authorized change window.
7. Call `/commerce/payment-capabilities` for each intended flow. An empty `routes` array blocks the checkout UI; it is not a reason to bypass the gate.

Required server-only secret names are `DATAFAST_ENTITY_ID`, `DATAFAST_BEARER_TOKEN`, `DATAFAST_BASE_URL`, PayPal client credentials/merchant/webhook identity, `COMMERCE_EVENT_ENCRYPTION_KEY`, `COMMERCE_BANK_TRANSFER_INSTRUCTIONS`, `PLACETOPAY_LOGIN`, `PLACETOPAY_SECRET_KEY`, `PLACETOPAY_RETURN_URL`, `PLACETOPAY_NOTIFICATION_URL`, `PAYPHONE_TOKEN`, `PAYPHONE_STORE_ID`, and `PAYPHONE_RESPONSE_URL`. PlaceToPay offers one checkout choice (the `card` method, shown as "Tarjeta, transferencia o DeUna!"). Leave `PLACETOPAY_CARD_PAYMENT_METHODS` unset so the session sends no `paymentMethod` and the buyer picks among the methods Placetopay enabled for the site on Placetopay's page; Placetopay (David Rojas, 2026-12-17) enables card, bank transfer and DeUna per site and gives merchants no codes to send. Set it, or `PLACETOPAY_BANK_PAYMENT_METHODS` / `PLACETOPAY_DEUNA_PAYMENT_METHODS`, only to restrict a session to specific provider codes; these are comma-separated provider IDs, not secrets, but still belong in environment configuration. Presence alone is not validation. A checkout method requires an enabled account plus exact environment-specific method/capability evidence; a documented capability row is never enough. The shared web/mobile recovery UX is implemented, but PlaceToPay and PayPhone remain absent until credentialed sandbox evidence exists and the exact method rows are explicitly activated.

Datafast phase two (Dataweb with 3-D Secure) also needs the creation metadata `DATAFAST_MID`, `DATAFAST_TID`, `DATAFAST_PSERV` and `DATAFAST_USER_DATA2`. In the certification sandbox (`DATAFAST_BASE_URL=https://eu-test.oppwa.com`) set `DATAFAST_PSERV=17913101` and `DATAFAST_TEST_MODE=EXTERNAL`, use the MID/TID that Datafast emails with the phase-two credentials, and keep test amounts at or below USD 50 and away from the reserved decline amounts (1, 2, 3, 4, 5, 50, 999, 1000). `DATAFAST_TEST_MODE` must be unset in production. `DATAFAST_TAX_PROJECTION` stays unset until the owner confirms that the untaxed sales routed to Datafast are 0% VAT; setting it to `untaxed_base0` then sends the mandatory `SHOPPER_VAL_BASE0`/`BASEIMP`/`IVA` breakdown. Without it the tax breakdown is omitted and certification will not pass. Every fresh Datafast checkout now requires the buyer's cédula or RUC and address (see `formal/system/datafast-merchant-metadata.md`).

Configure `PLACETOPAY_RETURN_URL` to the environment's HTTPS `/pagos/retorno` route. Test interruption both before and after the create response: the pre-response marker must permit only the exact same provider/method/idempotency key, and the post-response record must restore the exact checkout and attempt without putting the lookup token in the URL. An ambiguous, status-error, processing, or successful attempt must keep Datafast, PayPal, manual bank, and every other hosted rail disabled until the product order reflects the authoritative result. Configure `PAYPHONE_RESPONSE_URL` on the same environment and verify tab/app switching plus durable polling with controlled test users.

## 2. Sandbox qualification

For each provider and method, record commit SHA, provider environment/account alias, time, request/correlation IDs, sanitized response class and database evidence.

Exercise at minimum:

- approved, declined, cancelled, pending and timed-out payment;
- 3DS/OTP or other customer action and app/browser return;
- duplicate create/capture with the same idempotency key;
- interrupted client followed by status restore;
- full and partial refund, and void where supported;
- signed webhook success, invalid signature, duplicate, replay, out-of-order, retry and dead-letter;
- ambiguous transport result followed by authenticated reconciliation—never immediate provider fallback;
- settlement report/transaction match where the sandbox supplies it;
- mandate create/use/cancel/remove for recurring or saved methods;
- connected-seller onboarding, commission, refund/dispute allocation and payout only in a contracted marketplace sandbox.

Screenshots and mocks may support UX review but cannot be recorded as provider success evidence.

## 3. Webhook registration and rotation

1. Use an HTTPS public staging endpoint. Preserve the exact raw request bytes covered by the provider's signature scheme.
2. Store the webhook identity/signing material and inbox encryption key in server-only secrets.
3. Validate algorithm, signature, event ID, timestamp tolerance, environment and merchant before enqueueing.
4. After authenticating the original body, retain only the validated minimal evidence,
   encrypt/hash that projection, and insert through the unique
   provider/environment/merchant/event key. Do not persist arbitrary raw payloads.
5. Acknowledge only according to provider retry semantics. Processing happens from the persistent inbox, not inline assumptions.
6. Bind amount, currency, order and resource before a financial state change.
7. Rotate by accepting old/new secrets only for a short documented overlap. Test both, remove old, and record the rotation audit event.
8. For PayPhone, until a signed scheme is contractually documented, accept notification only as a hint and query the authenticated transaction endpoint before state change. Register `/NotificacionPago` when the provider portal requires the method name documented in PayPhone's current guide; the canonical notification URL is an equivalent alias.
9. For PlaceToPay, verify the documented SHA-256 notification but still query the authenticated session endpoint and bind the stored request ID, reference, amount and currency before state change.
10. PlaceToPay's current session documentation says callbacks are not retried.
    Acknowledge only after durable acceptance and reconcile missed notifications.
    Signed v2 IDs deduplicate new formatting/unsigned-field variants. Exact legacy
    redelivery retains its original row; reformatted pre-upgrade evidence may
    create one additional canonical query trigger. Never delete history to hide it.
    Recurring notifications without `requestId` are not supported by this handler.

## 4. Deployment and rollback

For fixed worker failure diagnostics and behavior when log output is unavailable,
see [ADR 0127](../adr/0127-payment-worker-diagnostic-boundaries.md) and
[verification](worker-log-safety-2026-09-15.md). Alert on component/level/message;
the two old raw `error` fields are intentionally removed. Do not re-enable
exception/payload logging. Investigate through authorized queue and reconciliation
views, and monitor log delivery and queue age separately. A failed log must not
trigger an immediate repeat of the payment or expiry action.

Pre-deploy:

- repository and generated-client checks pass;
- migration applies twice on disposable PostgreSQL and clean rollback succeeds;
- backup/restore and current schema checksum are verified;
- provider accounts and production flags remain disabled;
- no historical provider/order references will be rewritten;
- reconciliation baseline is zero or exceptions are owned;
- legal/accounting/PCI and provider evidence gates are signed off for any proposed activation.

Deploy code and schema separately from activation. Smoke-test health and read-only capabilities. If application behavior fails, roll back the image. If the lifecycle schema is unused, the provided rollback may remove it. Once any lifecycle/financial evidence exists, rollback intentionally refuses; roll forward instead.

The provider-execution rollback additionally refuses when a remote-operation row or an untrusted callback exists. It deletes only exact untouched feature-flag seeds, preserving any operator-modified row. A hosted redirect URL is encrypted and must never be copied into logs or incident tickets.

## 5. Ambiguous transaction incident

If the browser lost the create response, use **Recover original payment** with the original
provider/method/key and checkout lookup token. It can read a contacted operation even if new
payments are disabled. A 404, missing key or expired browser record is not no-charge evidence.
Do not ask the customer to clear storage, alter their PayPhone number, mint a new key or use
another provider. If the attempt ID is known, use the authorized payment-session GET. Otherwise
reconcile through the original order and its stored provider binding; never collect tokens,
secret keys or hosted redirect URLs in support tickets. A merely prepared operation still
requires new-contact gates and must not be manually labeled paid or declined to bypass them.

1. Freeze the checkout and prevent another provider attempt.
2. Record the timeout/transport class without sensitive payloads.
3. Query the original provider using the immutable merchant/order/resource binding and idempotency key.
4. Check the verified event inbox and provider console/settlement report.
5. If confirmed captured, finalize the original attempt exactly once. If confirmed no charge and no delayed event can arrive, record authoritative no-charge evidence before offering fallback.
6. If still unknown, leave the checkout pending and assign a reconciliation exception. Do not fulfill, refund through another provider, or ask the buyer to pay again.

## 6. Refund and void

1. Confirm requester authorization, order ownership/status, refundable policy and captured balance.
2. Select void only for a supported uncaptured authorization or documented same-day provider reversal. Otherwise create a refund against the original capture/provider.
3. Reserve the amount under an idempotency key so concurrent requests cannot exceed the balance.
4. Require an independent approver for staff refunds under the configured policy.
5. Submit with the original provider reference. An ambiguous response remains processing and requires reconciliation.
6. On authoritative success, append state/ledger evidence, allocate refund across tax/commission/seller liability, create the SRI credit-note workflow, and notify the customer.
7. Never change fulfillment/history generically to manufacture a refund.

The [refund execution fence](../adr/0128-refund-execution-fence.md) grants only
one provider execution permit. Repeating approval on `processing` is a read of
the held state, not another POST or a successful refund. A mismatch, timeout,
unknown response or crash after claiming keeps the amount reserved. Historical
`failed` rows also remain reserved and cannot be cancelled or reissued through
the store because their original outcome may be uncertain. Query the original
provider/capture/refund identity and escalate unresolved evidence; do not clear
the hold by SQL or use a new idempotency key. This increment does not implement
automatic held-refund resolution. Drain older refund handlers before rollout;
disable affected refund commands before any rollback to the previous binary.
See [test evidence and limits](refund-execution-safety-2026-09-16.md).

New verified completions now advance the original canonical intent, its state
history and the existing refund/checkout/ledger/credit-note records atomically;
see [ADR 0129](../adr/0129-atomic-canonical-refund-accounting.md) and
[verification](refund-accounting-2026-09-16.md). Historical aggregate drift or a
dispute keeps completion held for review. A conflict is not permission to reissue
the provider request. Existing succeeded refunds and unbound legacy intents are
not backfilled by replay. Compare checkout and per-attempt succeeded-refund sums
before rollout; preserve any discrepancy and escalate it for evidence-backed
resolution. The provider GET recovery command remains unimplemented.

### Placetopay reversals and refunds

TDF does not call Placetopay's reverse or refund API; the adapter refuses both
operations. For Placetopay certification (guide section 5) TDF declares that
reversals and refunds are made by staff in the Placetopay administrative
console, and the analyst is told so by email in the certification thread. A
reversal is possible only before the day's reconciliation cut-off; after it, a
refund is needed, subject to the card network's dates. Record the console
action's reference against the order and follow steps 1, 4, 6 and 7 above.

### PayPhone ticket reversal ("Anular")

PayPhone sends no notification when a charge is reversed, whether the owner
uses **Anular** in PayPhone Business or TDF calls the reverse API. PayPhone
allows a reversal only for the whole charge and only on the day of the
transaction ([reverse](https://docs.payphone.app/reversar-pago)). Every
switch below is off by default.

TDF never invents a refund from provider evidence alone. An external PayPal
refund is handled the same way. Every refund needs two different
authenticated parties: one requests it and another approves it. TDF does not
fake either party.

- **Detection** (`COMMERCE_PAYPHONE_REVERSAL_RECONCILIATION_ENABLED=true`, plus
  `checkout.provider_query_recovery` with a ready PayPhone account). Once a
  minute, a worker checks one PayPhone ticket checkout paid in the last two
  days. Each checkout is checked at most once every ten minutes. The check is
  `GET /api/Sale/client/{clientTransactionId}`
  ([status lookup](https://docs.payphone.app/api-sale)).
  - If PayPhone reports the charge reversed and a whole-order refund is
    already `processing`, the worker completes that refund.
  - Otherwise the worker opens an `external_reversal_detected` exception,
    keyed by order ID and sale binding. The exception blocks admission at once.
- **Recording a reversal** (`COMMERCE_PAYPHONE_TICKET_REFUNDS_ENABLED=true`).
  The buyer or organizer requests a refund of the whole order in the existing
  ticket refund flow. A different organizer or strict admin approves it.
  Approval first reads the same status lookup. If the charge is reversed, the
  approval records it and sends no reverse request. While the reversal
  exception is open, the request may include tickets that staff already
  cancelled by hand.
- **TDF-initiated reverse** (`COMMERCE_PAYPHONE_TICKET_REVERSE_ENABLED=true`
  as well). If the lookup still shows the charge as approved, approval commits
  a `processing` refund first. It then sends one same-day
  `POST /api/Reverse/Client`. A `true` answer completes the refund. Any other
  answer leaves the refund `processing` and its tickets reserved. Approving
  again reads PayPhone again and sends no second reverse request.

The worker records a reversal only when the lookup lists exactly one
transaction for the reference, with the stored amount and currency, status
code 2, and label `Canceled` when a label is present. PayPhone does not
document how a reversal appears in this lookup. Treating code 2 on a sale that
was approved as a reversal is an inference. Confirm it against order 13, the
first real reversal, before enabling detection in production.

A recorded reversal uses the canonical refund path, in one transaction.
- Money and records: the refund, intent, checkout, ledger, credit note and
  audit records are updated.
- Tickets and order: the runtime moves to `refunded/refunded` and every ticket
  becomes `refunded`. Seats return to inventory and the order becomes
  `refunded`.
- Exception: the order's open reversal exception is resolved.

A replay finds the same evidence ID, `payphone-reversal-<reference>`, and
changes nothing. Audit event types are `provider_reversal_check`,
`provider_reversal_recorded` and `provider_reversal_review`.

### Placetopay ticket reversal

A Placetopay ticket order uses the same two-party refund flow, behind its own
switches. Both are off unless set to exactly `true`.

- **Recording a reversal** (`COMMERCE_PLACETOPAY_TICKET_REFUNDS_ENABLED=true`).
  The buyer or organizer requests a refund of the whole order. A different
  organizer or strict admin approves it. Approval first reads the stored
  session (`POST /api/session/{requestId}`). If its one approved transaction
  has `refunded: true` (for example after a reversal in the Placetopay
  console), the approval records it and sends no reverse request.
- **TDF-initiated reverse** (`COMMERCE_PLACETOPAY_TICKET_REVERSE_ENABLED=true`
  as well). If the transaction is still unreversed, approval commits a
  `processing` refund first. It then sends one `POST /api/reverse` with the
  transaction's `internalReference`. An `APPROVED` answer completes the refund.
  Any other answer leaves the refund `processing` and its tickets reserved.
  Approving again reads the session again and sends no second reverse request.

Only the whole order can be reversed. There is no reversal worker for
Placetopay: a reversal made in the console is recorded when a refund request
is approved. The reverse answer and the `refunded` flag were implemented from
Placetopay's redirection client and documentation and have not yet been
observed against the test environment; confirm both there before enabling
either switch in production.

## 7. Dispute and chargeback

1. Ingest or manually register the provider dispute ID, kind, amount, currency, reason and due date.
2. Link the original capture/order/customer/seller without exposing card or sensitive provider payloads.
3. Freeze related available seller balance up to the provider-defined liability; do not produce a negative payout silently.
4. Assign an owner and evidence deadline. Upload evidence only through the provider's secure channel.
5. Record provider fees, reversals, outcome and ledger entries from authoritative evidence.
6. Notify finance, fulfillment and the seller under the approved policy. A dispute is not automatically a refund.

## 8. Daily reconciliation and settlement

For each provider/environment/currency:

1. Import or query provider transactions and settlement batches with immutable external IDs.
2. Match provider resource → binding → attempt → intent → checkout → domain order.
3. Compare captured/refunded/disputed gross, provider fees, withholding, chargebacks and net settlement in minor units.
4. Confirm settlement allocation sums equal the batch summary and ledger entries balance by currency.
5. Open a deduplicated exception for missing, duplicated, late, amount/currency/merchant mismatched or ambiguous items.
6. Do not mark a batch settled without the bank/provider evidence and `settled_at`.
7. Finance signs the daily gross/fee/tax/refund/net/seller-liability report. Zero-variance or owned-exception evidence is required before provider rollout expands.

## 9. Seller balance and payout

1. Confirm connected-account status, KYC requirements, charges/payout enablement and provider-managed-funds flag.
2. Calculate gross, TDF commission, provider fee, tax/withholding, refunds/disputes and seller net from immutable terms/evidence.
3. Only available, non-reserved balance entries may be allocated.
4. Requester and approver must be different authorized staff. Approval does not mean paid.
5. Submit through the contracted provider with an idempotency key. Bind the provider payout ID once.
6. Mark paid only from signed/provider-query/settlement evidence; reconcile to seller and provider statements.
7. Never transfer pooled seller money from a TDF bank account unless a separately reviewed lawful operating model explicitly authorizes it.

## 10. Incident redaction checklist

Allowed in an incident ticket: internal UUID, correlation ID, provider name/environment, truncated safe external ID, state, amount/currency, timestamps and redacted error class.

Never include: secret/token/signature values, Authorization headers, full provider payloads, PAN, CVV, magnetic-stripe data, bank credentials, unredacted payer/seller personal data, vault tokens, encryption keys or secret digests.

## Production merchant credential store

On the TDF production host, an operator with root access uses the following commands. The entry prompt hides the value. `status` checks that each encrypted value can be opened and reports its name and state.

```sh
sudo /usr/local/sbin/tdf-merchant-credentials put PAYPHONE_TOKEN
sudo /usr/local/sbin/tdf-merchant-credentials status
```

Run `put --help` for the Datafast, PayPhone and PlaceToPay field names. Enter only credentials issued for the production merchant. Entering a value again rotates the stored copy. A successful write is atomic and verifies decryption before replacement. Merchant-specific URLs, payment-method mappings and activation evidence belong in the existing rollout procedure.

The helper is maintained at `ops/hetzner/merchant-credentials`. Each encrypted value lives under `/etc/credstore.encrypted/tdf-production/<provider>/<field>`, owned by root. Its systemd credential name is `tdf-production-<field>`. Provision approved values into the API through the protected release configuration when the corresponding account is ready. The API reads its environment at startup.

Recovery on a replacement host needs the encrypted provider directories and the matching systemd host key at `/var/lib/systemd/credential.secret`. The key is stored on the host filesystem. An operator must arrange separate protected recovery custody or obtain new credentials from the providers if the host is lost.
