# Paying a store order online, and paying the seller

Status: specified and implemented behind flags that are off. Requirements
MKT-MERCH-PAY-001, MKT-MERCH-TRANSFER-001, MKT-MERCH-PAYPAL-001, MKT-MERCH-DATAFAST-001 and MKT-MERCH-PAYOUT-001; ADR 0140. Nothing here turns a flag
on. External sellers stay blocked by the legal, tax and operations checklist in
[OPERATIONS.md](./OPERATIONS.md).

## What the buyer does

1. Checks out the cart. The order is created with its stock held for 20
   minutes and its checkout waiting for payment.
2. Lands on the order page (`/tienda/orden/{id}`), which shows **Pay for this
   order** with the hosted methods that are ready for merchandise: PayPhone
   card and wallet, Placetopay card, bank redirect and DeUna. The page uses the
   same payment component as tickets, courses and services.
3. Pays on the provider's page and returns. The order is paid only when TDF
   verifies the provider's answer; the stock is then consumed and the seller
   sees the order.

## Rules

- **Switches.** A store order can start a hosted payment only when
  `merch.checkout`, `merch.checkout.runtime_ready` and `merch.checkout.hosted`
  are on for the checkout's environment and a provider is verified for the
  merchandise flow. `merch.checkout.hosted` is new and off everywhere.
  `GET /merch/capabilities` reports it as `paymentMethods.hosted`.
- **Payable once.** A failed payment releases the stock and fails the order.
  The payment route then answers 409 and the buyer starts a new order.
- **Payment in progress.** While an attempt has no final answer the order
  cannot be cancelled (409) and does not expire, for at most 30 minutes past
  its hold. After that the stock is released and the attempt is a
  reconciliation case.
  Expiry locks the checkout before it decides, so a payment admitted right at
  the deadline is always counted. After the hold ends no new payment starts
  (the route answers 404), but the order page still lets the buyer finish the
  payment they already started on the provider's page.
- **Pilot stores only.** The payment route answers 409 unless a merchant
  invitation opened the order's store and its pilot is still running: the
  invitation's pilot days, counted from the day the store opened. A store
  approved without an invitation, invited without pilot terms, or past its
  pilot cannot collect online (`merch_store_payout_pilot_open`).
- **Order response.** `payment` carries `checkoutId`, `checkoutStatus`,
  `expiresAt`, `inProgress`, `payable`, `rail` (the rail of a payment under
  way: `hosted`, `paypal` or `datafast`) and `datafastEligible`. The order
  lookup token is also the checkout lookup token.

## Paying by bank transfer

Requirement MKT-MERCH-TRANSFER-001. The journey is the one tickets use, on the
same shared payment records and with the same staff decision.

1. On the order page the buyer chooses **Pay by bank transfer**. The order
   shows where to transfer, the exact amount and its order number as the
   reference, and keeps its items for **2 hours**.
2. The buyer transfers and reports the receipt or reference number. This is a
   claim, not a payment: the order stays unpaid. It keeps its items for
   **48 hours** from the report.
3. A strict administrator finds the money in TDF's bank account and confirms
   it in the store administration page (**Bank transfers for store orders**).
   The order becomes paid, its stock is consumed and the seller sees it. If
   the money is not there, the administrator refuses it with a reason the
   buyer reads; the order fails and its stock is released.

Rules:

- **Switches.** `merch.checkout`, `merch.checkout.runtime_ready` and
  `merch.checkout.manual` must be on for the checkout's environment, the
  `bank_transfer` provider must be verified for the merchandise flow, and the
  instructions must be set (`COMMERCE_BANK_TRANSFER_INSTRUCTIONS`, or
  `MERCH_BANK_TRANSFER_INSTRUCTIONS` for store orders only).
  `GET /merch/capabilities` reports it as `paymentMethods.bankTransfer`.
- **One way to pay.** An order that chose a transfer cannot start an online
  payment, and an order with an online payment in progress cannot choose a
  transfer. The buyer cannot cancel it either; it closes by itself when its
  hold ends.
- **Payable once.** A refused transfer closes the order. The buyer starts a
  new one.
- **A different person confirms.** The transfer is reported by a contact
  record created for the buyer. The reviewer must be a strict administrator
  and cannot confirm an order bought with their own email. The seller does not
  confirm payments: the money arrives in TDF's account.
- **Late money.** A transfer confirmed after the hold ended is refused: the
  stock may already be sold to someone else. It is recorded as a
  reconciliation case and staff return the money by hand.
- **Processor cost.** A bank transfer has none. Confirming the transfer
  records that as a fact (`no_fee`), so the order can be settled without
  anyone entering a cost.
- The buyer reports a reference only. Uploading a receipt image is not part
  of this change.

Routes: `POST /merch/orders/{orderId}/bank-transfer`,
`POST /merch/orders/{orderId}/bank-transfer/evidence`,
`GET /merch/admin/bank-transfers` and
`POST /merch/admin/orders/{orderId}/bank-transfer/review`. The order response
gains `bankTransfer`.

## Paying with PayPal or Datafast

Requirements MKT-MERCH-PAYPAL-001 and MKT-MERCH-DATAFAST-001. Both journeys use
the provider calls, the bindings and the server-side verification that event
tickets use (`TDF.Server.ServiceStorefront`); the store adds its own admission
and its own rule for what a provider's answer may do to an order
(`TDF.Server.MerchProviderPayments`). No migration is needed.

**PayPal.**

1. On the order page the buyer chooses **Pay with PayPal**.
   `POST /merch/orders/{id}/paypal/create` creates one PayPal order for the
   checkout's amount and binds it to the store order. Asking again returns the
   same PayPal order.
2. The buyer approves the payment in PayPal's window.
3. `POST /merch/orders/{id}/paypal/capture` captures on the server and reads
   the answer. The order is paid only for a completed capture of the bound
   PayPal order, with the checkout's amount and currency, this order as the
   reference and TDF's merchant account.

**Datafast.**

1. The buyer chooses **Card · Datafast** and gives the document and address
   Datafast requires. `POST /merch/orders/{id}/datafast/checkout` creates one
   card form for the checkout's amount and binds it to the order. Asking again
   returns the same form.
2. The buyer pays in the card form and Datafast sends the browser back to the
   order page.
3. `GET /merch/orders/{id}/datafast/status` asks Datafast. The order is paid
   only for a successful debit of the bound form, with the checkout's amount
   and currency.

**Rules, beyond the ones above.**

- **Switches.** `merch.checkout.paypal` and `merch.checkout.datafast`, each
  with `merch.checkout` and `merch.checkout.runtime_ready`, read for the
  checkout's environment. Both exist already and are off everywhere.
  `GET /merch/capabilities` reports them as `paymentMethods.paypal` and
  `paymentMethods.datafast`, true only when the provider is also configured and
  verified for merchandise.
- **Pilot stores only**, as for every online payment.
- **One rail per order.** Once PayPal holds an order the buyer can approve, or
  Datafast holds a card form the buyer can pay, the order is paid by that rail
  only: the hosted route, the other provider and the bank transfer answer 409,
  and the order page offers only that rail. An order that chose a bank
  transfer, or that has a hosted payment under way, cannot start PayPal or
  Datafast. A request that never reached the provider holds nothing.
- **A creation that fails releases its attempt.** When PayPal or Datafast
  cannot create the payment, the buyer was given nothing to pay with, so no
  money can move. The attempt and its payment intent are cancelled
  (`provider_creation_failed`) and the order, its checkout and its stock stay
  as they were: the buyer can ask again or pay another way. Only an attempt
  without a provider payment is released, under the checkout's lock. If the
  server stops between the provider's failure and the release, the unused
  intent stays until the order expires and the other methods answer 409.
- **A PayPal payment approved just after the payment window.** A buyer who
  opened PayPal inside the window can still have the approved payment
  captured for 25 minutes after it, while the stock is held. The capture joins
  the payment already bound to the checkout
  (`beginCaptureContinuationGuarded`). Nothing that starts a payment is
  admitted after the window, and other products keep the usual admission.
- **What fails an order.** A store order releases its stock when its checkout
  fails, so only an answer that proves there was no charge, or a charge that
  does not match the order, fails it: a declined or failed PayPal capture, and
  a provider payment whose amount, currency, merchant or reference differ. A
  request that got no answer, and a Datafast answer that is not a success,
  leave the order open: Datafast lets the same form be paid again, and the
  order expires by its own clock.
- **Money for an order that released its items.** A payment the provider
  confirms is recorded in one transaction with a check that the order still
  waits for payment and still holds its stock. Otherwise the order stays
  unpaid and the payment is one open reconciliation case
  (`payment_after_merch_hold_expiry`) for staff to refund or complete.
- **An unconfirmed PayPal capture** (no answer, or an answer that cannot be
  read) leaves the order open and records a reconciliation case
  (`paypal_capture_unverified`). The buyer can ask again; PayPal does not
  capture the same order twice. A capture PayPal holds for its own review
  marks the order as being processed and records `paypal_capture_pending`.
- **Datafast describes only plain orders.** The Datafast card form sends each
  order line with its tax breakdown. The certified projection refuses a
  checkout with a delivery charge or a discount, so such an order is refused
  before anything is recorded (409) and the order page does not offer Datafast
  for it (`payment.datafastEligible`). Sending a store's delivery charge or
  discount to Datafast needs a fiscal decision first: which tax base a third
  party's sale and its delivery belong to.

**What is not automatic yet.**

- PayPal's webhook and the Datafast recovery worker do not settle store
  orders. A payment whose confirmation never reached the two routes above is
  found in the reconciliation cases or in the provider's panel, not paid by a
  background job.
- A PayPal order the buyer opened and did not approve keeps the order on
  PayPal, uncancellable, until the order expires (its hold plus up to 30
  minutes).

## Paying the seller (pilot)

TDF collects as the seller's collection agent and pays her by bank transfer
through the existing settlement: one person prepares it, a different person
approves it, and marking it paid needs the transfer receipt. This is a pilot
exception to ADR 0115, limited to stores opened with a merchant invitation
while their pilot lasts (ADR 0140). Each method moves to an automatic split at
the provider when the provider authorizes it.

The seller is the seller of record and invoices each buyer herself. TDF
invoices her only its commission.

### Invoicing and payout details

- The seller (finance permission on the store) saves her tax regime (general,
  RIMPE emprendedor, RIMPE negocio popular), RUC, legal name, bank, account
  type and number, and the account holder, and accepts that she sells and
  invoices. Routes: `GET`/`PUT /merch/seller/stores/{storeId}/payout-profile`.
- She sees the account masked to its last four digits. Strict administrators
  read it whole at `GET /merch/admin/stores/{storeId}/payout-profile`; each
  read is audited.
- A different person on staff verifies the details:
  `POST /merch/admin/stores/{storeId}/payout-profile/verify` with
  `{"expectedVersion": n}`, the `version` returned by the read. If the details
  changed after that read the call answers 409 and verifies nothing. Any later
  change puts them back to unverified.
- A settlement cannot be approved for a store without verified details. The
  approval checks them in its own transaction and waits for a change that is
  being saved.
- The setup guide has a required step for these details, before the first
  product goes to review.

## Operator steps for a payout

1. Open the store's payout details and compare the RUC and the account holder
   with the seller's documents. Verify them, sending the version you read.
2. Record the processor's cost of each order that shows "processor cost not
   recorded" (see below), then prepare the settlement for the period.
3. A second person approves it.
4. Make the transfer and record its receipt.

## The processor's cost of an order (MKT-MERCH-FEE-001)

What the seller is owed for an order is its total, minus TDF's commission,
minus what the payment processor charged. Every paid order says where that
last number came from (`processorFeeStatus`):

| State | Meaning | Who sets it |
| --- | --- | --- |
| `unknown` | Nobody has recorded the cost. The amount is not a number yet. | The default for every order, including the ones paid before this change. |
| `provider_reported` | The amount the processor reported for this payment. | PayPal, from the answer to the capture (`seller_receivable_breakdown.paypal_fee`). |
| `staff_recorded` | The amount staff read from the processor's statement. | A strict administrator, with the reference of the statement. |
| `no_fee` | The payment method charges nothing. | The confirmation of a bank transfer. |

- **Never guessed.** No rate is applied. If PayPal's answer carries no fee, or
  a fee in another currency, the order stays `unknown`. Datafast, PayPhone and
  Placetopay do not report the cost of a payment to TDF, so their orders stay
  `unknown` until staff record it at reconciliation.
- **An unknown cost blocks the settlement.** The eligible-order list shows the
  state of each order, the API refuses to prepare a settlement that includes
  an `unknown` order and names it, and the database refuses the same thing
  whatever writes the settlement.
- **Recording it.** `POST /merch/admin/orders/{orderId}/processor-fee` takes
  the amount in cents (zero is allowed when the statement shows no charge), the
  reference of the statement it was read from, and an optional note. Each
  record is appended to `merch_order_processor_fee` with who wrote it and what
  it replaced; rows are never edited. Staff can correct a cost they recorded
  until the order enters a settlement. A cost reported by the processor, or
  settled by the payment method, is not edited by hand. A cost cannot exceed
  what the seller is owed for the order.
- **Who sees it.** The seller's order list shows the cost and the net only to
  members with the `finance` permission, as "not recorded yet" while it is
  unknown. The settlement shows the sum for its orders.
- The net formula did not change: total − commission − processor cost, in
  whole cents (`formal/payments/merch_money_arithmetic.py`).

## Refunds of a store order (MKT-MERCH-REFUND-EXEC-001)

Everything here is behind `merch.refunds`, which is off in every environment.

A refund has three steps and at least two people: one strict administrator
requests it from a financial case, a different one approves it, and someone
who is not the requester executes it. Approval reserves the amount; it does
not return money. Partial refunds are allowed while the sum of completed and
reserved refunds stays within what was paid.

The executor's authorization is read again, under lock, inside the transaction
that takes the PayPal permit and inside the one that records a receipt. A
session or administrator role revoked while PayPal's token was being requested
or the receipt image was being stored sends nothing and records nothing.

**PayPal** (`POST /merch/admin/refunds/{refundId}/execute`). Besides
`merch.refunds`, it needs `checkout.paypal.refunds`,
`checkout.paypal.refund_reconciliation`, a ready PayPal account with verified
refund capabilities, and the server's PayPal credentials.

1. One transaction takes the refund's permit (`approved` → `processing`) and
   records the execution. Only the caller that took it continues.
2. One refund request is sent for the payment's capture, with the refund's own
   identifier as `PayPal-Request-Id`.
3. The refund counts only when PayPal's own record of it is read back and
   matches the refund in amount, currency and capture. That reading posts the
   ledger entry, the credit note and the order's refunded amount, once.

What happens when something goes wrong:

- The request is **never sent a second time**. A retry, a second click or a
  restart finds the permit already used and sends nothing.
- If PayPal does not answer, or answers something that does not match, the
  refund stays reserved as `outcome_unknown` and a reconciliation case is
  opened. Staff look in PayPal's panel. If the refund is there, they record
  its PayPal identifier (`POST …/provider-reference`) and read it back
  (`POST …/reconcile`); the identifier is only a candidate, and it completes
  the refund only if PayPal's record matches. If the refund is not there,
  nobody makes another refund: the screen shows the same state while the
  first request is still on its way, so its absence from the panel does not
  allow a second movement of money. It stays on hold until it is reconciled
  with PayPal, and nothing in the system releases it: see "Decisions still
  open".
- The fee PayPal says it returned with a refund is stored as reported
  (`providerFeeRefundedMinor`), or left empty when PayPal does not say. The
  order's processor cost is not changed by a refund.

**Every other payment method** (bank transfer, Datafast, PayPhone,
Placetopay). TDF does not send these refunds: no refund call for them exists
in this codebase for store orders. Staff return the money outside TDF (a
transfer back to the buyer, or a reversal in the provider's own panel) and
then record the receipt (`POST …/manual-evidence`): a JPEG or PNG, the date,
and an external reference that can be used once. The image is re-encoded and
kept privately under `MERCH_SETTLEMENT_EVIDENCE_DIR/refunds/`, with its
checksum. The receipt is recorded by someone other than the requester, after
the independent approval, and completes the refund in the same transaction.
The same `Idempotency-Key` with the same receipt changes nothing; with a
different receipt it is refused.

**After the seller was paid.** A completed refund of an order whose settlement
was already paid marks the order `adjusted` and adds the commission of the
refunded goods to its adjustment. The paid settlement and its receipt are not
rewritten. Recovering the money from the seller, or netting it against her
next settlement, is done by hand.

**Before the seller was paid.** A settlement copies its orders' refunded and
returned-commission amounts when it is prepared. If a refund completes while
the settlement is under review, approved or on hold, the database updates
that copy and the settlement's totals in the same transaction and puts the
settlement on hold, with a note and an audit event
(`settlement.held_for_refund`). Someone other than its preparer approves the
new total before it can be paid. A settlement is neither approved nor paid
while a refund of one of its orders is open (requested, approved or being
executed): the API names the order, and the database refuses it too.

**A fully refunded order.** The buyer got everything back and TDF returned
its commission, but the processor's cost was not returned. Such an order,
delivered or returned, stays in the settlement queue while its cost is not
recorded (the queue is where staff record it) and while it nets to
something, and its cost can still be recorded, so the seller's next
settlement carries it (for example −110 next to an order worth 2640 gives
2530). An order fully refunded before it was delivered does not enter a
settlement.

### Decisions still open

- A PayPal refund whose outcome is unknown and that PayPal's panel does not
  show stays reserved. Choosing between sending it again with the same
  `PayPal-Request-Id` or releasing it under a two-person rule needs PayPal's
  idempotency behaviour confirmed in sandbox first.
- Whether the refunded part of a processor cost should change what the seller
  is owed. Today it is recorded and changes nothing.
- How an `adjusted` order is recovered from the seller.
- Who bears the processor's cost of an order that was fully refunded before
  delivery. Today it never enters a settlement, so TDF bears it.

## Not in this change

- Settling a PayPal or Datafast store payment from PayPal's webhook or from
  the Datafast recovery worker.
- Datafast for an order with a delivery charge or a discount.
- A receipt image for a bank transfer, and returning a late or refused
  transfer through the system (staff return it by hand).
- Automatic splits at the provider.

## Verification of costs and refunds

`scripts/test-merch-refunds-and-fees.sh` (CI database
`tdf_merch_refunds_test`) applies the migration twice on the production-shaped
schema and drives the built API: the bank transfer's recorded zero cost, the
unknown cost of a card payment and how it blocks a settlement in the API and
in the database, the staff record and its correction, what the seller sees,
refunds switched off and reserved to strict administrators, the receipt of a
refund made outside TDF under the two-person rule, idempotent and partial
refunds within the paid balance, an interrupted refund, a refund after the
seller was paid, a refund while the settlement is still unpaid (approval and
payment refused while it is open, then the settlement recalculated and put on
hold), and a fully refunded order whose processor cost is netted in the next
settlement.

The PayPal side runs in `scripts/test-artist-merch-runtime.sh` against canned
PayPal answers (no network): the fee recorded on capture, one refund request,
no second request after a crash or a lost answer, the readback, a mismatched
answer, and the provider reference. PayPal's real answers were not exercised:
the field names follow PayPal's published format and must be confirmed in
sandbox before `merch.refunds` is turned on.

## Verification

`scripts/test-merch-order-payments.sh` (CI database `tdf_merch_payments_test`)
applies the migration twice on the production-shaped schema and drives the
built API: checkout exposure, refusal while the switch is off, refusal outside
the payout pilot, refusal without a ready provider, payment in progress against
cancellation and expiry, expiry against a concurrent admission, single payment,
the bank transfer journey (choice, report, confirmation, refusal, both hold
limits and money confirmed late), what a store order decides before PayPal or
Datafast is asked (who may call, both switches, the payout pilot, one rail per
order, and that a refusal records nothing), and the payout details rules
(including verification of a replaced version). `MerchRuntimeSpec` covers a
settlement approval that races a replacement of the payout details, and the
settlement of a payment PayPal or Datafast confirmed: it pays an order that
holds its items exactly once, and leaves one reconciliation case for an order
that released them. `MerchRailSpec` covers the rail decision. No provider is
contacted, so no PayPal or Datafast sandbox payment has been made for a store
order.
