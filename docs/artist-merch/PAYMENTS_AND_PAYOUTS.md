# Paying a store order online, and paying the seller

Status: specified and implemented behind flags that are off. Requirements
MKT-MERCH-PAY-001 and MKT-MERCH-PAYOUT-001; ADR 0140. Nothing here turns a flag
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
  `expiresAt`, `inProgress` and `payable`. The order lookup token is also the
  checkout lookup token.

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
2. Prepare the settlement for the period. Enter the processor's cost for the
   orders as an adjustment: it is not captured automatically yet.
3. A second person approves it.
4. Make the transfer and record its receipt.

## Not in this change

- Datafast, PayPal and a buyer's direct bank transfer for store orders.
- Automatic capture of the processor's cost per order.
- Automatic splits at the provider.
- Refunds of store orders through the provider (the refund flags stay off).

## Verification

`scripts/test-merch-order-payments.sh` (CI database `tdf_merch_payments_test`)
applies the migration twice on the production-shaped schema and drives the
built API: checkout exposure, refusal while the switch is off, refusal outside
the payout pilot, refusal without a ready provider, payment in progress against
cancellation and expiry, expiry against a concurrent admission, single payment,
and the payout details rules (including verification of a replaced version).
`MerchRuntimeSpec` covers a settlement approval that races a replacement of the
payout details. No provider is contacted.
