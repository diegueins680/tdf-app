# Paying a store order online, and paying the seller

Status: specified and implemented behind flags that are off. Requirements
MKT-MERCH-PAY-001, MKT-MERCH-TRANSFER-001 and MKT-MERCH-PAYOUT-001; ADR 0140. Nothing here turns a flag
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
- **Processor cost.** A bank transfer has none; the order's processor cost
  stays at zero.
- The buyer reports a reference only. Uploading a receipt image is not part
  of this change.

Routes: `POST /merch/orders/{orderId}/bank-transfer`,
`POST /merch/orders/{orderId}/bank-transfer/evidence`,
`GET /merch/admin/bank-transfers` and
`POST /merch/admin/orders/{orderId}/bank-transfer/review`. The order response
gains `bankTransfer`.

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

- Datafast and PayPal for store orders.
- Automatic capture of the processor's cost per order. The shared payment
  records hold no provider fee for a paid checkout today (only the quoted
  subtotal is written), so there is nothing to carry into the settlement yet.
- A receipt image for a bank transfer, and returning a late or refused
  transfer through the system (staff return it by hand).
- Automatic splits at the provider.
- Refunds of store orders through the provider (the refund flags stay off).

## Verification

`scripts/test-merch-order-payments.sh` (CI database `tdf_merch_payments_test`)
applies the migration twice on the production-shaped schema and drives the
built API: checkout exposure, refusal while the switch is off, refusal outside
the payout pilot, refusal without a ready provider, payment in progress against
cancellation and expiry, expiry against a concurrent admission, single payment,
the bank transfer journey (choice, report, confirmation, refusal, both hold
limits and money confirmed late), and the payout details rules (including
verification of a replaced version). `MerchRuntimeSpec` covers a settlement
approval that races a replacement of the payout details. No provider is
contacted.
