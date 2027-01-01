# Seller catalog, product photos and store discount codes

Contract for `MKT-MERCH-GALLERY-001`, `MKT-MERCH-EDIT-001` and
`MKT-MERCH-DISCOUNT-001`. Decision record: ADR 0139. It builds on brand
storefronts (`BRAND_STOREFRONTS.md`) and applies to every merch store, not only
brand stores. No merch flag is turned on by this change.

## Product options and made-to-order lead time

- A variant carries `optionValues`: up to five short text options (name at most
  40 characters, value at most 80). The seller panel asks for **Talla** and
  **Color**; other options a product already has are kept. Values are plain
  text, shown as written and copied into the order line when someone buys.
- Variants are listed in the order the seller wrote them.
- A product with availability `made_to_order` may state `leadTimeDays` (1 to
  180): the days the seller needs to make it, before delivery. It is stored only
  for made-to-order products and shown to buyers on the product page.
- There is no artwork upload and no quote: a custom product is described, priced
  and photographed like any other.

## Photos

- A product has up to eight photos in the seller panel. The first in order is
  the cover.
- `PUT …/products/{productId}/images/order` takes **every** current photo once,
  in the wanted order. A partial, repeated or foreign list is refused, so two
  editors cannot drop each other's photos.
- `DELETE …/products/{productId}/images/{imageId}` removes a photo from the
  gallery. The stored file and its row are kept. A product on sale keeps at
  least one approved photo.
- Photos are locked while a product awaits review and after it is archived.
- Buyers see every approved photo, one at a time, with previous/next controls,
  thumbnails and arrow-key support.

## Editing goes through review

What buyers see is what TDF reviewed.

- A product can be edited while it is `draft`, `rejected` (it returns to
  `draft`) or `paused`.
- A product on sale (`published`, `sold_out`) cannot be edited. The seller
  pauses it, edits, and sends it to review again (`paused → pending_review`).
  A seller cannot move a paused product straight back to sale.
- Stock is not reviewed content. A product edit sets the stock of a new variant,
  and may correct the stock mode and quantity of an existing one only while that
  variant has no unit reserved or sold. After that, stock changes only through
  the stock operation, which checks the quantity against reserved and sold units
  and the variant version.

## Discount codes

Decisions of 2026-12-22: the seller creates codes for their own store and
absorbs the discount; TDF's commission is charged on what is left.

- **Scope.** A code belongs to one store and is unique within it. Another store
  may use the same text. Codes are 3 to 32 characters, letters, digits and
  hyphens, stored in upper case; buyers may type them in any case.
- **Terms.** Either a percentage (1% to 100%, stored in basis points) or a
  fixed amount in USD. Optional: first and last moment of validity, a maximum
  number of uses, a minimum product subtotal.
- **Immutable.** Terms cannot be changed after creation; a code can only be
  switched off and on. A code is never deleted. An order's discount can
  therefore always be explained from the code's row and the order's own
  redemption record.
- **What is discounted.** The product subtotal only. Delivery is never
  discounted, and a free-delivery threshold is compared with the subtotal before
  the discount. A percentage rounds down to the cent. A fixed amount is capped
  at the subtotal. The discount is split across order lines in proportion to
  each line, exactly.
- **Money.** `total = products − discount + delivery`. Commission is
  `commission rate × (products − discount)`. The seller's net is what remains.
  The checkout record and its lines carry the same discount, so the payable
  total matches line by line.
- **Uses.** One order is one use. A cancelled order gives its use back. An
  order whose payment failed keeps its use while its checkout can still be
  paid (until the checkout expires, or while a retry is in progress), because a
  retry keeps the order's discount without asking for the code again; after
  that the use comes back. The cap holds when buyers check out at the same
  moment: the code row is locked and uses are counted after the lock.
- **Nothing to pay.** There is no zero-total order. A code that covers every
  product (100%, or a fixed amount at or above the subtotal) applies only when
  the chosen delivery has a cost; the buyer then pays delivery. With free
  delivery or pickup the checkout is refused with its own message and no order
  is created. The preview does not know the delivery option, so it still
  answers what the code takes off the products; the cart page compares that
  with the chosen delivery, shows why the purchase cannot continue instead of
  "applied", and keeps the continue button off.
- **Buyer.** The cart has an optional code field. `POST
  /merch/carts/{cartId}/discount-preview` answers what the code takes off the
  current cart and reserves nothing. The order applies the code again by the
  same rule; if it no longer applies, the checkout is refused and no order is
  created. Unknown, switched-off, not-yet-valid, expired and exhausted codes get
  one answer, so codes cannot be probed for their state. A purchase below the
  minimum is told the minimum.
- **Who manages codes.** Store members with the settings permission, the same
  as policies and delivery zones. Creation and switching are audited.
- **Guide.** The setup guide offers "create a discount code" as an optional
  step. It never holds the guide back.

## Verification

`scripts/test-merch-catalog-discounts.sh` (CI: `tdf_merch_catalog_test`) applies
the migration twice on the production-shaped schema, runs
`tdf-hq/test/integration/merch_discount_codes_postgres.sql`, and drives the
built API: options, lead time, photo order and removal, edit-through-review, the
stock rule, code creation and refusal cases, a discounted order with its money,
commission after discount, minimum purchase, a single-use code given back by a
cancellation, a failed payment that holds its use until its checkout expires, a
code that leaves nothing to pay, and two buyers racing for the last use.

## Not in this change

Paying a merch order online, payout details and the payout pilot exception are
in `PAYMENTS_AND_PAYOUTS.md`. Codes that TDF funds, codes across stores, codes per product
and automatic discounts are not offered. Rollback: the migration is
forward-only; to retire discount codes, switch the codes off.
