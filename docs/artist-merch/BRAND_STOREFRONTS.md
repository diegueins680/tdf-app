# Brand storefronts, merchant invitations and the store classified

Status: implemented on branch `feat/brand-storefronts-20261222`
(`2026-12-22_brand_storefronts`). Nothing here turns a merch flag on. Decisions
are in ADR 0138. Requirements: MKT-BRAND-STORE-001, MKT-BRAND-INVITE-001,
MKT-BRAND-TOUR-001.

## Who this is for

A merchant who is not an artist (first case: a custom T-shirt maker) can hold a
public profile and a store in the merch marketplace. Before this change only
artist, band and project profiles could request a store, and every store waited
for staff review of a claimed or verified profile.

## Brand profile

- `directory_profile.profile_kind` accepts `brand` (shown as "Marca").
- A brand profile is created, completed, published and moderated like any other
  directory profile. It is an organization-type profile on its public page.
- `merch_profile_kind_can_sell(kind)` is the single list of kinds that may
  request a store: artist, band, project, brand.
- A brand profile does **not** get an artist-profile listing.

## Merchant invitation

| Step | Who | Effect |
|---|---|---|
| Issue | Strict administrator, `POST /merch/admin/merchant-invitations` | A row in `merch_merchant_invitation`. The 64-character token is returned once; only its SHA-256 is stored. Expires in 30 days by default (at most 90). May carry a pilot commission (`pilotCommissionBps`, `pilotDays`, both or neither). |
| Revoke | Strict administrator | Only while unredeemed. |
| Redeem | Signed-in account, `POST /merch/seller/invitation/redeem` | Binds the link to the first account. The same account may replay it. Any other account, and any malformed, unknown, expired or revoked token, gets the same 404. An account holds at most one unused grant. |
| Open store | The redeeming account, `POST /merch/seller/applications` with a published brand profile it manages | The store is created `approved` and `active` in the same transaction, the invitation is bound to it, the pilot commission is recorded with an end date, and `store.opened_by_invitation` is audited with the issuer as reviewer. |

Rules that hold in the database, not only in the API:

- One invitation opens one store. The eligibility trigger locks the invitation
  row, so two simultaneous requests take turns and the second is refused.
- The invitation path applies to brand profiles only. Artist, band and project
  stores keep the claimed-or-verified rule and the staff queue.
- A brand without a claimed or verified profile and without a live grant cannot
  request a store.
- Redeeming and applying both require the `merch.seller_applications` flag.
- Every product is still reviewed by staff before it is public. The invitation
  skips the store queue, never product review.
- When the pilot ends, `merch_calculate_commission_bps` falls back to the global
  policy (10% by default) with no further action.

The web link is `/login?signup=1&redirect=/mi-tienda?invitacion=<token>`. The
seller panel redeems the token once after sign-in and removes it from the
address bar. The token has no underscores, so Instagram does not alter it.

## Store classified

Every brand profile with an approved, active store owns exactly one classified
in the `merch-store` category ("Tienda de marca").

- Title and description come from the store; taxonomy, location and preview
  image come from the profile. Slug: `<profile-slug>-tienda`. It never expires.
- It is published only while the profile is public and the store is approved
  and active. Suspending the store or unpublishing the profile pauses it;
  restoring either republishes the same row.
- It cannot be created or edited by hand (existing derivation guard).
- Artists, bands and projects keep their single artist-profile listing even if
  they have a store. Products never become classifieds (ADR 0105).
- The classified's `sourceProfile.storefrontUrl` and the public profile's
  `storefrontUrl` carry `/tienda/<store-slug>`. The web shows "Ver tienda" only
  while `storefronts` and `publicCatalog` are on.
- `directory_reconcile_artist_listings()` re-derives these listings too.

## First-arrival guide

The seller panel (`/mi-tienda`) shows a guide to an invited account and to any
store owner with catalog and settings permissions. Seven steps are required; an
eighth, creating a discount code, is optional and never holds the guide back
(see `CATALOG_AND_DISCOUNTS.md`):

1. Create the brand profile
2. Open the store
3. Shipping and returns (a policy **and** a delivery option)
4. First product
5. Photos
6. Invoicing and payout details (see `PAYMENTS_AND_PAYOUTS.md`)
7. Submit for review

Progress is computed from the server (`setup` on `GET /merch/seller/stores`),
so it is the same on a phone and a computer and resumes at the first step still
to do. It can be hidden and reopened; hiding is remembered per device and loses
nothing.

A draft product accepts up to 8 photos; the lowest order is the cover.

## Help for a first-time seller (MKT-BRAND-ONBOARD-001)

Web only; no server behaviour changes.

- **Refusals are explained where the action was taken, in Spanish.** A refused
  "Publicar" shows, inside the profile card, what is missing. The web mirrors
  the directory's completeness formula (`completeness_score`, minimum 0.5) to
  name it: a profile with a city and a way of working scores 0.45 and needs one
  more thing, such as a biography of at least 40 characters. When the refusal
  is the missing adult declaration, the card offers "Soy mayor de edad:
  publicar", which records the declaration and repeats the publication. A
  refused "Enviar a revisión" names the missing photo, active variant or
  policies under the product. A repeated SKU, an ineligible store request, a
  refused photo (JPEG or PNG, at most 10 MB, checked before sending) and an
  email that already has an account each have their own sentence.
- **Profile type.** The guide's first step links to
  `/mis-clasificados?tipo=brand`: the create form opens with "Marca" chosen
  (by itself when the account has no brand profile yet). A saved profile is not
  offered the types the directory refuses (person or artist cannot become an
  organisation type, nor the reverse).
- **Way back to the store.** An account with a store, or with a redeemed
  merchant invitation, gets "Mi tienda" listed after "Mis perfiles y anuncios"
  in the menu and in the session menu, and a "Volver a mi tienda" link on
  "Mis perfiles y anuncios". The feature registry entry `merch.seller` is
  unchanged and stays search-only for every other account. The condition reuses
  the seller panel's two cached reads (`GET /merch/seller/stores`, then
  `GET /merch/seller/invitation` only when there is no store); a failed read
  shows nothing and is not retried by the menu.
- **Variants.** A new product's first variant starts without a name. The name
  is taken from size and colour; an only variant with neither is saved as
  "Única".
- **Words instead of codes.** Team roles, invitation states and permissions and
  the profile type are shown in words.
- Step 7's button is "Ir a mis productos": it shows the product list, where
  each product has its own "Enviar a revisión".

## Verification

`scripts/test-brand-storefronts.sh` (CI: `tdf_brand_storefronts_test`) applies
the migration twice on the production-shaped schema, runs
`tdf-hq/test/integration/brand_storefronts_postgres.sql`, races two sessions on
one invitation, and drives the whole arrival through the built API.

## Not in this change

Product editing, size and colour options, photo order and discount codes are in
`CATALOG_AND_DISCOUNTS.md`. Payment for merch orders, payout details and the
pilot payout exception are in `PAYMENTS_AND_PAYOUTS.md`. Rollback: the migration is forward-only; to retire the feature, revoke
unused invitations and suspend the stores, which pauses their classifieds.
