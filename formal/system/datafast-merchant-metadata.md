# Dataweb merchant metadata admission: PAY-DATAFAST-001

Datafast API credentials alone do not make a new checkout ready. Every Dataweb
checkout creation must validate the configured MID, TID, PSERV and USER_DATA2
before allocating a provider attempt or calling the gateway. Shared service,
booking, course, ticket, Domo and music creation paths and marketplace creation
must send the same validated merchant parameters. Existing contract, environment,
merchant-account, capability, ownership and replay checks remain mandatory.

The merchant reference fields are nonempty, bounded to 256 characters and use
ASCII provider-reference characters. USER_DATA2 is nonempty text bounded to 30
characters with no control characters. Validation errors contain field names,
never configured values. VERSIONDF retains the documented default 2; an explicit
version is one to four ASCII digits with no leading zero. SHOPPER_ECI is the fixed
identification value 0103910 in the provider's published Dataweb guide. These are
protocol parameters, not proof of successful 3DS authentication.

The shared HTTP form encoder operates on UTF-8 bytes. Names containing accented
characters and values containing ampersands, equals signs or plus signs must
survive form decoding unchanged. No buyer or merchant value may create another
request parameter.

Ticket payment creation must retain the optional buyer_phone saved in the order
metadata. The stored projection uses the same trim, 24-character limit and
character validation as initial ticket input. Missing, null, malformed or invalid
stored phones remain absent; another metadata field never supplies a fallback.
No phone is invented and no new collection or availability requirement is added.

The marketplace and shared service Datafast builders project the same supplied
free-text buyer name. Empty input stays empty; a single name does not become a
fabricated surname, and multiple components retain their existing first/rest
projection. Splitting and rejoining must preserve the original name tokens,
apart from whitespace normalization. This removes the marketplace's former
Cliente/TDF fallback and duplicated mononym. It does not validate legal identity,
decide provider acceptance of mononyms, impose a new naming rule, or complete the
pending structured buyer profile. Existing replay and attempt authority is unchanged; the reference-verification
extension below retains legacy payments. Provider validation and certification
remain outstanding.

Creation metadata is not required to query an existing payment. A removed MID,
TID, PSERV or USER_DATA2 must hide fresh checkout availability while preserving
the existing credential-based status query configuration. This does not permit
a new attempt, fallback, capture or paid state without the original verification
and immutable payment binding.

## Immutable cart projection

New Dataweb requests in every existing checkout domain read the ordered line
items from the canonical checkout, not the current catalogue or client-supplied
prices. The stored parent total and currency must match the amount being sent.
The shared projection sends each description, integer quantity and exact USD
unit price as `cart.items[n].name`, `.description`, `.quantity` and `.price`.
It retains line order and never divides a gross total into a rounded invented
unit price. Exact integer products and their sum must conserve the charged total;
empty lines, nonpositive amounts, overflow and unsupported currency are refused
before a new gateway request.

The documented name field excludes ampersands and is bounded to 255 characters;
control characters and blank descriptions are refused without echoing their
contents. Quantity is limited to the documented five-digit integer field and
money to ten whole decimal digits plus two cents. UTF-8 and literal plus/equals
characters survive form encoding without adding parameters. Only the Dataweb
projection is changed; merchant product names are never rewritten.

This first projection accepts canonical parents and lines whose stored subtotal
equals their total and whose adjustment columns are zero. Nonzero discount, tax or fee
adjustments require their own qualified economic projection and are refused;
they are never absorbed into a fictitious item. Zero adjustment columns in this
generic checkout schema do not establish a zero VAT rate. By default the renderer
does not emit `SHOPPER_VAL_BASE0`, `SHOPPER_VAL_BASEIMP` or `SHOPPER_VAL_IVA`,
because the authoritative fiscal classification is still pending. Only when the
owner declares these untaxed sales 0% VAT with
`DATAFAST_TAX_PROJECTION=untaxed_base0` does the reader add the guide's
mandatory breakdown: the whole amount as `SHOPPER_VAL_BASE0` and `0.00` for
`SHOPPER_VAL_BASEIMP` and `SHOPPER_VAL_IVA`. That projection is reachable only
after the parent and every line have proved zero tax, discount and fee, so a
taxed checkout is still refused rather than reported as base 0. Any other value
of the variable refuses new checkouts as a configuration error. This cart work
does not establish a complete certifiable Dataweb payload.

Persisted provider checkout reuse and existing payment status verification do
not read or require this new cart projection. Removing or changing an editable
catalogue product cannot change the saved cart. No new API, schema migration,
card-storage capability, merchant activation or retry authority is introduced.

Evidence consists of 21 local Hspec parameter and form-decoding cases, two
100-case properties and six behavior-changing source controls. Eight isolated
PostgreSQL cart cases exercise the actual canonical cart reader; eight additional
reference cases and six behavior-changing controls exercise the exact bound
reference verifier. Fixtures use six unchanged canonical table definitions; this is not a complete migration replay.
The existing real SQLite-backed public availability handler tests remove each
required metadata field and retain a usable status configuration. There is no provider sandbox,
3DS, browser-widget, certification, production-charge or all-domain refinement
claim. Provider outcome, concurrency and idempotency retain their existing
contracts; no new lifecycle model or activation authority is introduced.

The provider's public integration guide is
https://developers.datafast.com.ec/Index.aspx (metadata read 2026-10-29; cart
fields read 2026-11-10). TDF's private
onboarding email, attachments and issued credentials remain outside Git.
Merchant certification still requires applicable buyer/cart/tax fields and
credentialed qualification of the actual application; separate operator-held
laboratory evidence is not proof of application checkout readiness. Do not infer
tax allocation from a gross total or replace missing buyer data with fictitious
defaults.


## Phase-two buyer fields

Datafast's guide marks the phase-two customer, billing and shipping fields
mandatory and forbids placeholder values such as `SN`, `NA` or `0999999999`.
Every fresh Dataweb checkout in the seven creation paths therefore requires
buyer details in the request body (`buyer`, or `mcrDatafastBuyer` for the
marketplace cart). They are validated before any provider attempt is allocated;
a missing or invalid value is refused with HTTP 400 and a Spanish message that
does not echo the value. Reopening a saved checkout accepts `{}` and never needs
them. Nothing is persisted: the details are projected into the one gateway
request and discarded.

- `customer.identificationDocType` is `IDCARD`; the guide documents no other
  type, so passports are not accepted for Datafast.
- `customer.identificationDocId` is a cédula (nine or ten digits; a dropped
  leading zero is restored to ten) or the first ten digits of a 13-digit RUC.
- `customer.middleName` is sent only when the buyer supplies 2 to 50 characters.
- `customer.merchantCustomerId` is the first 16 hexadecimal characters of the
  SHA-256 of the trimmed, lower-cased buyer email: stable per buyer, never the
  raw address.
- `billing.street1` and `shipping.street1` carry the same 1–100 character
  address without control characters; `billing.country` and `shipping.country`
  are an ISO 3166-1 alpha-2 code, `EC` when omitted; `billing.postcode` is sent
  only when supplied (up to 10 letters, digits or hyphens).

The web checkout asks for these details in one shared dialog before starting a
Datafast payment. Sandbox evidence (eu-test.oppwa.com, phase-two credentials,
`testMode=EXTERNAL`, 2026-12-17) with the complete guide field set:
`TDFF2-20261217025014-8570` approved `000.100.112` and
`TDFF2-20261217025115-8570` declined `800.100.152` at a reserved amount. That
run used an operator laboratory page, not this application, and the gateway
also accepted checkout creation without these fields, so creation success is
not evidence of certification readiness.

## Per-attempt provider reference and legacy verification

Every fresh Dataweb checkout uses the UUID of its already persisted creation
attempt as `merchantTransactionId`. The shared request builder requires a
`PaymentAttemptReference`, rather than an untyped order identifier; marketplace
uses that same type and projection. Distinct saved attempts have distinct wire
references, and an exact attempt replay retains its UUID. The seven creation
paths are storefront services, studio bookings, courses, event tickets, Domo,
music and marketplace. This does not grant a new retry or a second POST after an
unknown provider outcome; existing attempt, intent, capability and resource
reuse rules remain authoritative.

Verification queries the exact saved provider checkout binding. Checkout,
environment, merchant account, creation operation, provider checkout ID, amount,
currency and the binding's domain order relationship must all match. The only
admitted wire references are that binding's creation-attempt UUID and its saved
domain-order identifier used by legacy requests. There is no fallback for an
unbound checkout or a different attempt, even if it belongs to the same order.
The two allowed formats deliberately support an incremental application rollout;
there is no claim that old rows record which wire format was sent.

The provider binding's `merchant_reference`, verified payment's order reference
and settlement reference remain the domain-order identity. Ledger and domain
settlement triggers continue to enforce that relationship. Payment ID, exact
amount/currency and server-fetched success checks remain mandatory. Services'
read-only reconciliation uses the same verifier. Existing widget reuse never
rewrites a binding or starts a new transaction. No SQL, schema, API or migration
manifest change is needed for this protocol reference.

Run `sh scripts/test-datafast-cart.sh` for all 16 compiled PostgreSQL reader
cases and `sh scripts/test-datafast-cart.sh --reference-controls` for the intended
reference verifier plus six source variants. Each variant must finish all eight
reference cases with no pending examples; mutants must produce assertion
failures, not compilation, fixture or SQL errors. Tests include a real second
attempt on the same order, absent bindings, independently corrupted attempt and
binding fields, provider response mismatches, legacy compatibility and read-only
replay without cart/configuration reads. These fixtures do not replace full
migration, domain-handler, provider sandbox or certification qualification.

A separate case in the existing provider runtime suite uses the fully migrated
schema. It runs the actual bound-reference verifier before the canonical payment
store, asserts the paid amount, one receipt and one posted payment journal, then
checks both reference formats and a rejected unrelated reference against an
unchanged financial snapshot. This qualifies the shared verifier-to-store
boundary, not all seven public handler or fulfillment paths.

## Transport-owned customer address

Every fresh Dataweb creation in all seven existing domains must obtain
`customer.ip` from transport context before allocating a payment attempt. The
private `DatafastClientRequest :>` Servant combinator observes the WAI socket
peer and all occurrences of the dedicated `X-TDF-Client-IP` header. Its
constructor is private; JSON, URL, authentication and browser inputs cannot
construct the peer. The compiled API declaration records an internal input only;
public paths, payloads, parameters and authorization do not change.

An untrusted public peer supplies its own address; forwarded headers are ignored,
including malformed values. `DATAFAST_TRUSTED_PROXY_IPS` is an optional bounded
list of at most sixteen exact numeric peer IPs (1024 characters), empty by
default. Only an explicitly listed peer may supply exactly one dedicated header.
Missing, duplicate, chained, invalid UTF-8, control-bearing, hostname, URL,
port-suffixed and scoped values are refused. No X-Forwarded-For, Forwarded,
CF-Connecting-IP, server-address or JSON fallback exists. Mapped IPv4 is
normalized consistently for trust and customer admission. The outbound shared
form emits exactly one canonical `customer.ip` parameter.

The customer-address filter conservatively rejects local/private, documentation,
multicast and selected reserved ranges. Native IPv6 is restricted to 2000::/3,
excluding the IETF 2001::/23 and documentation prefixes 2001:db8::/32 and
3fff::/20. This is a documented admission policy, not a complete IANA registry,
a route lookup, customer ownership proof or provider IPv6 certification. Policy
references: [IANA IPv4 special registry](https://www.iana.org/assignments/iana-ipv4-special-registry/)
and [IANA IPv6 special registry](https://www.iana.org/assignments/iana-ipv6-special-registry/).

The checked-in Caddy input overwrites the dedicated header with `{client_ip}`.
A future installation must identify the actual TCP peer and explicitly configure
that peer in the API. Never trust an entire container/private subnet or accept
an arbitrary browser header. If another CDN/proxy precedes Caddy, its trusted
upstream handling must first be configured and verified according to
[Caddy's client IP rules](https://caddyserver.com/docs/caddyfile/options#trusted-proxies).
This source change does not install configuration, rotate a container address,
change production environment variables or authorize a deployment.

Invalid or unavailable fresh-creation context returns a generic 503 without
storing a client address or allocating a provider attempt. Existing authorization,
merchant configuration, immutable checkout binding and capability gates remain.
Saved checkout reuse bypasses the new address/configuration preflight and keeps
its prior payment binding checks. Status and settlement do not collect a new
address. There is no new database column, IP logging or local retention.

`python3 scripts/verify-datafast-client-ip.py` executes the actual Servant/WAI
boundary in eleven cases plus a 100-case spoofing property and six
behavior-changing source controls. Controls must finish the test group and fail
an assertion; compilation failures and empty runs are not accepted. The native
`Dataweb client IP HTTP preflight` PostgreSQL group exercises the real storefront
route: pre-attempt refusal, lookup authorization, saved checkout reuse with
invalid proxy configuration, and a checkout published concurrently while
admission waits for its row lock. An independently unsendable synthetic cart prevents
provider HTTP even if an IP refusal regresses. This is one domain's execution
proof; the seven-route compiler declaration and shared builder types do not
establish seven-domain provider certification. Buyer identity, digital-delivery
address handling, authoritative taxes, production proxy installation and external
certification remain separate obligations.

Before requesting a fresh provider resource, every domain rechecks its saved
checkout after payment admission. An initial read exists only to determine
whether IP preflight is needed; it cannot authorize gateway creation from a
snapshot taken before a checkout-row lock wait. A newly published resource wins
over the earlier fresh-creation decision. A previously saved resource that is
no longer available yields a conflict and never becomes authority to create
without preflight. Existing replay and binding checks still run. The storefront
also reloads the current payable order state. Two direct helper cases cover
latest-resource preference and missing-cache refusal; the native concurrent
storefront case observes an actual PostgreSQL lock waiter and verifies the
published financial snapshot remains unchanged after reuse. This is a specific
observed interleaving, not a general exactly-once gateway or concurrency proof.

The existing ticket sales-gate runner retains its handler assertions with the
new internal argument obtained through an actual WAI/Servant transport probe.
It does not expose a constructor or synthesize a verified customer IP. Its
loopback peer has no forwarded assertion, so a fresh gateway request remains
unavailable regardless of inherited merchant configuration; closed-sales
refusals must still precede network preflight.

## Recovery from a saved checkout

The backend can poll the authenticated Dataweb transaction report for a saved
checkout after a restore. The global provider worker, the dedicated
`DATAFAST_RESTORE_RECOVERY_ENABLED` switch, the database recovery flag and the
qualified merchant account must all allow the query. Both process switches
default off. The report endpoint accepts the merchant transaction reference.
A result can include both a debit and its reversal. A unique, successful debit
must match the currency, amount and reference before settlement. A legacy
order reference also requires evidence of the original provider checkout.
See the [Datafast transaction query](https://developers.datafast.com.ec/index.aspx).

The worker persists claims per original binding and rechecks the claim, account
and binding after the remote call. Ticket settlement requires a live seat hold
and runs the canonical ledger writer and ticket issuer in the same transaction.
For course seats, service bookings and Domo deposits, the worker locks the live
hold and the existing database triggers apply the domain transition.
A confirmed sale with an unsupported fulfillment contract is recorded for
reconciliation. An ambiguous or incomplete report never issues a ticket.
The worker can discover only bindings present in the restored database.
