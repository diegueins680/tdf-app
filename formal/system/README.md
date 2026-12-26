# TDF authoritative specification and conformance

Status: active reconciliation on consolidated main, 2026-10-13. **System-wide
conformance and delivery are not yet established.** The prior audit remains in
[history-2026-09-20.md](history-2026-09-20.md), with its original limitations.
Historical green results are not current-candidate evidence.

- [audit-2026-10-31-phase1.md](audit-2026-10-31-phase1.md): phase-1 inventory of the system-wide formal audit (docs/prompts/formal-validation.md): measured baseline, P0 money/security coverage gaps, state-machine structure checks, preliminary findings and open owner questions. Measurement only; no conformance claim.

- [desktop-shell.md](desktop-shell.md): Electron shell boundary over the hosted TDF origin, one system playback session shared by release player and radio, reproducible installers with a fail-closed shell update channel (SYS-DESKTOP-001..003); Linux Electron and unit evidence, installed macOS/Windows acceptance pending.

- [artist-similarity.md](artist-similarity.md): multi-signal artist similarity for fan recommendations (follows, favourites, RSVPs, plays), a nightly stored relation and its per-request reference behind a flag that is off by default (COMMUNITY-ARTIST-SIMILARITY-001); Z3 proofs of exclusions and order on a pinned translation, Apalache inductive proof and TLC controls for the job model, PostgreSQL probe; refinement of the code to the model by review.
- [event-affinity.md](event-affinity.md): `GET /social-events/events?scope=for_you` returns the page of `all` ordered by the caller's affinity to the lineups, from own signals and the stored artist similarity, behind a flag that is off by default (EVT-AFFINITY-ORDER-001); Z3 proofs of evidence and order on a pinned translation, Apalache inductive proof and TLC control for hidden artists, QuickCheck of the pure core.
- [queue-continuation.md](queue-continuation.md): the web player continues an ended queue with tracks of the artists the fan recommendations return, in that order, behind a build flag that is off by default (MEDIA-MUSIC-CONTINUATION-001); Apalache inductive proof and TLC control for the planning model, seeded random tests of the TypeScript function; no backend or contract change.

- [event-organizer-assignment.md](event-organizer-assignment.md): events without an organizer are never taken by the first caller; single conditional assignment to a strict administrator, bounded model, three negative controls and PostgreSQL concurrency tests.

- [event-organizer-claim.md](event-organizer-claim.md): an event without an organizer is claimed with evidence, like an artist profile without an account; only a strict administrator other than the claimant approves, and approval assigns the claimant through the single conditional assignment (EVT-ORGANIZER-CLAIM-001); PostgreSQL tests, no model, owner confirmation of the limits pending.

- [event-planning-ux.md](event-planning-ux.md): explicit event clocks, standard ticket fee estimates and bounded poster retry/session checks; delegated management is specified separately below.

- [event-admin-delegation.md](event-admin-delegation.md): organizer-issued single-use links that make one account administrator of one event, what that administrator can and cannot do, and courtesy tickets (EVT-ADMIN-DELEGATION-001); PostgreSQL tests, no model, owner confirmation of the limits pending.
- [event-ticket-sale-approval.md](event-ticket-sale-approval.md): an event manager's request to sell paid tickets under fixed standard terms and its approval or decline by a strict administrator (EVT-TICKET-SALE-001); PostgreSQL tests, no model.
- [event-series.md](event-series.md): an event manager copies an event to later dates as one series of ordinary events, and the web creator's weekly, fortnightly or monthly dates (EVT-SERIES-001); PostgreSQL and Jest tests, no model.
- [event-incentive-vouchers.md](event-incentive-vouchers.md): an event's campaign gives a verified account one single-use QR voucher per completed action (account, follow, moment) and the event team redeems it once inside the campaign's window (EVT-INCENTIVE-001); PostgreSQL and Jest tests, no model.

- [function-contracts.md](function-contracts.md): twenty-two function-level requirements (three authorization predicates, capture and refund arithmetic, recovery window arithmetic, lesson interval overlap, music numeric wire range, deposit policy, Domo cancellation refund, cart subtotal, payment authorization and void, artist tip platform fee, marketplace agreement processing fee, marketplace agreement payment split, marketplace agreement commission due, marketplace agreement frozen amounts, classified slot accounting, negotiation counter-offer rounds, offer amount admission, agreement completion and cancellation, negotiation turn) that the report marks PROVEN when their complete solver obligation set replays; parents and release decision unchanged.
- [assurance-report.md](assurance-report.md): generated four-state proof matrix, replayable source-derived SMT evidence (including payment-validator preconditions) and explicit blocked release decision.
- [receipt-admission.md](receipt-admission.md): source-bound consumer replay for every SMT suite, false-proof/refutation controls and an auditable synthetic counterexample.

- [auth-predicates.md](auth-predicates.md): three conditional authorization predicate contracts, cardinality lemmas, source mutation controls and explicit endpoint/refinement exclusions.
- [recovery-expiry-arithmetic.md](recovery-expiry-arithmetic.md): four conditional full-width recovery-time contracts, PostgreSQL correspondence, overflow refusal and finite database boundary probes.

- [fan-club-read-recovery.md](fan-club-read-recovery.md): distinguish read failures from confirmed missing clubs, retain artist/deep-link context and gate dependent content reads.

- [follow-response-recovery.md](follow-response-recovery.md): reconcile ambiguous follow/unfollow responses with current account-scoped server truth and no automatic write replay.

- [campaign-server.md](campaign-server.md): scoped multiuser campaign authority, durable execution, real-media drafts and explicit external provider/backup limitations.
- [tu-escena-conectada-offer.md](tu-escena-conectada-offer.md): what the Tu Escena Conectada campaign offers each segment, how invitations are sent and answered, and what is charged; bounded models and code checks in `formal/campaign/`.

## Executable gates

- [event-watch-service-auth.md](event-watch-service-auth.md): isolated short-lived
  service credentials, revocation and bounded event ingestion; runtime release
  obligations remain explicit.

These checks make drift fail CI; run them before changing a mapped surface.

| Gate | Enforces |
|---|---|
| `scripts/specification-inventory.py`, `scripts/specification-conformance.py` | Source discovery, requirement register and traceability are valid and regenerate from the candidate source; the two outputs are not committed |
| `scripts/check-new-specification-surfaces.py --base SHA` | Every changed material file maps to a requirement |
| `node scripts/inspect-compiled-api.mjs` (CI, after build) | Served Servant routes equal `compiled-api-surface.json` |
| `scripts/check-public-routes.py` | Every unauthenticated compiled route has a reviewed boundary (AUTH-PUBLIC-001) |
| `scripts/check-state-machines.py --database-url URL` (CI, migrated PG17) | Declared lifecycle states and SQL transitions equal the migrated schema (SYS-STATE-001) |
| `node scripts/check-generated-api.mjs` | Generated web/Mobile clients equal the OpenAPI contract |
| `npm run verify:formal`, `scripts/verify-system-evidence.mjs` | Bounded TLA+/PlusCal/Alloy models and their negative controls |

## Canonical package

- [uri-decoder.md](uri-decoder.md): patched Mobile decoder, actual CommonJS
  consumer compatibility, negative controls and corrected reachability scope.

- [event report link access](../../docs/events/report-link-access.md): server-only provisional closeout, capability checks, revocation and private response handling.

- [payment-intent-expiry.md](payment-intent-expiry.md): database-time admission
  after checkout locking, actual PostgreSQL lock-wait counterexamples, three
  compiled source controls and a bounded model with four negative configurations.

- [music-loudness-check.md](music-loudness-check.md): advisory loudness and
  true-peak check of delivered masters, bound to one file; two inductive
  proofs on models, a solver obligation for the decision and their limits.
- [music-money-wire.md](music-money-wire.md): exact Int64 transport, confirmed
  purchase price, source-bound numeric SMT obligation and compatible clients.
- [music-test-entrypoint.md](music-test-entrypoint.md): canonical execution of
  four music unit groups, with required nonempty probes.

- [music-purchase-replay.md](music-purchase-replay.md): buyer/request-bound purchase
  replay, concurrent reservation, conflict semantics and bounded negative controls.
- [backend-version.md](backend-version.md): fresh compiled metadata through restored Stack/GHC caches, actual two-build regression and independent cache-layer controls.
- [alloy-negative-controls.md](alloy-negative-controls.md): assertion-preserving
  mutations, named counterexample admission and retained bounded solver evidence.

- [public-knowledge-retrieval.md](public-knowledge-retrieval.md): current public
  metadata admission, colliding private index identities and bounded read/delete
  interleavings with four negative controls.

- [physical-recovery.md](physical-recovery.md): verified cold PG17 copy startup, isolated configuration and explicit coordinated-recovery exclusions.

- [recovery-envelope.md](recovery-envelope.md): sealed executable encryption/decryption and explicit off-host recovery obligations.

- [recovery-files.md](recovery-files.md): private content/metadata replay and remaining coordinated bundle obligations.

- [isolated-canary.md](isolated-canary.md): candidate startup/identity/failure-recovery on a disconnected disposable restore, with explicit deployment exclusions.

- [readiness.md](readiness.md): fresh database probe, fixed unavailable responses and cancellation/deadline controls.

- [meta-redelivery.md](meta-redelivery.md): a repeated or backfilled Instagram or Facebook message keeps its stored text, deletion and reply state; bounded model, three negative controls and PostgreSQL tests.
- [logical-backup.md](logical-backup.md): scheduled archive source admission, private completion evidence and explicit recovery exclusions.

- [mobile-query-isolation.md](mobile-query-isolation.md): shipped Mobile per-occurrence query cache isolation and actual-screen late-response regression.

- [session-query-isolation.md](session-query-isolation.md): web account-switch cache isolation, request epochs and bounded negative controls.

- [drive-replay.md](drive-replay.md): actor/request-bound Drive retry admission and provider concurrency exclusions.

- [meta-webhook-admission.md](meta-webhook-admission.md): fail-closed key configuration and exact-body authentication for all supported aliases.

- [webhook-log-privacy.md](webhook-log-privacy.md): private provider payload exclusion from operational receipt logs.

- [catalog-reorder.md](catalog-reorder.md): atomic administrative reordering, revision conflicts and bounded negative controls.

- [ddex-validation.md](ddex-validation.md): canonical validation, atomic failure, shipped Mobile reference compatibility and explicit unavailable responses.
- [api-availability.json](api-availability.json): explicit local-only API deferrals; the compiled gate rejects unexpected mounting or missing undeferred declarations.
- [requirements.json](requirements.json): stable normative obligations, contracts,
  actors, guards, effects, failure/recovery boundaries, implementation, tests,
  models, confidence and unresolved questions. Historical status is separate.
- `inventory.json` (generated, not committed; `python3 scripts/specification-inventory.py`): source discovery, candidate clauses,
  model configurations, exact Mobile pin and implementation fingerprints.
  Discovery does not make a clause an approved product requirement.
- `traceability.json` (generated, not committed; `python3 scripts/specification-conformance.py`, after the inventory): bidirectional mappings,
  unmapped implementation, untested requirements, critical formal gaps, domain
  state machines, resolved OpenAPI operations and feature capability predicates.
- [authority-decisions.json](authority-decisions.json): competing sources and their
  explicit resolution. [research.json](research.json) records primary sources,
  applicability and adoption rationale separately from verification evidence.
- [state-machine-correspondence.md](state-machine-correspondence.md) and [state-machine-bindings.json](state-machine-bindings.json):
  declared lifecycle states and SQL transitions checked against the migrated schema (SYS-STATE-001).
- [public-route-admission.md](public-route-admission.md) and [public-routes.json](public-routes.json):
  reviewed boundary for every unauthenticated compiled route (AUTH-PUBLIC-001).
- [operations-inbound-capture.md](operations-inbound-capture.md): inbound messages stored by the application reach Operations once; trigger direction repair, bounded model, three negative controls and PostgreSQL tests.
- [cors-boundary.md](cors-boundary.md): credentialed production browser origins,
  startup guards, runtime mutation controls and coordinated configuration rollout.
- [dependency-security.md](dependency-security.md): known-version regression floors, scan evidence and unresolved runtime/build-tool exposure.
- [deletion-workflow.md](deletion-workflow.md): private operator request ledger, deadline/evidence guards and explicit production fulfillment gaps.
- [streaming-admission.md](streaming-admission.md): native creation unavailable, legacy credential containment and Mobile remote failure semantics.
- [routed-read-boundaries.md](routed-read-boundaries.md): radio presence authentication and separate public/managed trial subject visibility.
- [compiled-api-boundary.md](compiled-api-boundary.md): compiler-derived route discovery, OpenAPI correspondence and unresolved handler/codec boundaries.
- [private-upload-persistence.md](private-upload-persistence.md): private attachment mount admission, legacy-file preservation and remaining coordinated recovery obligations.
- [whatsapp-redelivery.md](whatsapp-redelivery.md): a redelivered WhatsApp message changes nothing and is not answered again; opt-out stored and applied in one transaction; bounded model, four negative controls and PostgreSQL tests.
- [ticket-invoice-worker.md](ticket-invoice-worker.md): tax document submission worker rules, bounded model, four negative controls, PostgreSQL worker tests and the uncertain/rejected recovery gaps.
- [music-ddex-export.md](music-ddex-export.md): DDEX export/job lifecycle under worker leases, two gates, valid and failed finality, queued-only replay repair, bounded model with five controls and the fixed failure report.
- [whatsapp-consent.md](whatsapp-consent.md): double opt-in request, reply, withdrawal and undelivered-request rules with a bounded model, eight negative controls and PostgreSQL concurrency checks; confirmation-notice timestamps and real-backend checks (AUTHORITY-074).
- [migration-correspondence.md](migration-correspondence.md): production migration batch and release preparation: atomic ledger rows, fail-closed lock refusal (AUTHORITY-075), checksum drift, unknown rows and holes, bounded negative controls.

- [startup-gates.md](startup-gates.md): the capability-gate policy of the startup verifier, every asserted flag in every state against the real SQL, the restart-hazard list (AUTHORITY-077), exhaustive one-state model with controls.
- [operations-worker-tick.md](operations-worker-tick.md): Operations worker maintenance tick: poisoned outbox rows fail alone with attempts, backoff and dead letter (AUTHORITY-076), bounded negative controls.
- [access-grant.md](access-grant.md): reviewed access-request decisions, self-service correction (AUTHORITY-054), invitation-link claims, expiry repair and bounded negative controls.
- [messaging.md](messaging.md): current-session/consent authority, rejected mutation rollback, bounded model and delivery/idempotency exclusions.
- Domain contracts retain their existing source locations. This index references
  them instead of maintaining another handwritten copy of their transitions.
- [worker-completion.md](worker-completion.md): artist worker failure evidence, canonical target and scoped bounded completion checks.
- [interaction-write-budget.md](interaction-write-budget.md): the per-account interaction write charge survives every outcome of the write, including database errors; bounded model, four negative controls and PostgreSQL tests.
- [music-purchase-entitlement.md](music-purchase-entitlement.md): music order payment record, single entitlement, download limit and request replay window; bounded model, six negative controls and PostgreSQL tests.
- [music-payment-outcome.md](music-payment-outcome.md): separate money and fulfillment outcomes, locked failed-retry quarantine, closed-order reconciliation, SQL mutations and a bounded outcome model; provider recovery and activation remain open.
- [manual-bank-transfer.md](manual-bank-transfer.md): staff-verified ticket transfer review on the production schema, approval and ticket issuance in one transaction, bounded model with eight mutation controls and explicit bank exclusions.
- [feed-affinity-ranking.md](feed-affinity-ranking.md): personal hot order of the fan-club feed behind `FAN_FEED_AFFINITY_ENABLED` (`COMMUNITY-FEED-AFFINITY-001`). Permutation, exclusion, refinement of the previous order, determinism and a displacement bound are proved on a small model by an Apalache inductive invariant and over exact arithmetic by Z3, with bounded TLC runs and negative controls; the Haskell sort, `Double` arithmetic, SQL and handler wiring are tested, not proved.
- [social-discover-affinity.md](social-discover-affinity.md): people the actor reacted or replied to lead `GET /social/v2/discover`, at most half a page, behind `SOCIAL_DISCOVER_AFFINITY_ENABLED` (`SOCIAL-DISCOVER-AFFINITY-001`). Same candidates, previous order as fallback, own usable evidence only and the displacement bound are proved on a small model by an Apalache inductive invariant and the order key and units by Z3, with bounded TLC runs and negative controls; the SQL is tested on PostgreSQL against the previous function.
- [payment-retry.md](payment-retry.md): serialized retry admission, immutable evidence, bounded mutation controls and retirement of the conflicting non-runtime checkout table.
- [operations-failure-replay.md](operations-failure-replay.md): a manager's retry of a dead-lettered Operations projection re-queues it; the failure follows the projection to resolved or back to dead letter.
- [ticket-manual-review.md](ticket-manual-review.md): staff review of a ticket bank transfer keeps its row locks to commit; bounded model, three negative controls and PostgreSQL race tests.
- [index-declarations.md](index-declarations.md): nine uniqueness constraints created from index declarations become plain indexes; bounded model, three negative controls and PostgreSQL tests.
- [directory-semantic-search.md](directory-semantic-search.md): embedding similarity in the semantic term of directory search behind a default-off flag; ranking envelope proved with Z3, index interleavings with an Apalache inductive invariant, bounded model with four negative controls and PostgreSQL tests.
- [payment-arithmetic.md](payment-arithmetic.md), [legacy-escrow.md](legacy-escrow.md)
- [ledger-posting.md](ledger-posting.md): commerce ledger posting rules in PostgreSQL (SYS-MONEY-003)
- [ledger-header.md](ledger-header.md): immutable posted source/audit headers,
  stale-writer SQL schedules, startup drift checks and a bounded two-writer model.
- [ledger-namespace.md](ledger-namespace.md): trusted relation lookup for ledger
  guards, non-owner shadowing counterexamples and explicit privilege assumptions.
  and [identity-recovery.md](identity-recovery.md) define narrow verification
  boundaries. `formal/event-operations` and `formal/social` retain scoped
  TLA+/PlusCal/Alloy models and negative controls.

- [profile-editing-baseline.md](profile-editing-baseline.md): fan and artist edits require an owned successful profile read, isolate account generations and preserve dirty drafts through background reads.

- [provider-domain-binding.md](provider-domain-binding.md): exact durable PlaceToPay/PayPhone admission across the four checkout domains, full-schema fixtures and PostgreSQL controls.

## Authority and conflict resolution

1. Explicit approved product decisions, with their activation scope and recorded
   supersession, govern intended behavior. The current user instruction authorizes
   this audit, repairs, review, merge and eligible deployment; it does not activate
   experimental providers or authorize verification charges.
2. Applicable accepted ADRs and approved domain contracts refine that intent. A
   later source supersedes an earlier one only when its scope and decision actually
   conflict; a newer date or the word “canonical” alone is insufficient.
3. API, data and formal contracts specify boundaries under those decisions. A
   passing formal model cannot override a product requirement. Refinement from
   model to implementation is a separate obligation.
4. Implementation and tests establish observed behavior and executable evidence.
   They do not turn a bug into product policy. Source hashes establish freshness,
   not correctness or independent approval.
5. General documentation is explanatory. `specs.yaml` is historical v1 discovery
   material, not the current deployment, pricing, identity or platform contract.
   Dated audit receipts describe their recorded revision only.

Conflicts lacking an applicable decision remain `SPECIFICATION AMBIGUITY` or
`PARTIAL`. Do not silently choose whichever source is easiest to satisfy. Full
paths identify ADRs: the two historical ADR-0105 filenames are distinct decisions.

## Current audit checkpoint

The October13 isolated audit starts at root
`75f1a7ce85cdbf062b13b31e7f79d9efa62ed290`, with exact pinned Mobile gitlink
`67ee1afac203741aac5771d130a18498c4d4835a`. Fresh read-only inspection observed
backend `7ab344400d0878838b9b12742ca4cc5cd7f38f94` (`0.1.0.0`), 188 applied
migrations and 14 pending in the candidate manifest. The public web entry bundle
embeds the root baseline SHA. These observations are dated evidence, not a claim
that later production or main remains unchanged.

[The baseline package](evidence/2026-10-13-consolidated-baseline/baseline.json)
binds source hashes, the exact Mobile revision, current branch protection, runtime
flags and the read-only migration plan. Inventory and generated-client freshness
checks passed. The existing register contains 116 requirements, all PARTIAL;
discovery contains 430 candidate clauses. It lists 1,715 unmapped material surfaces,
one untested registered requirement and 58 critical requirements without formal
model mappings. These counts describe coverage debt, not implementation verdicts.
The current release plan rejects execution; guarded routine deployment remains an
open obligation. The following checkpoints are historical provenance only.

## Historical reconciliation checkpoints

The clean isolated branch starts at root `b07f67c3ebe2022d5f70e94578944b6401616696`
and Mobile `ede1f2a0ccf75f3794c7892f291e1751b279d19e`. The shared dirty checkout
was not used as the candidate. Read-only baseline and source hashes are in
[evidence/2026-10-04-baseline/baseline.json](evidence/2026-10-04-baseline/baseline.json).

The user initially chose on 2026-10-04 to retain the shipped Mobile lineage.
Mobile `main` at `d2fd9399126e3b456c310497fb7d9edba09f981d` contains additional
payment flows/contracts absent from this root baseline. Compatible Mobile fixes
were restricted to that shipped pin at this checkpoint. The subsequent explicit
decision below supersedes that restriction for the newly shipped revision only.

During reconciliation, root main advanced to
`fdac8e76523befee1603f49f6c7cf7d00762931b` through payment consolidation PR #414.
That checkpoint preserved the original Mobile lineage and combined all166 main
migrations with three audit migrations, for169 entries. Its generated API types
alone did not establish native payment-flow parity. Earlier receipts remain
evidence for their recorded trees, not later combined candidates.

Root main then advanced through PR#479 to
`5efd7ff31d55c1eb5b66b2f7710ea4ef87328727`, shipping Mobile
`147ec8bc4ad4150eaab1ad410aa1803822075697`. The product owner explicitly chose
**Use newly shipped Mobile pin**. The audit preserves that consolidated root and
Mobile lineage, including its already shipped tester/payment functionality; it
does not import unrelated later Mobile-main work. The compatibility revision
`ff10746207ba5b57428560db64fb255d7417a481` descends from147ec8bc and carries
the reviewed dependency, feature-registry and generated API repairs. These
ancestry facts do not establish every native payment workflow's conformance.
The additive booking-calendar repair brought that checkpoint to170 entries.
The subsequent DDEX legacy-nullability compatibility repair adds entry171.
AUTHORITY-020 records this baseline supersession; the original starting SHA
and its evidence remain unchanged.

The next consolidated checkpoint is root
`259148d2af3b511dd7d011534e024014c90dfb15` (PR#481). It updates Mobile
distribution evidence while retaining the same147ec8bc shipped gitlink. Those
changes are preserved in this audit; distribution receipts do not establish
application conformance.

Root main subsequently advanced through PR#480 to
`b06a4d3926e03a0b72a23732e454a33c72eb9705`, retaining shipped Mobile147ec8bc.
The consolidated audit preserves its atomic ticket admission/transfer and QR
changes. Its two additive SQL entries combine with the audit's171-entry manifest
for173 entries, preserving each branch's relative order, original introduction
commits and SQL bytes. EVT-TICKET-001 maps the newly shipped boundary. Current
combined checks and migration rehearsal must be rerun; earlier171-entry receipts
are historical. The compatible Mobile119e1e2 descends from the approved shipped
lineage and includes the API, session-cache and remote-broadcast-failure repairs.

The frontend observation at the fdac8e checkpoint identified that root SHA; it
is historical observation, not a claim about the latest frontend deployment.
Public `/version` and
container inspection independently identify production backend
`645f56fcc44f81609fbfd0e03d683b40376ce77a`, version `0.1.0.0`, on Hetzner.
PostgreSQL is 17.8 on the verified `tdf_production_postgres_data` volume.
There are 159 applied migrations versus 160 in the starting manifest; the unapplied
entry is `2026-10-03_discovery_ownership_metadata_boundary`. Recorded checksums
match expanded SQL or an explicitly accepted compatible checksum. Raw-file hashes
must not replace the release runner's include-expanded checksums.

Runtime boolean environment flags are retained in the baseline. Absent variables
and database-managed capabilities still require effective-default and database
verification; this is not a complete feature-enablement claim. No production write,
provider activation or financial transaction was performed for this baseline.

GitHub requires `quality`, `api-contracts`, `production-migrations`, a current
approving review, an up-to-date base and resolved conversations. Admin enforcement
is active. Agent review does not substitute for the required GitHub approval.
No bypass is part of this audit.

## Product and implementation boundaries

TDF includes Haskell/Servant/PostgreSQL, React web and the exact pinned Expo Mobile
repository. Cloudflare preview functions and operational jobs are source-inventoried.
Optional `streaming` and `tidal-agent` deployment status still needs verification.

The [identity lifecycle contract](identity-lifecycle.md) governs anonymous artist
claim denial and atomic credential/session transitions, with two bounded models
and six negative controls. Current runtime and deployment evidence remains required.

Identity is a principal acting as a Party; Party, artist-profile and domain-resource
IDs are distinct. The generated capability predicates are UI discovery policy,
**not backend authorization**. Ownership, scoped grants, RACI, bilateral consent,
session revocation and strict-admin checks need endpoint-level denial evidence.

Money uses currency-qualified integer minor units. Capture, refund, fulfillment,
custody, settlement and payout are separate facts. Server-verifiable evidence and
immutable commercial bindings govern financial transitions. Browser returns are
not payment evidence. Existing source-derived SMT checks cover a narrow Int64
boundary, not every provider, SQL transaction or money path.

Pinned Mobile uses in-memory query caching and disables automatic mutation retry.
Its booking adapter awaits an HTTP result. No durable offline booking queue was
found in that inspected path. Offline booking success must not be advertised.
Local preferences and experiment persistence are not booking acceptance guarantees.

Private-asset ADR requirements, current local-volume media, Google Drive adapters,
privacy/consent and deletion need per-content reconciliation. Do not claim universal
private storage, durable deletion or decentralized ownership from one adapter.

Production is currently Hetzner; the checked-in Fly release command is not
necessarily the current production procedure. `ops/hetzner` contains portable and
cutover configuration. Routine releases must preserve provenance, migration
history, identity recovery floors, database ownership and verified backups.
Canonical routine-release correspondence remains a delivery obligation; never
release to a historical host to obtain a green receipt.

## Published product promises

The discovery inventory includes every shipped HTML page under `tdf-hq-ui/public`,
including privacy, deletion, account terms and Mobile support pages. Their source
hashes are material implementation fingerprints and changes enter CI admission.
Public availability is provenance, not proof of product approval or fulfillment.
The social-message deletion page promises completion within30days; the Mobile
page describes identity verification, a30day target and retention exceptions.
No pre-existing operational deletion runbook or completion ledger was found.
The owner directed creation; the canonical deletion-workflow contract now provides
a guarded private ledger and operator runbook. Production fulfillment remains unverified. Do not replace those
commitments merely to match absent automation, or infer completed deletion from
a signed webhook/tombstone. Per-content execution, exceptions, backups and
operator evidence remain unresolved. Static text is indexed as a source, not
automatically promoted into verified requirement clauses.

## Authored domain requirement declarations

The discovery inventory additionally indexes explicitly identified Markdown-table
clauses from domain contracts. Authored IDs such as `TC01`, `FH-01` and `PROFILE-01`
remain in `declaredId`; a source-qualified discovery ID remains stable across
wording and line-number edits. Source hashes, line locations, original columns and
every repeated declaration are retained. Different statements under one source ID
are surfaced for reconciliation, not overwritten or automatically called a logical
contradiction. Fenced examples, test-result tables and requirement ranges are not
new declarations. Archived documents remain historical.

These are **unreviewed source declarations**, separate from the explicitly
reviewed cross-system requirement register. Their neighboring implementation/test claims
are provenance, not current-head evidence. Extraction does not promote historical
status, roadmap scope or a claimed PASS to current authority. Inline prose, implicit
code rules and semantic reconciliation remain open; this index is not exhaustive.

## Reproduction

```sh
git submodule update --init --checkout --recursive
python3 -m pip install -r formal/system/requirements-verification.txt
python3 scripts/specification-inventory.py
python3 scripts/specification-conformance.py
python3 scripts/specification-inventory.py
python3 scripts/specification-conformance.py
PYTHONDONTWRITEBYTECODE=1 python3 scripts/test-specification-inventory.py
PYTHONDONTWRITEBYTECODE=1 python3 scripts/test-specification-conformance.py
npm run generate:api
node scripts/check-generated-api.mjs
node --test scripts/__tests__/generated-api-conformance.test.mjs
```

Mobile is mandatory. Client checks compare committed bytes inside each repository
and reject a wrong checkout, including staged generated drift. Source changes
require reviewed regeneration. Formal CI checks both inventories on every PR/main.

Use pinned Java/TLC/Alloy from `formal/event-operations/README.md`:

```sh
node scripts/verify-system-evidence.mjs --output /tmp/NEW-UNUSED-RUN-DIRECTORY
python3 scripts/verify-payment-arithmetic.py
python3 scripts/test-payment-arithmetic-verifier.py
```

Bind logs to command, full revision, source/tool hashes, exit status and negative
controls. Revalidate after source edits. Never admit timeout, incomplete execution,
stale fingerprints or handwritten PASS assertions. Bounded safety/liveness applies
only under each model's stated bounds, fairness, assumptions and exclusions.
Whole-system refinement remains open.

Studio booking scope, resource projection, bounded models and remaining exclusions: [bookings.md](bookings.md).

## Admission of changed implementation surfaces

CI runs `python3 scripts/check-new-specification-surfaces.py --base <full-base-SHA>`
on immutable Git trees. Every added, modified or type-changed material implementation or test file
must have a source fingerprint and a bidirectional relationship to the canonical
requirement register. Renames are evaluated as additions; changes to the Mobile
pin are compared inside the actual repository between both committed gitlinks.
Missing Mobile history, a mismatched checkout, symlink source, missing mapping or
stale source hash fails admission. Unit and real temporary-Git controls exercise
omission, forged mappings, rename bypass and wrong Mobile checkout rejection.

This gate stops new orphan files and edits to existing orphan files. Unchanged
unmapped debt remains listed in traceability. The gate does not establish semantic
correctness of a plausible mapping or replace implementation review. Deleted
paths remain subject to the inventory and requirement orphan checks.
[fixture-routing.md](fixture-routing.md) records the separate test database routing
boundary and the ownership guarantees it does not provide.

Operations transactional command, approval and worker boundaries: [operations-command-boundary.md](operations-command-boundary.md).

Operations projection, read and auxiliary command authority: [operations-projection-boundary.md](operations-projection-boundary.md).

The next consolidated main is `9abd8551b` (PR#482), shipping Mobile `23948ec5`.
Its approved ticket-order limit and immutable policy-history repairs are retained;
the compatible Mobile merge also retains reviewed shipped release `925952571c`.
The combined manifest contains the175 parent entries unchanged, plus the scoped
Operations projection compatibility migration. Current combined rehearsal is
required; the previous173-entry receipt is historical evidence only.

The consolidated confirmation audit also includes shipped main `cae7a54f3c9a712837e71186b0a6bf564c13180d` and its default-disabled notification worker (`NOTIF-TICKET-001`). Its historical SQL remains immutable; an additive migration repairs lease completion after lock waits. `SYS-CI-001` maps inherited pinned Mobile CI selection and conditional synthetic evidence. These source additions require fresh combined validation and production migration rehearsal.

## Metadata and analytics consolidation

Main182fe6a2ae12ac99cdcf651c23bbfa3a09a09d13 (PR487) is retained by normal
merge. Its analytics serializer and transactional ticket-page response boundaries
are mapped as PRIV-ANALYTICS-001 and EVT-PRESENTATION-001; their existing domain
contracts remain at `docs/analytics.md` and `docs/events/ticket-page-metadata.md`.
This checkpoint does not change the current shipped root Mobile23948ec5 baseline
or the compatible audite7cb33eb source. Later Mobile-main merges are not silently
substituted for a shipped root gitlink.

Main7b801dedb97f034355d4ddfe8f69762a0632a021 (PR485) subsequently merged
the scheme-like campaign-label correction. It is retained by normal merge;
PRIV-ANALYTICS-001 keeps the same serializer boundary and mapped regression suite.

Invoice receipt authority and bounded verification scope: [invoice-receipts.md](invoice-receipts.md) (`PAY-INVOICE-001`). The additive migration rejects incompatible historical receipts; no automatic financial-evidence rewrite is permitted.

Independent cross-solver and CPC certificate checking, its all sixteen formula obligations
and their source/refinement limitations:
[proof-certificates.md](proof-certificates.md). These results never discharge
complete implementation or refinement obligations.

The [release intent journal](release-journal.md) orders durable operations and rejects
uncertain replay. Separate append-only terminal succession preserves its global
lock and historical evidence; current-effect admission and deployment remain
coordinator obligations. It remains a library, not a guarded production executor.

Catalog refresh must preserve historical retirement records and their original review evidence. `scripts/build-catalog-decisions.mjs` recomputes discovery counters while retaining reconciliation provenance. Source-specific decisions that require preservation use an explicit successor review method with hash-verified immutable ancestor references, so a deterministic-policy refresh cannot silently replace their priority or rationale. This is review-provenance preservation, not new product or release authority; `SYS-TRACE-001` maps its regression check.

Event-memory source moderation: [contract and verification limits](event-memory-moderation.md).

- [content-storage.md](content-storage.md): explicit storage authority, five-GB reservations, recovery and open production obligations (MEDIA-STORAGE-001).
