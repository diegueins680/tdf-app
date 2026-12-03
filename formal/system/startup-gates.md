# Startup capability-gate policy (DEPLOY-STARTUP-001)

Reconstructed on 2026-10-12 from `buildSchemaVerificationSql` in
`scripts/lib/production-release.mjs` (the `revenue_feature_flag` assertions)
and `tdf-hq/production-entrypoint.sh`, which runs that verification after the
migration batch and before the server accepts traffic whenever
`AUTO_APPLY_PRODUCTION_MIGRATIONS` is true (the shipped image, Dockerfile and
`ops/hetzner/compose.production.yaml` default; the precheck requires it). With it false the container
starts with no verification at all. The requirement text
was read against the code, not the other way round.

## The policy as coded

Every rule reads `revenue_feature_flag` rows with `environment = 'production'`
and raises a fixed message; the verification never writes a flag.

| Flags | Accepted states | Fixed message |
| --- | --- | --- |
| `checkout.bank_transfer`, `checkout.cash`, `checkout.pos` | enabled | Manual settlement capability flags are missing or disabled |
| `commerce.marketplace_sales`, `commerce.marketplace_rentals` | enabled | Production marketplace sales and rentals capability gates must exist enabled |
| `commerce.service_bookings` | disabled | Production service booking capability gate must exist disabled |
| `commerce.courses` | enabled or disabled (AUTHORITY-100) | Production course checkout gate must exist |
| `commerce.course_recurring_billing` | disabled | Production course recurring billing gate must exist disabled |
| `checkout.paypal.webhooks`, `checkout.paypal.refunds`, `checkout.datafast.webhooks`, `checkout.datafast.refunds` | enabled or disabled (AUTHORITY-050) | Production provider capability gates must exist; PlaceToPay must remain staged |
| `checkout.payphone.notifications` | enabled or disabled (AUTHORITY-101) | same |
| `checkout.placetopay.webhooks` | disabled | same |

A missing row fails in every group. No other `revenue_feature_flag` row is
asserted at startup (the hetzner preparation observes more flags; it does not
gate startup). The verifier does assert other data toggles of the same
class, outside this table: `interaction_entity_kind` `artist_update` must be
disabled, `security_role_assignment_policy` `artist.invitation.artist` and
`classified_category` `artist-profile` must be active, the directory
artist-listing audit must report nothing, no suppressed imported directory
event may exist, catalog backfill runs must hold their expected statuses and
several tables must hold minimum active-row counts. Each blocks every later
start in the same way; they are listed here as hazards and are not swept by
this slice's test.

## What this means for operations (the restart hazard)

Enabling `commerce.service_bookings`,
`commerce.course_recurring_billing` or `checkout.placetopay.webhooks` in
production, or disabling any of the
manual-settlement or marketplace gates, does not affect the running API but
makes every later container start fail verification with the message above:
the class of the 2026-10-07 incident (AUTHORITY-050), when
`checkout.paypal.refunds` was enabled by product decision while the verifier
still required it disabled and production returned 502 at the first restart.
Such a decision must change the verifier (and this policy) in the same release
as the flag. The requirement's statement, which named only the provider gates,
is completed with the full asserted set (AUTHORITY-077); the code is unchanged.

2026-11-29 (AUTHORITY-100): the product owner decided to switch on course
payments in production. The single course rule was split: `commerce.courses`
must only exist (enabled or disabled, like the PayPal and Datafast gates), and
`commerce.course_recurring_billing`, which is not being switched on, must still
exist disabled. The verifier change ships first; the flag is enabled in the
release window after the deploy, so no start runs the old verifier against an
enabled course gate.

2026-12-02 (AUTHORITY-101): PayPhone approved TDF Records' production
notification callback on 2026-12-01 and `checkout.payphone.notifications` was
enabled in production before the verifier accepted it, so the next release's
migration check failed and the previous image was restored. The gate must now
only exist. It admits callbacks as triggers for an authoritative provider
query; it does not offer PayPhone at checkout, which `checkout.payphone` and
the provider account state govern. `checkout.placetopay.webhooks` stays
disabled.

## Evidence

- `scripts/__tests__/startup-gates-postgres.mjs` (CI step "Verify the startup
  capability-gate policy for every asserted flag state"): the real
  verification SQL run through psql on the migrated fixture, the approved
  baseline and the two joint extremes of the either-state gates accepted, then
  each of the fourteen flags alone in each of its three states (42 runs):
  every state accepted or rejected exactly as the table says, with the fixed
  message; the sweep restores the fixture's rows and checks, by comparing every
  production flag row before and after each run, that the verification wrote
  none.
- `formal/event-operations/StartupGates.tla` (+4 controls): one state; the
  policy copied per flag, guard by guard; `ApprovedStarts` (every approved
  configuration verifies) and `StartImpliesApproved` (a verifying configuration
  is approved) over all 3^14 = 4,782,969 assignments. Controls
  `StagedAccepted`, `MissingAccepted`, `EitherRejected` (a coarser stand-in for the pre-AUTHORITY-050
  verifier, which required the PayPal refund and Datafast gates disabled, and the
  pre-AUTHORITY-100 one, which required course checkout disabled) and `RequiredUnchecked` each fail on the named invariant.
- `scripts/__tests__/production-release.test.mjs` and
  `scripts/test-automatic-migrations-production-schema.sh` (unchanged):
  structure of the verification and its acceptance of the fixture.

## Bounds and ambiguities

- The policy is a conjunction of per-flag rules, so varying one flag at a
  time over an approved baseline is exhaustive for the runtime evidence; the
  model quantifies over all joint assignments.
- The model is a hand copy of the rules; the PostgreSQL sweep ties it to the
  SQL. Neither covers the verifier's other assertions (tables, triggers,
  functions), which the automatic-migrations rehearsal exercises.
- Production's actual flag states are not observable from the repository;
  the hazard list is a precondition for flag changes, not a statement about
  production.
