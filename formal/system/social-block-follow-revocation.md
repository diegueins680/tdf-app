# Canonical social block and follow revocation

Status: proposed implementation qualification, 2026-12-10.

The owner requested consistency between `social_v2_mutate`, `interaction_sever_follows`,
and fan-follow-based recommendations (PR #861 audit and December 8 follow-up).
This is a forward migration; it changes neither runtime flags nor historical migration bytes.

## State and transitions

Let P(a,b) be the canonical unordered pair of two distinct live accounts; B its
two independently owned block bits, C its two consent bits, F its two canonical
follow bits, R its revision, L_f the directed fan_follow relation, and L_p the
directed party_follow relation. Define E(a,b)={(a,b),(b,a)}.

For a fresh authorized, revision-matched block request that commits:

- Set the actor's B bit, retain the peer's B bit, set C=F=0.
- L_f'=L_f minus E(a,b), L_p'=L_p minus E(a,b).
- R'=R+1 exactly once; unrelated edges remain unchanged.
- Pair update, edge deletion, response and command receipt share one transaction.
  A failed transaction rolls back every effect.

Unblock clears only the actor's bit and does not recreate a removed edge.
Invalid, stale, unavailable or conflicting commands do not delete edges.
An identical request-key replay returns current state without replaying deletion.
An explicit later follow after unblock is distinct from a replay of an old block.

## Concurrency and recommendations

Existing ordered party and credential locks are held by social_v2_mutate and
the admitted FanEffects write transaction. The block additionally holds the
canonical pair lock. If a follow commits first, block deletes that edge; if
block commits first, social_v2_profile_eligible denies the later admitted follow.
These are properties of the read-committed, locked writer boundary, not arbitrary
direct owner SQL or a proof over every possible scheduler.

The existing recommendation queries read fan_follow, including the seed query
followedArtistsSql and followSignalsSql. The removed edge therefore stops
contributing as a live follow seed after commit. This change does not rewrite
historical play, favourite or RSVP signals, delete unrelated evidence, or force
regeneration of a materialized similarity snapshot. Independent read-side
authorization and historical stale-edge reconciliation remain open.

## Correspondence and acceptance

- SQL: tdf-hq/sql/2026-12-10_social_block_follow_revocation.sql delegates to the
  same interaction_sever_follows helper as interaction_block.
- Migration manifest retains the original migration and adds the forward repair.
- Full-schema PostgreSQL: social-block-follow-properties.sql covers stale
  revision, both directions, unrelated edges, current block eligibility,
  unblocking and stale request replay after a new explicit follow.
- scripts/interactions/test-concurrency.py exercises both observed lock orders
  with a synthetic SQL writer using the FanEffects lock/eligibility boundary.
- scripts/interactions/test-database.sh runs the regression in an isolated
  database; fixture replay must reapply the repair after older function definitions.

Acceptance requires fresh exact-candidate PostgreSQL execution, generated
specification indexes, independent review, and protected-main admission.
No production data repair, deployment, provider action, flag activation, full
HTTP recommendation test or proof of complete system conformance is claimed.
