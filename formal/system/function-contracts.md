# Proven function contracts

Authority: AUTHORITY-103 (owner request of 2026-12-22 to choose the easiest
specifications to prove and prove them). `SYS-VERIFY-002` owns the reporting rule.

## What this adds

Until this change the assurance report could prove solver obligations but never a
requirement: every registered requirement spans handlers, storage and clients, and
no proof covers that much. The eight requirements below are different in kind. Each
is the contract of one pure function or guard expression, and the source-derived
solver obligations that already ran on every change cover that contract
completely, for every input in the declared domain.

| Requirement | Function or expression | Obligations that discharge it | Parent (stays UNPROVEN) |
|---|---|---|---|
| AUTH-PREDICATE-STRICT-ADMIN-001 | `TDF.Auth.hasStrictAdminAccess` | `strict-admin` | AUTH-ARTIST-INVITE-001 |
| AUTH-PREDICATE-MODULE-ACCESS-001 | `TDF.Auth.hasModuleAccess` | `module-access` | AUTH-REGISTRY-001 |
| AUTH-PREDICATE-INGESTION-GUARD-001 | guard of `recordsIngestionServer.requireAdmin` | `ingestion-admission` | AUTH-REGISTRY-001 |
| PAY-ARITHMETIC-CAPTURE-001 | guards and count update of `TDF.Commerce.StateMachine.capture` | `safety`, `admission`, `caller-precondition` | SYS-MONEY-001 |
| PAY-ARITHMETIC-REFUND-001 | guards and count update of `TDF.Commerce.StateMachine.refund` | `safety`, `admission`, `caller-precondition` | SYS-MONEY-002 |
| ID-RECOVERY-WINDOW-ARITHMETIC-001 | `TDF.ServerAuth.recoveryWindowValid`, the issuance expiry expression and the `auth_recovery_time_window` CHECK text | `window-equivalence`, `schema-correspondence`, `issuance-admission`, `issuance-exact` | ID-SESSION-003 |
| SCHOOL-SLOT-OVERLAP-PREDICATE-001 | `TDF.Trials.SlotSuggestions.overlaps` | `overlap-equivalence`, `overlap-symmetry` | SCHOOL-SLOT-SUGGESTION-001 |
| PAY-MUSIC-NUMERIC-WIRE-001 | guard of `TDF.MusicRelease.Money.musicMinorUnitsJSON` and the BETWEEN condition of `public.music_minor_units_json` | `numeric-exact`, `sql-agreement` | PAY-MUSIC-MONEY-WIRE-001 |

For the first six, the exact formulas, input domains, translations and controls
are unchanged and remain in [auth-predicates.md](auth-predicates.md),
[payment-arithmetic.md](payment-arithmetic.md) and
[recovery-expiry-arithmetic.md](recovery-expiry-arithmetic.md). The last two have
their own suites, described below. No axiom, application behavior or business rule
is introduced: each contract restates a rule its parent requirement already carries.

## Interval overlap — SCHOOL-SLOT-OVERLAP-PREDICATE-001

Contract [interval-overlap.json](interval-overlap.json), producer
`scripts/verify-interval-overlap.py`. The single defining expression of `overlaps`
is read from the pinned `SlotSuggestions.hs` and lowered clause by clause; only a
conjunction of comparisons between `ivStart`/`ivEnd` of the two arguments is
accepted, and the `Interval` record must have exactly those two `UTCTime` fields.
Instants are mathematical integers, with no bound.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| overlap-equivalence | start a < end a and start b < end b imply: overlaps a b iff exists t with start a <= t < end a and start b <= t < end b |
| overlap-symmetry | overlaps a b = overlaps b a |

Witnesses: an overlapping pair and a touching, non-overlapping pair. Controls
(source mutations that must give a counterexample): weak comparisons, and only the
first conjunct. An empty interval is outside the equivalence; the search never
builds one from valid input, but that is a property of the callers and is not
claimed here. The older `scripts/verify-lesson-slot-suggestions.py` keeps its
bounded optimality check and its reading of the PostgreSQL constraint; neither is
part of this contract.

## Music numeric wire range — PAY-MUSIC-NUMERIC-WIRE-001

Contract [music-numeric-wire.json](music-numeric-wire.json), producer
`scripts/verify-music-numeric-wire.py`. The encoder must have exactly two branches
(`Number (fromIntegral amount)` under a guard, decimal text otherwise). The guard is
read from the pinned `Money.hs` and lowered as signed 64-bit comparisons with
`maxNumericMinor` and its `negate`; the BETWEEN bounds are read from the pinned SQL
function, which must be the only statement of its file.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| numeric-exact | guard(amount) implies toInt64(toBinary64(amount)) = amount |
| sql-agreement | guard(amount) iff low <= amount <= high of the SQL function |

Witnesses: both bounds are numeric and exact; some amount takes the text branch and
is not exact. Controls: bound 2^53 + 1, missing lower guard, different database
bound. The contract says which amounts take the number branch and that binary64
holds them; it says nothing about how Aeson or `to_jsonb` print the number, the
decoder, or what a client does with it.

## Rule in the report

`scripts/verification-report.py` marks a requirement PROVEN only when all of the
following hold on the same run:

1. Its identifier is in the reporter's own `FUNCTION_CONTRACTS` inventory, and its
   `proofDischarge.obligations` in the register equal that inventory entry. A
   requirement that only declares a discharge, or an inventory entry the register
   lacks, stops report construction.
2. Every file in its `implementation` list is a source that the discharging proof
   suite reads and pins by hash. A contract cannot name a file no proof looked at.
3. Every listed obligation is PROVEN under the existing admission rules: fresh
   solver execution, witnesses, mutation controls and serialized replay.

Any REFUTED obligation makes the requirement REFUTED; anything else leaves it
UNPROVEN. Its implementation and refinement obligations take the same status. The
refinement obligation is meaningful only because these are stateless functions:
there is no initialization or step, and the returned value is the only observation.

## What PROVEN means here, and what it does not

PROVEN is conditional on the same trusted base as the underlying obligations: the
hand-written restricted source translator and its reviewed pins, Z3 (cross-checked
by CVC5 on every input, with Ethos-checked certificates for sixteen obligations of the first three suites; the four obligations of the two newer suites have no independent certificate yet), Python, GHC and
PostgreSQL semantics for the recognized expressions. The translation itself has no
machine-checked proof.

It is a statement about the named function alone:

- The payment contracts cover admission and the stored cumulative count. They do
  not cover the resulting `paymentState`, the persistence adapter, or any provider
  handler; the adapter still has no discovered active caller.
- The authorization contracts do not show that any endpoint calls the predicate,
  that sessions are authentic or that grants are current.
- The recovery contract relates expressions. It does not show that the constraint
  is installed, that the transaction succeeds or that the clock is fresh.

The parent requirements and every other registered requirement remain UNPROVEN,
and the release decision remains BLOCKED.

## Reproduce

```sh
python scripts/verification-report.py --output /absolute/new-directory
python scripts/test-verification-report.py
python scripts/test-function-suites.py
```

`report.md` lists the eight requirements as PROVEN with `Both PROVEN`; `report.json`
carries each one's `functionContract` (boundary, discharging obligations,
assumptions, limitations). The tests remove or alter a declaration, widen a
boundary, drop one obligation, fail a replay and refute an obligation, and require
that none of those leaves a requirement PROVEN.
