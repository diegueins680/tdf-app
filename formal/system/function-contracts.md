# Proven function contracts

Authority: AUTHORITY-103 (owner request of 2026-12-22 to choose the easiest
specifications to prove and prove them). `SYS-VERIFY-002` owns the reporting rule.

## What this adds

Until this change the assurance report could prove solver obligations but never a
requirement: every registered requirement spans handlers, storage and clients, and
no proof covers that much. The six requirements below are different in kind. Each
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

The exact formulas, input domains, translations and controls are unchanged and
remain in [auth-predicates.md](auth-predicates.md),
[payment-arithmetic.md](payment-arithmetic.md) and
[recovery-expiry-arithmetic.md](recovery-expiry-arithmetic.md). No new formula,
axiom, application behavior or business rule is introduced: each contract restates
a rule its parent requirement already carries.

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
by CVC5, with Ethos-checked certificates for sixteen obligations), Python, GHC and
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
```

`report.md` lists the six requirements as PROVEN with `Both PROVEN`; `report.json`
carries each one's `functionContract` (boundary, discharging obligations,
assumptions, limitations). The tests remove or alter a declaration, widen a
boundary, drop one obligation, fail a replay and refute an obligation, and require
that none of those leaves a requirement PROVEN.
