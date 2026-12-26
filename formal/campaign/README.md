# Campaign models

Bounded TLA+ models for the Tu Escena Conectada campaign, each followed by a bounded run of
the code it describes. The contract is `formal/system/tu-escena-conectada-offer.md`. These are
finite checks, not proofs.

Tools: TLC 2.17 from `tla2tools.jar` 1.7.2 (the checksum pinned in
`scripts/verify-event-operations-formal.sh`), Temurin 21, Python 3. Run on 2026-12-13.
Specifications are `Init /\ [][Next]_vars`; no fairness is assumed and only invariants are
checked. Deadlock checking is off because every model stops at its bounds.

| Model | Bounds | States | Invariants | Controls |
| --- | --- | ---: | --- | --- |
| `OutreachAdmission.tla` | 3 profiles, 2 operators, 2 days, limit 2 | 25,908 | InvitedOnce, QuotaRespected, ExcludedNeverContacted, OnlyInHours | IgnoreHours, RepeatInvitation, RetryUncertain, IgnoreExclusion, NoQuota, PerOperatorCount, CheckThenWrite |
| `FollowUp.tla` | 1 person, 2 messages, 4 clock values, window 2 | 18,056 | OneAnswerPerMessage, NoAnswerAfterStop, AnswerInsideWindow, AnswerNeedsInvitation, AnswerInHours, NoAnswerOverTeam, UncertainStops, OnlyQuestions | LateAnswer, NoInvitation, IgnoreStop, OverTeam, AnswerTwice, AfterUncertain, OffHours, AnyMessage |
| `PlanGrant.tla` | buyer and administrator, 2 requests, 4 clock values, period 1 | 1,552 | AdminDecides, NoSelfApproval, PaymentBeforeApproval, DecisionIsFinal, GrantNeedsApproval, PaidSpaceNeedsRunningPlan | AnyoneDecides, SelfApproval, ApproveUnpaid, DecideAgain, NeverEnds |

Each control turns off one guard and must violate the invariant named in the runner.

## Code against model

- `outreach_refinement.py` reads the state graph TLC dumps for `OutreachAdmission.cfg` and
  walks the ledger (`ops/hetzner/tu_escena_outreach.py`) from every reachable state through
  every action. Result on 2026-12-13: 25,908 states and 89,841 transitions on both sides, none
  missing on either. Five broken variants of the decision rule were each detected.
- `followup_conformance.py` runs the follow-up service through every sequence of the model's
  environment actions: 138,256 concrete states, no rule broken; eight broken guards detected.
  It checks the model's rules on the code; it does not compare graphs.
- `plan_conformance.py` runs the plan and quota code through every sequence of the model's
  actions: 1,552 states, the model's count, no rule broken; five removed guards detected.
- `offer-links.json` is the list of addresses the offer may send, kept equal to
  `ops/hetzner/tu_escena_offer.py` by its tests and used by the web tests.

## Limits

- The scripts play Instagram, Meta, the CRM, the clock, crashes and the bank. The real
  providers are not exercised.
- Operators send invitations by hand. The ledger governs what is reported to it.
- Loading past invitations (`load`) sets the ledger's starting point and is outside the model,
  which starts with no profile invited. It never changes a profile the ledger already holds.
- The model has no segments. The contest segment (`batalla`, added 2026-12-26) is admitted by
  the same rules; the refusal after its call closes is checked before them, removes
  reservations only, and is covered by unit tests, not by the model or the graph comparison.
- The follow-up model reads the person's unanswered messages as one burst, as the service
  does. If the provider lists the service's own answer late and the person writes again, the
  service can answer the same question for the new message; the model allows this.
- Bounds are small. A defect that needs four profiles, three messages or three requests is
  not excluded.
