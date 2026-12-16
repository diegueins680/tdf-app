# Free open-call contests

Requirement `EVENT-OPEN-CALL-001`. First edition: Batalla de Bandas, `/concursos/batalla-de-bandas-2027`. This slice covers applications and the shortlist. Fan scoring, the jury and the result are later slices.

## What is reused and what is new

| Piece | Decision |
|---|---|
| `music_contest`, `music_contest_entry` | Reused. `format` separates `open-call` from the existing `paid-support` editions. A check constraint keeps each format's fee, genres and ticket tier consistent |
| `music_contest_page`, `_desk`, `_act`, `event_production_*` | Unchanged. SpaceTrip keeps its rules |
| `/contests/{edition}` routes | Reused. `music_contest_change` sends `open-*` actions to open calls and refuses them anywhere else |
| Uploads, artist profiles, sessions, review log | Reused |
| `music_contest_open_call`, `music_contest_application` | New. Recording dates and finalist limit; contact data, lineup and declarations |
| `music_contest_ranking` | Not used by open calls. It scores 3 points per new fan and 1 per reaction, with paid admission |

## Rules

1. Only the person set in `TDF_EVENT_APPROVER_PARTY_ID` opens a call, by confirming the exact terms on file. Terms and dates are fixed from then on. Repeating the request changes nothing.
2. One application per artist account and edition. It can be edited or withdrawn until the deadline, and submitted again after a withdrawal.
3. Every declaration is required: adult representative, original music, availability, own travel costs and accepted terms. A lineup with minors also needs the guardian's authorization.
4. Staff can shortlist up to the edition's limit until the fan competition starts. A mark applies to the version the reviewer had on screen. Editing or withdrawing an application clears it.
5. The public response never includes applicants, or terms that are not approved. Applicants see their own application, without review marks.

## Model and correspondence

`OpenCall.tla` separates reading from writing to expose races, with three artists, a limit of two and at most two versions each. TLC finds no violation in 37,678 distinct states. Each control removes one rule and must fail:

| Control | Rule removed | Violated invariant |
|---|---|---|
| `OpenCallAnyoneOpens` | Director opens | `OpenedByDirector` |
| `OpenCallLateWrite` | Deadline read under the edition lock | `NoLateApplication` |
| `OpenCallUnlockedReview` | Reviews exclude each other | `WithinLimit` |
| `OpenCallStaleReview` | An edit clears the mark | `ListedWasReviewed` |
| `OpenCallUnseenEdit` | The mark names the version seen | `ListedWasReviewed` |

In SQL, applications take the edition row `FOR SHARE` and reviews take it `FOR UPDATE`. Both read `clock_timestamp()` after the lock. `tdf-hq/test/integration/music_contest_open_call.sql` checks the same rules, the refusals and the paid edition on PostgreSQL.

## Limits

- The model is bounded, and its link to the SQL is by review and tests, not by proof.
- The deadline is the clock read inside the transaction. A request that passes it may commit moments later.
- The declarations are the applicant's word. Nothing here verifies age, authorship or guardianship.
- Uploaded songs use public storage: anyone with the link can play them. The form says so.
- Deletion of contact data after the contest is not automated yet.
