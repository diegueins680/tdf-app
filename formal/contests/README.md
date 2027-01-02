# Open-call contests, fan identity and fan score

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
6. The application records the band's accounts: the applicant and the members linked to the applicant's band in TDF (`band_member`). Nobody seated on the jury or holding an accepted jury invitation may apply, or be among those accounts, and such a band cannot be shortlisted.
7. The recording is held `FOR SHARE` until the application commits, so a concurrent deletion either sees the application or the application sees the deletion.
8. The director can open the call only once the canonical interactions are active (`interaction_runtime.activated_once`), because fan support is read from them.

## Model and correspondence

`OpenCall.tla` separates reading from writing to expose races, with three artists, a limit of two and at most two versions each. TLC finds no violation in 1,493,446 distinct states, starting free or paid. Each control removes one rule and must fail:

| Control | Rule removed | Violated invariant |
|---|---|---|
| `OpenCallAnyoneOpens` | Director opens | `OpenedByDirector` |
| `OpenCallLateWrite` | Deadline read under the edition lock | `NoLateApplication` |
| `OpenCallUnlockedReview` | Reviews exclude each other | `WithinLimit` |
| `OpenCallStaleReview` | An edit clears the mark | `ListedWasReviewed` |
| `OpenCallUnseenEdit` | The mark names the version seen | `ListedWasReviewed` |
| `OpenCallUnpaidReview` | Only paid applications are shortlisted | `ListedWasPaid` |
| `OpenCallRepriceNoExempt` | Applications received before the call starts charging keep their free terms | `ListedWasPaid` |

In SQL, applications take the edition row `FOR SHARE` and reviews take it `FOR UPDATE`. Both read `clock_timestamp()` after the lock. `tdf-hq/test/integration/music_contest_open_call.sql` checks the same rules, the refusals and the paid edition on PostgreSQL.

## Limits

- The model is bounded, and its link to the SQL is by review and tests, not by proof.
- The deadline is the clock read inside the transaction. A request that passes it may commit moments later.
- The declarations are the applicant's word. Nothing here verifies age, authorship or guardianship.
- Uploaded songs use public storage: anyone with the link can play them. The form says so.
- Deletion of contact data after the contest is not automated yet.

## Registration fee

Requirement `EVENT-OPEN-CALL-FEE-001`. An open call may charge one fee per application, whatever the size of the lineup. Batalla de Bandas 2027 charges USD 10 per band (decided 2027-01-01).

- Staff choose the fee before opening (`open-fee`) from an event tier with code `contest-registration`: active, in USD, without transfers, the only active tier of its event and used by no other edition. The price comes from the tier. An empty choice makes the call free again. Once the call is open the fee no longer changes, and opening refuses a tier whose price no longer matches.
- A call that opened free may start charging once, while applications are open (`open-reprice`, decided 2027-01-02 because Batalla de Bandas 2027 opened free on 31 Dec). Only direction does it, with new terms and a tier checked as above, in one step under the edition lock. Every application received until then, withdrawn ones included, keeps the free terms it accepted and counts as paid (`music_contest_open_fee_exempt`); later applicants accept the new terms and pay. A call that already charges cannot reprice.
- Payment reuses the paid editions' storefront path. The checkout key of the application is the storefront's idempotency key; a trigger binds the reservation to that one live application before the gateway collects, for exactly one registration at the stored fee, and only while applications are open.
- An application counts as paid when its order is reconciled in full and not refunded, or when it was received before the call started charging (`music_contest_open_paid`). Only paid applications can be shortlisted, so only they reach the fan competition and the jury.
- The applicant can bind an order bought on another device with its lookup key (`open-receipt`), and start a new order only after the previous one ended in failure, expiry, cancellation or refund (`open-renew`). The key is never logged.
- The fee is not refunded for withdrawing or for not being shortlisted. Withdrawing keeps the paid order, and applying again before the deadline reuses it.

`tdf-hq/test/integration/music_contest_open_call_fee.sql` and `music_contest_open_call_reprice.sql` check these rules on PostgreSQL. Limits:

- A reservation bound before the deadline may be paid moments after it; it still counts.
- A refund issued after shortlisting does not clear the mark by itself: staff remove the band from the shortlist (the paid check refuses marking it again).
- The registration event and tier are created by staff in the event tools; this slice only checks them.

# Fan identity

Requirement `EVENT-FAN-IDENTITY-001`. A supporter counts only when the account has a Google sign-in and a phone proven on WhatsApp (`fan_identity_eligible`). Fan scoring, the next slice, uses only that predicate.

## How the phone is proven

1. The signed-in fan asks for a code. The server draws eight random characters and keeps them for 15 minutes. Repeated requests within a minute return the same code.
2. The fan sends "Mi código TDF-XXXXXXXX" to TDF's WhatsApp number from their own phone.
3. Meta's signed webhook already stores every incoming message in `whats_app_message`. A trigger on that table finds the live code and binds the sender's number to the account, then spends the code.

TDF sends nothing in this flow, so it needs no message template, no WhatsApp payment method and no per-message charge. It does need a number registered on the WhatsApp Cloud API with the webhook subscribed, set in the web build as `VITE_FAN_VERIFICATION_WHATSAPP`. Until it is set, the page offers no code. The studio number stays in the WhatsApp Business app: using it on the API too (coexistence) requires a Meta Solution Partner or Tech Provider, so verification uses a dedicated number. A code sent by TDF, with an authentication template, is the fallback if that ever changes.

## Rules

- A number proves one account, and an account keeps one number. A refused attempt says why and spends the code.
- Only incoming messages count, and only while the code is live.
- The number is stored as a hash in `fan_verified_phone`. The message itself is already kept by the existing webhook.
- Google identity is the existing `auth_provider_identity` binding of an active login. Accounts created before Google subjects were recorded get one by signing in with Google once.
- Binding never rejects the webhook's message.
- A message that carries a code, valid or not, leaves the automatic-reply queue (`reply_status='ignored'`), so TDF still sends nothing in this flow.

## Model

`FanIdentity.tla`: two accounts, two phones, incoming and outgoing messages, codes that expire, and binding split into a check and a write. TLC finds no violation in 45,631 distinct states.

| Control | Rule removed | Violated invariant |
|---|---|---|
| `FanIdentitySharedPhone` | Unique phone | `OnePersonPerPhone` |
| `FanIdentitySecondPhone` | Spent code and one phone per account | `OnePhonePerAccount_` |
| `FanIdentityOwnReply` | Incoming messages only | `BoundBySender` |

`tdf-hq/test/integration/fan_identity_verification.sql` checks the same rules on PostgreSQL, plus expiry, inactive logins and that an odd sender still leaves the message stored.

## Limits

- Two proofs make fraud costlier; a person with two Google accounts and two phones can still count twice. Detecting that is the review queue's job.
- WhatsApp numbers can be virtual. Nothing here tells a real SIM from a virtual one.
- A lost phone cannot be replaced yet. Staff need a release action with a recorded reason before the competition.
- Verified numbers are not deleted automatically after the contest.

# Fan score

Requirement `EVENT-FAN-SCORE-001`. The fan part of the result (70 %) of a free open call. The jury part (30 %), the tiebreak and the announcement come in the results slice.

## Rules

Per person and finalist, counting only people whose Google sign-in was linked and whose phone was verified before the close:

| Support | Points | Limit |
|---|---|---|
| In the artist's fan club at the close (following the artist, from any date) | 5 | once |
| An artist's post reacted to during the competition | 1 each | 5 posts |
| An artist's post commented during the competition | 2 each | 3 posts |

- "Artist's post" means a top-level, visible post by the artist in the artist's own fan club. Fans' posts, replies, Instagram and other networks do not count.
- The artist and the band's own accounts count for nothing on their own entry. A finalist may support another finalist.
- Fan score = 100 × points / highest points among finalists. The public table shows totals only and says it is provisional until the close.
- Each signed-in person sees their own support per finalist. Staff see every countable supporter and can exclude or restore one person for one finalist with a reason of at least 10 characters; each change is in `music_contest_review`. Exclusions close when the announcement day starts.

## Freezing at the close

Scores are computed from current rows, so changes after the close must not move them:

- Unfollowing after the close: a trigger on `fan_follow` keeps the membership in `music_contest_open_kept_member`.
- Removing a reaction after the close: a trigger on `interaction_reaction` keeps it in `music_contest_open_kept_reaction`.
- Deleting a comment after the close while it is visible: a trigger on `interaction_comment` lists it in `music_contest_open_kept_comment`, and it still counts. A comment hidden or removed by moderation never counts, and deleting a hidden comment does not bring it back.
- Kept reactions and comments count only while their post still counts, like live ones.
- Following, reacting, commenting, verifying a phone or linking a Google sign-in after the close adds nothing.

Exclusions and moderation are the only intended changes after the close.

## Model

`FanScore.tla`: one person, two artist posts, caps of one reaction and one comment so the caps bind, every action stamped with the phase it happens in. At the close a ghost records what the rules give. TLC finds no violation in 170,137 distinct states.

| Control | Rule removed | Violated invariant |
|---|---|---|
| `FanScoreNoKeep` | Kept rows on deletion | `FrozenAtClose` |
| `FanScoreNoWindow` | Competition window | `LiveMatchesRules` |
| `FanScoreUncapped` | Caps | `Bounded` |
| `FanScoreLateVerify` | Verification before the close | `FrozenAtClose` |

One person suffices: no rule makes one person's points depend on another's. `tdf-hq/test/integration/music_contest_fan_score.sql` checks the same rules on PostgreSQL, plus exclusions, the band rule, inactive logins, moderation and normalization.

## Limits

- A post the artist hides after the close stops counting, with its kept reactions and comments; that only lowers the artist's own score.
- The table is computed on each read. With 10 finalists and a few thousand fans this is fine; a cache would be needed beyond that.

## Jury and result (EVENT-CONTEST-JURY-001)

Migration `tdf-hq/sql/2026-12-18_music_contest_jury.sql`.

- **Seats by invitation.** Staff create a personal link per invited person (name and Instagram user); the token is shown once and stored hashed. The person accepts in TDF and becomes ready when their artist profile has a photo. The first ready people take the `jury_size` seats (7) in that order; later ones wait as substitutes. A seat freed by leaving, revoking or removal goes to the first substitute until the first mark, also after the competition opens. Invitations close when the competition opens; the director may appoint or remove people, within the seats. Seats are fixed once anyone marks. Applicants and the accounts of their bands cannot sit on the jury, jurors cannot apply, and jurors add no fan support.
- **Marks.** From the opening, each juror gives every finalist a whole score from 0 to 100, or abstains with a reason; a juror never scores their own band. Marks are sealed: each juror sees only their own, and the log keeps abstentions, not scores. They lock when every juror has marked every finalist and each finalist has a score. Marks queue on the open-call row (`FOR NO KEY UPDATE`), so no mark changes after another one completes the jury.
- **Result.** Jury score = average of the scores given. Final = 0.7 × fan score + 0.3 × jury score, rounded to two decimals. Equal final, jury score and valid club members share a place. Only the director sees the preview, once the jury is complete.
- **Announcement.** The director announces from the announcement day (and at least 48 hours after the close). The winner must be first on the table the director saw; a tie at the top needs a reason of 10 characters or more. The table is frozen in `music_contest_winner`, published, and no longer changes. If the winner cannot record, the director passes the prize to the best remaining place with a published reason, until the recording dates end.

Model `Jury.tla` (4 candidates, 2 seats, 2 finalists, 2 scores) checks SeatsFollowReadiness, SeatsFixed, NoConflictScore, Sealed and WinnerIsTop; the controls JurySeatOutOfOrder, JuryLateLeave, JuryConflictScore, JuryUnlocked and JuryAnyWinner each remove one rule and must fail. Limits: the model abstracts the fan score as fixed and ties below the top are not modelled; dates are checked in the PostgreSQL fixture.
