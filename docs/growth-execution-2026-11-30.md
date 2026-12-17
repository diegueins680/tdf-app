# TDF growth: execution contract and first increment (2026-11-30)

## Evidence and scope

Snapshot: 8283a55ac4e76172c36704d813c12d0631464bb5. Static review only; no production analytics, deployment or live payments checked. Open PR scan returned work on invitation landing tests, ticket QR scanning, event import, playback, event agreements, organizer invitations and event CRM; avoid parallel implementations. No matching open RSVP/growth PR returned by targeted search (not proof of absence).

| Evidence | Hypothesis (not established for TDF) | Existing implementation | Next decision |
| --- | --- | --- | --- |
| Ryan & Deci (2000), [SDT](https://doi.org/10.1037/0003-066X.55.1.68), theoretical review | Contextual, dismissible sharing supports autonomy | EventRsvpControls, server-backed onboarding | Correct prompt semantics first; validate satisfaction |
| Aral & Walker (2011), [randomized network field experiment](https://doi.org/10.1287/mnsc.1110.1421) | Sharing after a useful action may bring relevant new fans | eventSharing.ts, public event detail, UTM attribution | Measure confirmed positive responses separately from share attempts |
| Berger & Milkman (2012), [content diffusion](https://doi.org/10.1509/jmr.10.0353) | Useful and emotionally resonant event memories may spread | event moments and public detail | Pilot recap before building new social infrastructure |
| Salganik et al. (2006), [music market experiment](https://doi.org/10.1126/science.1121066) | Popularity-only ranking can concentrate exposure | ServerFanClub leaderboard, canonical interactions | Audit period semantics and exposure before changing ranking |
| Centola (2010), [network experiment](https://doi.org/10.1126/science.1185231) | Local network density may improve adoption | fan clubs and event communities | Pilot existing communities, no empty new groups |
| Schäfer et al. (2013), [music listening functions](https://doi.org/10.3389/fpsyg.2013.00511) | Music discovery has value without public interaction | player, radio, release feed | Resolve playback reliability and measure listening value |
| Gershon et al. (2020), [prosocial referrals](https://doi.org/10.1177/0022243719888440) | Recipient benefit may improve quality of acquisition | generic UTM/referral attribution | Only test benefits after verified attribution and consent |

## First increment: RSVP intent integrity

State is unknown, absent, declined, maybe or accepted. A response is positive iff accepted or maybe. A confirmed conversion requires a successful response command, known prior state absent/declined, positive authoritative result, eligible public sharing and valid existing shared attribution. The prompt requires the same transition plus event eligibility, not attribution. Privacy-only commands, failures, repeated positive responses and unknown state never establish a new conversion. Removal/decline clears the prompt; share remains voluntary and can be dismissed. Deduplication is local per mounted account/event; cross-device authority is deferred. No reward or financial action is introduced. Existing status events stay intact. Auth resume waits for a successful read to avoid interpreting unknown as absent.

Regression cases: initial positive, repeated response, privacy edit, decline then positive, removal, failed write. Additional follow-up: cross-account in-flight mutation audit, auth-resume test, mobile implementation parity, production verification. Rollback: revert this PR; no migration.

## 90-day staged backlog and gates

| Window | Deliverable | Gate |
| --- | --- | --- |
| Weeks 1–2 | Audit deployed versions, analytics delivery, consent, funnel counts, existing onboarding and invitations | Distinguish client attempt from confirmed backend action; document missing data |
| Weeks 2–5 | Event conversion integrity, follow artist after event, recap pilot | Verify public link/auth continuation on mobile and web; no payment changes |
| Weeks 4–8 | Reliable discovery/player, intent-specific activation | Playback respects latest intent; measure first useful action |
| Weeks 5–9 | Artist campaign attribution and outcome dashboard | Reuse campaign tools; validate deduplicated conversions and permission boundaries |
| Weeks 7–11 | Opt-in musical history and shareable recap, reuse profile | Consent, export/delete, no invented stats |
| Weeks 9–13 | Community pilots, useful recognition and diversity | No raw popularity reward; verify moderation, abuse and exposure |

Priorities are hypotheses, not measured RICE scores. Avoid parallel feature work until the prior gate is met. No production experimentation or economic policy changes without approval.

## Metrics and pilot design

Primary baseline: unique eligible public event visitors with a confirmed positive RSVP within 7 days / unique eligible public event visitors; report signup, return from auth, failed writes and D7 separately. Treat existing client analytics as incomplete; reconcile with backend and deduplicate by account/event where permitted. Share sheet completion is not delivery; generic UTM does not identify individual senders or prove a viral coefficient. Report K only after validated sender attribution and unique activated recipients; D7 separately. North star: weekly users with meaningful value, segmented by fan, artist and professional; define actions and exclusions before aggregation. No fake baseline.

Pilot: observe existing event cohorts and moderated usability sessions first. A later experiment can compare one optional contextual invitation versus no automatic prompt (manual sharing available in both). Assign stable account or event clusters depending on interference; pre-register sample size from baseline and minimum worthwhile effect; report intent-to-treat, confidence intervals and missing data. Stop for privacy leaks, broken RSVP, abuse or ticket regressions. Do not infer causality from before/after counts. Require authorization and rollback plan before activation.

## Remaining verification

Run web typecheck, lint, targeted Jest and CI; mobile parity, production telemetry, backend authority, server-side dedupe and experiments remain unverified. Do not mark deployed or successful merely because a PR exists.

## Event activation increment, 2026-12-17

The first journey starts on an eligible public event. A guest chooses an RSVP,
registers and returns to the event. Refresh must retain the answer without
another write. A positive answer offers an optional path to the lineup.
Both clients check up to three distinct linked Party IDs against public
artist profiles. Native navigation also requires the explicit social artist ID.
Keep unverified credits as text. Ask organizers to confirm the lineup and each
public TDF profile before linking imported credits. A name match alone is
insufficient. Following requires a separate action on the artist profile.

If a mobile guest response fails after login, a successful manual response or
removal retires the matching pending choice. Preserve any newer guest choice.
A privacy edit leaves the pending response alone.

Web and native shared-link conversions require a successful explicit response
from known absence or decline to accepted or maybe. Use the server receipt
for the result. Exclude privacy changes, unknown reads and repeats. The
in-memory account/event guard applies for the mounted screen only. The
[weekly relationship report](analytics/weekly-platform-metrics.md#event-activation-and-artist-follows)
uses retained database records to measure later activity independently.

The real browser fixture in scripts/test-event-activation-browser.mjs exercises
signup, return, one RSVP write, refresh, artist navigation and explicit follow
on a phone viewport. Its owning runner checks both rows in PostgreSQL.
Physical devices, delivered builds, consented analytics delivery and the
eligible visitor denominator require separate verification. Keep payment
and campaign settings unchanged. Before a wider Quito pilot, verify that
the selected events have linked, publicly visible artist profiles. Observe
the guest journey and report missing links separately from visitor drop-off.
