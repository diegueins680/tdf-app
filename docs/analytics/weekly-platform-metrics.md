# Weekly platform measurement

Status: implemented offline preparation; disposable PostgreSQL 16 execution qualified.
Production export and the production read-only role's grants remain unverified.

Generate a bounded, read-only PostgreSQL aggregate query from the actual model
fields `UserOnboardingProgress` and `ArtistProfile` in `tdf-hq/src/TDF/Models.hs`:

```sh
python3 scripts/weekly-platform-metrics.py --cutoff 2026-10-30T08:40:00-05:00 > /private/new-query.sql
```

An authorized database operator runs that query through an existing approved
read-only connection, using `psql -XqAt -v ON_ERROR_STOP=1`, and privately exports
only the single JSON row. No credential or connection URL belongs in the report.
The tool itself never opens a database or network connection. The production
inspection role's table grants have not been verified; a permission failure is a
blocker, not permission to broaden those grants or switch credentials.

```sh
python3 scripts/weekly-platform-metrics.py --cutoff 2026-10-30T08:40:00-05:00 --input /private/aggregate.json
python3 scripts/test-weekly-platform-metrics.py
```

The query uses one repeatable-read snapshot, half-open current and previous
seven-day windows, a 15-second statement limit and a two-second lock limit. It
exports no identities, contact details, tokens, captions or raw analytics events.
The summarizer refuses missing periods, foreign fields, negative/boolean counts,
cutoff mismatches and exports collected before the cutoff. It preserves an
undefined percentage when the previous count is zero.

`recorded_signups` counts stored signup timestamps, not unique humans or all
historical accounts. Deleted records and missing timestamps remain a coverage
limitation. `recorded_first_values` counts persisted first-value milestones in
the window across signup cohorts; it is not a conversion rate for that week's
signups. `artist_profiles_all_origins` counts created profiles, including imported
or administrator-created profiles. No origin/claim classifier is inferred.
Professional profiles, human signups, imported/unclaimed profiles, weekly active
users and campaign conversions remain explicitly unavailable. A supplied export
is evidence provided by the operator, not an independently verified production
snapshot. Do not publish private inputs or substitute synthetic fixtures for
production results. The existing PostHog funnel contract remains unchanged.

The exact generated query also passes a disposable PostgreSQL 16.13 fixture using
the actual Party and ArtistProfile table declarations and onboarding migration.
Synthetic rows cover both half-open window boundaries, equivalent UTC offsets,
first values across signup cohorts and unavailable coverage. A SELECT-only role
reads the aggregates while writes and private Party fields reject; a separate
owner control confirms the read-only transaction itself rejects writes. Snapshot
isolation and both deadlines are checked, row counts remain unchanged, and the
owned cluster is stopped. This is not full canonical migration replay or a
production role/data observation. Source-bound receipt and retained setup failures:
`reports/weekly-platform-metrics-main-qualification-2026-11-05.json`.

## Optional mature-cohort activation report (schema v2)

The original CLI and schema v1 remain the default. For comparable activation
rates, opt into a separate aggregate with two **fully observed** signup cohorts:

```sh
python3 scripts/weekly-platform-metrics.py --cohorts --cutoff 2026-11-30T02:00:00-05:00 > /private/cohort-query.sql
python3 scripts/weekly-platform-metrics.py --cohorts --cutoff 2026-11-30T02:00:00-05:00 --input /private/cohort-aggregate.json
```

Current cohort: [cutoff-14d, cutoff-7d); previous: [cutoff-21d, cutoff-14d).
A positive outcome is a persisted first value with timestamp in the half-open
168-hour interval beginning at that account's recorded signup. An empty cohort
has an undefined rate. Report absolute percentage-point change, never a
division of first values across unrelated signup windows. This is an activation
proxy, not D7 retention, causal lift, or verified human acquisition. No individual
IDs are emitted. The same approved read-only operator workflow applies.
Schema v2 needs its own PostgreSQL and production-role qualification; the v1
qualification above does not prove it. No production data was accessed here.

## Event activation and artist follows

For a signup-to-RSVP or follow-to-RSVP question, use the separate
[retained relationship report](../../scripts/event-activation.sql). The v2
report filters historical milestones to 168 hours. The current onboarding
writer accepts evidence only within 24 hours of signup, and event_saved means
a directory favorite. A positive RSVP alone never completes that milestone.
The event report measures the actual response and follow records independently.

Run the fixed query with an approved read-only connection and no startup file.
Keep its single aggregate row private. The query opens one repeatable-read
snapshot, sets UTC, and limits statements to 15 seconds and lock waits to two
seconds. It requires SELECT access to the referenced relations. On a permission
failure leave the baseline unavailable. Do not change roles or grants.

```sh
psql -XqAt -v ON_ERROR_STOP=1 -f scripts/event-activation.sql
```

The snapshot contains two seven-day cohorts starting 21 and 14 days before
collection. Each has at least seven days of follow-up. Intervals include the
start and exclude the end. There are two different denominators.

* Divide `signups_with_positive_rsvp_7d` by `recorded_signups` for the
  fraction of stored signup records with a retained accepted or maybe response
  to a public event in the first 168 hours.
* Divide `follows_with_later_lineup_rsvp_7d` by `retained_follows` for the
  fraction of retained fan–artist pairs with a new positive response to an
  event featuring that artist in the next 168 hours. Use
  `follows_after_lineup_rsvp_7d` for the opposite sequence and
  `rsvp_follow_rsvp_pairs` for pairs with evidence on both sides. Report counts
  alongside rates. An empty denominator means the rate is unavailable.

The web subscription uses fan_follow. The native social follow uses
artist_follow and a social artist profile key. The earliest surviving follow
per canonical Party pair wins across both. Native rows without a resolvable
Party pair and self-follows are excluded. Repeated lineup credits cannot
multiply a pair. Each response must have both its creation and latest edit
inside the corresponding interval, with strict ordering around the follow.
This conservative rule can lose evidence after a privacy edit or withdrawal.
It cannot reconstruct a first positive transition. Current lineups, public
visibility, suppression and unfollows can change subsequent snapshots.
The report cannot measure anonymous visits, campaign attribution, attendance,
unique humans, or day-seven retention. Do not infer a missing user action
from a zero match without checking lineup identity coverage.

The disposable browser test runs this SQL against the migrated schema after
checking the real guest journey. It moves only synthetic timestamps, checks
duplicate native/web follows, a native-only follow, a decline, a second
positive response and the exact 168-hour limit. Run with
`./scripts/test-event-raci-browser.sh --event-memories` after building the
canonical API and installing the web dependencies.
