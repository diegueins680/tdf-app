# Profile playback and personal Top Songs

Requirement `MEDIA-LISTENER-CHART-001` applies to the web player, including mobile web. The catalog unit is a published TDF recording with an authorized audio rendition. Legacy release cards retain their provider links. Following an external link supplies no TDF playback evidence. An existing release with a canonical recording participates under that recording's UUID.

## Ranking specification

At the transaction timestamp T, define E(u,r) as the set of durable eligible playback events owned by account u for recording r with T − 720 hours < occurred_at ≤ T. The event writer's unique partial index admits at most one eligible event per (session, recording). Exact retries therefore preserve E. The chart consumes the deployed SQL eligibility decision. That writer uses min(30000 ms, floor(0.8 × duration_ms)) and its replay-frequency guard. The separate Haskell domain example has different thresholds near 30 seconds and additionally models continuity. A chart entry alone does not establish those additional properties.

Let A(r,v) be the set of current public release contexts for r with a stream or preview authorized for viewer v's trusted territory. The delivery gate includes current source health. Choose the newest authorized publication, breaking ties by release ID, disc, track number and track ID. The chart contains the first ten recordings with nonempty E and A, ordered by |E| descending, latest eligible event descending, recording UUID ascending. Apply authorization before the limit. Titles do not participate in identity. The projected response contains deferred asset references. The engine authorizes again on selection.

The owner endpoint derives u and v from the authenticated account. The public endpoint supplies no owner privilege. Visibility is the presence of an explicit publication row. A public read of a private chart returns 404 for every song history. Publishing and withdrawing grant/revoke public access to future reads, including for anonymous listeners. Authorization and projection share one SQL statement snapshot. Clicking a shared row writes playback for the requesting listener or an anonymous session. Chart owner IDs never enter the write payload. An open page polls every 15 seconds while visible.

## Playback transitions

Opening an artist, a chart, or another route does not select audio. A user gesture supplies an ordered queue, the exact selected track ID and a start position of zero. Artist queues prefer a playable featured recording, then newest publication and release sequence. Each page contains up to 50 recordings. More pages load on request. Profile queues play loaded tracks in order and stop after their last track unless the listener subsequently changes the queue controls. Pause, radio takeover, a later selection and source authorization retain their existing cancellation rules. A listener can explicitly open radio after exhaustion. The home route uses its existing landing policy.

## Correspondence and bounds

| Obligation | Implementation | Verification |
|---|---|---|
| Eligibility, attribution and publication | Servant music handlers, PostgreSQL playback writer and listener chart | Real PostgreSQL, production SQL functions, private/public transitions, replayed event, member and anonymous evidence |
| Window, ordering, playable top ten | `music_listener_chart` and `music_profile_recordings` | Independent Python reference compared with SQL under 243 combinations. Includes matching titles, exact cutoff, future records, viewer territory and ties. Twelve-recording cutoff checked separately |
| Exact selection, queue termination and listener intent | `ProfileSongs`, global player and queue reducer | Player regressions for late recommendations, explicit pause and radio takeover, plus selection from a ranked row |
| One gesture through to a shared chart | Production web bundle, real Chromium media decoder and PostgreSQL | Browser runner opens an artist, plays audio, opens the private profile, publishes, plays as another user and a guest, checks persisted attribution, then withdraws |

From the repository root, set `PG_BIN` to the directory containing PostgreSQL 16's initdb and postgres. Run `python3 formal/listener-charts/verify.py`. The test creates a disposable database cluster using single-user mode. The browser check also requires a build from `npm run build:e2e --workspace=tdf-hq-ui`, Python Playwright and Chromium. Set `CHROME_BIN` for an existing executable and run `python3 formal/listener-charts/browser.py`. Its local HTTP adapter supplies fixture identities and invokes production SQL. The existing isolated HTTP conformance runner, `scripts/test-booking-conformance.py`, also exercises the compiled Servant artist and chart endpoints with database-backed test accounts. It checks anonymous access, owner-only publication, idempotent withdrawal, cross-account isolation and the stored visibility row. Passing the browser adapter alone does not establish those HTTP results. Real CDN delivery and physical devices require separate evidence.
