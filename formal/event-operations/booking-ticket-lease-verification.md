# Room bookings, ticket admission, and confirmation worker recovery

The December 3 backend baseline is `b7845b4ee1ae5fce0848a3a647174e40c75c2fef`. The original workspace checkout was `4f733124a0218e68c08277695f15f91672910c50` with existing local changes. All requests used synthetic data and disposable PostgreSQL databases. The changes introduced here affect specifications, documentation, and tests.

| Model | Scope | Reachable states checked | Counterexample with a guard removed |
| --- | --- | ---: | --- |
| [BookingCommitRace](BookingCommitRace.tla) | One exclusive room, two clients, three target intervals. Each client can create a booking or move its existing booking. | 616 | Both clients see a free interval. Without exclusion at commit, both confirm overlapping intervals. |
| [TicketDoorRace](TicketDoorRace.tla) | One paid, issued ticket, one transfer, one scan of the original code and two presentations of the replacement. | 261 | Transfer and original scan each observe an eligible ticket. Using those observations at commit lets both succeed. |
| [NotificationLease](NotificationLease.tla) | One confirmation, two successive lease owners, four clock values, two callbacks that may overlap. | 142 | Without the token check, a delayed first worker completes against the second worker’s fresh lease. |

The positive runs exhausted the state queues. Five deliberately defective configurations violated their specified invariants. A sixth configuration checks reachability by asking TLC to disprove the claim that worker 2 never completes while worker 1 still has a callback outstanding. The counterexample reached that state. State counts apply only to the listed finite models. The models allow stuttering and make no scheduling or eventual-delivery guarantee.

## Studio bookings

The create handler resolves the requested room before its write transaction. An ordinary booking and its room assignment then commit together. Moving a booking locks its row and projects the new interval through an update trigger. The active allocation table has a GiST exclusion constraint on resource ID and overlapping half-open timestamp ranges. PostgreSQL arbitrates conflicting writes even when both requests passed the earlier availability check. The booking handler maps the exclusion violation (`23P01`) to HTTP 409. [Allocation constraint](../../tdf-hq/sql/2026-08-16_service_booking_checkout_runtime.sql) · [Projection triggers](../../tdf-hq/sql/2026-10-05_booking_calendar_projection.sql) · [Booking backend](../../tdf-hq/src/TDF/Server.hs)

On PostgreSQL 16.13, two independent connections inserted overlapping ordinary bookings. When the first committed, the blocked second statement failed with `23P01`. When the first rolled back, the second committed. For adjacent windows, the second transaction committed while the first remained open. Each scenario checked the remaining booking titles and matching reserved allocations. The scope is one assigned room and future active bookings. Bookings without a resource assignment and multi-room transactions are outside this result.

The December 3 HTTP run passed all 793 checks on a freshly built backend. The original workspace HTTP run passed 777 checks using its existing binary. Each fixture checked the reported backend revision and dropped its own database. Two requests waited inside PostgreSQL before the test released their booking write barrier. Overlapping creates and create-versus-move each returned one 200 and one 409. Adjacent creates both returned 200. The tests checked the committed booking and room allocation after each race. Concurrent moves also produced one winner.

## Ticket transfer and check-in

Both operations lock the event, order and ticket, then decide against the locked state. In the two-connection Haskell regression, the first operation held its transaction open until PostgreSQL reported the second waiting for its lock. Transfer first rotated the QR, made the old code unrecognizable, and admitted the recipient once. Scan first preserved the buyer and original code, rejected acceptance, and rejected the repeated scan. Each ordering produced exactly one admission audit. The direct suite passed all 24 examples on both baselines. At the HTTP boundary, accepting after a scan returned 409. Scanning the revoked QR after a transfer returned 404, the replacement returned 200, and its replay returned 409. [Database regression](../../tdf-hq/test/TicketAdmissionMain.hs) · [Transfer](../../tdf-hq/src/TDF/Ticketing/Transfer.hs) · [Admission](../../tdf-hq/src/TDF/Ticketing/Admission.hs)

### Transfer failure at commit

The [rollback model](TicketDoorRollback.tla) covers one transfer and one scanner presenting the original QR. TLC exhausted 15 reachable states. Its witness showed the transfer staging a replacement, the scanner waiting, the transfer rolling back, and the original QR being admitted. A mutation that retained only the replacement code after rollback violated the atomicity invariant.

The PostgreSQL regression ran the real transfer inside a transaction and confirmed the new QR was visible to that transaction. A deferred fixture constraint then caused commit to fail with SQLSTATE `23505` after PostgreSQL reported that the scanner was waiting. The original QR admitted once, its replay was rejected, the replacement QR was rejected, the buyer remained the holder, the complete invitation row matched its pre-transfer snapshot, and the database contained one admission audit. This exercises a failed database commit. A lost response after a successful commit is a different outcome.

### Successful transfer with a lost response

The recipient discarded the first successful acceptance response, then retried the same invitation. The retry returned HTTP 409. PostgreSQL snapshots showed that every field of both the ticket and invitation remained identical across the retry. Using the authenticated ticket list for the known event, the recipient obtained the replacement QR. At the door the original returned 404, the replacement returned 200, and its second scan returned 409. The fixture recorded one admission. All 798 HTTP checks passed on the December 3 backend. The fixture simulated loss at the application boundary by discarding a received response.

The [reply-loss model](TicketTransferReplyLoss.tla) also considers the other possible timeout outcome, where the first request has no durable effect and the retry succeeds. TLC exhausted eight states and checked eventual admission under the assumption that the retry, any needed read, and the scan eventually execute. A second rotation violated the safety invariant. Returning the stale QR on recovery violated eventual admission. A reachability witness exercised admission after a 409. The implementation check covers one transferred ticket visible in the recipient’s event listing, which currently returns at most 400 rows. It does not establish recovery from an invitation alone or automatic mobile or web recovery.

## Confirmation worker recovery

The original lease model only allowed claims from the initial pending state. Its second lease could never be issued. The updated model permits takeover at expiry and tracks each worker’s pending callback independently. The SQL regression used the original worker’s real issued token, accelerated its expiry, and obtained a fresh lease using the application’s claim function. Both late success and late failure returned false and preserved every column, before and after the replacement completed. The confirmation worker suite passed six examples on the original baseline and eight on the December 3 baseline. This covers durable database acknowledgement. A crash between SMTP acceptance and database commit can still produce duplicate email. [Lease model and SQL behavior](../ticket-admission/confirmation-delivery.md) · [Database regression](../../scripts/test-ticket-confirmation-lease.py)

## Repository verification

The full event-operations gate passed for the original three models at `af6d76541` on the December 3 checkout. TLC completed 126 positive configurations and 370 expected counterexample configurations. Alloy found instances for all three scenarios and all 21 negative controls. Its 17 assertions had no counterexample within their stated scopes. The specification inventory and traceability checks passed on this checkout.

The older workspace is supplemental runtime evidence. Its independent traceability generator stopped on a deferred API operation lacking requirement ownership. The review branch and its generated indexes use the December 3 baseline.

The rollback follow-up ran its three TLC configurations and the full 25-example PostgreSQL ticket admission suite.

## Reproduce

- The repository formal gate runs the three positive configurations, five mutations and handoff witness with the checksum-pinned TLC 1.7.2 jar. Use `npm run verify:event-operations:formal` with the tool environment described in [Formal Verification](../../FORMAL_VERIFICATION.md).
- Run `scripts/test-ticket-admission.sh` and `scripts/test-ticket-confirmation.sh` with their documented dedicated local test databases and DSN variables. The latter script includes the delayed-callback test.
- Run `scripts/test-booking-conformance.py` with `TDF_BOOKING_TEST_PG_PORT`, `TDF_BOOKING_TEST_SERVER_BIN` and a new `TDF_BOOKING_TEST_OUTPUT` directory. Use a UTF-8 loopback test cluster and a Stack-built backend from the checkout under test. The harness creates its own database and verifies the backend’s reported revision.
