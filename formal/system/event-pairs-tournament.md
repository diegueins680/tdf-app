# Event pairs tournament

EVT-TOURNAMENT-001 describes the pairs tournament an event can hold, for
example the "Torneo de 40" (cuarenta) of event 220. It was requested by the
owner on 2026-11-28: "Implement the signup and the tournament dynamics and
utilities in the system." The poster of that event fixes three facts:
registration until 1 December, USD 20 per pair, prizes for the winners. Every
other number below is an implementation choice awaiting the owner's
confirmation.

The rules live in `tdf-hq/src/TDF/Events/TournamentBracket.hs` (pure) and
`tdf-hq/src/TDF/Server/EventTournament.hs` (transactions and handlers). This
is a description with finite tests, not a proof.

## What it is

One tournament per event, single elimination, played by pairs. A match is won
by the pair that first reaches the configured number of *chicas* (a chica is a
game to 40 points); the default is 2, that is, best of three.

A tournament has a status:

- `registration`: pairs sign up; there is no bracket.
- `drawn`: the bracket exists; results are being recorded.
- `finished`: the final is decided and, when one is played, the third-place
  match too.

## Actors

- **Visitor**: anyone, without an account. Reads the public view and signs up
  a pair.
- **Manager**: the event's stored organizer, an administrator the organizer
  delegated the event to (EVT-ADMIN-DELEGATION-001), or a strict administrator.
- Any other signed-in account receives 403 on the organizer routes.

## Routes

Public, without a session:

- `GET /public/events/{eventId}/tournament` answers `{"tournament": null}`
  when the event has no tournament or it is not enabled; otherwise the public
  view. 404 when the event is not publicly visible.
- `POST /public/events/{eventId}/tournament/registrations` signs up a pair.

Manager, with a bearer session:

- `GET /social-events/events/{eventId}/tournament`
- `PUT /social-events/events/{eventId}/tournament` creates or replaces the
  configuration.
- `POST /social-events/events/{eventId}/tournament/pairs` adds a pair.
- `PATCH /social-events/events/{eventId}/tournament/pairs/{pairId}` with
  `action` `mark_paid`, `mark_unpaid`, `withdraw` or `restore`.
- `POST /social-events/events/{eventId}/tournament/draw`
- `DELETE /social-events/events/{eventId}/tournament/draw`
- `PATCH /social-events/events/{eventId}/tournament/matches/{matchId}` with
  `action` `result`, `clear_result` or `table`.

Every manager write answers the whole organizer view.

## Configuration

| Field | Bound | Default in the form |
| --- | --- | --- |
| enabled | shown to the public and open to sign-ups | off |
| title | 1 to 80 characters | Torneo de 40 |
| registration deadline | optional instant; sign-ups are accepted up to and including it | none |
| fee per pair | 0 to 1,000,000 minor units, with a three-letter currency | USD 20.00 |
| maximum pairs | optional, 2 to 256 | none |
| chicas to win | 1 to 5 | 2 |
| third-place match | on or off | off |
| rules, prizes | optional text, 4000 and 1000 characters | empty |

The chicas to win and the third-place choice cannot change once the bracket is
drawn.

## Sign-up

A visitor sends two full names (2 to 80 characters each, different from each
other), a contact phone (7 to 15 digits, optional leading `+`), an optional
pair name (up to 60 characters), an optional email, and the acceptance of the
tournament terms. Names are trimmed and their inner spaces collapsed.

The sign-up is accepted only when the tournament is enabled, in
`registration`, not past its deadline and below its maximum. It is refused as
a duplicate when a registered pair of the same tournament has the same phone
and the same two names in either order, ignoring case and spacing; `+593 99
123 4567` and `099 123 4567` count as the same phone. A withdrawn pair does
not block a new sign-up.

Anonymous sign-ups are limited to 60 per event per hour and 5 per contact
phone per day, counted over stored pairs.

The answer carries a registration code (`T-` and eight characters). **No
payment is taken.** The pair is stored with payment `pending`; the fee is paid
to the organizer by transfer or at the door, and a manager marks it paid.

## Public view

The registration state (open or the reason it is closed), the deadline, the
fee, the number of registered pairs and the places left; once drawn, every
match with its round, position, table number, chicas, optional points and
winner; and the podium. A pair appears as its pair name, or as "Player 1 /
Player 2". The public view never carries a phone, an email or a registration
code. The sign-up form states that the names appear in the public bracket.

## Manager tools

- List the pairs with their contact data, code, payment and seed.
- Mark a pair paid or unpaid.
- Withdraw or restore a pair, until the draw.
- Add a pair (a walk-in), until the draw, whatever the deadline, as paid or
  pending. The duplicate rule and the maximum apply; the rate limit does not.
- Draw the bracket; reset it while no match has been played.
- Assign a table number (1 to 999) to a match.
- Record a result, correct it or clear it.

## Draw

The draw takes the registered pairs that paid, or every registered pair when
the manager includes pending ones. It needs 2 to 256 pairs.

1. The server picks a 64-bit seed and stores it.
2. The pairs, in ascending id order, are shuffled by a Fisher-Yates shuffle
   driven by SplitMix64 from that seed. The result is the seed order 1..n.
   The generator is written out in the module so that a stored seed gives the
   same order after dependency upgrades.
3. The bracket size is the smallest power of two that holds every pair. Seeds
   are placed in the standard order (`1, 8, 4, 5, 2, 7, 3, 6` for eight), so
   each first-round match joins seeds adding up to size + 1.
4. Seeds above n are byes. Because n is more than half the size, each bye sits
   opposite a real pair: no two byes meet. The pair opposite a bye is already
   placed in its second-round slot.
5. A third-place match is created when the manager asked for one and at least
   four pairs were drawn.

The draw closes registration.

## Results

A result gives the chicas of each side: exactly one side holds the chicas to
win and the other holds fewer. Points are an optional record (0 to 9999 per
side). The winner moves to the next round: the match at position *p* of round
*r* feeds position ⌊p/2⌋ of round *r*+1, side A when *p* is even and side B
when odd. With a third-place match, the losers of the semi-finals move to it.

A result can be corrected or cleared only while the match it feeds (and, for
a semi-final, the third-place match) has no result. Clearing empties the slot
it fed. A bye has no result. The draw can be reset only when no match has a
result; resetting returns the tournament to `registration`.

After the draw a pair cannot be withdrawn: the manager records the result of
its match (a walkover is entered as a win for the opponent) or resets the
draw.

## Podium

Champion and runner-up from the final; third and fourth from the third-place
match when it was played; otherwise the losers of the semi-finals are listed
as semi-finalists.

## Data

`event_tournament` (one row per event), `event_tournament_pair` and
`event_tournament_match`, created by
`tdf-hq/sql/2026-11-28_event_tournament.sql`. Deleting an event deletes its
tournament and bracket, but the database refuses the deletion while the
tournament holds pairs.

Production runs with `RUN_MIGRATIONS=false`, so that SQL file is its only
source. A development or test database created by the Persistent migration
(`migrateEventTournament`) holds the same tables and columns without the check
constraints, the partial unique index and the cascade from the event.

## Concurrency

Every write locks the tournament row (`SELECT … FOR UPDATE`) in its
transaction, so sign-ups, the draw and results of one tournament run one after
another. A partial unique index on (tournament, duplicate key) for registered
pairs backs the duplicate rule. The very first configuration save of an event
has no row to lock; two simultaneous first saves are resolved by the unique
constraint on the event, and the loser receives 409.

## Not covered

- No online payment, refund or receipt.
- No email, WhatsApp or push message to the pair or the organizer.
- No lookup of a registration by its code; the pair shows the code to the
  organizer.
- No CAPTCHA and no per-address limit; the limits above count stored pairs
  only, so a determined sender can fill an hour's quota with junk pairs that a
  manager then has to withdraw.
- No group stage, double elimination, manual seeding or manual pairing.
- No walkover or disqualification state after the draw.
- No Mobile client. The web page is the only client.

## Verification

- `tdf-hq/test/TDF/EventTournamentBracketSpec.hs`: Hspec and QuickCheck over
  the pure rules (bracket size, seed order, shuffle, byes, advancement, score
  validation, podium, normalisation).
- `tdf-hq/test/TDF/EventTournamentSpec.hs`: the transactions on SQLite
  (configuration, sign-up, limits, manager actions, draw, results, reset).
  With `TDF_EVENT_TOURNAMENT_DATABASE_URL` naming a disposable PostgreSQL
  database that has the migration, the same examples run under its
  constraints; no CI step sets it. Each example uses one connection, so two
  requests racing for the row lock are not exercised.
- Jest tests of the web client, the public section, the bracket and the
  organizer page.
