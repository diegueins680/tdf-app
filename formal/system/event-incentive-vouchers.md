# Incentive vouchers of an event

EVT-INCENTIVE-001 describes how an account earns single-use vouchers for
completing actions around one event, and how the event's team redeems them. It
is derived from `tdf-hq/src/TDF/Server/EventIncentive.hs`,
`tdf-hq/src/TDF/Routes/EventIncentive.hs`, the migration
`2026-12-22_event_incentive_vouchers` and the web section
`EventIncentiveSection`. It describes the shipped behaviour with finite tests;
it is not a proof.

The first use is BLUE NIGHT, the Blue Records anniversary of 26 December 2026:
one free drink, served by TDF from its own stock, for each of three actions.

## Model

- `event_incentive_campaign`: at most one per event. It holds what a voucher is
  worth (`incentive_text`), the instant from which actions count (`starts_at`),
  the redemption window (`valid_from` to `valid_until`), one switch per action
  and the party to follow.
- `event_incentive_voucher`: one row per campaign, account and action, with a
  random code `TDFV-` plus 32 hexadecimal characters, when it was issued and,
  once used, when and by whom it was redeemed.
- `event_incentive_email_code`: the pending six-digit code of an account that
  has not proved its email address, stored as a SHA-256 bound to the account.

No endpoint creates a campaign. An operator inserts the row; the migration
creates none.

## Actions

| Action | Counts when |
|---|---|
| `account` | the account was created at or after `starts_at` |
| `follow` | the account follows `follow_party_id` (`fan_follow`) |
| `moment` | the account is the author of a moment of the event created at or after `starts_at` |

Each action counts once per account: the unique constraint on campaign,
account and action refuses a second voucher, so unfollowing and following
again, or posting more moments, earns nothing more. An account created before
the campaign can earn only the other actions. There is no limit on the number
of accounts or vouchers.

An "install the app" action is planned. It is not stored or offered yet.

## Verified email

A voucher is issued only to an account that proved control of its email
address, to discourage duplicate accounts. The account is verified when any of
these holds:

1. it has a Google or Apple identity (`auth_provider_identity`);
2. it has a row in `party_email_verification` (a completed password reset);
3. it confirmed the six-digit code this feature emails, which writes that row.

A code lasts 15 minutes, accepts five wrong attempts, and a new one can be
requested after 60 seconds. There is no phone verification.

## Routes

| Route | Who | Effect |
|---|---|---|
| `GET /public/events/{eventId}/incentive` | anyone | the campaign of a public event, or `null` |
| `POST /social-events/events/{eventId}/incentive/claim` | signed-in account | issues every earned voucher not yet issued; answers the account's state |
| `POST /social-events/events/{eventId}/incentive/email-code` | signed-in, unverified account | emails a code |
| `POST /social-events/events/{eventId}/incentive/email-code/confirm` | signed-in account | checks the code, records the verified email, then claims |
| `POST /social-events/events/{eventId}/incentive/redeem` | event team | marks the voucher used |
| `GET /social-events/events/{eventId}/incentive/summary` | event team | vouchers issued and redeemed per action |

Nothing hooks into sign-up, following or moments. `claim` reads what the
account has already done, in one statement, and inserts with
`ON CONFLICT DO NOTHING`; it is safe to repeat and the web calls it whenever
the section loads. Vouchers are issued from `starts_at` until `valid_until`.

The public read and the three account routes require the event to be in the
public projection (`directory_public_rsvp_event`) and not suppressed, so a
draft event shows no offer.

## Redemption

The event team is the event's stored organizer, an administrator the organizer
delegated the event to (EVT-ADMIN-DELEGATION-001), or a strict administrator.
For BLUE NIGHT the event is owned by a TDF account and only TDF staff are
delegated; Blue Records and the venue get no access.

`redeem` locks the voucher row and answers, with a stable code at the start of
the body:

| Case | Status | Code |
|---|---|---|
| no voucher of this event has that code, or the text is not a voucher code | 404 | `incentive_voucher_unknown` |
| already redeemed | 409 | `incentive_voucher_used` |
| before `valid_from` | 409 | `incentive_voucher_early` |
| at or after `valid_until` | 409 | `incentive_voucher_expired` |
| otherwise | 200 | the action, what to hand over and the holder's name |

Two scans of one voucher give one redemption and one refusal. A redemption is
not reversible through the API.

## Web

`EventIncentiveSection` is mounted on the public event page (`/eventos/{id}`)
and on the community event page (`/social/eventos/{id}`). It renders nothing
for an event without a campaign.

- A visitor sees the offer, the actions and a button to create an account that
  returns to the event. The printed entry QR points to `/eventos/{id}?signup=1`,
  which does the same in one step.
- A signed-in account sees each action with its voucher QR, a button to save
  the voucher as an image, or the control that completes the action. An
  unverified account is asked for the emailed code first.
- The event team also sees the redemption desk: a typed code, the camera
  scanner of the ticket check-in with voucher wording, and the counts.

The voucher QR encodes the bare code and is drawn in the browser.

## Not covered

- No mobile app screens.
- No endpoint to create or edit a campaign, and no way to undo a redemption.
- No rate limit beyond the email code's; `claim` costs a few indexed reads.
- The "account" voucher goes to any account created after `starts_at`, wherever
  it signed up; the campaign does not record that it came from the entry QR.
- Stock is not decremented in the inventory module; the summary is the count
  to reconcile against.

## Tests

- `tdf-hq/test/TDF/EventIncentiveSpec.hs`: the rule without a database, and
  on the disposable PostgreSQL runner (`scripts/test-event-incentive.sh`) one
  voucher per action, no second voucher after undoing and repeating, older and
  unverified accounts, the email code, redemption once inside the window and
  for its own event, and the counts.
- `tdf-hq-ui/src/components/events/eventIncentive.logic.test.ts` and
  `EventIncentiveSection.test.tsx`: wording, the visitor, account and team
  views.
