# Events that repeat

EVT-SERIES-001 describes how the manager of one event copies it to later dates
as a series. It is derived from `tdf-hq/src/TDF/Server/EventSeries.hs`
(`eventSeriesServer`, `validateRepeatStarts`), `copyRepeatedEventArt` in
`tdf-hq/src/TDF/Server/SocialEventsHandlers.hs`, the migration
`2026-12-17_social_event_series` and the web event creator. It describes the
shipped behaviour with finite tests; it is not a proof.

Before this contract a weekly event, such as a Thursday jam, was created by
hand once per date and nothing recorded that the dates belonged together.

## Model

Every date is an ordinary `social_event` with its own page, tickets, RSVPs and
memories. A series adds two tables:

- `social_event_series`: one row per series, with the organizer it was created
  for and when.
- `social_event_series_member`: which events belong to it. An event belongs to
  at most one series (`unique_social_event_series_member`). Deleting an event
  removes only its membership; deleting a series removes only its memberships.

The server stores no rule such as "every Thursday", only the dates. The rule is
computed in the browser, in the event's time zone, so each date keeps the same
local hour across daylight saving changes.

## Route

`POST /social-events/events/{eventId}/repeat` with `{ "erStarts": [instant, …] }`
answers the series: its id and every date, the original first. It requires an
authenticated session and an event visible to the caller.

Under the event row lock (`lockSocialEventForMutation`) the server checks, in
this order:

1. The event has a stored organizer (403 otherwise).
2. The caller is the organizer or a delegated administrator of the event
   (EVT-ADMIN-DELEGATION-001) (403).
3. The event was not imported from an external source (409).
4. The event is not already part of a series (409). A copy cannot be repeated
   either, because it already belongs to one.
5. The dates (`validateRepeatStarts`, 422): at least one, at most 52, strictly
   increasing, every one after the event's start and none more than 400 days
   after it.

It then creates the series, adds the event and inserts one copy per date. A
copy takes every field of the event except its start, end, lifecycle state and
timestamps: the start is the given date, the end keeps the event's duration,
and the state is the lifecycle's initial state, as for any new event. Each copy
also receives the event's lineup (`event_artist`), collaborators
(`event_logistics_member`) and delegated administrators (`event_admin_member`).
Everything happens in one transaction: a refusal creates nothing.

Ticket tiers, sale approval (EVT-TICKET-SALE-001), RSVPs, invitations,
memories, budget and logistics plans are not copied: each date starts without
them.

### Art

Deleting an event removes its asset folder, so a copy must not depend on the
original's file. After the transaction, when the event's art is a file uploaded
to the event's own folder, the server copies the file into each copy's folder
and points the copy at it. Art at any other address is kept as it is. If a copy
fails, that date keeps the original's address, which still shows the art, and
the failure is written to the log buffer.

## Web creator

The event creator offers "Se repite": no, every week, every two weeks, or every
month on the same weekday (the first to fourth, or the last when the event falls
on the fifth). An end day is required and defaults to three months after the
event. The form shows how many dates will be created and which ones, and never
asks for more than 52.

After creating the event the creator saves the lineup, art and collaborators
and then asks the server to repeat it. When one of those steps failed, the later
dates wait, and the organizer creates them with one button after fixing what is
missing, so no copy starts out incomplete.

Publishing from the creator publishes every date, one after another, with the
same rule as a single event. A date that cannot be published is reported and
can be retried. When the dates are created after the event was already
published, they are published too.

## Not covered

- Editing, moving or cancelling every date at once. Each date is edited on its
  own.
- Showing the series on an event's page, or grouping its dates in listings.
- The mobile app, which has no repeat option.
