# Changing an event's date and time from its page (EVT-SCHEDULE-EDIT-001)

Source: product owner request on 2026-12-23. The Jueves de Jam session of
24 December 2026 (event 243) had to move from 17:00–21:00 to 14:00–18:00. The
server accepted the change through the existing event update, but no screen
offered it: the event page let a manager change the poster, the lineup, ticket
types and publication, and nothing else. The change for event 243 was made with
the existing update route on the same day; this requirement adds the control.

## Guarantees

1. The organizer or a delegated administrator of an event sees a "Fecha y
   horario" card on the event page with the start and the end in the event's
   own time zone. An event stored without a time zone uses the viewer's.
2. Saving is offered only after one of the two values changes. The end is
   optional; when present it must be after the start. A clock time that a
   daylight-saving change skips or repeats is refused instead of being moved.
3. Saving reads the event again and sends the existing full-event update with
   the title, description, time zone, venue, price, capacity, type and lineup
   read at that moment, and only the start and the end from the form. Poster,
   ticket link, visibility, currency, budget and workflow state are left out of
   the request, which the server treats as "keep".
4. When the start, end or time zone read at that moment differ from the ones
   the form was showing, nothing is written and the manager is asked to reload.
5. A save started by one account, or from a page that was left, does not
   continue after the session changes or the page closes.
6. The card states that saving sends no notice, so the manager tells the
   people who confirmed or bought tickets and checks the poster, the
   description and the logistics schedule.

## Not covered

- The server does not compare versions on the event update. Two managers who
  change different fields within the same second can still overwrite each
  other; guarantee 4 narrows this for the schedule only.
- Nobody is notified of a schedule change, and logistics activities, reminders
  and the other dates of a series are not moved.
- The mobile app has no event editing; this control exists on the web only.
- Title, description, venue, price and capacity still have no editing control
  after creation.

## Verification

`tdf-hq-ui/src/components/events/EventScheduleEditor.test.tsx` covers the time
zone shown, the fields sent and omitted, clearing the end, the refused order,
the stale schedule, session change and unmount during the read, retry after a
failed write, the fallback time zone and the daylight-saving refusal.
The server route and its authorization are unchanged.
