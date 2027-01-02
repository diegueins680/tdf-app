import { useEffect, useMemo, useRef } from 'react';
import { useMutation, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Card, CardContent, Stack, TextField, Typography } from '@mui/material';
import { DateTime } from 'luxon';
import { SocialEventsAPI, type SocialEventDTO } from '../../api/socialEvents';
import { useOwnedSessionDraft } from '../../session/useOwnedSessionDraft';
import { friendlyErrorMessage } from '../../api/errorMessage';

const LOCAL_DATE_TIME_FORMAT = "yyyy-LL-dd'T'HH:mm";

export interface EventScheduleDraft { start: string; end: string }

/**
 * The clock times being edited, kept with the saved schedule they were read
 * from. A background refresh leaves unsaved edits in place, so the form must
 * remember which schedule those edits started from.
 */
interface EditedSchedule extends EventScheduleDraft {
  shownStart: string | null;
  shownEnd: string | null;
  timezone: string;
}

const toLocalInput = (value: string | null | undefined, timezone: string): string => {
  if (!value) return '';
  const date = DateTime.fromISO(value, { zone: 'utc' }).setZone(timezone);
  return date.isValid ? date.toFormat(LOCAL_DATE_TIME_FORMAT) : '';
};

const sameInstant = (left: string | null | undefined, right: string | null | undefined): boolean => {
  if (!left || !right) return !left && !right;
  return Date.parse(left) === Date.parse(right);
};

/**
 * Reads the two clock times in the event's own timezone. A time that a
 * daylight-saving change skips or repeats is refused: saving it would move the
 * event to an hour the organizer did not choose.
 */
export function parseEventSchedule(draft: EventScheduleDraft, timezone: string): { eventStart: string; eventEnd: string | null } {
  const read = (value: string, label: string): DateTime => {
    const parsed = DateTime.fromFormat(value, LOCAL_DATE_TIME_FORMAT, { zone: timezone });
    if (!parsed.isValid) throw new Error(`Selecciona ${label} con fecha y hora.`);
    if (parsed.toFormat(LOCAL_DATE_TIME_FORMAT) !== value || parsed.getPossibleOffsets().length > 1) {
      throw new Error('Esa hora cambia por el horario de verano. Selecciona otra hora.');
    }
    return parsed;
  };
  const start = read(draft.start, 'el inicio');
  const end = draft.end ? read(draft.end, 'el fin') : null;
  if (end && end.toMillis() <= start.toMillis()) throw new Error('El evento debe terminar después de empezar.');
  const eventStart = start.toUTC().toISO();
  const eventEnd = end ? end.toUTC().toISO() : null;
  if (!eventStart || (end && !eventEnd)) throw new Error('No se pudo interpretar la fecha del evento.');
  return { eventStart, eventEnd };
}

/**
 * Lets the organizer or a delegated event administrator move an event's start
 * and end. It reads the event immediately before the existing full-event PUT,
 * so the save keeps the title, description, venue, capacity and lineup that
 * are current at that moment, and it stops when someone else already moved the
 * schedule that this form was showing.
 */
export default function EventScheduleEditor({ event, ownerId, fallbackTimezone }: { event: SocialEventDTO; ownerId: number; fallbackTimezone: string }) {
  const queryClient = useQueryClient();
  const mounted = useRef(true);
  useEffect(() => { mounted.current = true; return () => { mounted.current = false; }; }, []);
  const timezone = event.eventTimezone ?? fallbackTimezone;
  const baseline = useMemo<EditedSchedule>(
    () => ({
      start: toLocalInput(event.eventStart, timezone),
      end: toLocalInput(event.eventEnd, timezone),
      shownStart: event.eventStart ?? null,
      shownEnd: event.eventEnd ?? null,
      timezone,
    }),
    [event.eventStart, event.eventEnd, timezone],
  );
  const editor = useOwnedSessionDraft({ ownerId, scope: `schedule:${event.eventId}`, baseline, empty: baseline });
  const changed = editor.draft.start !== baseline.start || editor.draft.end !== baseline.end;
  // Unsaved edits that began on a schedule someone has since replaced.
  const outdated = !sameInstant(editor.draft.shownStart, baseline.shownStart)
    || !sameInstant(editor.draft.shownEnd, baseline.shownEnd) || editor.draft.timezone !== baseline.timezone;
  const mutation = useMutation({
    mutationFn: async (attempt: { draft: EditedSchedule; isCurrentOwner: () => boolean }) => {
      const ensureOwner = () => { if (!mounted.current || !attempt.isCurrentOwner()) throw new Error('Tu sesión cambió. Vuelve al evento antes de guardar.'); };
      ensureOwner();
      const schedule = parseEventSchedule(attempt.draft, attempt.draft.timezone);
      const latest = await SocialEventsAPI.getEvent(event.eventId!);
      ensureOwner();
      if (!sameInstant(latest.eventStart, attempt.draft.shownStart) || !sameInstant(latest.eventEnd, attempt.draft.shownEnd)
        || (latest.eventTimezone ?? fallbackTimezone) !== attempt.draft.timezone) {
        throw new Error('Alguien más cambió el horario de este evento. Recarga la página y revisa antes de guardar.');
      }
      return SocialEventsAPI.updateEvent(event.eventId!, {
        eventTitle: latest.eventTitle,
        eventStart: schedule.eventStart,
        eventEnd: schedule.eventEnd,
        eventDescription: latest.eventDescription,
        eventTimezone: latest.eventTimezone,
        eventVenueId: latest.eventVenueId,
        eventPriceCents: latest.eventPriceCents,
        eventCapacity: latest.eventCapacity,
        eventTypeId: latest.eventTypeId,
        eventArtists: latest.eventArtists.flatMap((artist) => artist.artistId ? [{ artistId: artist.artistId, artistName: '' }] : []),
      });
    },
    onSuccess: (_saved, attempt) => {
      if (!mounted.current || !attempt.isCurrentOwner()) return;
      editor.acknowledgeSave(attempt.draft);
      void queryClient.invalidateQueries({ queryKey: ['social-event', event.eventId] });
      void queryClient.invalidateQueries({ queryKey: ['social-events'] });
      void queryClient.invalidateQueries({ queryKey: ['public-upcoming-events'] });
    },
  });
  const edit = (field: keyof EventScheduleDraft, value: string) => {
    mutation.reset();
    editor.setDraft((current) => ({ ...current, [field]: value }));
  };
  return <Card variant="outlined" component="section" aria-labelledby="event-schedule-title">
    <CardContent><Stack spacing={1.5}>
      <Typography id="event-schedule-title" component="h2" variant="h6">Fecha y horario</Typography>
      <Typography variant="body2">Cambia cuándo empieza y termina el evento. Las horas están en la zona horaria del evento ({editor.draft.timezone}).</Typography>
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5}>
        <TextField label="Empieza" type="datetime-local" value={editor.draft.start} disabled={!editor.ready || mutation.isPending}
          onChange={(change) => edit('start', change.target.value)} InputLabelProps={{ shrink: true }} />
        <TextField label="Termina" type="datetime-local" value={editor.draft.end} disabled={!editor.ready || mutation.isPending}
          onChange={(change) => edit('end', change.target.value)} InputLabelProps={{ shrink: true }}
          helperText="Opcional" />
      </Stack>
      {outdated && <Alert severity="warning">Alguien más cambió el horario de este evento mientras lo editabas. Recarga la página y revisa antes de guardar.</Alert>}
      <Typography variant="caption" color="text.secondary">
        Guardar no envía avisos: cuéntale el cambio a quienes ya confirmaron o compraron entradas, y revisa si el afiche, la descripción o el cronograma mencionan la hora anterior.
      </Typography>
      <Button variant="outlined" sx={{ alignSelf: 'flex-start' }} disabled={!editor.ready || !changed || mutation.isPending || mutation.isSuccess}
        onClick={() => mutation.mutate({ draft: editor.draft, isCurrentOwner: editor.isCurrentOwner })}>
        {mutation.isPending ? 'Guardando horario…' : 'Guardar horario'}
      </Button>
      {mutation.isError && <Alert severity="error">{friendlyErrorMessage(mutation.error, 'No se pudo guardar el horario.')}</Alert>}
      {mutation.isSuccess && <Alert severity="success" role="status">Horario guardado.</Alert>}
    </Stack></CardContent>
  </Card>;
}
