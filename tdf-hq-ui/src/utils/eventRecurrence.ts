import { DateTime } from 'luxon';

/**
 * EVT-SERIES-001: how an event repeats. Every later date is computed here in
 * the event's own time zone, so it keeps the same local hour; the server only
 * receives the resulting instants.
 */
export type EventRepeatFrequency = 'weekly' | 'biweekly' | 'monthly';

export interface EventRepeatDraft {
  frequency: EventRepeatFrequency;
  /** Last day that may hold a date, `yyyy-MM-dd` in the event's time zone. */
  until: string;
}

/** The server accepts at most a year of weekly dates. */
export const MAX_REPEAT_DATES = 52;

/** The server refuses a date more than 400 days (of 24 hours) after the event. */
export const MAX_REPEAT_SPAN_DAYS = 400;

const UNTIL_FORMAT = 'yyyy-MM-dd';

/** The form's choices, in order. The browser computes the dates of each. */
export const REPEAT_LABELS: Readonly<Record<EventRepeatFrequency, string>> = {
  weekly: 'Cada semana',
  biweekly: 'Cada 2 semanas',
  monthly: 'Cada mes, el mismo día de la semana',
};

export const repeatFrequencies = (): EventRepeatFrequency[] =>
  Object.keys(REPEAT_LABELS) as EventRepeatFrequency[];

export function isEventRepeatFrequency(value: unknown): value is EventRepeatFrequency {
  return typeof value === 'string' && (repeatFrequencies() as string[]).includes(value);
}

/** Three months after the event, a sensible first answer for "until when". */
export function defaultRepeatUntil(start: DateTime): string {
  return start.plus({ months: 3 }).toFormat(UNTIL_FORMAT);
}

// The ordinal of the event's weekday within its month; a fifth one is "the last".
function weekOfMonth(start: DateTime): number {
  return Math.ceil(start.day / 7);
}

function monthlyDate(start: DateTime, monthsLater: number): DateTime {
  const month = start.startOf('month').plus({ months: monthsLater });
  const week = weekOfMonth(start);
  let day: number;
  if (week >= 5) {
    const lastDay = month.endOf('month');
    day = lastDay.day - ((lastDay.weekday - start.weekday + 7) % 7);
  } else {
    day = 1 + ((start.weekday - month.weekday + 7) % 7) + (week - 1) * 7;
  }
  return month.set({ day, hour: start.hour, minute: start.minute, second: 0, millisecond: 0 });
}

function nthDate(start: DateTime, frequency: EventRepeatFrequency, n: number): DateTime {
  if (frequency === 'monthly') return monthlyDate(start, n);
  return start.plus({ weeks: frequency === 'biweekly' ? 2 * n : n });
}

/**
 * The dates after `start` up to the end of `until`, at most
 * {@link MAX_REPEAT_DATES} and within {@link MAX_REPEAT_SPAN_DAYS} of `start`.
 * `truncated` says a later date was left out.
 */
export function repeatStarts(
  start: DateTime,
  repeat: EventRepeatDraft,
): { starts: DateTime[]; truncated: boolean } {
  const last = DateTime.fromFormat(repeat.until, UNTIL_FORMAT, { zone: start.zone }).endOf('day');
  if (!start.isValid || !last.isValid) return { starts: [], truncated: false };
  const latest = start.plus({ milliseconds: MAX_REPEAT_SPAN_DAYS * 86_400_000 });
  const starts: DateTime[] = [];
  for (let n = 1; ; n += 1) {
    const next = nthDate(start, repeat.frequency, n);
    if (next > last) return { starts, truncated: false };
    if (starts.length === MAX_REPEAT_DATES || next > latest) return { starts, truncated: true };
    starts.push(next);
  }
}

/**
 * Later dates whose local hour a daylight-saving change moves or makes happen
 * twice. Such a date would not keep the event's hour, so it must be resolved
 * before the series is created.
 */
export function shiftedRepeatStarts(start: DateTime, starts: readonly DateTime[]): DateTime[] {
  const clock = start.toFormat('HH:mm');
  return starts.filter((date) => date.toFormat('HH:mm') !== clock || date.getPossibleOffsets().length > 1);
}

function weekdayPlural(start: DateTime): string {
  const name = start.setLocale('es').toFormat('cccc');
  return /[ao]$/.test(name) ? `${name}s` : name;
}

function ordinal(week: number): string {
  if (week >= 5) return 'último';
  return ['primer', 'segundo', 'tercer', 'cuarto'][week - 1] ?? 'último';
}

/** "Cada jueves", "Cada 2 semanas, los jueves" or "El primer jueves de cada mes". */
export function describeRepeat(start: DateTime, frequency: EventRepeatFrequency): string {
  if (frequency === 'weekly') return `Cada semana, los ${weekdayPlural(start)}`;
  if (frequency === 'biweekly') return `Cada 2 semanas, los ${weekdayPlural(start)}`;
  return `El ${ordinal(weekOfMonth(start))} ${start.setLocale('es').toFormat('cccc')} de cada mes`;
}

/** "jue 18 dic" for a list of dates. */
export function shortRepeatDate(date: DateTime): string {
  return date.setLocale('es').toFormat('ccc d LLL');
}
