import { DateTime } from 'luxon';

import {
  MAX_REPEAT_DATES,
  MAX_REPEAT_SPAN_DAYS,
  defaultRepeatUntil,
  describeRepeat,
  repeatStarts,
  shiftedRepeatStarts,
} from './eventRecurrence';

// EVT-SERIES-001: later dates keep the event's local hour in its own zone.
describe('event recurrence', () => {
  const thursday = DateTime.fromISO('2026-12-17T20:00', { zone: 'America/Guayaquil' });
  const local = (dates: DateTime[]) => dates.map((date) => date.toFormat("yyyy-LL-dd'T'HH:mm"));

  it('repeats every week or every two weeks up to the end of the last day', () => {
    expect(local(repeatStarts(thursday, { frequency: 'weekly', until: '2027-01-07' }).starts))
      .toEqual(['2026-12-24T20:00', '2026-12-31T20:00', '2027-01-07T20:00']);
    expect(local(repeatStarts(thursday, { frequency: 'biweekly', until: '2027-01-20' }).starts))
      .toEqual(['2026-12-31T20:00', '2027-01-14T20:00']);
  });

  it('repeats monthly on the same weekday of the month, or on the last one', () => {
    expect(local(repeatStarts(thursday, { frequency: 'monthly', until: '2027-02-28' }).starts))
      .toEqual(['2027-01-21T20:00', '2027-02-18T20:00']);
    const fifth = DateTime.fromISO('2026-12-31T20:00', { zone: 'America/Guayaquil' });
    expect(local(repeatStarts(fifth, { frequency: 'monthly', until: '2027-03-01' }).starts))
      .toEqual(['2027-01-28T20:00', '2027-02-25T20:00']);
    expect(describeRepeat(thursday, 'monthly')).toBe('El tercer jueves de cada mes');
    expect(describeRepeat(fifth, 'monthly')).toBe('El último jueves de cada mes');
  });

  it('keeps the local hour across a daylight saving change', () => {
    const newYork = DateTime.fromISO('2027-03-04T20:00', { zone: 'America/New_York' });
    const [first, second] = repeatStarts(newYork, { frequency: 'weekly', until: '2027-03-18' }).starts;
    expect(first?.toISO()).toBe('2027-03-11T20:00:00.000-05:00');
    expect(second?.toISO()).toBe('2027-03-18T20:00:00.000-04:00');
  });

  it('stops at the server limit and says a later date was left out', () => {
    const { starts, truncated } = repeatStarts(thursday, { frequency: 'weekly', until: '2028-12-31' });
    expect(starts).toHaveLength(MAX_REPEAT_DATES);
    expect(truncated).toBe(true);
    expect(repeatStarts(thursday, { frequency: 'weekly', until: '2026-12-20' })).toEqual({ starts: [], truncated: false });
  });

  it('stops within the server 400-day span even with fewer dates than the limit', () => {
    const { starts, truncated } = repeatStarts(thursday, { frequency: 'monthly', until: '2028-12-31' });
    expect(truncated).toBe(true);
    expect(starts.length).toBeLessThan(MAX_REPEAT_DATES);
    const latest = thursday.plus({ milliseconds: MAX_REPEAT_SPAN_DAYS * 86_400_000 });
    expect(starts.every((date) => date <= latest)).toBe(true);
    expect(local(starts).at(-1)).toBe('2028-01-20T20:00');
  });

  it('finds the dates a daylight-saving change moves off the event hour', () => {
    const night = DateTime.fromISO('2027-03-07T02:30', { zone: 'America/New_York' });
    const { starts } = repeatStarts(night, { frequency: 'weekly', until: '2027-03-21' });
    expect(local(shiftedRepeatStarts(night, starts))).toEqual(['2027-03-14T03:30']);
    expect(shiftedRepeatStarts(thursday, repeatStarts(thursday, { frequency: 'weekly', until: '2027-12-31' }).starts)).toEqual([]);
  });

  it('describes the rule in words and suggests three months', () => {
    expect(describeRepeat(thursday, 'weekly')).toBe('Cada semana, los jueves');
    const saturday = DateTime.fromISO('2026-12-19T20:00', { zone: 'America/Guayaquil' });
    expect(describeRepeat(saturday, 'biweekly')).toBe('Cada 2 semanas, los sábados');
    expect(defaultRepeatUntil(thursday)).toBe('2027-03-17');
  });
});
