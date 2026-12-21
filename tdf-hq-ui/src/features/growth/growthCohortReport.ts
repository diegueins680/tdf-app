import { z } from 'zod';

const DAY_MS = 86400000;
export const MAX_GROWTH_REPORT_BYTES = 65536;
const timestamp = z.string().datetime({ offset: true });
const count = z.number().int().nonnegative().max(Number.MAX_SAFE_INTEGER);
const rate = z.number().min(0).max(100).nullable();
const cohort = z.object({
  start_utc: timestamp,
  end_utc: timestamp,
  recorded_signups: count,
  recorded_first_values_within_7d: count,
  activation_percent: rate,
}).strict().refine((v) => {
  if (v.recorded_first_values_within_7d > v.recorded_signups) return false;
  if (v.recorded_signups === 0) return v.activation_percent === null;
  return v.activation_percent !== null && Math.abs(v.activation_percent - 100 * v.recorded_first_values_within_7d / v.recorded_signups) <= 0.0050001;
});
const schema = z.object({
  schema_version: z.literal(2),
  cutoff_utc: timestamp,
  collected_at: timestamp,
  source: z.literal('postgresql-read-only-aggregate'),
  evidence: z.literal('supplied aggregate export; not independently verified'),
  cohorts: z.object({ current: cohort, previous: cohort }).strict(),
  activation_change_percentage_points: z.number().min(-100).max(100).nullable(),
  unavailable: z.object({
    verified_human_signups: z.null(),
    D7_retention: z.null(),
    verified_referral_coefficient: z.null(),
    campaign_attributed_conversions: z.null(),
    weekly_active_users: z.null(),
  }).strict(),
  limitations: z.array(z.string().max(500)).max(10),
}).strict().superRefine((v, ctx) => {
  const cutoff = Date.parse(v.cutoff_utc);
  const current = v.cohorts.current;
  const previous = v.cohorts.previous;
  const expected = [cutoff - 14 * DAY_MS, cutoff - 7 * DAY_MS, cutoff - 21 * DAY_MS, cutoff - 14 * DAY_MS];
  const actual = [current.start_utc, current.end_utc, previous.start_utc, previous.end_utc].map(Date.parse);
  if (!Number.isFinite(cutoff) || Date.parse(v.collected_at) < cutoff || actual.some((x, i) => x !== expected[i])) {
    ctx.addIssue({ code: z.ZodIssueCode.custom, message: 'Mismatched mature cohort windows' });
  }
  const delta = v.activation_change_percentage_points;
  const comparable = current.recorded_signups > 0 && previous.recorded_signups > 0;
  if (!comparable ? delta !== null : delta === null || Math.abs(delta - 100 * (
      current.recorded_first_values_within_7d / current.recorded_signups
      - previous.recorded_first_values_within_7d / previous.recorded_signups)) > 0.0050001) {
    ctx.addIssue({ code: z.ZodIssueCode.custom, message: 'Mismatched activation change' });
  }
});

export type GrowthCohortReport = z.infer<typeof schema>;
export function parseGrowthCohortReport(raw: string): GrowthCohortReport {
  if (new TextEncoder().encode(raw).byteLength > MAX_GROWTH_REPORT_BYTES) throw new Error('Report too large');
  return schema.parse(JSON.parse(raw) as unknown);
}
