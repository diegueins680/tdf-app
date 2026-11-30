import { describe, expect, it } from '@jest/globals';
import { parseGrowthCohortReport, MAX_GROWTH_REPORT_BYTES } from './growthCohortReport';

const fixture = () => ({
  schema_version: 2, cutoff_utc: '2026-11-30T07:00:00+00:00', collected_at: '2026-11-30T08:00:00Z',
  source: 'postgresql-read-only-aggregate', evidence: 'supplied aggregate export; not independently verified',
  cohorts: {
    current: { start_utc: '2026-11-16T07:00:00Z', end_utc: '2026-11-23T07:00:00Z', recorded_signups: 10, recorded_first_values_within_7d: 4, activation_percent: 40 },
    previous: { start_utc: '2026-11-09T07:00:00Z', end_utc: '2026-11-16T07:00:00Z', recorded_signups: 8, recorded_first_values_within_7d: 2, activation_percent: 25 },
  },
  activation_change_percentage_points: 15,
  unavailable: { verified_human_signups: null, D7_retention: null, verified_referral_coefficient: null, campaign_attributed_conversions: null, weekly_active_users: null },
  limitations: [],
});

describe('growth cohort report boundary', () => {
  it('accepts a coherent v2 aggregate with comparable windows', () => {
    expect(parseGrowthCohortReport(JSON.stringify(fixture())).activation_change_percentage_points).toBe(15);
  });
  it('rejects private fields, malformed input and oversized files', () => {
    expect(() => parseGrowthCohortReport(JSON.stringify({ ...fixture(), email: 'private@example.test' }))).toThrow();
    expect(() => parseGrowthCohortReport('not json')).toThrow();
    expect(() => parseGrowthCohortReport('x'.repeat(MAX_GROWTH_REPORT_BYTES + 1))).toThrow();
  });
  it('rejects impossible counts, rates and observation windows', () => {
    const bad = fixture();
    bad.cohorts.current.recorded_first_values_within_7d = 11;
    expect(() => parseGrowthCohortReport(JSON.stringify(bad))).toThrow();
    const badRate = fixture();
    badRate.activation_change_percentage_points = 99;
    expect(() => parseGrowthCohortReport(JSON.stringify(badRate))).toThrow();
    const badDate = fixture();
    badDate.cohorts.current.end_utc = '2026-11-24T07:00:00Z';
    expect(() => parseGrowthCohortReport(JSON.stringify(badDate))).toThrow();
  });
});
