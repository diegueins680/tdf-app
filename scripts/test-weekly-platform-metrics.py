import copy
import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('metrics', Path(__file__).with_name('weekly-platform-metrics.py'))
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)


class WeeklyMetrics(unittest.TestCase):
    def fixture(self):
        return {'schema_version': 1, 'source': 'postgresql-read-only-aggregate',
                'cutoff_utc': '2026-10-30T13:40:00+00:00', 'collected_at': '2026-10-30T14:00:00Z',
                'periods': {'current': dict(zip(m.COUNTS, [3, 2, 8])),
                            'previous': dict(zip(m.COUNTS, [0, 4, 6]))}}

    def test_equivalent_offsets_and_half_open_windows(self):
        sql = m.query('2026-10-30T08:40:00-05:00')
        self.assertEqual(sql, m.query('2026-10-30T13:40:00Z'))
        for stamp in ('2026-10-16T13:40:00', '2026-10-23T13:40:00', '2026-10-30T13:40:00'):
            self.assertIn(stamp, sql)
        self.assertIn('READ ONLY', sql)
        self.assertIn(' < end_at', sql)
        self.assertNotIn('primary_email', sql)

    def test_deltas_zero_denominator_and_unknowns(self):
        result = m.summarize(self.fixture(), '2026-10-30T08:40:00-05:00')
        self.assertIsNone(result['metrics']['recorded_signups']['percent_change'])
        self.assertEqual(result['metrics']['recorded_first_values']['percent_change'], -50)
        self.assertTrue(all(v is None for v in result['unavailable'].values()))
        self.assertEqual(result['cutoff'], '2026-10-30T08:40:00-05:00')

    def test_refuses_incomplete_negative_boolean_and_private_fields(self):
        changes = [lambda d: d['periods'].pop('previous'),
                   lambda d: d['periods']['current'].update(recorded_signups=-1),
                   lambda d: d['periods']['current'].update(recorded_signups=True),
                   lambda d: d.update(email='private@example.test'),
                   lambda d: d.update(collected_at='2026-10-29T14:00:00Z')]
        for change in changes:
            data = copy.deepcopy(self.fixture()); change(data)
            with self.assertRaises(ValueError):
                m.summarize(data, '2026-10-30T13:40:00Z')

    def test_refuses_stale_cutoff_and_injected_or_naive_dates(self):
        with self.assertRaises(ValueError):
            m.summarize(self.fixture(), '2026-10-31T13:40:00Z')
        for value in ('2026-10-30T08:40:00', "2026-10-30'; DROP TABLE party;--"):
            with self.assertRaises(ValueError): m.query(value)


class MatureCohorts(unittest.TestCase):
    def fixture(self):
        return {'schema_version': 2, 'source': 'postgresql-read-only-aggregate',
                'cutoff_utc': '2026-11-30T07:00:00Z', 'collected_at': '2026-11-30T08:00:00Z',
                'periods': {'current': dict(zip(m.COHORT_COUNTS, [10, 4])),
                            'previous': dict(zip(m.COHORT_COUNTS, [8, 2]))}}

    def test_mature_windows_and_exact_observation(self):
        sql = m.cohort_query('2026-11-30T02:00:00-05:00')
        self.assertEqual(sql, m.cohort_query('2026-11-30T07:00:00Z'))
        for stamp in ('2026-11-09T07:00:00', '2026-11-16T07:00:00', '2026-11-23T07:00:00'):
            self.assertIn(stamp, sql)
        self.assertIn('READ ONLY', sql)
        self.assertIn('interval \'168 hours\'', sql)
        self.assertIn('p.first_value_completed_at >= p.signup_completed_at', sql)
        self.assertIn('p.signup_completed_at < end_at', sql)
        self.assertNotIn('primary_email', sql)

    def test_conversion_is_within_same_mature_cohort(self):
        result = m.summarize_cohorts(self.fixture(), '2026-11-30T07:00:00Z')
        self.assertEqual(result['cohorts']['current']['activation_percent'], 40)
        self.assertEqual(result['cohorts']['previous']['activation_percent'], 25)
        self.assertEqual(result['activation_change_percentage_points'], 15)
        self.assertIsNone(result['unavailable']['D7_retention'])

    def test_empty_cohort_is_not_zero_conversion(self):
        data = self.fixture()
        data['periods']['previous'] = dict(zip(m.COHORT_COUNTS, [0, 0]))
        result = m.summarize_cohorts(data, '2026-11-30T07:00:00Z')
        self.assertIsNone(result['cohorts']['previous']['activation_percent'])
        self.assertIsNone(result['activation_change_percentage_points'])

    def test_rejects_invalid_or_private_exports(self):
        changes = [lambda d: d['periods']['current'].update(recorded_first_values_within_7d=11),
                   lambda d: d['periods']['current'].update(recorded_signups=True),
                   lambda d: d['periods']['current'].update(email='private@example.test'),
                   lambda d: d['periods'].pop('previous'),
                   lambda d: d.update(schema_version=1),
                   lambda d: d.update(collected_at='2026-11-29T07:00:00Z')]
        for change in changes:
            data = self.fixture(); change(data)
            with self.assertRaises(ValueError):
                m.summarize_cohorts(data, '2026-11-30T07:00:00Z')


if __name__ == '__main__':
    unittest.main()
