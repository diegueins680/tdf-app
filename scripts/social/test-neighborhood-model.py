import re
import runpy
import sqlite3
import unittest
from contextlib import closing
from pathlib import Path

model = runpy.run_path(str(Path(__file__).with_name('train-neighborhood.py')))


class NeighborhoodFixture(unittest.TestCase):
    def test_only_enables_runtime_singleton(self):
        sql = Path(__file__).with_name('music-neighborhood-test.sql').read_text()
        update = re.search(r'UPDATE\s+social_v2_runtime\b[^;]*;', sql, re.IGNORECASE)
        self.assertIsNotNone(update)
        # Omit the production CHECK (singleton) so an unscoped update is observable.
        with closing(sqlite3.connect(':memory:')) as db:
            db.execute('CREATE TABLE social_v2_runtime(singleton boolean PRIMARY KEY, enabled boolean)')
            db.execute('INSERT INTO social_v2_runtime VALUES (true,false),(false,false)')
            db.execute(update.group())
            self.assertEqual(db.execute('SELECT singleton FROM social_v2_runtime WHERE enabled').fetchall(), [(1,)])


class TemporalRanking(unittest.TestCase):
    def test_mature_labels_and_fit_precedence(self):
        rows = []
        for mode in ('artist', 'collaborator'):
            for day in (1, 20):
                for i in (0, 1):
                    rows.append(dict(mode=mode, slate=f'{mode}-{day}', shown_at=f'2026-01-{day:02}T00:00Z',
                                     label_ready_at=f'2026-01-{day+1:02}T00:00Z', outcome=str(i),
                                     fit=1, genres=1+3*i, mutual=1-i, tie_order=i, newcomer='1', niche='1'))
        rows.append(dict(rows[0], label_ready_at='2026-03-01T00:00Z'))
        result = model['train'](rows, model['instant']('2026-01-15T00:00Z'), model['instant']('2026-02-01T00:00Z'))
        for mode in ('artist', 'collaborator'):
            self.assertEqual(result[mode]['train_rows'], 2)
            for metrics in result[mode]['evaluation'].values():
                self.assertEqual(metrics['baseline']['mrr'], 0.5)
                self.assertEqual(metrics['model']['mrr'], 1)
        self.assertEqual(model['evaluate']([dict(rows[0], fit=3), rows[1]], [10, 0])['mrr'], 0.5)


if __name__ == '__main__':
    unittest.main()
