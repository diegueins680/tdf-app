#!/usr/bin/env python3
"""Fail-closed controls for the interval overlap and music numeric wire suites."""
import importlib.util
from itertools import islice
import json
from pathlib import Path
import shutil
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parent.parent


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, ROOT/path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


overlap = load('overlap', 'scripts/verify-interval-overlap.py')
wire = load('wire', 'scripts/verify-music-numeric-wire.py')
suite = overlap.smt_suite
report = load('report', 'scripts/verification-report.py')


def solve(problems):
    import z3
    results = {}
    for name, formula, expected in problems:
        solver = z3.Solver()
        solver.set(timeout=30_000)
        solver.add(formula)
        results[name] = (str(solver.check()), expected)
    return results


class OverlapTests(unittest.TestCase):
    def setUp(self):
        self.source = (ROOT/overlap.SOURCE).read_text()
        self.line = 'overlaps a b = ivStart a < ivEnd b && ivStart b < ivEnd a\n'
        self.assertEqual(self.source.count(self.line), 1)

    def test_current_source_meets_every_expectation_of_the_report_inventory(self):
        results = solve(overlap.problems({overlap.SOURCE: self.source}))
        self.assertEqual({k: v[1] for k, v in results.items()}, report.SUITES['overlap']['expectations'])
        self.assertTrue(all(actual == expected for actual, expected in results.values()))

    def test_wrong_predicates_are_refuted_not_proven(self):
        for body in ('ivStart a <= ivEnd b && ivStart b <= ivEnd a', 'ivStart a < ivEnd b',
                     'ivStart a < ivStart b && ivEnd b < ivEnd a', 'ivEnd a > ivStart b && ivEnd a < ivEnd b'):
            changed = self.source.replace(self.line, 'overlaps a b = ' + body + '\n')
            with self.subTest(body=body):
                first = next(iter(overlap.problems({overlap.SOURCE: changed})))
                self.assertEqual(first[0], 'overlap-equivalence')
                self.assertEqual(solve([first])['overlap-equivalence'][0], 'sat')

    def test_unsupported_source_shapes_fail_closed(self):
        changes = {
            'disjunction': self.line.replace('&&', '||'),
            'parenthesised call': 'overlaps a b = not (ivEnd a <= ivStart b) && ivStart b < ivEnd a\n',
            'other field': self.line.replace('ivEnd b', 'ivMid b'),
            'guards': 'overlaps a b\n  | ivStart a < ivEnd b = ivStart b < ivEnd a\n  | otherwise = False\n',
            'continuation line': self.line + '  && True\n',
            'second clause': self.line + 'overlaps _ _ = True\n',
        }
        for name, replacement in changes.items():
            with self.subTest(case=name), self.assertRaises(ValueError):
                list(overlap.problems({overlap.SOURCE: self.source.replace(self.line, replacement)}))
        for name, changed in {
            'field type': self.source.replace('{ ivStart :: !UTCTime', '{ ivStart :: !Reversed'),
            'shadowing field': self.source + '\nivEnd :: Interval -> UTCTime\nivEnd = ivStart\n',
            'missing': self.source.replace(self.line, ''),
        }.items():
            with self.subTest(case=name), self.assertRaises(ValueError):
                list(overlap.problems({overlap.SOURCE: changed}))


class NumericWireTests(unittest.TestCase):
    def setUp(self):
        self.haskell = (ROOT/wire.HASKELL).read_text()
        self.sql = (ROOT/wire.SQL).read_text()

    def problems(self, haskell=None, sql=None):
        return wire.problems({wire.HASKELL: haskell or self.haskell, wire.SQL: sql or self.sql})

    def test_current_sources_meet_every_expectation_of_the_report_inventory(self):
        results = solve(self.problems())
        self.assertEqual({k: v[1] for k, v in results.items()}, report.SUITES['numericwire']['expectations'])
        self.assertTrue(all(actual == expected for actual, expected in results.values()))

    def test_wrong_bounds_are_refuted_not_proven(self):
        wider = self.haskell.replace('maxNumericMinor = 9007199254740991', 'maxNumericMinor = 9007199254740995')
        self.assertNotEqual(wider, self.haskell)
        results = solve(islice(self.problems(haskell=wider), 2))
        self.assertEqual(results['numeric-exact'][0], 'sat')
        self.assertEqual(results['sql-agreement'][0], 'sat')
        narrower = self.sql.replace('AND 9007199254740991', 'AND 9007199254740990')
        self.assertNotEqual(narrower, self.sql)
        results = solve(islice(self.problems(sql=narrower), 2))
        self.assertEqual(results['numeric-exact'][0], 'unsat')
        self.assertEqual(results['sql-agreement'][0], 'sat')

    def test_unsupported_source_shapes_fail_closed(self):
        haskell = {
            'changed payload': self.haskell.replace('Number (fromIntegral amount)', 'Number (fromIntegral (amount + 1))'),
            'disjunctive guard': self.haskell.replace('amount >= negate maxNumericMinor && amount <= maxNumericMinor =',
                                                      'amount >= negate maxNumericMinor || amount <= maxNumericMinor ='),
            'other operand': self.haskell.replace('amount <= maxNumericMinor =', 'amount <= otherBound ='),
            'untyped bound': self.haskell.replace('maxNumericMinor :: Int64\n', ''),
            'bound above Int64': self.haskell.replace('maxNumericMinor = 9007199254740991',
                                                      'maxNumericMinor = 9223372036854775808'),
            'second bound': self.haskell + '\nmaxNumericMinor = 1\n',
        }
        for name, changed in haskell.items():
            self.assertNotEqual(changed, self.haskell, name)
            with self.subTest(case=name), self.assertRaises(ValueError):
                list(self.problems(haskell=changed))
        sql = {
            'extra statement': self.sql + '\nSELECT 1;\n',
            'disjunction': self.sql.replace('AND 9007199254740991', 'AND 9007199254740991 OR amount = 0'),
            'exclusive comparison': self.sql.replace('amount BETWEEN -9007199254740991 AND 9007199254740991',
                                                     'amount > -9007199254740991 AND amount < 9007199254740991'),
            'bound above bigint': self.sql.replace('AND 9007199254740991', 'AND 9223372036854775808'),
        }
        for name, changed in sql.items():
            self.assertNotEqual(changed, self.sql, name)
            with self.subTest(case=name), self.assertRaises(ValueError):
                list(self.problems(sql=changed))


class ProducerTests(unittest.TestCase):
    def copy(self, root, contract, script):
        data = json.loads((ROOT/contract).read_text())
        for path in {*data['reviewedSources'], contract, script, *suite.COMMON}:
            (root/path).parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT/path, root/path)
        return data

    def run_suite(self, root, out, module, problems=None):
        with patch.object(suite.subprocess, 'check_output', side_effect=['a'*40 + '\n', '']):
            code = suite.run(out, module.CONTRACT, module.SCRIPT, 'LIA', problems or module.problems, root=root)
        return code, json.loads((out/'result.json').read_text())

    def test_changed_pinned_source_runs_no_solver_and_proves_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)/'source'
            self.copy(root, overlap.CONTRACT, overlap.SCRIPT)
            with (root/overlap.SOURCE).open('a') as handle:
                handle.write('\n-- unreviewed edit\n')
            code, result = self.run_suite(root, Path(tmp)/'out', overlap)
            self.assertEqual(code, 1)
            self.assertIn('Unreviewed source snapshot', result['error'])
            self.assertEqual(result['artifacts'], [])
            self.assertEqual({o['status'] for o in result['obligations']}, {'UNPROVEN'})
            self.assertEqual(len(result['obligations']), 2)

    def test_failed_control_or_satisfiable_claim_is_never_proven(self):
        import z3
        x = z3.Int('x')
        cases = {
            'control fails': ([('overlap-equivalence', x != x, 'unsat'), ('overlap-symmetry', x != x, 'unsat'),
                               ('control-closed-comparison', x != x, 'sat')], {'UNPROVEN'}),
            'claim refuted': ([('overlap-equivalence', x == 1, 'unsat'), ('overlap-symmetry', x != x, 'unsat')],
                              {'REFUTED', 'UNPROVEN'}),
        }
        for name, (rows, statuses) in cases.items():
            with self.subTest(case=name), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)/'source'
                self.copy(root, overlap.CONTRACT, overlap.SCRIPT)
                code, result = self.run_suite(root, Path(tmp)/'out', overlap, problems=lambda sources: iter(rows))
                self.assertEqual(code, 1)
                self.assertFalse(result['executionPassed'])
                self.assertEqual({o['status'] for o in result['obligations']}, statuses)

    def test_existing_output_is_refused(self):
        with tempfile.TemporaryDirectory() as tmp, self.assertRaises(FileExistsError):
            suite.run(Path(tmp), overlap.CONTRACT, overlap.SCRIPT, 'LIA', overlap.problems)

    def test_contracts_name_only_their_own_requirement_and_pinned_sources(self):
        requirements = {r['id']: r for r in json.loads((ROOT/'formal/system/requirements.json').read_text())['requirements']}
        for name, requirement in (('overlap', 'SCHOOL-SLOT-OVERLAP-PREDICATE-001'),
                                  ('numericwire', 'PAY-MUSIC-NUMERIC-WIRE-001')):
            contract = json.loads((ROOT/report.SUITES[name]['contract']).read_text())
            self.assertEqual({o['requirementId'] for o in contract['obligations']}, {requirement})
            self.assertEqual({o['category'] for o in contract['obligations']}, {'source-derived-' + name + '-SMT'})
            self.assertEqual(tuple(o['id'] for o in contract['obligations']), report.SUITES[name]['claims'])
            self.assertEqual(set(requirements[requirement]['implementation']), set(contract['reviewedSources']))


if __name__ == '__main__':
    unittest.main()
