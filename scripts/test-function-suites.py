#!/usr/bin/env python3
"""Fail-closed controls for the interval overlap and music numeric wire suites."""
import importlib.util
from itertools import islice
import json
from pathlib import Path
import shutil
import subprocess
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
deposit = load('deposit', 'scripts/verify-deposit-policy.py')
cancel = load('cancel', 'scripts/verify-domo-cancellation-refund.py')
hs = deposit.hs
fc = load('fc', 'scripts/lib/function_contract.py')
cart = load('cart', 'scripts/verify-cart-amount.py')
lifecycle = load('lifecycle', 'scripts/verify-payment-authorization.py')
tip = load('tip', 'scripts/verify-artist-tip-fee.py')
agreement_fee = load('agreement_fee', 'scripts/verify-agreement-processing-fee.py')
agreement_split = load('agreement_split', 'scripts/verify-agreement-payment-split.py')
agreement_commission = load('agreement_commission', 'scripts/verify-agreement-commission-due.py')
agreement_amounts = load('agreement_amounts', 'scripts/verify-agreement-amounts.py')
classified_slots = load('classified_slots', 'scripts/verify-classified-slots.py')
negotiation_rounds = load('negotiation_rounds', 'scripts/verify-negotiation-rounds.py')
offer_amount = load('offer_amount', 'scripts/verify-offer-amount.py')
agreement_completion = load('agreement_completion', 'scripts/verify-agreement-completion.py')
negotiation_turn = load('negotiation_turn', 'scripts/verify-negotiation-turn.py')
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


class ExpressionTests(unittest.TestCase):
    """The translator must compute what GHC computes on concrete values."""
    def evaluate(self, text, kinds, values):
        import z3
        names = {name: hs.Value(z3.Int(name), kind) for name, kind in kinds.items()}
        names['fromInteger'] = hs.from_integer('Int64')
        value = hs.lower(text, names)
        result = z3.simplify(z3.substitute(value.term, *[(z3.Int(n), z3.IntVal(v)) for n, v in values.items()]))
        return (z3.is_true(result) if value.kind == 'Bool' else result.as_long()), value.kind

    def test_fixed_width_arithmetic_wraps_and_integer_arithmetic_is_exact(self):
        top, bottom = 2**63 - 1, -2**63
        cases = [
            ('a + b', {'a': 'Int64', 'b': 'Int64'}, {'a': top, 'b': 1}, (bottom, 'Int64')),
            ('a - b', {'a': 'Int', 'b': 'Int'}, {'a': bottom, 'b': 1}, (top, 'Int')),
            ('a * 2', {'a': 'Int64'}, {'a': top}, (-2, 'Int64')),
            ('toInteger a + toInteger b', {'a': 'Int64', 'b': 'Int64'}, {'a': top, 'b': 1}, (2**63, 'Integer')),
            ('toInteger a * 10000', {'a': 'Int64'}, {'a': top}, (top * 10000, 'Integer')),
            ('fromInteger (toInteger a + 1)', {'a': 'Int64'}, {'a': top}, (bottom, 'Int64')),
            ('(toInteger a * b + 5000) `div` 10000', {'a': 'Int64', 'b': 'Integer'}, {'a': 1, 'b': 5000}, (1, 'Integer')),
            ('(toInteger a * b + 5000) `div` 10000', {'a': 'Int64', 'b': 'Integer'}, {'a': 1, 'b': 4999}, (0, 'Integer')),
            ('(toInteger a + 5) `div` 10', {'a': 'Int64'}, {'a': -6}, (-1, 'Integer')),
            ('max 0 a', {'a': 'Int64'}, {'a': -5}, (0, 'Int64')),
            ('a `div` 10', {'a': 'Int64'}, {'a': -7}, (-1, 'Int64')),
            ('(a * 1000) `div` 10000', {'a': 'Int'}, {'a': 2**63 - 1}, (-1, 'Int')),
            ('max 1 (max a b)', {'a': 'Int64', 'b': 'Int64'}, {'a': 7, 'b': 3}, (7, 'Int64')),
            ('min a b', {'a': 'Int', 'b': 'Int'}, {'a': 7, 'b': 3}, (3, 'Int')),
            ('a - b - 1', {'a': 'Integer', 'b': 'Integer'}, {'a': 10, 'b': 3}, (6, 'Integer')),
            ('a + b * 2', {'a': 'Integer', 'b': 'Integer'}, {'a': 1, 'b': 3}, (7, 'Integer')),
            ('a < 0 || a > 10000', {'a': 'Int'}, {'a': 10001}, (True, 'Bool')),
            ('a <= 9223372036854775807', {'a': 'Int64'}, {'a': 2**63 - 1}, (True, 'Bool')),
            ('toInteger a < 9223372036854775808', {'a': 'Int64'}, {'a': 2**63 - 1}, (True, 'Bool')),
            ('a >= 0 && a <= b || b == 5', {'a': 'Int', 'b': 'Int'}, {'a': 9, 'b': 5}, (True, 'Bool')),
            ('a >= 0 && (a <= b || b == 5)', {'a': 'Int', 'b': 'Int'}, {'a': -1, 'b': 5}, (False, 'Bool')),
            ('if a > 0 then toInteger a else 0', {'a': 'Int64'}, {'a': -3}, (0, 'Integer')),
            ('not (a /= b)', {'a': 'Int', 'b': 'Int'}, {'a': 2, 'b': 2}, (True, 'Bool')),
            ('toInteger a > toInteger (maxBound :: Int)', {'a': 'Int'}, {'a': 2**63 - 1}, (False, 'Bool')),
            ('a + (minBound :: Int64)', {'a': 'Int64'}, {'a': -1}, (2**63 - 1, 'Int64')),
        ]
        for text, kinds, values, expected in cases:
            with self.subTest(expression=text, values=values):
                self.assertEqual(self.evaluate(text, kinds, values), expected)

    def test_unsupported_expressions_are_refused(self):
        import z3
        names = {'a': hs.Value(z3.Int('a'), 'Int64'), 'b': hs.Value(z3.Int('b'), 'Integer'),
                 'n': hs.Value(z3.Int('n'), 'Int'), 'flag': hs.Value(z3.Bool('flag'), 'Bool')}
        for text in ('a + b', 'a < n', 'a `div` n', 'b `div` a', 'b `div` 0', 'b `mod` 2', 'a / 2', 'a ^ 2',
                     'negate a', 'abs a', 'unknown', 'max a', 'max a a a', 'toInteger b', 'fromInteger b',
                     'a < a < a', 'flag + 1', 'a && flag', 'if a then b else b', 'let a = b in a', 'let x = a y = b in x', 'let x = a',
                     'a . b', '\\x -> x', 'a + ', '(a', 'a where', 'max a b where', '"te\\axt"', '"te\\x41xt"', '"text" + 1', "a + 'c'",
                     'if flag then a else b', '-1 + a', 'a :: Int64', '(a :: Int64)', '(maxBound :: Integer)',
                     '(maxBound :: Int) + a', '(maxBound ::)', 'a < 9223372036854775808',
                     'max a 9223372036854775808', 'a + 9223372036854775808', 'a `div` 9223372036854775808',
                     'if flag then 9223372036854775808 else a'):
            with self.subTest(expression=text), self.assertRaises(hs.Unsupported):
                hs.lower(text, names)

    def test_fromInteger_results_need_a_declared_type_nearby(self):
        import z3
        names = {'a': hs.Value(z3.Int('a'), 'Int64'), 'b': hs.Value(z3.Int('b'), 'Integer'),
                 'flag': hs.Value(z3.Bool('flag'), 'Bool'), 'fromInteger': hs.from_integer('Int64')}
        # GHC defaults these conversions to Integer, so nothing wraps; the translator refuses them.
        for text in ('toInteger (fromInteger (9223372036854775807 + 1))', 'toInteger (fromInteger b)',
                     'toInteger (fromInteger b + 1)', 'toInteger (max 0 (fromInteger b))',
                     'toInteger (if flag then fromInteger b else 0)', 'toInteger (fromInteger b `div` 2)',
                     'fromInteger b < 0', 'fromInteger b == fromInteger (b + 1)',
                     'if toInteger (fromInteger (9223372036854775807 + 1)) < 0 then a else 0'):
            with self.subTest(expression=text), self.assertRaises(hs.Unsupported):
                hs.lower(text, names)
        # An operand of a declared type fixes the conversion, and the mark is gone afterwards.
        for text, kind in (('fromInteger b < a', 'Bool'), ('toInteger (a + fromInteger b)', 'Integer'),
                           ('toInteger (max a (fromInteger b))', 'Integer'),
                           ('toInteger (if flag then fromInteger b else a)', 'Integer')):
            with self.subTest(expression=text):
                value = hs.lower(text, names)
                self.assertEqual((value.kind, value.inferred), (kind, False))
        # A whole result stays marked; the producer compares its kind with the signature.
        self.assertTrue(hs.lower('fromInteger (b + 1)', names).inferred)
        self.assertEqual(self.evaluate('toInteger (a + fromInteger b)', {'a': 'Int64', 'b': 'Integer'},
                                       {'a': 2**63 - 1, 'b': 1}), (-2**63, 'Integer'))

    def test_definition_and_guard_readers_fail_closed(self):
        source = 'f :: Int -> Int\nf x\n  | x > 0 = 1\n  | otherwise = 0\n\ng :: Int\ng = 2\n'
        self.assertEqual(hs.guards(hs.definition(source, 'f', ['x'])), [('x > 0', '1'), ('otherwise', '0')])
        for name, changed in {
            'second clause': source + 'f 0 = 3\n',
            'no signature': source.replace('f :: Int -> Int\n', ''),
            'other parameter': source.replace('f x\n', 'f y\n'),
            'unclosed block comment': source.replace('f x\n', 'f x {- hidden\n'),
            'commented-out signature': source.replace('f :: Int -> Int\n', '{- f :: Int -> Int -}\n'),
        }.items():
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                hs.definition(changed, 'f', ['x'])
        for body in ('| x > 0 = 1', '| otherwise = 0 | x > 0 = 1', '= 1', '| x > 0 = 1 | otherwise = 0 = 2'):
            with self.subTest(body=body), self.assertRaises(hs.Unsupported):
                hs.guards(body)
        self.assertEqual(hs.guards(hs.definition(source.replace('f x\n', 'f x {- hidden\n  | x > 5 = 9 -}\n'), 'f', ['x'])),
                         [('x > 0', '1'), ('otherwise', '0')])
        for written, expected in {
            '{-# LANGUAGE OverloadedStrings #-}\nx = 1 -- note\n': '\nx = 1\n',
            'x = "a" -- b': 'x = "a"',
            'x = "a -- b" -- c': 'x = "a -- b"',
            'x = "a {- b" {- c -} + 1': 'x = "a {- b"         + 1',
            'x = "\\"" -- q': 'x = "\\""',
            "x = '\"' -- q\ny = 1": "x = '\"'\ny = 1",
            "x' = '-' -- q": "x' = '-'",
            "x = '\\'' -- q": "x = '\\''",
            'x = a --> b': 'x = a --> b',
            'x = a |-- b': 'x = a |-- b',
            'x = a --- b': 'x = a',
            'x = {- a {- b -} c -} 1\ny = 2': 'x =                   1\ny = 2',
            '{- a\nx = 1\n-}\ny = 2': '\n\n\ny = 2',
            '{- a -} x = 1': '        x = 1',
        }.items():
            with self.subTest(written=written):
                self.assertEqual(hs.strip_comments(written), expected)
        for written in ('x = "a', 'x = "a\n  b"', 'x = {- a', 'x = {- a {- b -}', 'x = "a\\'):
            with self.subTest(written=written), self.assertRaises(hs.Unsupported):
                hs.strip_comments(written)

    def test_constructors_maybe_values_and_clauses(self):
        import z3
        source = ('data Mode = Off | On | Auto\n  deriving (Eq, Show)\n\n'
                  'pick :: Mode -> Maybe Int64 -> Int64 -> Int64\n'
                  'pick Off _ fallback = fallback\n'
                  'pick On (Just wanted) _\n  | wanted > 0 = wanted\n  | otherwise = 0\n'
                  'pick _ chosen fallback = if chosen == Nothing then fallback else fallback + 1\n')
        self.assertEqual(hs.constructors(source, 'Mode'), ['Off', 'On', 'Auto'])
        modes = hs.enumeration('Mode', ['Off', 'On', 'Auto'])
        mode, present, wanted, fallback = z3.Int('mode'), z3.Bool('present'), z3.Int('wanted'), z3.Int('fallback')
        flag = z3.Bool('flag')
        domain = z3.And(mode >= 0, mode < 3)
        arguments = [hs.Value(mode, hs.data('Mode')), hs.Value((present, wanted), hs.optional('Int64')),
                     hs.Value(fallback, 'Int64')]

        def pick(*values):
            value = hs.function(source, 'pick', arguments, modes, 'Int64', domain)
            self.assertEqual((value.kind, value.inferred), ('Int64', False))
            given = [(mode, z3.IntVal(values[0])), (present, z3.BoolVal(values[1])),
                     (wanted, z3.IntVal(values[2])), (fallback, z3.IntVal(values[3]))]
            return z3.simplify(z3.substitute(value.term, *given)).as_long()
        # The first matching clause decides, guards included; a later clause sees what the earlier ones left.
        for values, expected in (((0, True, 5, 9), 9), ((1, True, 5, 9), 5), ((1, True, -5, 9), 0),
                                 ((1, False, 5, 9), 9), ((2, False, 5, 9), 9), ((2, True, 5, 9), 10),
                                 ((2, True, 5, 2**63 - 1), -2**63)):
            with self.subTest(values=values):
                self.assertEqual(pick(*values), expected)
        names = {**modes, 'mode': arguments[0], 'chosen': arguments[1],
                 'other': hs.Value((present, fallback), hs.optional('Int64')),
                 'fallback': arguments[2], 'flag': hs.Value(flag, 'Bool')}
        for text, values, expected in (
                ('mode == On', {mode: 1}, True), ('mode /= On', {mode: 1}, False),
                ('chosen == Nothing', {present: False}, True), ('Nothing /= chosen', {present: False}, False),
                ('chosen == Just fallback', {present: True, wanted: 3, fallback: 3}, True),
                ('chosen == Just fallback', {present: False, wanted: 3, fallback: 3}, False),
                ('chosen == other', {present: False, wanted: 3, fallback: 4}, True),
                ('chosen == other', {present: True, wanted: 3, fallback: 4}, False),
                ('(if flag then On else Auto) == Auto', {flag: False}, True)):
            with self.subTest(expression=text, values=str(values)):
                value = hs.lower(text, names)
                given = [(name, z3.BoolVal(v) if isinstance(v, bool) else z3.IntVal(v)) for name, v in values.items()]
                self.assertEqual((z3.is_true(z3.simplify(z3.substitute(value.term, *given))), value.kind),
                                 (expected, 'Bool'))
        # Membership in a written-out list, at the precedence of a comparison.
        for text, values, expected in (
                ('mode `elem` [Off, Auto]', {mode: 2}, True), ('mode `elem` [Off, Auto]', {mode: 1}, False),
                ('fallback `elem` [1, 3] && flag', {fallback: 3, flag: True}, True),
                ('fallback + 1 `elem` [1, 3]', {fallback: 2}, True), ('not (fallback `elem` [1])', {fallback: 1}, False),
                ('chosen `elem` [Nothing, other]', {present: True, wanted: 3, fallback: 3}, True)):
            with self.subTest(expression=text, values=str(values)):
                value = hs.lower(text, names)
                given = [(name, z3.BoolVal(v) if isinstance(v, bool) else z3.IntVal(v)) for name, v in values.items()]
                self.assertEqual((z3.is_true(z3.simplify(z3.substitute(value.term, *given))), value.kind),
                                 (expected, 'Bool'))
        for text in ('mode `elem` []', 'mode `elem` [Off,]', 'mode `elem` [Off', 'mode `elem` other', 'mode `elem` [1]',
                     'mode `elem` [Off] == flag', 'mode `elem` [Off] `elem` [flag]', 'fallback `elem` [1, flag]',
                     '[Off]', 'mode `notElem` Off', 'elem mode [Off]', 'fallback `elem` [1 .. 3]'):
            with self.subTest(expression=text), self.assertRaises(hs.Unsupported):
                hs.lower(text, names)
        for text in ('mode == 1', 'mode < On', 'mode + 1', 'chosen == fallback', 'chosen < other', 'Nothing == Nothing',
                     'Just 1 == chosen', 'Just flag', 'Just chosen', 'max mode On', 'if flag then chosen else fallback',
                     'if flag then Nothing else Nothing', 'if flag then chosen else mode',
                     'mode == flag', 'chosen == On', 'Just (fromInteger 1) == chosen', 'chosen && flag', 'Just'):
            with self.subTest(expression=text), self.assertRaises(hs.Unsupported):
                hs.lower(text, {**names, 'fromInteger': hs.from_integer('Int64')})
        last = 'pick _ chosen fallback = if chosen == Nothing then fallback else fallback + 1\n'
        for name, changed in {
            'uncovered case': source.replace(last, 'pick Auto chosen fallback = fallback\n'),
            'guards without otherwise': source.replace('  | otherwise = 0\n', ''),
            'clause after another definition': source.replace(last, 'other :: Int\nother = 1\n' + last),
            'two signatures': source + 'pick :: Mode -> Maybe Int64 -> Int64 -> Int64\n',
            'missing pattern': source.replace('pick Off _ fallback', 'pick Off fallback'),
            'unknown constructor': source.replace('pick Off _', 'pick Idle _'),
            'literal pattern': source.replace('pick On (Just wanted) _', 'pick On (Just 0) _'),
            'nested pattern': source.replace('(Just wanted)', '(Just (wanted))'),
            'constructor against a number': source.replace('pick Off _ fallback', 'pick Off _ On'),
            'Maybe pattern against a constructor': source.replace('pick Off _', 'pick Nothing _'),
            'repeated variable': source.replace('pick _ chosen fallback', 'pick _ fallback fallback'),
            'Boolean result': source.replace('pick Off _ fallback = fallback', 'pick Off _ fallback = fallback > 0'),
            'Maybe result': source.replace('pick Off _ fallback = fallback', 'pick Off _ fallback = Just fallback'),
            'where on the clause line': source.replace(last, last + '  where spare = 1\n'),
            'where binding hiding a name': source.replace(last, last + '  where\n    fallback = 1\n'),
            'where binding with two parameters': source.replace(last, last + '  where\n    spare x y = x\n'),
        }.items():
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                self.assertNotEqual(changed, source)
                hs.function(changed, 'pick', arguments, modes, 'Int64', domain)
        # Without the constructor range the wildcard clause still covers everything; without it nothing does.
        self.assertEqual(hs.function(source, 'pick', arguments, modes, 'Int64', z3.BoolVal(True)).kind, 'Int64')
        with self.assertRaises(hs.Unsupported):
            hs.function(source.replace(last, 'pick Auto _ fallback = fallback\npick On Nothing fallback = fallback\n'),
                        'pick', arguments, modes, 'Int64', z3.BoolVal(True))
        # A pattern variable may be called otherwise. An unguarded clause stays unconditional; a guard
        # reads the variable, as Haskell does, so the clauses no longer cover every case.
        shadowed = 'same :: Bool -> Bool\nsame otherwise = False\nsame _ = True\n'
        truth = z3.Bool('truth')
        value = hs.function(shadowed, 'same', [hs.Value(truth, 'Bool')], {}, 'Bool', z3.BoolVal(True))
        for given in (True, False):
            self.assertTrue(z3.is_false(z3.simplify(z3.substitute(value.term, (truth, z3.BoolVal(given))))))
        with self.assertRaises(hs.Unsupported):
            hs.function('same :: Bool -> Bool\nsame otherwise\n  | otherwise = False\n', 'same',
                        [hs.Value(truth, 'Bool')], {}, 'Bool', z3.BoolVal(True))
        for name, changed in {
            'constructor with a field': source.replace('Off | On', 'Off Int | On'),
            'record': source.replace('data Mode = Off | On | Auto', 'data Mode = Mode { on :: Bool }'),
            'newtype': source.replace('data Mode = Off | On | Auto', 'newtype Mode = Off'),
            'second declaration': source + 'data Mode = Off\n',
            'repeated constructor': source.replace('Off | On | Auto', 'Off | On | Off'),
            'missing': source.replace('data Mode', 'data Other'),
            'hand-written equality': source.replace('  deriving (Eq, Show)\n', '  deriving (Show)\n')
            + 'instance Eq Mode where\n  _ == _ = True\n',
            'no deriving clause': source.replace('  deriving (Eq, Show)\n', ''),
            'equality derived elsewhere': source.replace('  deriving (Eq, Show)\n', '  deriving (Show)\n')
            + 'deriving instance Eq Mode\n',
            'deriving strategy': source.replace('deriving (Eq, Show)', 'deriving stock (Eq, Show)'),
        }.items():
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                hs.constructors(changed, 'Mode')


class FunctionContractLibraryTests(unittest.TestCase):
    SOURCE = ('module Sample where\n\nimport Data.Int (Int64)\n\n'
              'data Level = Bronze | Silver | Gold\n  deriving (Eq, Show)\n\n'
              'threshold :: Int64\nthreshold = 100\n\n'
              'bonus :: Int64 -> Int64\nbonus points\n  | even points = 2\n  | otherwise = 1\n\n'
              'levelFor :: Maybe Int64 -> Bool -> Level\n'
              'levelFor Nothing _ = Bronze\n'
              'levelFor (Just points) member\n'
              '  | member && points + bonus points >= threshold = Gold\n'
              '  | points >= 10 = Silver\n'
              '  | otherwise = Bronze\n')

    def level(self, source, has_points, points, member):
        import z3
        module = fc.Module(source)
        module.use('threshold', 'bonus')
        earned, is_member = module.variable('points', 'Maybe Int64'), module.variable('member', 'Bool')
        value = module.call('levelFor', earned, is_member)
        self.assertEqual(value.kind, 'data Level')
        given = [(earned.term[0], z3.BoolVal(has_points)), (earned.term[1], z3.IntVal(points)),
                 (is_member.term, z3.BoolVal(member))]
        result = z3.simplify(z3.substitute(value.term, *given)).as_long()
        return next(name for name in ('Bronze', 'Silver', 'Gold') if module.constructor(name).as_long() == result)

    def test_module_reads_signatures_constants_and_other_definitions(self):
        for arguments, expected in (((False, 500, True), 'Bronze'), ((True, 98, True), 'Gold'),
                                    ((True, 97, True), 'Silver'), ((True, 98, False), 'Silver'),
                                    ((True, 9, True), 'Bronze'), ((True, 99, True), 'Gold')):
            with self.subTest(arguments=arguments):
                self.assertEqual(self.level(self.SOURCE, *arguments), expected)
        module = fc.Module(self.SOURCE)
        self.assertEqual(module.signature('levelFor'), (['Maybe Int64', 'Bool'], 'data Level'))
        self.assertEqual(module.signature('threshold'), ([], 'Int64'))
        points = module.variable('points', 'Int64')
        import z3
        solver = z3.Solver()
        solver.add(module.domain(), z3.Or(points.term > 2**63 - 1, points.term < -2**63))
        self.assertEqual(solver.check(), z3.unsat)
        with self.assertRaises(hs.Unsupported):
            module.call('bonus', module.variable('wide', 'Integer'))
        with self.assertRaises(hs.Unsupported):
            module.call('bonus', points, points)
        with self.assertRaises(hs.Unsupported):
            module.call('levelFor', module.variable('other', 'Maybe Int64'), points)
        with self.assertRaises(hs.Unsupported):
            module.constructor('Platinum')
        for written in ('Text', '[Int]', 'Maybe Bool', 'Maybe (Maybe Int)', 'Level -> Level', 'a', '(Int, Int)'):
            with self.subTest(type=written), self.assertRaises(hs.Unsupported):
                module.kind(written)
        for name, changed in {
            'constrained signature': self.SOURCE.replace('bonus :: Int64 -> Int64', 'bonus :: Integral a => a -> a'),
            'two-line signature': self.SOURCE.replace('bonus :: Int64 -> Int64', 'bonus\n  :: Int64 -> Int64'),
            'missing signature': self.SOURCE.replace('bonus :: Int64 -> Int64\n', ''),
            'undefined name in a body': self.SOURCE.replace('bonus points >= threshold', 'bonus points >= ceiling'),
        }.items():
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                self.level(changed, True, 98, True)

    def test_module_context_is_refused_when_it_could_change_meanings(self):
        for name, changed in {
            'redefined max': self.SOURCE + '\nmax :: Int64 -> Int64 -> Int64\nmax a _ = a\n',
            'redefined even': self.SOURCE + '\neven :: Int64 -> Bool\neven _ = True\n',
            'redefined otherwise': self.SOURCE + '\notherwise :: Bool\notherwise = False\n',
            'operator definition': self.SOURCE + '\n(>=) :: Int64 -> Int64 -> Bool\n(>=) _ _ = True\n',
            'infix operator definition': self.SOURCE + '\na >= b = True\n',
            'fixity declaration': self.SOURCE + '\ninfixl 6 `plus`\n',
            'Prelude imported from a named package': self.SOURCE.replace(
                'import Data.Int (Int64)', 'import "base" Prelude hiding (max)\nimport Data.Int (Int64)'),
            'Prelude imported safely': self.SOURCE.replace(
                'import Data.Int (Int64)', 'import safe qualified Prelude as P\nimport Data.Int (Int64)'),
            'max defined between its arguments': self.SOURCE + '\na `max` _ = a\n',
            'max defined between two patterns': self.SOURCE + '\n(Just a) `max` _ = Just a\n',
            'hidden Prelude': self.SOURCE.replace('import Data.Int (Int64)', 'import Prelude hiding (max)\nimport Data.Int (Int64)'),
            'no implicit Prelude': '{-# LANGUAGE NoImplicitPrelude #-}\n' + self.SOURCE,
            'rebindable syntax': '{-# LANGUAGE OverloadedStrings, RebindableSyntax #-}\n' + self.SOURCE,
            'strict extension': '{-# LANGUAGE Strict #-}\n' + self.SOURCE,
            'compiler option': '{-# OPTIONS_GHC -XCPP #-}\n' + self.SOURCE,
            'preprocessor line': self.SOURCE.replace('threshold = 100', '#define LIMIT 100\nthreshold = 100'),
            'quasi-quotes': '{-# LANGUAGE QuasiQuotes #-}\n' + self.SOURCE,
            'template Haskell': '{-# LANGUAGE TemplateHaskell #-}\n' + self.SOURCE,
            'unclosed block comment': self.SOURCE + '\n{- hidden\n',
        }.items():
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                fc.Module(changed)
        # Names that only start like a reserved one, strict containers, comments and ordinary pragmas are fine.
        fc.Module(self.SOURCE + '\n{- max :: Int64\nmax = 1 -}\n-- (>=) a b = True\n')
        fc.Module('{-# LANGUAGE OverloadedStrings #-}\n' + self.SOURCE.replace(
            'import Data.Int (Int64)', 'import Data.Int (Int64)\nimport qualified Data.Map.Strict as Map')
            + "\nmaxLevel :: Level\nmaxLevel = Gold\n\nmax' :: Int64\nmax' = 1\n")

    def test_problem_generator_requires_each_mutation_to_apply_once(self):
        import z3

        def build(module):
            points = module.variable('points', 'Int64')
            extra = module.call('bonus', points).term
            return {'bonus-range': z3.Not(z3.And(extra >= 1, extra <= 2))}, {'odd-points': z3.And(points.term == 3, extra == 1)}
        good = fc.problems(build, [('bonus-of-three', '  | even points = 2', '  | even points = 3', 'bonus-range')])
        rows = list(good(self.SOURCE))
        self.assertEqual([(name, expected) for name, _, expected in rows],
                         [('bonus-range', 'unsat'), ('witness-odd-points', 'sat'), ('control-bonus-of-three', 'sat')])
        for name, formula, expected in rows:
            solver = z3.Solver()
            solver.add(formula)
            self.assertEqual(str(solver.check()), expected, name)
        for mutation in (('absent', '  | even points = 5', '  | even points = 3', 'bonus-range'),
                         ('unchanged', '  | even points = 2', '  | even points = 2', 'bonus-range'),
                         ('ambiguous', 'points', 'score', 'bonus-range')):
            with self.subTest(mutation=mutation[0]), self.assertRaises(ValueError):
                list(fc.problems(build, [mutation])(self.SOURCE))

    def test_repin_tool_reports_no_stale_pin(self):
        result = subprocess.run([sys.executable, str(ROOT/'scripts/repin-function-contracts.py'), '--check'],
                                capture_output=True, text=True)
        self.assertEqual((result.returncode, result.stdout.strip()), (0, 'all function contract pins are current'))


class ExtendedShapeTests(unittest.TestCase):
    """case expressions, tuples, written-out sets, where blocks, optional results and text literals."""
    SOURCE = ('{-# LANGUAGE OverloadedStrings #-}\nmodule Sample where\n\n'
              'import qualified Data.Set as Set\nimport Data.Set (Set)\nimport Data.Text (Text)\n\n'
              'data State\n  = Draft\n  -- ^ not yet sent\n  | Open\n  | Closed\n  deriving (Eq, Ord, Show)\n\n'
              'data Event = Send | Close | Reopen\n  deriving (Eq, Show)\n\n'
              'step :: State -> Event -> Maybe State\n'
              'step state event = case (state, event) of\n'
              '  (Draft, Send) -> Just Open\n'
              '  -- a closed item stays closed\n'
              '  (Closed, _) -> Nothing\n'
              '  (_, Close) -> Just Closed\n'
              '  _ -> Nothing\n\n'
              'allowed :: State -> State -> Bool\n'
              'allowed from to =\n'
              '  from == to || (from, to) `Set.member` moves\n'
              '  where\n'
              '    moves = Set.fromList\n'
              '      [ (Draft, Open), (Open, Closed)\n'
              '      , (Draft, Closed)\n'
              '      ]\n\n'
              'live :: Set State\nlive = Set.fromList [Draft, Open]\n\n'
              'isLive :: State -> Bool\nisLive state = state `Set.member` live\n\n'
              'mayMove :: Bool -> State -> State -> Bool\n'
              'mayMove admin from to =\n'
              '  from /= to && allowed from to && case (admin, to) of\n'
              '    (True, _) -> True\n'
              '    (_, Closed) -> False\n'
              '    _ -> True\n\n'
              'kept :: Maybe Int -> Maybe Int\n'
              'kept budget =\n'
              '  case budget of\n'
              '    Just n | n >= 0 -> Just n\n'
              '    _ -> Nothing\n\n'
              'label :: State -> Text\n'
              'label state = case state of\n'
              '  Draft -> "draft"\n'
              '  Open -> "open"\n'
              '  Closed -> "closed"\n\n'
              'named :: Text -> Maybe State\n'
              'named "draft" = Just Draft\n'
              'named raw\n'
              '  | raw == "open" = Just Open\n'
              '  | raw `elem` ["closed", "done"] = Just Closed\n'
              '  | otherwise = Nothing\n')
    STATES, EVENTS = ('Draft', 'Open', 'Closed'), ('Send', 'Close', 'Reopen')

    def value(self, source, name, written, given, uses=()):
        """Concrete result of `name` on the given inputs, as Python values."""
        import z3
        module = fc.Module(source)
        variables = [module.variable('v' + str(index), kind) for index, kind in enumerate(written)]
        module.use(*uses)
        result = module.call(name, *variables)
        pairs = []
        for variable, kind, item in zip(variables, written, given):
            if kind.startswith('Maybe '):
                pairs += [(variable.term[0], z3.BoolVal(item is not None)), (variable.term[1], z3.IntVal(item or 0))]
            elif kind == 'Bool':
                pairs.append((variable.term, z3.BoolVal(item)))
            elif kind == 'Text':
                pairs.append((variable.term, z3.StringVal(item)))
            elif kind == 'Int':
                pairs.append((variable.term, z3.IntVal(item)))
            else:
                pairs.append((variable.term, module.constructor(item)))

        def concrete(term, kind):
            found = z3.simplify(z3.substitute(term, *pairs))
            if kind == 'Bool':
                return z3.is_true(found)
            if kind == 'Text':
                return found.as_string()
            if kind == 'Int':
                return found.as_long()
            names = module.types[kind[len('data '):]]
            return names[found.as_long()]
        if result.kind.startswith('Maybe '):
            return concrete(result.term[1], result.kind[len('Maybe '):]) if concrete(result.term[0], 'Bool') else None
        return concrete(result.term, result.kind)

    def test_case_tuples_sets_where_and_optional_results_follow_haskell(self):
        steps = {('Draft', 'Send'): 'Open', ('Draft', 'Close'): 'Closed', ('Open', 'Close'): 'Closed'}
        moves = {('Draft', 'Open'), ('Open', 'Closed'), ('Draft', 'Closed')}
        for state in self.STATES:
            self.assertEqual(self.value(self.SOURCE, 'isLive', ['State'], [state], uses=['live']), state != 'Closed')
            self.assertEqual(self.value(self.SOURCE, 'label', ['State'], [state]), state.lower())
            for event in self.EVENTS:
                with self.subTest(state=state, event=event):
                    self.assertEqual(self.value(self.SOURCE, 'step', ['State', 'Event'], [state, event]),
                                     steps.get((state, event)))
            for target in self.STATES:
                expected = state == target or (state, target) in moves
                with self.subTest(state=state, target=target):
                    self.assertEqual(self.value(self.SOURCE, 'allowed', ['State', 'State'], [state, target]), expected)
                    for admin in (False, True):
                        self.assertEqual(
                            self.value(self.SOURCE, 'mayMove', ['Bool', 'State', 'State'], [admin, state, target],
                                       uses=['allowed']),
                            state != target and expected and (admin or target != 'Closed'))
        for budget, expected in ((None, None), (0, 0), (7, 7), (-1, None)):
            self.assertEqual(self.value(self.SOURCE, 'kept', ['Maybe Int'], [budget]), expected)
        for raw, expected in (('draft', 'Draft'), ('open', 'Open'), ('closed', 'Closed'), ('done', 'Closed'),
                              ('Draft', None), ('', None), ('draft ', None)):
            self.assertEqual(self.value(self.SOURCE, 'named', ['Text'], [raw]), expected)

    def test_unreadable_shapes_are_refused(self):
        cases = {
            'case that misses a state': ('label', ['State'], [], ('  Closed -> "closed"\n', '')),
            'case alternative of another type': ('label', ['State'], [], ('Open -> "open"', 'Open -> Open')),
            'two case expressions': ('mayMove', ['Bool', 'State', 'State'], ['allowed'],
                                     ('    _ -> True\n', '    _ -> case to of\n      _ -> True\n')),
            'case before the end of the clause': ('mayMove', ['Bool', 'State', 'State'], ['allowed'],
                                                  ('allowed from to && case (admin, to) of',
                                                   'allowed from to && (case (admin, to) of')),
            'case under a guard': ('kept', ['Maybe Int'], [], ('kept budget =\n  case budget of',
                                                               'kept budget\n  | True = case budget of')),
            'tuple pattern of the wrong size': ('step', ['State', 'Event'], [], ('(Closed, _) -> Nothing',
                                                                                 '(Closed, _, _) -> Nothing')),
            'variable for a whole tuple': ('step', ['State', 'Event'], [], ('Just Closed\n  _ -> Nothing', 'Just Closed\n  other -> Nothing')),
            'constructor of another type in a pattern': ('step', ['State', 'Event'], [],
                                                         ('(Closed, _) -> Nothing', '(Send, _) -> Nothing')),
            'set of a type with its own ordering': ('allowed', ['State', 'State'], [], (
                '  deriving (Eq, Ord, Show)\n\n', '  deriving (Eq, Show)\n\ninstance Ord State where\n  compare _ _ = EQ\n\n')),
            'set of a type that derives no ordering': ('isLive', ['State'], ['live'], (
                '  deriving (Eq, Ord, Show)\n\n', '  deriving (Eq, Show)\n\n')),
            'set of numbers': ('allowed', ['State', 'State'], [], ('(from, to) `Set.member` moves',
                                                                   '(from, to) `Set.member` Set.fromList [1, 2]')),
            'set of another type': ('isLive', ['State'], ['live'], ('live = Set.fromList [Draft, Open]',
                                                                   'live = Set.fromList [Send]')),
            'set of mixed types': ('allowed', ['State', 'State'], [], ('(Draft, Open), (Open, Closed)',
                                                                       '(Draft, Open), (Open, Send)')),
            'computed set': ('allowed', ['State', 'State'], [], ('moves = Set.fromList\n', 'moves = Set.union extra $ Set.fromList\n')),
            'set under another name': ('allowed', ['State', 'State'], [],
                                       ('import qualified Data.Set as Set', 'import qualified Data.IntSet as Set')),
            'second module named Set': ('allowed', ['State', 'State'], [],
                                        ('import Data.Set (Set)', 'import Data.Set (Set)\nimport qualified Data.HashSet as Set')),
            'where binding that hides a parameter': ('allowed', ['State', 'State'], [],
                                                     ('    moves = Set.fromList', '    to = Draft\n    moves = Set.fromList')),
            'where binding used before it is defined': ('allowed', ['State', 'State'], [],
                                                        ('    moves = Set.fromList', '    moves = later\n    later = Set.fromList')),
            'text of another module': ('label', ['State'], [], ('import Data.Text (Text)', 'import Data.Text.Lazy (Text)')),
            'text without string literals': ('label', ['State'], [], ('{-# LANGUAGE OverloadedStrings #-}\n', '')),
            'local text type': ('label', ['State'], [], ('data Event', 'type Text = String\n\ndata Event')),
            'optional result of another type': ('kept', ['Maybe Int'], [], ('Just n | n >= 0 -> Just n',
                                                                          'Just n | n >= 0 -> n')),
            'optional literal': ('kept', ['Maybe Int'], [], ('    _ -> Nothing', '    _ -> Just 0')),
            'unmatched optional result': ('named', ['Text'], [], ('  | otherwise = Nothing\n', '')),
            'string pattern against a state': ('label', ['State'], [], ('  Draft -> "draft"', '  "draft" -> "draft"')),
            'boolean pattern against a state': ('step', ['State', 'Event'], [], ('(Closed, _) -> Nothing', '(True, _) -> Nothing')),
        }
        for name, (function, written, uses, (old, new)) in cases.items():
            self.assertEqual(self.SOURCE.count(old), 1, name)
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                self.value(self.SOURCE.replace(old, new), function, written,
                           [None if kind.startswith('Maybe ') else True if kind == 'Bool' else 'x' if kind == 'Text'
                            else 'Draft' for kind in written], uses=uses)
        import z3
        text = hs.Value(z3.String('t'), 'Text')
        for expression in ('t < "a"', 't + "a"', '(t, t) == (t, t)', '[t]', 't `Set.member` [t]', 'Set.fromList []',
                           'Set.fromList [t] == Set.fromList [t]', 't `Set.member` Set.fromList [(t, t)]',
                           'Set.member t t', '(t, 1) `Set.member` Set.fromList [(t, 1)]', '"a\\&b" == t'):
            with self.subTest(expression=expression), self.assertRaises(hs.Unsupported):
                hs.lower(expression, {'t': text})
        self.assertTrue(z3.is_true(z3.simplify(hs.lower('"a" `Set.member` Set.fromList ["b", "a"]', {}).term)))
        self.assertTrue(z3.is_false(z3.simplify(hs.lower('"a" == "A"', {}).term)))
        self.assertEqual(z3.simplify(hs.lower('"a\\"b\\\\c\\n"', {}).term).as_string(), 'a"b\\c\n')

    TEXT_MODULE = ('{-# LANGUAGE OverloadedStrings #-}\nmodule M where\nimport Data.Char\nimport Data.Text (Text)\n'
                   'import qualified Data.Text as T\n')
    # (expression over the text t, the text, the value). Every value is what GHC 9.10.3 with
    # its text package printed for the expression; the cases are kept here, not compiled in CI.
    TEXT_CASES = [
            ('T.null t', '', True), ('T.null t', ' ', False), ('T.length t', 'a\U0001f600b', 3),
            ('T.length t', '', 0), ('T.all isDigit t', '', True), ('T.all isDigit t', '0129', True),
            ('T.all isDigit t', '01a9', False), ('T.any isDigit t', '', False), ('T.any isDigit t', 'ab3', True),
            ('T.any isDigit t', 'abc', False), ("T.all (\\c -> c >= 'a' && c <= 'f' || isDigit c) t", 'dead00', True),
            ("T.all (\\c -> c >= 'a' && c <= 'f' || isDigit c) t", 'deaf0g', False),
            ("T.any (== '-') t", 'a-b', True), ("T.any (== '-') t", 'ab', False), ("T.all (/= ' ') t", 'a b', False),
            ('"ab" `T.isPrefixOf` t', 'abc', True), ('"ab" `T.isPrefixOf` t', 'a', False),
            ('T.isPrefixOf "" t', '', True), ('"bc" `T.isSuffixOf` t', 'abc', True),
            ('"bc" `T.isSuffixOf` t', 'c', False), ('T.isSuffixOf "bc" t', 'bcd', False),
            ('"<b" `T.isInfixOf` t', 'a<b>', True), ('"<b" `T.isInfixOf` t', 'a<c<', False),
            ('"" `T.isInfixOf` t', '', True), ('"aa" `T.isInfixOf` t', 'baab', True),
            ('"aba" `T.isInfixOf` t', 'abba', False), ('T.strip t', ' \t\xa0x y\u2003\n', 'x y'),
            ('T.strip t', ' \n\t ', ''), ('T.strip t', '', ''), ('T.strip t', 'a', 'a'),
            ('T.strip t', '\u200bx\u200b', '\u200bx\u200b'),
            ('T.strip t', '\u2028x\u2029\u3000\u1680\x0b\x0c\r\x85', '\u2028x\u2029\u3000\u1680\x0b\x0c\r\x85'),
            ('T.strip t', '\u3000\u1680\x0b\x0c\rx\u2000', 'x'), ('T.strip t', '\x1fx\x1c', '\x1fx\x1c'),
            ('T.stripStart t', ' \t\xa0x y\u2003\n', 'x y\u2003\n'),
            ('T.stripEnd t', ' \t\xa0x y\u2003\n', ' \t\xa0x y'), ('T.length (T.strip t)', ' \t\xa0x y\u2003\n', 3),
            ('T.null (T.strip t)', ' \xa0 ', True), ('t == T.strip t', 'a b', True),
            ('t == T.strip t', 'a b ', False), ('T.strip t == "x y"', ' \t\xa0x y\u2003\n', True),
            ('T.strip t `elem` ["NEW", "x y"]', ' \t\xa0x y\u2003\n', True), ('T.take 2 t', 'abc', 'ab'),
            ('T.take 5 t', 'abc', 'abc'), ('T.take 0 t', 'abc', ''), ('T.drop 2 t', 'abc', 'c'),
            ('T.drop 5 t', 'abc', ''), ('T.takeEnd 2 t', 'abc', 'bc'), ('T.takeEnd 9 t', 'abc', 'abc'),
            ('T.dropEnd 2 t', 'abc', 'a'), ('T.dropEnd 9 t', 'abc', ''), ('T.dropWhile isDigit t', '12ab3', 'ab3'),
            ('T.dropWhile isDigit t', '123', ''), ('T.takeWhile isDigit t', '12ab3', '12'),
            ('T.takeWhile isDigit t', 'ab', ''), ('T.dropWhileEnd isDigit t', '1ab23', '1ab'),
            ('T.takeWhileEnd isDigit t', '1ab23', '23'), ("T.dropAround (== '/') t", '//a/b/', 'a/b'),
            ("T.dropAround (== '/') t", '///', ''), ('T.all isAlphaNum (T.drop 1 t)', '-ab', True),
            ('"x" `T.isPrefixOf` T.strip t', '  xy', True), ('T.length (T.take 3 (T.drop 1 t)) == 3', 'abcd', True),
            ('T.takeEnd 1 (T.dropEnd 1 t) == "c"', 'abcd', True),
            ('let s = T.strip t in not (T.null s) && T.length s <= 3', '  abc ', True),
            ('let s = T.strip t in not (T.null s) && T.length s <= 3', '  abcd ', False),
            ('T.all isSpace t', '\xa0\u2000 \t', True), ('T.any isUpper t', 'a\xc9', True),
            ('T.all isAscii t', 'a\xe9', False),
    ]

    def test_text_functions_give_the_values_of_the_text_package_on_written_cases(self):
        import z3
        for expression, characters, expected in self.TEXT_CASES:
            with self.subTest(expression=expression, text=characters):
                module = fc.Module(self.TEXT_MODULE)
                text = module.text_input('t')
                fixed = z3.And(text.term.length == len(characters),
                               *[text.term.at(index) == ord(character) for index, character in enumerate(characters)])
                value = hs.lower(expression, {**module.names, 't': text})
                differs = (z3.Not(hs.identical(value, hs.text_literal(expected))) if isinstance(expected, str)
                           else value.term != expected)
                for formula, result in ((differs, z3.unsat), (z3.Not(differs), z3.sat)):
                    solver = z3.Solver()
                    solver.set(timeout=30_000)
                    solver.add(module.domain(), fixed, formula)
                    self.assertEqual(solver.check(), result)

    OPTIONAL_TEXTS = TEXT_MODULE + '''
nonBlank :: Text -> Maybe Text
nonBlank raw = let value = T.strip raw in if T.null value then Nothing else Just value

clean :: Maybe Text -> Maybe Text
clean Nothing = Nothing
clean (Just raw)
  | T.null (T.strip raw) = Nothing
  | otherwise = Just (T.strip raw)

orWhole :: Text -> Text
orWhole raw = if T.null (T.strip raw) then raw else T.strip raw
'''

    def test_optional_texts_and_choices_between_runs_of_one_text(self):
        import z3
        cases = [('nonBlank', '  a b ', 'a b'), ('nonBlank', ' \u00a0 ', None), ('nonBlank', '', None), ('nonBlank', 'x', 'x'),
                 ('clean', ' x', 'x'), ('clean', '   ', None), ('clean', None, None),
                 ('orWhole', '  ', '  '), ('orWhole', ' a ', 'a')]
        for name, given, expected in cases:
            with self.subTest(function=name, given=given):
                module = fc.Module(self.OPTIONAL_TEXTS)
                if name == 'clean':
                    value = module.optional_text_input('value')
                    text = value.term[1]
                    fixed = [value.term[0] == (given is not None)]
                else:
                    value = module.text_input('value')
                    text = value.term
                    fixed = []
                given = given or ''
                fixed += [text.length == len(given), *[text.at(index) == ord(character) for index, character in enumerate(given)]]
                result = module.call(name, value)
                if name == 'orWhole':
                    agrees = hs.identical(result, hs.text_literal(expected))
                elif expected is None:
                    agrees = z3.Not(result.term[0])
                else:
                    agrees = z3.And(result.term[0], hs.identical(hs.Value(result.term[1], 'Text'), hs.text_literal(expected)))
                for formula, answer in ((z3.Not(agrees), z3.unsat), (agrees, z3.sat)):
                    solver = z3.Solver()
                    solver.set(timeout=30_000)
                    solver.add(module.domain(), *fixed, formula)
                    self.assertEqual(solver.check(), answer)
        chosen = hs.lower('if flag then chosen else other', {
            'flag': hs.Value(z3.Bool('flag'), 'Bool'), 'chosen': hs.Value((z3.Bool('has_c'), z3.Int('c')), 'Maybe Int'),
            'other': hs.Value((z3.Bool('has_o'), z3.Int('o')), 'Maybe Int')})
        self.assertEqual(chosen.kind, 'Maybe Int')
        solver = z3.Solver()
        solver.add(z3.Bool('flag'), z3.Or(chosen.term[0] != z3.Bool('has_c'), chosen.term[1] != z3.Int('c')))
        self.assertEqual(solver.check(), z3.unsat)

    # Values that GHC 9.10.3 with text-2.1.3 printed for the same definitions and texts.
    CONVERTED_CASES = [
        ('T.toLower raw == "open"', [
         ('OPEN', True), ('Open', True), ('open', True), ('op\xe9n', False), ('ope', False), ('openn', False),
         ('\u212a', False)]),
        ('T.toLower raw == "kit"', [('\u212aIT', True), ('K\u0130T', False), ('kit', True), ('KIT', True)]),
        ('T.toLower raw == "i\u0307x"', [('\u0130x', True), ('\u0130X', True), ('I\u0307X', True), ('ix', False)]),
        ('T.toCaseFold raw == "first"', [
         ('\ufb01rst', True), ('FIRST', True), ('\ufb01r\ufb06', True), ('fir\ufb05', True), ('fist', False),
         ('FIRS\u0164', False)]),
        ('T.toCaseFold raw == "strasse"', [
         ('STRASSE', True), ('stra\xdfe', True), ('STRA\u1e9eE', True), ('strase', False)]),
        ('T.toUpper raw == "SS"', [('\xdf', True), ('ss', True), ('sS', True), ('\xdf\xdf', False), ('s', False)]),
        ('T.toUpper raw == "\u1f08\u0399"', [
         ('\u1f80', True), ('\u1f88', True), ('\u1f00\u03b9', True), ('\u1f08\u0345', True), ('a', False)]),
        ('"http" `T.isPrefixOf` T.toLower raw', [
         ('HTTP://x', True), ('hTtPs', True), ('htt', False), ('xhttp', False), ('', False)]),
        ('"s" `T.isPrefixOf` T.toCaseFold raw', [
         ('\xdfx', True), ('Sx', True), ('\ufb06', True), ('x\xdf', False), ('', False)]),
        ('"ss" `T.isSuffixOf` T.toCaseFold raw', [
         ('a\xdf', True), ('aSS', True), ('as', False), ('\xdf', True), ('ass\u017f', True)]),
        ('"s" `T.isSuffixOf` T.toCaseFold raw', [
         ('a\xdf', True), ('fir\ufb06', False), ('\ufb06', False), ('st', False)]),
        ('"i" `T.isSuffixOf` T.toCaseFold raw', [('\ufb01', True), ('\ufb03', True), ('\ufb00', False), ('I', True)]),
        ('"t" `T.isSuffixOf` T.toCaseFold raw', [('\ufb06', True), ('\ufb05', True), ('\u1e97', False), ('T', True)]),
        ('"i" `T.isPrefixOf` T.toLower raw', [('\u0130', True), ('I', True), ('\u0131', False)]),
        ('T.null (T.toLower (T.strip raw))', [('  ', True), ('', True), (' a ', False), ('\xa0', True)]),
        ('T.toLower (T.strip raw) == "ab"', [
         (' AB ', True), ('\xa0aB\u2003', True), ('a b', False), ('AB\u200b', False)]),
        ('T.strip (T.toUpper raw) == "A"', [(' a ', True), ('a', True), ('  ', False), ('\xa0A ', True)]),
        ('T.all isLower (T.toLower raw)', [
         ('ABC', True), ('aBc', True), ('a1', False), ('\u0130', False), ('\u01c5', True), ('', True),
         ('\u03a3', True)]),
        ('T.any isUpper (T.toUpper raw)', [
         ('abc', True), ('123', False), ('\xdf', True), ('', False), ('\u0149', True)]),
        ("T.all (\\c -> c >= 'a' && c <= 'z') (T.toLower raw)", [
         ('ABC', True), ('\u212a', True), ('\u0130', False), ('a-b', False)]),
        ('T.all isAscii (T.toUpper raw)', [
         ('\xdf', True), ('\u017f', True), ('\u0131', True), ('\xe9', False), ('ok', True)]),
        ("T.any (== '\\x307') (T.toLower raw)", [('\u0130', True), ('I', False), ('i\u0307', True)]),
        ('T.length (T.toLower raw) == 3', [
         ('abc', True), ('a\u0130', True), ('\u0130\u0130', False), ('ab', False), ('\u0130', False)]),
        ('T.length (T.toUpper raw) <= 4', [
         ('\xdf\xdf', True), ('\xdf\xdfa', False), ('\ufb03x', True), ('\u0390\u0390', False), ('abcde', False),
         ('', True)]),
        ('T.toLower raw `elem` ["a", "b\xe9", "c"]', [
         ('A', True), ('B\xc9', True), ('b\xe9', True), ('C ', False), ('d', False)]),
        ('T.toLower "ABC\u0130" == raw', [('abci\u0307', True), ('abc\u0130', False), ('ABC', False)]),
        ('T.toCaseFold raw == "\u03c3"', [('\u03a3', True), ('\u03c2', True), ('\u03c3', True), ('s', False)]),
        ('T.toLower raw == "\u03c3\u03c3"', [
         ('\u03a3\u03a3', True), ('\u03c3\u03c2', False), ('\u03a3\u03c3', True)]),
    ]
    BUILT_CASES = [
        (' raw = "id:" <> T.take 3 raw', [('abcdef', 'id:abc'), ('', 'id:'), ('a\xe9', 'id:a\xe9')]),
        (' raw = "a" <> "b" <> raw <> "!"', [('xy', 'abxy!'), ('', 'ab!')]),
        (' raw = if T.null raw then "none" else T.strip raw', [('', 'none'), (' q ', 'q'), ('   ', '')]),
        (' raw = T.take 4 ("ab" <> raw <> "cd")', [('x', 'abxc'), ('', 'abcd'), ('wxyz', 'abwx')]),
        (' raw = T.dropWhile (== \'a\') ("aa" <> raw)', [('abc', 'bc'), ('aaa', ''), ('', '')]),
        (' raw = T.strip ("  " <> raw <> " ") <> "."', [(' k ', 'k.'), ('', '.'), ('a b', 'a b.')]),
        (' raw = T.dropWhileEnd (== \'.\') (raw <> "..") <> T.takeWhile (/= \'-\') raw', [
         ('a.-b', 'a.-ba.'), ('..', '..'), ('x', 'xx')]),
        (' raw = if "x" `T.isPrefixOf` raw then raw <> "1" else "y" <> raw', [('xa', 'xa1'), ('a', 'ya'), ('', 'y')]),
        (" = T.dropAround (== ' ') . T.strip", [('\xa0 a b \xa0', 'a b'), ('  ', ''), ('', '')]),
        (" = T.take 3 . T.dropWhile (== '.') . T.strip", [(' ..abcd ', 'abc'), ('...', ''), ('', '')]),
        (' = T.strip', [(' a ', 'a'), ('', '')]),
        (" = T.dropWhile (\\c -> c == '.' || c == ' ') . T.stripEnd", [(' . a. ', 'a.'), ('', '')]),
        (' raw = let value = T.strip raw in if T.null value then "-" else value', [('  ', '-'), (' v ', 'v')]),
    ]

    def test_case_conversions_give_the_values_of_the_text_package_on_written_cases(self):
        import z3
        for body, pairs in self.CONVERTED_CASES:
            for given, expected in pairs:
                with self.subTest(body=body, given=given):
                    module = fc.Module(self.TEXT_MODULE + 'f :: Text -> Bool\nf raw = ' + body + '\n')
                    value = module.text_input('value')
                    result = module.call('f', value)
                    fixed = [value.term.length == len(given),
                             *[value.term.at(index) == ord(character) for index, character in enumerate(given)]]
                    for formula, answer in ((result.term == expected, z3.sat), (result.term != expected, z3.unsat)):
                        solver = z3.Solver()
                        solver.set(timeout=30_000)
                        solver.add(module.domain(), *fixed, formula)
                        self.assertEqual(solver.check(), answer)

    def test_built_texts_and_compositions_give_the_values_of_the_text_package_on_written_cases(self):
        import z3
        for definition, pairs in self.BUILT_CASES:
            for given, expected in pairs:
                with self.subTest(definition=definition, given=given):
                    module = fc.Module(self.TEXT_MODULE + 'f :: Text -> Text\nf' + definition + '\n')
                    value = module.text_input('value')
                    agrees = hs.identical(module.call('f', value), hs.text_literal(expected))
                    fixed = [value.term.length == len(given),
                             *[value.term.at(index) == ord(character) for index, character in enumerate(given)]]
                    for formula, answer in ((agrees, z3.sat), (z3.Not(agrees), z3.unsat)):
                        solver = z3.Solver()
                        solver.set(timeout=30_000)
                        solver.add(module.domain(), *fixed, formula)
                        self.assertEqual(solver.check(), answer)

    def test_case_tables_and_spellings(self):
        self.assertEqual(hs.case_versions(), {'compiler': 'ghc-9.10.3', 'text': 'text-2.1.3', 'resolver': 'lts-24.42'})
        self.assertEqual(hs.case_table('toLower')[0x130], (0x69, 0x307))
        self.assertEqual(hs.case_table('toUpper')[0xDF], (0x53, 0x53))
        self.assertEqual(hs.convert_written('toCaseFold', 'Stra\xdfe'), 'strasse')
        self.assertEqual(hs.spellings('toLower', 'k'), [[[0x4B, 0x6B, 0x212A]]])
        self.assertEqual(hs.spellings('toLower', 'K'), [])
        self.assertEqual(sorted(map(len, hs.spellings('toCaseFold', 'ss'))), [1, 2])
        self.assertTrue(hs.keeps_test('toUpper', hs.unicode_tables()['predicates']['isSpace']))
        self.assertFalse(hs.keeps_test('toUpper', hs.unicode_tables()['predicates']['isUpper']))
        with self.assertRaises(hs.Unsupported):
            hs.spellings('toCaseFold', 's' * 40)
        names = fc.Module(self.TEXT_MODULE)
        value = names.text_input('value')
        scope = {**names.names, 'raw': value}
        for expression in ('T.toLower (T.toUpper raw)', 'T.take 2 (T.toLower raw)', 'T.toLower raw <> "x"', 'T.toLower raw == raw',
                           'T.isInfixOf "a" (T.toLower raw)', 'T.dropWhile isSpace (T.toLower raw)',
                           'if T.null raw then T.toLower raw else raw', 'if T.null raw then T.toLower raw else T.toUpper raw',
                           '1 + 2 <> raw', 'raw <> 1'):
            with self.subTest(expression=expression), self.assertRaises(hs.Unsupported):
                hs.lower(expression, scope)

    def test_definitions_without_parameters_are_compositions_of_plain_applications(self):
        for body in ('T.take 3 <> T.strip', '(T.take 3)', '\\x -> x', 'T.take 3 $ T.strip', 'if True then T.strip else T.strip',
                     "T.strip . T.take 2 . g ' ' '.'", 'T.strip . (T.take 2)'):
            with self.subTest(body=body), self.assertRaises(hs.Unsupported):
                module = fc.Module(self.TEXT_MODULE + 'f :: Text -> Text\nf = ' + body + '\n')
                module.call('f', module.text_input('value'))

    OPTIONAL_CASES = [
        (' = (>>= nonBlank)',
         [(None, None), (' AB ', 'AB'), ('  ', None), ('ab', 'ab')]),
        (' value = value >>= nonBlank',
         [(None, None), (' AB ', 'AB'), ('', None)]),
        (' value = T.toLower <$> (value >>= nonBlank)',
         [(None, None), (' A\u0130 ', 'ai\u0307'), ('  ', None)]),
        (' = fmap T.toLower . (>>= nonBlank)',
         [(None, None), (' AB ', 'ab'), ('  ', None)]),
        (' value = case T.strip <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
         [(None, None), (' AB ', 'AB'), ('  ', None), ('ab', 'ab')]),
        (' value = fmap T.strip value',
         [(None, None), (' AB ', 'AB'), ('  ', '')]),
        (' value = value >>= (\\t -> if T.null t then Nothing else Just t)',
         [(None, None), (' AB ', ' AB '), ('', None)]),
        (' value = T.take 1 <$> value',
         [(None, None), (' AB ', ' '), ('', '')]),
        (" value = fmap (T.dropWhile (== '@')) (value >>= nonBlank)",
         [(None, None), (' @@a@ ', 'a@'), ('@', '')]),
        (' Nothing = Nothing\nf (Just raw)\n  | T.null (T.strip raw) = Nothing\n  | otherwise = Just (T.strip raw <> "!")',
         [(None, None), (' a ', 'a!'), (' ', None)]),
    ]

    def test_functions_over_optional_texts_give_the_values_of_ghc_on_written_cases(self):
        import z3
        head = self.TEXT_MODULE + ('nonBlank :: Text -> Maybe Text\n'
                                   'nonBlank raw = let value = T.strip raw in if T.null value then Nothing else Just value\n\n')
        for definition, pairs in self.OPTIONAL_CASES:
            for given, expected in pairs:
                with self.subTest(definition=definition, given=given):
                    module = fc.Module(head + 'f :: Maybe Text -> Maybe Text\nf' + definition + '\n')
                    module.use('nonBlank')
                    value = module.optional_text_input('value')
                    result, text, characters = module.call('f', value), value.term[1], given or ''
                    fixed = [value.term[0] == (given is not None), text.length == len(characters),
                             *[text.at(index) == ord(character) for index, character in enumerate(characters)]]
                    agrees = z3.Not(result.term[0]) if expected is None else z3.And(
                        result.term[0], hs.identical(hs.Value(result.term[1], 'Text'), hs.text_literal(expected)))
                    for formula, answer in ((agrees, z3.sat), (z3.Not(agrees), z3.unsat)):
                        solver = z3.Solver()
                        solver.set(timeout=30_000)
                        solver.add(module.domain(), *fixed, formula)
                        self.assertEqual(solver.check(), answer)
        module = fc.Module(head)
        module.use('nonBlank')
        scope = {**module.names, 'value': module.optional_text_input('value'), 'raw': module.text_input('raw')}
        for expression in ('nonBlank <$> value', 'value >>= T.strip', 'T.strip <$> raw', 'raw >>= nonBlank', 'T.strip <$> value == value',
                           'value >>= (== raw)', 'fmap T.strip', 'T.strip <$> T.strip <$> value'):
            with self.subTest(expression=expression), self.assertRaises(hs.Unsupported):
                hs.lower(expression, scope)

    def test_a_part_of_the_text_is_told_from_a_text_built_or_chosen_apart_from_it(self):
        import z3
        for body, part in (('T.strip raw', True), ('T.toLower (T.strip raw)', True), ('T.drop 1 (T.strip raw)', True),
                           ('T.takeWhile isDigit raw', True), ('T.take 0 raw', True),
                           ('T.strip (if raw == "b" then "c" else raw)', False),
                           ('T.toLower (T.strip (if raw == "b" then "c" else raw))', False),
                           ('T.strip ("x" <> raw)', False), ('if T.null raw then "none" else T.strip raw', False)):
            with self.subTest(body=body):
                module = fc.Module(self.TEXT_MODULE + 'f :: Text -> Text\nf raw = ' + body + '\n')
                value = module.text_input('value')
                result = module.call('f', value).term
                run = result.source if isinstance(result, hs.Converted) else result
                solver = z3.Solver()
                solver.set(timeout=30_000)
                solver.add(module.domain(), z3.Not(hs.part_of(run, value.term)))
                self.assertEqual(solver.check(), z3.unsat if part else z3.sat)

    def test_text_functions_are_read_only_under_their_conditions(self):
        import z3
        module = fc.Module(self.TEXT_MODULE)
        scope = {**module.names, 't': module.text_input('t'), 'plain': module.variable('plain', 'Text')}
        for expression in ('T.null plain', 'T.length', 'T.all isDigit', 'T.toTitle t', 'T.all t t', 'T.all (T.null) t',
                           '(\\c -> isDigit c)', 'T.take t t',
                           'T.all (\\c -> T.null (T.strip t)) t', 'T.isPrefixOf t t', 'if T.null t then t else plain', 'if T.null t then Just t else Just plain',
                           'let t = T.strip t in T.null t', 'let s = T.strip t s2 = s in T.null s', 't == plain',
                           '1 + 2 `T.isPrefixOf` t', 'T.all (\\isDigit -> isDigit == \'a\') t', 'T.any (== 1) t',
                           'T.all (\\c -> c) t', 'T.strip plain == "a"', 't < "a"'):
            with self.subTest(expression=expression), self.assertRaises(hs.Unsupported):
                hs.lower(expression, scope)
        self.assertEqual(hs.lower('T.null (T.take 1 t)', scope).kind, 'Bool')
        self.assertTrue(z3.is_true(z3.simplify(hs.lower('let x = 2 + 1 in x * 2 == 6', {}).term)))
        for old, new in (('import qualified Data.Text as T\n', 'import qualified Data.Text.Lazy as T\n'),
                         ('import qualified Data.Text as T\n', 'import qualified Data.Text as T\nimport qualified Data.Map as T\n'),
                         ('import qualified Data.Text as T\n', 'import qualified Data.Text as Text\n')):
            changed = fc.Module(self.TEXT_MODULE.replace(old, new))
            with self.subTest(new=new), self.assertRaises(hs.Unsupported):
                hs.lower('T.null t', {**changed.names, 't': changed.text_input('t')})
        # T.strip needs the tables of isSpace: without them it is not read.
        with patch.object(fc, 'unicode_tables_current', return_value=False):
            stale = fc.Module(self.TEXT_MODULE)
            with self.assertRaises(hs.Unsupported):
                hs.lower('T.null (T.strip t)', {**stale.names, 't': stale.text_input('t')})
            self.assertEqual(hs.lower('T.null (T.take 1 t)', {**stale.names, 't': stale.text_input('t')}).kind, 'Bool')

    def test_unicode_generator_avoids_partial_range_endpoints(self):
        source = (ROOT/'scripts/lib/unicode-tables.hs').read_text()
        self.assertNotRegex(hs.strip_comments(source), r'\b(?:head|last)\b')

    def test_unicode_tables_are_consistent_and_read_only_for_their_resolver(self):
        import z3
        tables = hs.unicode_tables()
        order = tables['classOrder']
        self.assertEqual((order[0], order[-1], len(order)), ('UppercaseLetter', 'NotAssigned', 30))
        self.assertEqual(set(tables['classes']), set(order))

        def points(ranges):
            return {point for low, high in ranges for point in range(low, high + 1)}
        every = sorted((low, high) for ranges in tables['classes'].values() for low, high in ranges)
        self.assertEqual((every[0][0], every[-1][1]), (0, 0x10FFFF))
        self.assertTrue(all(first[1] + 1 == second[0] for first, second in zip(every, every[1:])))
        # The tests with a fixed definition agree with the table the compiler printed.
        fixed = {'isDigit': range(48, 58), 'isAsciiLower': range(97, 123), 'isAsciiUpper': range(65, 91),
                 'isAscii': range(128), 'isControl': [*range(32), *range(127, 160)]}
        for name, expected in fixed.items():
            self.assertEqual(points(tables['predicates'][name]), set(expected), name)
        self.assertEqual(points(tables['predicates']['isControl']), points(tables['classes']['Control']))
        self.assertEqual(points(tables['predicates']['isSpace']),
                         {9, 10, 11, 12, 13, 32, 160} | points(tables['classes']['Space']))
        self.assertEqual(points(tables['classes']['LineSeparator']), {0x2028})
        self.assertEqual(points(tables['classes']['ParagraphSeparator']), {0x2029})
        self.assertTrue({0xAD, 0x200B, 0x200E, 0x202E, 0x2060, 0xFEFF} <= points(tables['classes']['Format']))
        self.assertTrue({ord('a'), ord('Z'), ord('7'), 0xE9, 0x660, 0x4E2D} <= points(tables['predicates']['isAlphaNum']))
        self.assertFalse({ord('_'), ord(' '), ord('-'), 0x200B} & points(tables['predicates']['isAlphaNum']))
        character = z3.Int('character')
        tree = hs.category_of(character)
        for point, name in ((0, 'Control'), (32, 'Space'), (ord('A'), 'UppercaseLetter'), (ord('a'), 'LowercaseLetter'),
                            (ord('5'), 'DecimalNumber'), (0x200B, 'Format'), (0x2028, 'LineSeparator'),
                            (0xD800, 'Surrogate'), (0xE000, 'PrivateUse'), (0x10FFFF, 'NotAssigned')):
            self.assertEqual(z3.simplify(z3.substitute(tree, (character, z3.IntVal(point)))).as_long(),
                             order.index(name), name)

        source = ('module Sample where\n\n'
                  'import Data.Char (GeneralCategory (Format, LineSeparator, Space), generalCategory, isAlphaNum,\n'
                  '  isControl, isSpace)\n\n'
                  'hidden :: Char -> Bool\n'
                  'hidden c = isControl c || generalCategory c `elem` [Format, LineSeparator]\n\n'
                  'wideSpace :: Char -> Bool\n'
                  "wideSpace c = generalCategory c == Space && c /= ' '\n\n"
                  'word :: Char -> Bool\n'
                  "word c = isAlphaNum c || c == '_'\n\n"
                  'blank :: Char -> Bool\n'
                  'blank c = isSpace c\n')

        def verdicts(text, name, samples):
            module = fc.Module(text)
            value = module.variable('character', 'Char')
            holds = module.call(name, value).term
            return [z3.is_true(z3.simplify(z3.substitute(holds, (value.term, z3.IntVal(sample))))) for sample in samples]
        self.assertEqual(verdicts(source, 'hidden', (0, 31, 32, 0x7F, 0x9F, 0xA0, 0xAD, 0x200B, 0x2028, 0x2029, 0xFEFF, ord('a'))),
                         [True, True, False, True, True, False, True, True, True, False, True, False])
        self.assertEqual(verdicts(source, 'wideSpace', (32, 0xA0, 0x2003, 0x3000, 9, 0x200B)),
                         [False, True, True, True, False, False])
        self.assertEqual(verdicts(source, 'word', (ord('_'), ord('a'), 0xE9, ord('-'), 0x4E2D, 0x200B)),
                         [True, True, True, False, True, False])
        self.assertEqual(verdicts(source, 'blank', (9, 13, 14, 32, 0xA0, 0x1680, 0x200B, 0x3000)),
                         [True, True, False, True, True, True, False, True])
        # Comparing a category with a constructor does not build the decision tree.
        module = fc.Module(source)
        self.assertLess(len(module.call('hidden', module.variable('character', 'Char')).term.sexpr()), 4000)
        for name, (function, old, new) in {
            'constructor that is not imported': ('wideSpace', 'GeneralCategory (Format, LineSeparator, Space)',
                                                 'GeneralCategory (Format, LineSeparator)'),
            'category function that is not imported': ('hidden', ' generalCategory,', ''),
            'table test that is not imported': ('blank', 'isControl, isSpace)', 'isControl)'),
            'own definition of a table test': ('blank', 'blank :: Char', 'isSpace :: Char -> Bool\nisSpace _ = True\n\nblank :: Char'),
            'own type with a constructor of the same name': (
                'wideSpace', 'wideSpace :: Char -> Bool', 'data Gap = Space | Tab\n  deriving (Eq)\n\nwideSpace :: Char -> Bool'),
            'category compared with a character': ('wideSpace', 'generalCategory c == Space', "generalCategory c == ' '"),
            'category in arithmetic': ('wideSpace', 'generalCategory c == Space', 'generalCategory c + 1 == 2'),
        }.items():
            self.assertEqual(source.count(old), 1, name)
            with self.subTest(case=name), self.assertRaises((hs.Unsupported, ValueError)):
                module = fc.Module(source.replace(old, new))
                if name.startswith('own type'):
                    module.kind('Gap')
                module.call(function, module.variable('character', 'Char'))
        self.assertEqual(verdicts(source.replace('GeneralCategory (Format, LineSeparator, Space)', 'GeneralCategory (..)'),
                                  'wideSpace', (0xA0, 32)), [True, False])
        # A table generated for another resolver is not used.
        self.assertTrue(fc.unicode_tables_current())
        with patch.dict(tables, {'resolver': 'lts-0.0'}):
            self.assertFalse(fc.unicode_tables_current())
            for name in ('hidden', 'blank', 'word', 'wideSpace'):
                with self.subTest(stale=name), self.assertRaises(hs.Unsupported):
                    verdicts(source, name, (32,))

    def test_characters_are_code_points_with_fixed_range_tests(self):
        import z3
        source = ('module Sample where\n\nimport Data.Char (isAsciiLower, isControl,\n  isDigit)\n\n'
                  'local :: Char -> Bool\n'
                  'local c = isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)\n\n'
                  'control :: Char -> Bool\n'
                  'control ch = isControl ch && ch `notElem` ("\\n\\r\\t" :: String)\n\n'
                  'separator :: Char -> Bool\n'
                  "separator ch = ch == '/' || ch == '\\\\' || ch `elem` ['\\x3a', '\\'']\n\n"
                  'visible :: Char -> Bool\n'
                  "visible ch = ch >= '!' && ch <= '~' && ch /= '\"'\n")

        def members(text, name):
            module = fc.Module(text)
            character = module.variable('character', 'Char')
            holds = module.call(name, character).term
            solver = z3.Solver()
            solver.add(module.domain(), character.term > 0x10FFFF)
            self.assertEqual(solver.check(), z3.unsat)
            return {point for point in (*range(0, 700), 0x2028, 0x10FFFF)
                    if z3.is_true(z3.simplify(z3.substitute(holds, (character.term, z3.IntVal(point)))))}
        self.assertEqual(members(source, 'local'),
                         {ord(c) for c in "abcdefghijklmnopqrstuvwxyz0123456789!#$%&'*+/=?^_`{|}~.-"})
        self.assertEqual(members(source, 'control'), (set(range(0, 32)) | set(range(127, 160))) - {9, 10, 13})
        self.assertEqual(members(source, 'separator'), {ord('/'), ord('\\'), ord(':'), ord("'")})
        self.assertEqual(members(source, 'visible'), set(range(33, 127)) - {ord('"')})
        for name, (function, old, new) in {
            'table test that is not imported': ('local', 'isDigit c', 'isAlphaNum c'),
            'test that is not imported': ('local', '  isDigit)', '  isOctDigit)'),
            'test hidden from the import': ('local', 'import Data.Char (isAsciiLower, isControl,\n  isDigit)',
                                            'import Data.Char hiding (isDigit)'),
            'qualified import': ('local', 'import Data.Char (isAsciiLower, isControl,\n  isDigit)',
                                 'import qualified Data.Char'),
            'own definition of a test': ('local', 'local :: Char', 'isDigit :: Char -> Bool\nisDigit _ = True\n\nlocal :: Char'),
            'string that is not annotated': ('control', '("\\n\\r\\t" :: String)', '"\\n\\r\\t"'),
            'string of another type': ('control', '"\\n\\r\\t" :: String)', '"\\n\\r\\t" :: Text)'),
            'character compared with a number': ('visible', "ch <= '~'", 'ch <= 126'),
            'character arithmetic': ('visible', "ch <= '~'", "ch + 1 <= '~'"),
            'unknown escape': ('visible', "'!'", "'\\a'"),
            'escape beyond the code points': ('visible', "'!'", "'\\x110000'"),
        }.items():
            self.assertEqual(source.count(old), 1, name)
            with self.subTest(case=name), self.assertRaises(hs.Unsupported):
                members(source.replace(old, new), function)
        # A whole-module import brings the tests in; a number is not a character.
        self.assertEqual(members(source.replace('import Data.Char (isAsciiLower, isControl,\n  isDigit)', 'import Data.Char'),
                                 'control'), (set(range(0, 32)) | set(range(127, 160))) - {9, 10, 13})
        with self.assertRaises(hs.Unsupported):
            hs.characters()['isDigit'].apply(hs.Value(z3.Int('n'), 'Int'))


# Extra source mutations and refused shapes for the suites built on scripts/lib/function_contract.py:
# suite name -> ({label: (old, new, refuted claim)}, {label: (old, new)}).
GENERIC_CASES = {
    'coursebasispoints': (
        {'amount ignored': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (toInteger basisPoints + 5000) `div` 10000', 'whole-and-nothing'),
         'halves round down': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 4999) `div` 10000', 'rounding')},
        {'Int amount': ('roundBasisPoints :: Integer -> Int -> Integer\n', 'roundBasisPoints :: Int -> Int -> Int\n'),
         'quot': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 5000) `quot` 10000')}),
    'domobasispoints': (
        {'amount ignored': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (toInteger basisPoints + 5000) `div` 10000', 'whole-and-nothing'),
         'halves round down': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 4999) `div` 10000', 'rounding')},
        {'Int amount': ('roundBasisPoints :: Integer -> Int -> Integer\n', 'roundBasisPoints :: Int -> Int -> Int\n'),
         'quot': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 5000) `quot` 10000')}),
    'ticketbasispoints': (
        {'amount ignored': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (toInteger basisPoints + 5000) `div` 10000', 'whole-and-nothing'),
         'halves round down': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 4999) `div` 10000', 'rounding')},
        {'Int amount': ('roundBasisPoints :: Integer -> Int -> Integer\n', 'roundBasisPoints :: Int -> Int -> Int\n'),
         'quot': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 5000) `quot` 10000')}),
    'servicebasispoints': (
        {'amount ignored': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (toInteger basisPoints + 5000) `div` 10000', 'whole-and-nothing'),
         'halves round down': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 4999) `div` 10000', 'rounding')},
        {'Int amount': ('roundBasisPoints :: Integer -> Int -> Integer\n', 'roundBasisPoints :: Int -> Int -> Int\n'),
         'quot': ('  (amount * toInteger basisPoints + 5000) `div` 10000', '  (amount * toInteger basisPoints + 5000) `quot` 10000')}),
    'merchsettlementnet': (
        {'adjustment subtracted': ('  toInteger sellerNet - toInteger refunded + toInteger adjusted',
                                   '  toInteger sellerNet - toInteger refunded - toInteger adjusted',
                                   'net-sign')},
        {'Int64 result': ('settlementOrderNet :: Int64 -> Int64 -> Int64 -> Integer\n', 'settlementOrderNet :: Int64 -> Int64 -> Int64 -> Int64\n'),
         'fromIntegral': ('  toInteger sellerNet - toInteger refunded + toInteger adjusted', '  fromIntegral sellerNet - toInteger refunded + toInteger adjusted')}),
    'opssafeid': (
        {'negative accepted': ('isSafePositiveInteger value = value > 0 && value <= 9007199254740991',
                               'isSafePositiveInteger value = value /= 0 && value <= 9007199254740991',
                               'safe-range')},
        {'Integer identifier': ('isSafePositiveInteger :: Int64 -> Bool\n', 'isSafePositiveInteger :: Integer -> Bool\n'),
         'named limit': ('isSafePositiveInteger value = value > 0 && value <= 9007199254740991', 'isSafePositiveInteger value = value > 0 && value <= maxSafeInteger')}),
    'tournamentthirdplace': (
        {'request alone is enough': ('thirdPlaceEffective requested pairs = requested && pairs >= 4',
                                     'thirdPlaceEffective requested pairs = requested || pairs >= 4',
                                     'never-below-four-pairs')},
        {'Integer pairs': ('thirdPlaceEffective :: Bool -> Int -> Bool\n', 'thirdPlaceEffective :: Bool -> Integer -> Bool\n'),
         'helper': ('thirdPlaceEffective requested pairs = requested && pairs >= 4', 'thirdPlaceEffective requested pairs = requested && enoughPairs pairs')}),
    'tournamentside': (
        {'everyone on b': ('sideFor position = if even position then SideA else SideB',
                           'sideFor position = if even position then SideB else SideB',
                           'neighbours-on-opposite-sides')},
        {'mod': ('sideFor position = if even position then SideA else SideB', 'sideFor position = if position `mod` 2 == 0 then SideA else SideB'),
         'unknown side': ('sideFor position = if even position then SideA else SideB', 'sideFor position = if even position then SideA else SideC')}),
    'similarityplaypoints': (
        {'ten plays give two': ('  | plays >= 10 = 3', '  | plays >= 10 = 2', 'points-table')},
        {'helper band': ('  | plays >= 10 = 3', '  | heavyListener plays = 3'), 'no otherwise': ('  | plays >= 1 = 1\n  | otherwise = 0', '  | plays >= 1 = 1')}),
    'invoiceprovince': (
        {'thirty-one accepted': ('provinceValid province = (province >= 1 && province <= 24) || province == 30',
                                 'provinceValid province = (province >= 1 && province <= 24) || province == 31',
                                 'province-codes')},
        {'helper': ('provinceValid province = (province >= 1 && province <= 24) || province == 30',
                    'provinceValid province = inRange (1, 24) province || province == 30'),
         'range list': ('provinceValid province = (province >= 1 && province <= 24) || province == 30',
                        'provinceValid province = province `elem` [1 .. 24] || province == 30')}),
    'reputationconfidence': (
        {'moderate up to twenty-five': ('  | n < 25 = Moderate', '  | n < 26 = Moderate', 'confidence-bands')},
        {'no otherwise': ('  | otherwise = High', '  | n >= 25 = High'), 'unknown band': ('  | otherwise = High', '  | otherwise = Certain')}),
    'payphoneconfirmationready': (
        {'permission optional': ('  queryWorker && queryPermitted && notificationIntake && inboxKey',
                                 '  queryWorker && notificationIntake && inboxKey',
                                 'all-four-parts')},
        {'and of a list': ('  queryWorker && queryPermitted && notificationIntake && inboxKey', '  and [queryWorker, queryPermitted, notificationIntake, inboxKey]'),
         'three flags': ('payPhoneButtonConfirmationReady :: Bool -> Bool -> Bool -> Bool -> Bool\n',
                         'payPhoneButtonConfirmationReady :: Bool -> Bool -> Bool -> Bool\n')}),
    'socialdeliveryeligible': (
        {'designation or connection': ('deliveryEligible designated connected hasToken = designated && connected && hasToken',
                                       'deliveryEligible designated connected hasToken = (designated || connected) && hasToken',
                                       'undesignated-never-delivers')},
        {'and of a list': ('deliveryEligible designated connected hasToken = designated && connected && hasToken',
                           'deliveryEligible designated connected hasToken = and [designated, connected, hasToken]'),
         'two flags': ('deliveryEligible :: Bool -> Bool -> Bool -> Bool\n', 'deliveryEligible :: Bool -> Bool -> Bool\n')}),
    'discoverpromotedcount': (
        {'whole page': ('promotedCount pageSize = max 0 pageSize `div` 2', 'promotedCount pageSize = max 0 pageSize `div` 1', 'at-most-half-a-page')},
        {'Integer size': ('promotedCount :: Int -> Int\n', 'promotedCount :: Integer -> Integer\n'),
         'quot': ('promotedCount pageSize = max 0 pageSize `div` 2', 'promotedCount pageSize = max 0 pageSize `quot` 2')}),
    'discoveraffinitygate': (
        {'gate inverted': ('runsAffinityStatement gateOn installed = gateOn && installed',
                           'runsAffinityStatement gateOn installed = not gateOn && installed',
                           'gate-and-installation')},
        {'and of a list': ('runsAffinityStatement gateOn installed = gateOn && installed', 'runsAffinityStatement gateOn installed = and [gateOn, installed]'),
         'one flag': ('runsAffinityStatement :: Bool -> Bool -> Bool\n', 'runsAffinityStatement :: Bool -> Bool\n')}),
    'discoverevidenceunits': (
        {'replies weigh three': ('replyWeight = 2', 'replyWeight = 3', 'capped-weighted-sum')},
        {'computed cap': ('interactionCap = 20', 'interactionCap = length weights'),
         'sum of a list': ('  min interactionCap (max 0 reactions + replyWeight * max 0 replies)',
                           '  min interactionCap (sum [max 0 reactions, replyWeight * max 0 replies])')}),
    'negotiationnextactor': (
        {'author keeps the turn': ('nextRoundActor ActorAuthor = ActorApplicant', 'nextRoundActor ActorAuthor = ActorAuthor', 'other-participant')},
        {'missing clause': ('nextRoundActor ActorAuthor = ActorApplicant\n', ''),
         'unknown actor': ('nextRoundActor ActorAuthor = ActorApplicant', 'nextRoundActor ActorAuthor = ActorAdmin')}),
    'classifiedclosesoffers': (
        {'drafts close': ('  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected]',
                          '  status `elem` [Draft, Filled, Expired, Withdrawn, Moderated, Rejected]',
                          'open-states-keep-offers')},
        {'named list': ('  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected]', '  status `elem` closingStates'),
         'reversed list': ('  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected]', '  status `elem` reverse [Filled, Expired, Withdrawn, Moderated, Rejected]')}),
    'profiletransition': (
        {'move removed': ('(ProfileDraft, ProfilePendingReview)', '(ProfileDraft, ProfilePublished)', 'listed-moves')},
        {'computed move': ('(ProfileDraft, ProfilePublished)', 'pair ProfileDraft ProfilePublished'),
         'state of another type': ('(ProfileDraft, ProfilePublished)', '(ProfileDraft, True)')}),
    'classifiedtransition': (
        {'move removed': ('(Draft, Withdrawn)', '(Draft, PendingModeration)', 'listed-moves')},
        {'computed move': ('(Draft, PendingModeration)', 'pair Draft PendingModeration'), 'state of another type': ('(Draft, PendingModeration)', '(Draft, True)')}),
    'agreementtransition': (
        {'move removed': ('(AgreementPendingDeposit, AgreementExpired)', '(AgreementPendingDeposit, AgreementConfirmed)', 'listed-moves')},
        {'computed move': ('(AgreementPendingDeposit, AgreementConfirmed)', 'pair AgreementPendingDeposit AgreementConfirmed'),
         'state of another type': ('(AgreementPendingDeposit, AgreementConfirmed)', '(AgreementPendingDeposit, True)')}),
    'agreementpaymenttransition': (
        {'move removed': ('(AgreementPaymentPending, AgreementPaymentCancelled)', '(AgreementPaymentPending, AgreementPaymentPaid)', 'listed-moves')},
        {'computed move': ('(AgreementPaymentPending, AgreementPaymentPaid)', 'pair AgreementPaymentPending AgreementPaymentPaid'),
         'state of another type': ('(AgreementPaymentPending, AgreementPaymentPaid)', '(AgreementPaymentPending, True)')}),
    'applicationtransition': (
        {'move removed': ('(ApplicationSubmitted, ApplicationCounteredByAuthor)', '(ApplicationSubmitted, ApplicationViewed)', 'listed-moves')},
        {'computed move': ('(ApplicationSubmitted, ApplicationViewed)', 'pair ApplicationSubmitted ApplicationViewed'),
         'state of another type': ('(ApplicationSubmitted, ApplicationViewed)', '(ApplicationSubmitted, True)')}),
    'invitationtransition': (
        {'move removed': ('(InvitationPending, InvitationWithdrawn)', '(InvitationPending, InvitationAccepted)', 'listed-moves')},
        {'computed move': ('(InvitationPending, InvitationAccepted)', 'pair InvitationPending InvitationAccepted'),
         'state of another type': ('(InvitationPending, InvitationAccepted)', '(InvitationPending, True)')}),
    'pricemodetext': (
        {'second text changed': ('priceModeText PriceSuggested = "suggested"', 'priceModeText PriceSuggested = "suggested-"', 'wire-values')},
        {'computed text': ('priceModeText PriceFixed = "fixed"', 'priceModeText PriceFixed = T.pack "fixed"'),
         'missing value': ('\npriceModeText PriceSuggested = "suggested"\n', '\n')}),
    'opslifecycletext': (
        {'second text changed': ('  Planning -> "planning"', '  Planning -> "planning-"', 'wire-values')},
        {'computed text': ('  Cancelled -> "cancelled"', '  Cancelled -> T.pack "cancelled"'), 'missing value': ('\n  Planning -> "planning"\n', '\n')}),
    'opstaskstatustext': (
        {'second text changed': ('  TaskConfirmed -> "confirmed"', '  TaskConfirmed -> "confirmed-"', 'wire-values')},
        {'computed text': ('  TaskCancelled -> "cancelled"', '  TaskCancelled -> T.pack "cancelled"'), 'missing value': ('\n  TaskConfirmed -> "confirmed"\n', '\n')}),
    'opsracitext': (
        {'second text changed': ('  RaciAccountable -> "accountable"', '  RaciAccountable -> "accountable-"', 'wire-values')},
        {'computed text': ('  RaciInformed -> "informed"', '  RaciInformed -> T.pack "informed"'), 'missing value': ('\n  RaciAccountable -> "accountable"\n', '\n')}),
    'ernreleasekindtext': (
        {'second text changed': ('releaseKindText ErnEP = "EP"', 'releaseKindText ErnEP = "EP-"', 'wire-values')},
        {'computed text': ('releaseKindText ErnAlbum = "Album"', 'releaseKindText ErnAlbum = T.pack "Album"'),
         'missing value': ('\nreleaseKindText ErnEP = "EP"\n', '\n')}),
    'loudnessflagtext': (
        {'second text changed': ('  TooQuiet -> "too_quiet"', '  TooQuiet -> "too_quiet-"', 'wire-values')},
        {'computed text': ('  TruePeakOver -> "true_peak_over"', '  TruePeakOver -> T.pack "true_peak_over"'), 'missing value': ('\n  TooQuiet -> "too_quiet"\n', '\n')}),
    'loudnessstatetext': (
        {'second text changed': ('  Measured -> "measured"', '  Measured -> "measured-"', 'wire-values')},
        {'computed text': ('  Superseded -> "superseded"', '  Superseded -> T.pack "superseded"'), 'missing value': ('\n  Measured -> "measured"\n', '\n')}),
    'loudnesschecktext': (
        {'second text changed': ('  CheckWarn -> "warn"', '  CheckWarn -> "warn-"', 'wire-values')},
        {'computed text': ('  CheckNotMeasured -> "not_measured"', '  CheckNotMeasured -> T.pack "not_measured"'), 'missing value': ('\n  CheckWarn -> "warn"\n', '\n')}),
    'workstatustext': (
        {'second text changed': ('workStatusText WorkSeen = "seen"', 'workStatusText WorkSeen = "seen-"', 'wire-values')},
        {'computed text': ('workStatusText WorkArchived = "archived"', 'workStatusText WorkArchived = T.pack "archived"'),
         'missing value': ('\nworkStatusText WorkSeen = "seen"\n', '\n')}),
    'workprioritytext': (
        {'second text changed': ('workPriorityText High = "high"', 'workPriorityText High = "high-"', 'wire-values')},
        {'computed text': ('workPriorityText Low = "low"', 'workPriorityText Low = T.pack "low"'), 'missing value': ('\nworkPriorityText High = "high"\n', '\n')}),
    'incentiveactioncode': (
        {'second text changed': ('actionCode FollowAction = "follow"', 'actionCode FollowAction = "follow-"', 'wire-values')},
        {'computed text': ('actionCode MomentAction = "moment"', 'actionCode MomentAction = T.pack "moment"'),
         'missing value': ('\nactionCode FollowAction = "follow"\n', '\n')}),
    'ddexfamilytext': (
        {'second text changed': ('familyToText FamilyRIN  = "RIN"', 'familyToText FamilyRIN  = "RIN-"', 'wire-values')},
        {'computed text': ('familyToText FamilyMEAD = "MEAD"', 'familyToText FamilyMEAD = T.pack "MEAD"'),
         'missing value': ('\nfamilyToText FamilyRIN  = "RIN"\n', '\n')}),
    'ddexfamilyparse': (
        {'MEAD not read': ('textToFamily "MEAD" = Just FamilyMEAD\n', '', 'round-trip')},
        {'no refusal clause': ('textToFamily _      = Nothing\n', ''),
         'normalizing guard': ('textToFamily "ERN"  = Just FamilyERN', 'textToFamily raw | T.toUpper raw == "ERN" = Just FamilyERN')}),
    'ernexplicittext': (
        {'lower case': ('explicitText True = "Explicit"', 'explicitText True = "explicit"', 'explicit-values')},
        {'computed text': ('explicitText True = "Explicit"', 'explicitText True = T.pack "Explicit"'), 'missing value': ('explicitText False = "NotExplicit"\n', '')}),
    'applicationopen': (
        {'meaning inverted': ('applicationIsOpen status = status `Set.member` openApplicationStatuses',
                              'applicationIsOpen status = not (status `Set.member` openApplicationStatuses)',
                              'open-states')},
        {'set built another way': ('openApplicationStatuses = Set.fromList', 'openApplicationStatuses = Set.fromDistinctAscList'),
         'unknown set': ('applicationIsOpen status = status `Set.member` openApplicationStatuses',
                         'applicationIsOpen status = status `Set.member` closedApplicationStatuses')}),
    'agreementpartytransition': (
        {'provider completes': ('(PartyBuyer, AgreementInProgress, AgreementCompleted) -> True',
                                '(_, AgreementInProgress, AgreementCompleted) -> True',
                                'provider-starts-buyer-completes')},
        {'no final alternative': ('(_, AgreementBalanceDue, AgreementDisputed) -> True\n    _ -> False', '(_, AgreementBalanceDue, AgreementDisputed) -> True'),
         'pattern of the wrong size': ('(PartyAdmin, _, _) -> False', '(PartyAdmin, _) -> False')}),
    'claimtransition': (
        {'draft approved directly': ('("draft", "submitted")', '("draft", "approved")', 'claim-moves')},
        {'computed state': ('("draft", "submitted")', '(T.toTitle "draft", "submitted")'),
         'number among the states': ('"approved", "rejected", "withdrawn", "revoked"]', '"approved", "rejected", "withdrawn", 1]')}),
    'publicsearcheligible': (
        {'anything but private': ('  lifecycle == "published" && visibility == "public" && moderation == "allowed" && current',
                                  '  lifecycle == "published" && visibility /= "private" && moderation == "allowed" && current',
                                  'all-four-conditions')},
        {'normalized comparison': ('  lifecycle == "published" && visibility == "public" && moderation == "allowed" && current',
                                   '  T.toLower lifecycle == "published" && visibility == "public" && moderation == "allowed" && current'),
         'three inputs': ('publicSearchEligible :: Text -> Text -> Text -> Bool -> Bool\n', 'publicSearchEligible :: Text -> Text -> Bool -> Bool\n')}),
    'ageassurancegate': (
        {'unverified adult': ('minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
                              'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_unverified", "guardian_approved"]',
                              'accepted-assurances')},
        {'excluded values': ('minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
                             'minorMayPublishOrRespond assurance = assurance `elem` reverse ["adult_attested", "adult_verified", "guardian_approved"]'),
         'normalized value': ('minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
                              'minorMayPublishOrRespond assurance = T.toLower assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]')}),
    'providerfallbacksafe': (
        {'success retried': ('  ProviderSucceeded -> False', '  ProviderSucceeded -> True', 'possible-charge-never-retried')},
        {'computed answer': ('  ProviderAmbiguous -> False', '  ProviderAmbiguous -> retryAllowed'), 'missing outcome': ('  ProviderSucceeded -> False\n', '')}),
    'loudnessstep': (
        {'measured recorded as failed': ('  (Pending, RecordMeasured) -> Just Measured', '  (Pending, RecordMeasured) -> Just Failed', 'measurement-steps')},
        {'no final alternative': ('  (_, Supersede) -> Just Superseded\n  _ -> Nothing', '  (_, Supersede) -> Just Superseded'),
         'pattern of the wrong size': ('  (Superseded, _) -> Nothing', '  (Superseded, _, _) -> Nothing')}),
    'refundexecutionstep': (
        {'unanswered request refused': ('advanceExecution Executing NoUsableAnswer = Just OutcomeUnknown\n', '', 'execution-steps')},
        {'clause with one pattern': ('advanceExecution _ _ = Nothing', 'advanceExecution _ = Nothing'), 'no refusal clause': ('advanceExecution _ _ = Nothing\n', '')}),
    'googletokensegmentchar': (
        {'space accepted': ('validGoogleIdTokenSegmentChar ch =\n'
                            "  (ch >= 'A' && ch <= 'Z')\n"
                            "    || (ch >= 'a' && ch <= 'z')\n"
                            '    || isDigit ch\n'
                            "    || ch == '-'\n"
                            "    || ch == '_'",
                            'validGoogleIdTokenSegmentChar ch =\n'
                            "  (ch >= 'A' && ch <= 'Z')\n"
                            "    || (ch >= 'a' && ch <= 'z')\n"
                            '    || isDigit ch\n'
                            "    || ch == '-'\n"
                            "    || ch == '_' || ch == ' '",
                            'character-set')},
        {'search in a named list': ('validGoogleIdTokenSegmentChar ch =\n'
                                    "  (ch >= 'A' && ch <= 'Z')\n"
                                    "    || (ch >= 'a' && ch <= 'z')\n"
                                    '    || isDigit ch\n'
                                    "    || ch == '-'\n"
                                    "    || ch == '_'",
                                    'validGoogleIdTokenSegmentChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('validGoogleIdTokenSegmentChar ch =\n'
                                       "  (ch >= 'A' && ch <= 'Z')\n"
                                       "    || (ch >= 'a' && ch <= 'z')\n"
                                       '    || isDigit ch\n'
                                       "    || ch == '-'\n"
                                       "    || ch == '_'",
                                       'validGoogleIdTokenSegmentChar ch =\n'
                                       "  (ch >= 'A' && ch <= 'Z')\n"
                                       "    || (ch >= 'a' && ch <= 'z')\n"
                                       '    || isDigit ch\n'
                                       "    || ch == '-'\n"
                                       "    || ch == '_' || isAlpha ch")}),
    'authemaillocalchar': (
        {'space accepted': ('isValidAuthEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidAuthEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidAuthEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidAuthEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidAuthEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidAuthEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'authemaildomainchar': (
        {'space accepted': ("isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidAuthDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidAuthDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'tournamentdigitchar': (
        {'space accepted': ("isAsciiDigit char = isDigit char && char <= '9'", "isAsciiDigit char = isDigit char && char <= '9' || char == ' '", 'character-set')},
        {'search in a named list': ("isAsciiDigit char = isDigit char && char <= '9'", 'isAsciiDigit char = any (== char) allowed'),
         'test from a Unicode table': ("isAsciiDigit char = isDigit char && char <= '9'", "isAsciiDigit char = isDigit char && char <= '9' || isAlpha char")}),
    'contractemaillocalchar': (
        {'space accepted': ('isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidContractEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'contractemaildomainchar': (
        {'space accepted': ("isValidContractEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidContractEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidContractEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                    'isValidContractEmailDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidContractEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidContractEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'releasealphanumericchar': (
        {'space accepted': ("isAsciiAlphaNum c = (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')",
                            "isAsciiAlphaNum c = (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9') || c == ' '",
                            'character-set')},
        {'search in a named list': ("isAsciiAlphaNum c = (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')", 'isAsciiAlphaNum c = any (== c) allowed'),
         'test from a Unicode table': ("isAsciiAlphaNum c = (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')",
                                       "isAsciiAlphaNum c = (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9') || isAlpha c")}),
    'artistslugchar': (
        {'space accepted': ('isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch',
                            "isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch || ch == ' '",
                            'character-set')},
        {'search in a named list': ('isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch', 'isArtistProfileSlugAtom ch = any (== ch) allowed'),
         'test from a Unicode table': ('isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch',
                                       'isArtistProfileSlugAtom ch = isAsciiLower ch || isDigit ch || isAlpha ch')}),
    'academyslugchar': (
        {'space accepted': ('isAcademySlugAtom ch = isAsciiLower ch || isDigit ch',
                            "isAcademySlugAtom ch = isAsciiLower ch || isDigit ch || ch == ' '",
                            'character-set')},
        {'search in a named list': ('isAcademySlugAtom ch = isAsciiLower ch || isDigit ch', 'isAcademySlugAtom ch = any (== ch) allowed'),
         'test from a Unicode table': ('isAcademySlugAtom ch = isAsciiLower ch || isDigit ch', 'isAcademySlugAtom ch = isAsciiLower ch || isDigit ch || isAlpha ch')}),
    'academyemaillocalchar': (
        {'space accepted': ('isValidAcademyEmailLocalChar ch =\n  isAsciiLower ch || isDigit ch || ch `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidAcademyEmailLocalChar ch =\n  isAsciiLower ch || isDigit ch || ch `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || ch == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidAcademyEmailLocalChar ch =\n  isAsciiLower ch || isDigit ch || ch `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidAcademyEmailLocalChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isValidAcademyEmailLocalChar ch =\n  isAsciiLower ch || isDigit ch || ch `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidAcademyEmailLocalChar ch =\n'
                                       '  isAsciiLower ch || isDigit ch || ch `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha ch')}),
    'academyemaildomainchar': (
        {'space accepted': ("isValidAcademyEmailDomainChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-'",
                            "isValidAcademyEmailDomainChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == ' '",
                            'character-set')},
        {'search in a named list': ("isValidAcademyEmailDomainChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-'",
                                    'isValidAcademyEmailDomainChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isValidAcademyEmailDomainChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-'",
                                       "isValidAcademyEmailDomainChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || isAlpha ch")}),
    'socialsynclabelchar': (
        {'space accepted': ("isSocialSyncLabelChar c =\n  isDigit c || isAsciiLower c || isAsciiUpper c || c == '-' || c == '_'",
                            "isSocialSyncLabelChar c =\n  isDigit c || isAsciiLower c || isAsciiUpper c || c == '-' || c == '_' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isSocialSyncLabelChar c =\n  isDigit c || isAsciiLower c || isAsciiUpper c || c == '-' || c == '_'",
                                    'isSocialSyncLabelChar c = any (== c) allowed'),
         'test from a Unicode table': ("isSocialSyncLabelChar c =\n  isDigit c || isAsciiLower c || isAsciiUpper c || c == '-' || c == '_'",
                                       "isSocialSyncLabelChar c =\n  isDigit c || isAsciiLower c || isAsciiUpper c || c == '-' || c == '_' || isAlpha c")}),
    'feedbackcontenttypekeychar': (
        {'space accepted': ("isContentTypeParameterKeyChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == '*'",
                            "isContentTypeParameterKeyChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == '*' || ch == ' '",
                            'character-set')},
        {'search in a named list': ("isContentTypeParameterKeyChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == '*'",
                                    'isContentTypeParameterKeyChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isContentTypeParameterKeyChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == '*'",
                                       "isContentTypeParameterKeyChar ch =\n  isAsciiLower ch || isDigit ch || ch == '-' || ch == '*' || isAlpha ch")}),
    'feedbackpathseparatorchar': (
        {'space accepted': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || ch == ' '", 'character-set')},
        {'search in a named list': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", 'isPathSeparator ch = any (== ch) allowed'),
         'test from a Unicode table': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || isAlpha ch")}),
    'feedbackemaillocalchar': (
        {'space accepted': ('isValidFeedbackEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidFeedbackEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidFeedbackEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidFeedbackEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidFeedbackEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidFeedbackEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'feedbackemaildomainchar': (
        {'space accepted': ("isValidDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'facebookgraphidchar': (
        {'space accepted': ('isFacebookGraphIdChar ch =\n'
                            "  (ch >= 'a' && ch <= 'z')\n"
                            "    || (ch >= 'A' && ch <= 'Z')\n"
                            "    || (ch >= '0' && ch <= '9')\n"
                            "    || ch == '-'\n"
                            "    || ch == '_'",
                            'isFacebookGraphIdChar ch =\n'
                            "  (ch >= 'a' && ch <= 'z')\n"
                            "    || (ch >= 'A' && ch <= 'Z')\n"
                            "    || (ch >= '0' && ch <= '9')\n"
                            "    || ch == '-'\n"
                            "    || ch == '_' || ch == ' '",
                            'character-set')},
        {'search in a named list': ('isFacebookGraphIdChar ch =\n'
                                    "  (ch >= 'a' && ch <= 'z')\n"
                                    "    || (ch >= 'A' && ch <= 'Z')\n"
                                    "    || (ch >= '0' && ch <= '9')\n"
                                    "    || ch == '-'\n"
                                    "    || ch == '_'",
                                    'isFacebookGraphIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isFacebookGraphIdChar ch =\n'
                                       "  (ch >= 'a' && ch <= 'z')\n"
                                       "    || (ch >= 'A' && ch <= 'Z')\n"
                                       "    || (ch >= '0' && ch <= '9')\n"
                                       "    || ch == '-'\n"
                                       "    || ch == '_'",
                                       'isFacebookGraphIdChar ch =\n'
                                       "  (ch >= 'a' && ch <= 'z')\n"
                                       "    || (ch >= 'A' && ch <= 'Z')\n"
                                       "    || (ch >= '0' && ch <= '9')\n"
                                       "    || ch == '-'\n"
                                       "    || ch == '_' || isAlpha ch")}),
    'instagramusernamechar': (
        {'space accepted': ("isInstagramUsernameAtom ch =\n  (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9')",
                            "isInstagramUsernameAtom ch =\n  (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9') || ch == ' '",
                            'character-set')},
        {'search in a named list': ("isInstagramUsernameAtom ch =\n  (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9')",
                                    'isInstagramUsernameAtom ch = any (== ch) allowed'),
         'test from a Unicode table': ("isInstagramUsernameAtom ch =\n  (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9')",
                                       "isInstagramUsernameAtom ch =\n  (ch >= 'a' && ch <= 'z') || (ch >= '0' && ch <= '9') || isAlpha ch")}),
    'proposalemaillocalchar': (
        {'space accepted': ('isValidProposalEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidProposalEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidProposalEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidProposalEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidProposalEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidProposalEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'proposalemaildomainchar': (
        {'space accepted': ("isValidProposalDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidProposalDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidProposalDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidProposalDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidProposalDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidProposalDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'schoolemaillocalchar': (
        {'space accepted': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'schoolemaildomainchar': (
        {'space accepted': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidEmailDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'inventorypathseparatorchar': (
        {'space accepted': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || ch == ' '", 'character-set')},
        {'search in a named list': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", 'isPathSeparator ch = any (== ch) allowed'),
         'test from a Unicode table': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || isAlpha ch")}),
    'inventoryurldelimiterchar': (
        {'space accepted': ("isUrlDelimiterUploadNameChar ch =\n  ch == '?' || ch == '#' || ch == '%'",
                            "isUrlDelimiterUploadNameChar ch =\n  ch == '?' || ch == '#' || ch == '%' || ch == ' '",
                            'character-set')},
        {'search in a named list': ("isUrlDelimiterUploadNameChar ch =\n  ch == '?' || ch == '#' || ch == '%'",
                                    'isUrlDelimiterUploadNameChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isUrlDelimiterUploadNameChar ch =\n  ch == '?' || ch == '#' || ch == '%'",
                                       "isUrlDelimiterUploadNameChar ch =\n  ch == '?' || ch == '#' || ch == '%' || isAlpha ch")}),
    'inventorybasenamechar': (
        {'space accepted': ("isUploadBaseNameAtom ch =\n  (ch >= 'A' && ch <= 'Z')\n    || (ch >= 'a' && ch <= 'z')\n    || (ch >= '0' && ch <= '9')",
                            "isUploadBaseNameAtom ch =\n  (ch >= 'A' && ch <= 'Z')\n    || (ch >= 'a' && ch <= 'z')\n    || (ch >= '0' && ch <= '9') || ch == ' '",
                            'character-set')},
        {'search in a named list': ("isUploadBaseNameAtom ch =\n  (ch >= 'A' && ch <= 'Z')\n    || (ch >= 'a' && ch <= 'z')\n    || (ch >= '0' && ch <= '9')",
                                    'isUploadBaseNameAtom ch = any (== ch) allowed'),
         'test from a Unicode table': ("isUploadBaseNameAtom ch =\n  (ch >= 'A' && ch <= 'Z')\n    || (ch >= 'a' && ch <= 'z')\n    || (ch >= '0' && ch <= '9')",
                                       'isUploadBaseNameAtom ch =\n'
                                       "  (ch >= 'A' && ch <= 'Z')\n"
                                       "    || (ch >= 'a' && ch <= 'z')\n"
                                       "    || (ch >= '0' && ch <= '9') || isAlpha ch")}),
    'adminemaillocalchar': (
        {'space accepted': ('isValidAdminEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                            'isValidAdminEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \' \'',
                            'character-set')},
        {'search in a named list': ('isValidAdminEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidAdminEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidAdminEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidAdminEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'adminemaildomainchar': (
        {'space accepted': ("isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                            "isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == ' '",
                            'character-set')},
        {'search in a named list': ("isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidAdminEmailDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidAdminEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'academynonvisiblechar': (
        {'delete passes': ("isNonVisibleAscii ch = ch < '!' || ch > '~'", "isNonVisibleAscii ch = ch < '!' || ch > '\\x7f'", 'outside-visible-ascii')},
        {'compared as a number': ("isNonVisibleAscii ch = ch < '!' || ch > '~'", "isNonVisibleAscii ch = ord ch < 33 || ch > '~'"),
         'test from a Unicode table': ("isNonVisibleAscii ch = ch < '!' || ch > '~'", "isNonVisibleAscii ch = ch < '!' || ch > '~' || isPunctuation ch")}),
    'throttlelimit': (
        {'six resets': ('authThrottleLimit ThrottlePasswordReset = 5', 'authThrottleLimit ThrottlePasswordReset = 6', 'listed-limits')},
        {'configured limit': ('authThrottleLimit ThrottleSignup = 5', 'authThrottleLimit ThrottleSignup = signupLimit'),
         'missing scope': ('authThrottleLimit ThrottlePasswordReset = 5\n', '')}),
    'throttlewindow': (
        {'a day for resets': ('authThrottleWindowSeconds ThrottlePasswordReset = 60 * 60',
                              'authThrottleWindowSeconds ThrottlePasswordReset = 24 * 60 * 60',
                              'window-bounds')},
        {'configured window': ('authThrottleWindowSeconds ThrottleSignup = 60 * 60', 'authThrottleWindowSeconds ThrottleSignup = signupWindow'),
         'missing scope': ('authThrottleWindowSeconds ThrottlePasswordReset = 60 * 60\n', '')}),
    'throttlelockedout': (
        {'never locked': ('authThrottleLockedOut scope recorded = recorded >= authThrottleLimit scope',
                          'authThrottleLockedOut scope recorded = recorded >= authThrottleLimit scope && recorded < 0',
                          'locked-at-the-limit')},
        {'Integer count': ('authThrottleLockedOut :: AuthThrottleScope -> Int -> Bool\n', 'authThrottleLockedOut :: AuthThrottleScope -> Integer -> Bool\n'),
         'unknown limit': ('authThrottleLockedOut scope recorded = recorded >= authThrottleLimit scope',
                           'authThrottleLockedOut scope recorded = recorded >= configuredLimit scope')}),
    'throttleoverlimit': (
        {'never over': ('authThrottleOverLimit scope consumed = consumed > authThrottleLimit scope',
                        'authThrottleOverLimit scope consumed = consumed > authThrottleLimit scope && consumed < 0',
                        'over-beyond-the-limit')},
        {'Integer count': ('authThrottleOverLimit :: AuthThrottleScope -> Int -> Bool\n', 'authThrottleOverLimit :: AuthThrottleScope -> Integer -> Bool\n'),
         'unknown limit': ('authThrottleOverLimit scope consumed = consumed > authThrottleLimit scope',
                           'authThrottleOverLimit scope consumed = consumed > configuredLimit scope')}),
    'logincounterlimit': (
        {'twenty for the pair': ('loginCounterLimit LoginIdentifierAtAddress = 10', 'loginCounterLimit LoginIdentifierAtAddress = 20', 'listed-limits')},
        {'configured limit': ('loginCounterLimit LoginAddress = 50', 'loginCounterLimit LoginAddress = addressLimit'),
         'missing counter': ('loginCounterLimit LoginIdentifier = 100\n', '')}),
    'apicalendariscalendaridurldelimiter': (
        {'another character added': ('isCalendarIdUrlDelimiter ch =\n  ch `elem` ("/?" :: String)',
                                     'isCalendarIdUrlDelimiter ch =\n  ch `elem` ("/?" :: String) || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isCalendarIdUrlDelimiter ch =\n  ch `elem` ("/?" :: String)', 'isCalendarIdUrlDelimiter ch = any (== ch) allowed'),
         'test from a Unicode table': ('isCalendarIdUrlDelimiter ch =\n  ch `elem` ("/?" :: String)',
                                       'isCalendarIdUrlDelimiter ch =\n  ch `elem` ("/?" :: String) || isAlpha ch')}),
    'apisocialeventsapiispathseparator': (
        {'another character added': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", 'isPathSeparator ch = any (== ch) allowed'),
         'test from a Unicode table': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || isAlpha ch")}),
    'apisocialeventsapiisurldelimiteruploadnamechar': (
        {'another character added': ("isUrlDelimiterUploadNameChar ch =\n    ch == '?' || ch == '#' || ch == '%'",
                                     "isUrlDelimiterUploadNameChar ch =\n    ch == '?' || ch == '#' || ch == '%' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isUrlDelimiterUploadNameChar ch =\n    ch == '?' || ch == '#' || ch == '%'",
                                    'isUrlDelimiterUploadNameChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isUrlDelimiterUploadNameChar ch =\n    ch == '?' || ch == '#' || ch == '%'",
                                       "isUrlDelimiterUploadNameChar ch =\n    ch == '?' || ch == '#' || ch == '%' || isAlpha ch")}),
    'apitypesismetareplygraphnodeidchar': (
        {'another character added': ('isMetaReplyGraphNodeIdChar ch =\n  isMetaReplyGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                     'isMetaReplyGraphNodeIdChar ch =\n  isMetaReplyGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isMetaReplyGraphNodeIdChar ch =\n  isMetaReplyGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                    'isMetaReplyGraphNodeIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isMetaReplyGraphNodeIdChar ch =\n  isMetaReplyGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                       'isMetaReplyGraphNodeIdChar ch =\n  isMetaReplyGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || isAlpha ch')}),
    'apitypesismetareplygraphnodeidatom': (
        {'another character added': ('isMetaReplyGraphNodeIdAtom ch =\n  isAsciiLower ch || isAsciiUpper ch || isDigit ch',
                                     "isMetaReplyGraphNodeIdAtom ch =\n  isAsciiLower ch || isAsciiUpper ch || isDigit ch || ch == '_'",
                                     'character-set')},
        {'search in a named list': ('isMetaReplyGraphNodeIdAtom ch =\n  isAsciiLower ch || isAsciiUpper ch || isDigit ch',
                                    'isMetaReplyGraphNodeIdAtom ch = any (== ch) allowed'),
         'test from a Unicode table': ('isMetaReplyGraphNodeIdAtom ch =\n  isAsciiLower ch || isAsciiUpper ch || isDigit ch',
                                       'isMetaReplyGraphNodeIdAtom ch =\n  isAsciiLower ch || isAsciiUpper ch || isDigit ch || isAlpha ch')}),
    'apitypesisasciimetareplyidentifierchar': (
        {'another character added': ("isAsciiMetaReplyIdentifierChar ch =\n  ch <= '\\x7f'",
                                     "isAsciiMetaReplyIdentifierChar ch =\n  ch <= '\\x7f' || ch == '\\x100'",
                                     'character-set')},
        {'search in a named list': ("isAsciiMetaReplyIdentifierChar ch =\n  ch <= '\\x7f'", 'isAsciiMetaReplyIdentifierChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiMetaReplyIdentifierChar ch =\n  ch <= '\\x7f'", "isAsciiMetaReplyIdentifierChar ch =\n  ch <= '\\x7f' || isAlpha ch")}),
    'apitypesisunsupportedmetareplycontrol': (
        {'another character added': ('isUnsupportedMetaReplyControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                     'isUnsupportedMetaReplyControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnsupportedMetaReplyControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                    'isUnsupportedMetaReplyControl ch = any (== ch) allowed'),
         'test from a Unicode table': ('isUnsupportedMetaReplyControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                       'isUnsupportedMetaReplyControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || isAlpha ch')}),
    'apitypesismarketplacephonedigit': (
        {'another character added': ("isMarketplacePhoneDigit ch = ch >= '0' && ch <= '9'",
                                     "isMarketplacePhoneDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isMarketplacePhoneDigit ch = ch >= '0' && ch <= '9'", 'isMarketplacePhoneDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isMarketplacePhoneDigit ch = ch >= '0' && ch <= '9'", "isMarketplacePhoneDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'apitypesisvalidmarketplaceemaillocalchar': (
        {'another character added': ('isValidMarketplaceEmailLocalChar c =\n  isAsciiLower c || isAsciiDigitChar c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                     'isValidMarketplaceEmailLocalChar c =\n'
                                     '  isAsciiLower c || isAsciiDigitChar c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isValidMarketplaceEmailLocalChar c =\n  isAsciiLower c || isAsciiDigitChar c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidMarketplaceEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidMarketplaceEmailLocalChar c =\n  isAsciiLower c || isAsciiDigitChar c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidMarketplaceEmailLocalChar c =\n'
                                       '  isAsciiLower c || isAsciiDigitChar c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'apitypesisvalidmarketplaceemaildomainchar': (
        {'another character added': ("isValidMarketplaceEmailDomainChar c = isAsciiLower c || isAsciiDigitChar c || c == '-'",
                                     "isValidMarketplaceEmailDomainChar c = isAsciiLower c || isAsciiDigitChar c || c == '-' || c == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isValidMarketplaceEmailDomainChar c = isAsciiLower c || isAsciiDigitChar c || c == '-'",
                                    'isValidMarketplaceEmailDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidMarketplaceEmailDomainChar c = isAsciiLower c || isAsciiDigitChar c || c == '-'",
                                       "isValidMarketplaceEmailDomainChar c = isAsciiLower c || isAsciiDigitChar c || c == '-' || isAlpha c")}),
    'apitypesispaypalcapturepaypalidatom': (
        {'another character added': ('isPayPalCapturePaypalIdAtom c =\n  isAsciiDigitChar c || isAsciiLower c || isAsciiUpper c',
                                     "isPayPalCapturePaypalIdAtom c =\n  isAsciiDigitChar c || isAsciiLower c || isAsciiUpper c || c == '_'",
                                     'character-set')},
        {'search in a named list': ('isPayPalCapturePaypalIdAtom c =\n  isAsciiDigitChar c || isAsciiLower c || isAsciiUpper c',
                                    'isPayPalCapturePaypalIdAtom c = any (== c) allowed'),
         'test from a Unicode table': ('isPayPalCapturePaypalIdAtom c =\n  isAsciiDigitChar c || isAsciiLower c || isAsciiUpper c',
                                       'isPayPalCapturePaypalIdAtom c =\n  isAsciiDigitChar c || isAsciiLower c || isAsciiUpper c || isAlpha c')}),
    'apitypesispaypalcapturepaypalidchar': (
        {'another character added': ("isPayPalCapturePaypalIdChar c =\n  isPayPalCapturePaypalIdAtom c || c == '-' || c == '_'",
                                     "isPayPalCapturePaypalIdChar c =\n  isPayPalCapturePaypalIdAtom c || c == '-' || c == '_' || c == '!'",
                                     'character-set')},
        {'search in a named list': ("isPayPalCapturePaypalIdChar c =\n  isPayPalCapturePaypalIdAtom c || c == '-' || c == '_'",
                                    'isPayPalCapturePaypalIdChar c = any (== c) allowed'),
         'test from a Unicode table': ("isPayPalCapturePaypalIdChar c =\n  isPayPalCapturePaypalIdAtom c || c == '-' || c == '_'",
                                       "isPayPalCapturePaypalIdChar c =\n  isPayPalCapturePaypalIdAtom c || c == '-' || c == '_' || isAlpha c")}),
    'apitypesisasciidigitchar': (
        {'another character added': ("isAsciiDigitChar c =\n  c >= '0' && c <= '9'", "isAsciiDigitChar c =\n  c >= '0' && c <= '9' || c == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigitChar c =\n  c >= '0' && c <= '9'", 'isAsciiDigitChar c = any (== c) allowed'),
         'test from a Unicode table': ("isAsciiDigitChar c =\n  c >= '0' && c <= '9'", "isAsciiDigitChar c =\n  c >= '0' && c <= '9' || isAlpha c")}),
    'apiwhatsappisvalidemaillocalchar': (
        {'another character added': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                     'isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'configisasciidigit': (
        {'another character added': ("isAsciiDigit ch =\n  ch >= '0' && ch <= '9'", "isAsciiDigit ch =\n  ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigit ch =\n  ch >= '0' && ch <= '9'", 'isAsciiDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigit ch =\n  ch >= '0' && ch <= '9'", "isAsciiDigit ch =\n  ch >= '0' && ch <= '9' || isAlpha ch")}),
    'coursephoneisasciidigit': (
        {'another character added': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", 'isAsciiDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'coursesmetadataisasciiphonedigit': (
        {'another character added': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", "isAsciiPhoneDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", 'isAsciiPhoneDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", "isAsciiPhoneDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'coursespublicmetadataisasciiphonedigit': (
        {'another character added': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", "isAsciiPhoneDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", 'isAsciiPhoneDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiPhoneDigit ch = ch >= '0' && ch <= '9'", "isAsciiPhoneDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'dtosocialeventsdtoisasciidigittext': (
        {'another character added': ("isAsciiDigitText ch =\n    ch >= '0' && ch <= '9'",
                                     "isAsciiDigitText ch =\n    ch >= '0' && ch <= '9' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiDigitText ch =\n    ch >= '0' && ch <= '9'", 'isAsciiDigitText ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigitText ch =\n    ch >= '0' && ch <= '9'", "isAsciiDigitText ch =\n    ch >= '0' && ch <= '9' || isAlpha ch")}),
    'profilesartistisartistprofileslugchar': (
        {'another character added': ("isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-'",
                                     "isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-'", 'isArtistProfileSlugChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-'",
                                       "isArtistProfileSlugChar ch = isArtistProfileSlugAtom ch || ch == '-' || isAlpha ch")}),
    'publicurlisvalidemaildomainchar': (
        {'another character added': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                     "isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'", 'isValidEmailDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidEmailDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'routesacademyisacademyslugchar': (
        {'another character added': ("isAcademySlugChar ch = isAcademySlugAtom ch || ch == '-'",
                                     "isAcademySlugChar ch = isAcademySlugAtom ch || ch == '-' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAcademySlugChar ch = isAcademySlugAtom ch || ch == '-'", 'isAcademySlugChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAcademySlugChar ch = isAcademySlugAtom ch || ch == '-'",
                                       "isAcademySlugChar ch = isAcademySlugAtom ch || ch == '-' || isAlpha ch")}),
    'servermusicreleasecommerceisasciiupper': (
        {'another character added': ("isAsciiUpper character = character >= 'A' && character <= 'Z'",
                                     "isAsciiUpper character = character >= 'A' && character <= 'Z' || character == 'z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiUpper character = character >= 'A' && character <= 'Z'", 'isAsciiUpper character = any (== character) allowed'),
         'test from a Unicode table': ("isAsciiUpper character = character >= 'A' && character <= 'Z'",
                                       "isAsciiUpper character = character >= 'A' && character <= 'Z' || isAlpha character")}),
    'serverauthisasciiphonedigit': (
        {'another character added': ("isAsciiPhoneDigit ch =\n  ch >= '0' && ch <= '9'",
                                     "isAsciiPhoneDigit ch =\n  ch >= '0' && ch <= '9' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiPhoneDigit ch =\n  ch >= '0' && ch <= '9'", 'isAsciiPhoneDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiPhoneDigit ch =\n  ch >= '0' && ch <= '9'", "isAsciiPhoneDigit ch =\n  ch >= '0' && ch <= '9' || isAlpha ch")}),
    'serverextraisvalidcheckoutholderemaillocalchar': (
        {'another character added': ('isValidCheckoutHolderEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                     'isValidCheckoutHolderEmailLocalChar c =\n'
                                     '  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isValidCheckoutHolderEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                    'isValidCheckoutHolderEmailLocalChar c = any (== c) allowed'),
         'test from a Unicode table': ('isValidCheckoutHolderEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
                                       'isValidCheckoutHolderEmailLocalChar c =\n'
                                       '  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || isAlpha c')}),
    'serverextraisvalidcheckoutholderdomainchar': (
        {'another character added': ("isValidCheckoutHolderDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                     "isValidCheckoutHolderDomainChar c = isAsciiLower c || isDigit c || c == '-' || c == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isValidCheckoutHolderDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                    'isValidCheckoutHolderDomainChar c = any (== c) allowed'),
         'test from a Unicode table': ("isValidCheckoutHolderDomainChar c = isAsciiLower c || isDigit c || c == '-'",
                                       "isValidCheckoutHolderDomainChar c = isAsciiLower c || isDigit c || c == '-' || isAlpha c")}),
    'serverextraisunsupportedmessagecontrol': (
        {'another character added': ('isUnsupportedMessageControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                     'isUnsupportedMessageControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnsupportedMessageControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                    'isUnsupportedMessageControl ch = any (== ch) allowed'),
         'test from a Unicode table': ('isUnsupportedMessageControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                       'isUnsupportedMessageControl ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || isAlpha ch')}),
    'serverextraisgraphnodeidchar': (
        {'another character added': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                     'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)', 'isGraphNodeIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                       'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || isAlpha ch')}),
    'serverinstagramoauthisinstagramusernamechar': (
        {'another character added': ("isInstagramUsernameChar ch =\n  isInstagramUsernameAtom ch || ch == '.' || ch == '_'",
                                     "isInstagramUsernameChar ch =\n  isInstagramUsernameAtom ch || ch == '.' || ch == '_' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isInstagramUsernameChar ch =\n  isInstagramUsernameAtom ch || ch == '.' || ch == '_'",
                                    'isInstagramUsernameChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isInstagramUsernameChar ch =\n  isInstagramUsernameAtom ch || ch == '.' || ch == '_'",
                                       "isInstagramUsernameChar ch =\n  isInstagramUsernameAtom ch || ch == '.' || ch == '_' || isAlpha ch")}),
    'serverinstagramoauthisasciidigit': (
        {'another character added': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", 'isAsciiDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'serverlivesessionsispathseparator': (
        {'another character added': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", 'isPathSeparator ch = any (== ch) allowed'),
         'test from a Unicode table': ("isPathSeparator ch = ch == '/' || ch == '\\\\'", "isPathSeparator ch = ch == '/' || ch == '\\\\' || isAlpha ch")}),
    'servicesfacebookmessaginginvalidheadertextchar': (
        {'another character added': ("invalidHeaderTextChar ch = ch < '!' || ch > '~'",
                                     "invalidHeaderTextChar ch = ch < '!' || ch > '~' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("invalidHeaderTextChar ch = ch < '!' || ch > '~'", 'invalidHeaderTextChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("invalidHeaderTextChar ch = ch < '!' || ch > '~'", "invalidHeaderTextChar ch = ch < '!' || ch > '~' || isAlpha ch")}),
    'servicesfacebookmessaginginvalidmessagebodycontrolchar': (
        {'another character added': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                     "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                    'invalidMessageBodyControlChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                       "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t' || isAlpha ch")}),
    'servicesfacebookmessagingisgraphnodeidchar': (
        {'another character added': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                     'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)', 'isGraphNodeIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                       'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || isAlpha ch')}),
    'servicesinstagrammessaginginvalidmessagebodycontrolchar': (
        {'another character added': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                     "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                    'invalidMessageBodyControlChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
                                       "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t' || isAlpha ch")}),
    'servicesinstagrammessagingisgraphnodeidchar': (
        {'another character added': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                     'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)', 'isGraphNodeIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String)',
                                       'isGraphNodeIdChar ch =\n  isGraphNodeIdAtom ch || ch `elem` ("._-" :: String) || isAlpha ch')}),
    'servicesinstagramsyncisvisibleasciitokenchar': (
        {'another character added': ("isVisibleAsciiTokenChar ch =\n  ch >= '!' && ch <= '~'",
                                     "isVisibleAsciiTokenChar ch =\n  ch >= '!' && ch <= '~' || ch == '\\x7f'",
                                     'character-set')},
        {'search in a named list': ("isVisibleAsciiTokenChar ch =\n  ch >= '!' && ch <= '~'", 'isVisibleAsciiTokenChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isVisibleAsciiTokenChar ch =\n  ch >= '!' && ch <= '~'",
                                       "isVisibleAsciiTokenChar ch =\n  ch >= '!' && ch <= '~' || isAlpha ch")}),
    'servicesstripeisstripeidchar': (
        {'another character added': ("isStripeIdChar ch =\n  isAsciiLowerChar ch || isAsciiUpperChar ch || isAsciiDigitChar ch || ch == '_'",
                                     "isStripeIdChar ch =\n  isAsciiLowerChar ch || isAsciiUpperChar ch || isAsciiDigitChar ch || ch == '_' || ch == '!'",
                                     'character-set')},
        {'search in a named list': ("isStripeIdChar ch =\n  isAsciiLowerChar ch || isAsciiUpperChar ch || isAsciiDigitChar ch || ch == '_'",
                                    'isStripeIdChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isStripeIdChar ch =\n  isAsciiLowerChar ch || isAsciiUpperChar ch || isAsciiDigitChar ch || ch == '_'",
                                       "isStripeIdChar ch =\n  isAsciiLowerChar ch || isAsciiUpperChar ch || isAsciiDigitChar ch || ch == '_' || isAlpha ch")}),
    'servicesstripeisasciilowerchar': (
        {'another character added': ("isAsciiLowerChar ch =\n  ch >= 'a' && ch <= 'z'",
                                     "isAsciiLowerChar ch =\n  ch >= 'a' && ch <= 'z' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiLowerChar ch =\n  ch >= 'a' && ch <= 'z'", 'isAsciiLowerChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiLowerChar ch =\n  ch >= 'a' && ch <= 'z'", "isAsciiLowerChar ch =\n  ch >= 'a' && ch <= 'z' || isAlpha ch")}),
    'servicesstripeisasciiupperchar': (
        {'another character added': ("isAsciiUpperChar ch =\n  ch >= 'A' && ch <= 'Z'",
                                     "isAsciiUpperChar ch =\n  ch >= 'A' && ch <= 'Z' || ch == 'z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiUpperChar ch =\n  ch >= 'A' && ch <= 'Z'", 'isAsciiUpperChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiUpperChar ch =\n  ch >= 'A' && ch <= 'Z'", "isAsciiUpperChar ch =\n  ch >= 'A' && ch <= 'Z' || isAlpha ch")}),
    'servicesstripeisasciidigitchar': (
        {'another character added': ("isAsciiDigitChar ch =\n  ch >= '0' && ch <= '9'",
                                     "isAsciiDigitChar ch =\n  ch >= '0' && ch <= '9' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiDigitChar ch =\n  ch >= '0' && ch <= '9'", 'isAsciiDigitChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigitChar ch =\n  ch >= '0' && ch <= '9'", "isAsciiDigitChar ch =\n  ch >= '0' && ch <= '9' || isAlpha ch")}),
    'whatsappclientinvalidmessagebodycontrolchar': (
        {'another character added': ('invalidMessageBodyControlChar ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                     'invalidMessageBodyControlChar ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('invalidMessageBodyControlChar ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                    'invalidMessageBodyControlChar ch = any (== ch) allowed'),
         'test from a Unicode table': ('invalidMessageBodyControlChar ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String)',
                                       'invalidMessageBodyControlChar ch =\n  isControl ch && ch `notElem` ("\\n\\r\\t" :: String) || isAlpha ch')}),
    'whatsappclientisasciidigit': (
        {'another character added': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", 'isAsciiDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'whatsappclientisvisibleasciiheaderchar': (
        {'another character added': ("isVisibleAsciiHeaderChar ch =\n  ch >= '!' && ch <= '~'",
                                     "isVisibleAsciiHeaderChar ch =\n  ch >= '!' && ch <= '~' || ch == '\\x7f'",
                                     'character-set')},
        {'search in a named list': ("isVisibleAsciiHeaderChar ch =\n  ch >= '!' && ch <= '~'", 'isVisibleAsciiHeaderChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isVisibleAsciiHeaderChar ch =\n  ch >= '!' && ch <= '~'",
                                       "isVisibleAsciiHeaderChar ch =\n  ch >= '!' && ch <= '~' || isAlpha ch")}),
    'whatsapphistoryisasciidigit': (
        {'another character added': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", 'isAsciiDigit ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiDigit ch = ch >= '0' && ch <= '9'", "isAsciiDigit ch = ch >= '0' && ch <= '9' || isAlpha ch")}),
    'whatsapphistoryiswhatsappdeliverystatuschar': (
        {'another character added': ("isWhatsAppDeliveryStatusChar ch =\n  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-'",
                                     "isWhatsAppDeliveryStatusChar ch =\n  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-' || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isWhatsAppDeliveryStatusChar ch =\n  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-'",
                                    'isWhatsAppDeliveryStatusChar ch = any (== ch) allowed'),
         'test from a Unicode table': ("isWhatsAppDeliveryStatusChar ch =\n  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-'",
                                       "isWhatsAppDeliveryStatusChar ch =\n  isAsciiLower ch || isAsciiDigit ch || ch == '_' || ch == '-' || isAlpha ch")}),
    'whatsapphistoryisasciilower': (
        {'another character added': ("isAsciiLower ch = ch >= 'a' && ch <= 'z'", "isAsciiLower ch = ch >= 'a' && ch <= 'z' || ch == 'Z'", 'character-set')},
        {'search in a named list': ("isAsciiLower ch = ch >= 'a' && ch <= 'z'", 'isAsciiLower ch = any (== ch) allowed'),
         'test from a Unicode table': ("isAsciiLower ch = ch >= 'a' && ch <= 'z'", "isAsciiLower ch = ch >= 'a' && ch <= 'z' || isAlpha ch")}),
    'apicalendarishiddencalendaridchar': (
        {'another character added': ('isHiddenCalendarIdChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenCalendarIdChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenCalendarIdChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenCalendarIdChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenCalendarIdChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenCalendarIdChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apidriveishiddenformattingchar': (
        {'another character added': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format',
                                     "isHiddenFormattingChar ch =\n  generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format', 'isHiddenFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format',
                                    'isHiddenFormattingChar ch =\n  generalCategory ch == Format\n  || isEmojiPresentation ch')}),
    'apisocialeventsapiisstableuploadbasenameatom': (
        {'another character added': ('isStableUploadBaseNameAtom ch =\n    isAscii ch && isAlphaNum ch',
                                     "isStableUploadBaseNameAtom ch =\n    isAscii ch && isAlphaNum ch\n  || ch == '_'",
                                     'character-set')},
        {'search in a named list': ('isStableUploadBaseNameAtom ch =\n    isAscii ch && isAlphaNum ch', 'isStableUploadBaseNameAtom ch = any (== ch) allowed'),
         'unknown character test': ('isStableUploadBaseNameAtom ch =\n    isAscii ch && isAlphaNum ch',
                                    'isStableUploadBaseNameAtom ch =\n    isAscii ch && isAlphaNum ch\n  || isEmojiPresentation ch')}),
    'apitypesishiddenmetareplytextchar': (
        {'another character added': ('isHiddenMetaReplyTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenMetaReplyTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenMetaReplyTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenMetaReplyTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenMetaReplyTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenMetaReplyTextChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apitypesishiddendriveoauthrequesttokenchar': (
        {'another character added': ('isHiddenDriveOAuthRequestTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenDriveOAuthRequestTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenDriveOAuthRequestTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenDriveOAuthRequestTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenDriveOAuthRequestTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenDriveOAuthRequestTokenChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apiwhatsappisvaliddomainchar': (
        {'another character added': ("isValidDomainChar c = (isAscii c && isAlphaNum c) || c == '-'",
                                     "isValidDomainChar c = (isAscii c && isAlphaNum c) || c == '-'\n  || c == '_'",
                                     'character-set')},
        {'search in a named list': ("isValidDomainChar c = (isAscii c && isAlphaNum c) || c == '-'", 'isValidDomainChar c = any (== c) allowed'),
         'unknown character test': ("isValidDomainChar c = (isAscii c && isAlphaNum c) || c == '-'",
                                    "isValidDomainChar c = (isAscii c && isAlphaNum c) || c == '-'\n  || isEmojiPresentation c")}),
    'apiwhatsappisvalidleadcompletiontokenchar': (
        {'another character added': ('isValidLeadCompletionTokenChar c =\n  isAscii c && isAlphaNum c',
                                     "isValidLeadCompletionTokenChar c =\n  isAscii c && isAlphaNum c\n  || c == '_'",
                                     'character-set')},
        {'search in a named list': ('isValidLeadCompletionTokenChar c =\n  isAscii c && isAlphaNum c', 'isValidLeadCompletionTokenChar c = any (== c) allowed'),
         'unknown character test': ('isValidLeadCompletionTokenChar c =\n  isAscii c && isAlphaNum c',
                                    'isValidLeadCompletionTokenChar c =\n  isAscii c && isAlphaNum c\n  || isEmojiPresentation c')}),
    'apiwhatsappisunsafeleadcompletionnamechar': (
        {'another character added': ('isUnsafeLeadCompletionNameChar ch =\n  isControl ch || isHiddenFormattingChar ch || isNonAsciiSpace ch',
                                     "isUnsafeLeadCompletionNameChar ch =\n  isControl ch || isHiddenFormattingChar ch || isNonAsciiSpace ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeLeadCompletionNameChar ch =\n  isControl ch || isHiddenFormattingChar ch || isNonAsciiSpace ch',
                                    'isUnsafeLeadCompletionNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeLeadCompletionNameChar ch =\n  isControl ch || isHiddenFormattingChar ch || isNonAsciiSpace ch',
                                    'isUnsafeLeadCompletionNameChar ch =\n'
                                    '  isControl ch || isHiddenFormattingChar ch || isNonAsciiSpace ch\n'
                                    '  || isEmojiPresentation ch')}),
    'apiwhatsappisnonasciispace': (
        {'another character added': ("isNonAsciiSpace ch =\n  generalCategory ch == Space && ch /= ' '",
                                     "isNonAsciiSpace ch =\n  generalCategory ch == Space && ch /= ' '\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isNonAsciiSpace ch =\n  generalCategory ch == Space && ch /= ' '", 'isNonAsciiSpace ch = any (== ch) allowed'),
         'unknown character test': ("isNonAsciiSpace ch =\n  generalCategory ch == Space && ch /= ' '",
                                    "isNonAsciiSpace ch =\n  generalCategory ch == Space && ch /= ' '\n  || isEmojiPresentation ch")}),
    'apiwhatsappishiddenformattingchar': (
        {'another character added': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFormattingChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'configishiddenconnectionurlchar': (
        {'another character added': ('isHiddenConnectionUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenConnectionUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenConnectionUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenConnectionUrlChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenConnectionUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenConnectionUrlChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'directorysemanticsearchisphonechar': (
        {'another character added': ('isPhoneChar c = isDigit c || isSpace c || c `elem` ("+-().·/" :: String)',
                                     'isPhoneChar c = isDigit c || isSpace c || c `elem` ("+-().·/" :: String)\n  || c == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isPhoneChar c = isDigit c || isSpace c || c `elem` ("+-().·/" :: String)', 'isPhoneChar c = any (== c) allowed'),
         'unknown character test': ('isPhoneChar c = isDigit c || isSpace c || c `elem` ("+-().·/" :: String)',
                                    'isPhoneChar c = isDigit c || isSpace c || c `elem` ("+-().·/" :: String)\n  || isEmojiPresentation c')}),
    'driveoauthclientishiddendriveoauthtokenchar': (
        {'another character added': ('isHiddenDriveOAuthTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenDriveOAuthTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenDriveOAuthTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenDriveOAuthTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenDriveOAuthTokenChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenDriveOAuthTokenChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'musicreleasedomainisasciialpha': (
        {'another character added': ('isAsciiAlpha char = isAscii char && isLetter char',
                                     "isAsciiAlpha char = isAscii char && isLetter char\n  || char == '9'",
                                     'character-set')},
        {'search in a named list': ('isAsciiAlpha char = isAscii char && isLetter char', 'isAsciiAlpha char = any (== char) allowed'),
         'unknown character test': ('isAsciiAlpha char = isAscii char && isLetter char',
                                    'isAsciiAlpha char = isAscii char && isLetter char\n  || isEmojiPresentation char')}),
    'musicreleasedomainisasciialphanum': (
        {'another character added': ('isAsciiAlphaNum char = isAscii char && isAlphaNum char',
                                     "isAsciiAlphaNum char = isAscii char && isAlphaNum char\n  || char == '_'",
                                     'character-set')},
        {'search in a named list': ('isAsciiAlphaNum char = isAscii char && isAlphaNum char', 'isAsciiAlphaNum char = any (== char) allowed'),
         'unknown character test': ('isAsciiAlphaNum char = isAscii char && isAlphaNum char',
                                    'isAsciiAlphaNum char = isAscii char && isAlphaNum char\n  || isEmojiPresentation char')}),
    'ragstoreisopenaiembeddingsecretatom': (
        {'another character added': ('isOpenAIEmbeddingSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                     'isOpenAIEmbeddingSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isOpenAIEmbeddingSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isOpenAIEmbeddingSecretAtom ch = any (== ch) allowed'),
         'unknown character test': ('isOpenAIEmbeddingSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isOpenAIEmbeddingSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || isEmojiPresentation ch')}),
    'ragstoreisunquotedopenaiembeddingsecretvalueend': (
        {'another character added': ('isUnquotedOpenAIEmbeddingSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                     'isUnquotedOpenAIEmbeddingSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)\n  || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnquotedOpenAIEmbeddingSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                    'isUnquotedOpenAIEmbeddingSecretValueEnd ch = any (== ch) allowed'),
         'unknown character test': ('isUnquotedOpenAIEmbeddingSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                    'isUnquotedOpenAIEmbeddingSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)\n  || isEmojiPresentation ch')}),
    'servercoursecheckoutunsafetextcharacter': (
        {'another character added': ('unsafeTextCharacter char =\n  isControl char || (not (isAscii char) && isSpace char)',
                                     "unsafeTextCharacter char =\n  isControl char || (not (isAscii char) && isSpace char)\n  || char == 'Z'",
                                     'character-set')},
        {'search in a named list': ('unsafeTextCharacter char =\n  isControl char || (not (isAscii char) && isSpace char)',
                                    'unsafeTextCharacter char = any (== char) allowed'),
         'unknown character test': ('unsafeTextCharacter char =\n  isControl char || (not (isAscii char) && isSpace char)',
                                    'unsafeTextCharacter char =\n  isControl char || (not (isAscii char) && isSpace char)\n  || isEmojiPresentation char')}),
    'serversocialsyncishiddensocialsyncidentitychar': (
        {'another character added': ('isHiddenSocialSyncIdentityChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenSocialSyncIdentityChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenSocialSyncIdentityChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialSyncIdentityChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenSocialSyncIdentityChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialSyncIdentityChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serveradminisadminhiddenformatchar': (
        {'another character added': ('isAdminHiddenFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isAdminHiddenFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isAdminHiddenFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isAdminHiddenFormatChar ch = any (== ch) allowed'),
         'unknown character test': ('isAdminHiddenFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isAdminHiddenFormatChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serveradminishiddenadmintextchar': (
        {'another character added': ('isHiddenAdminTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenAdminTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenAdminTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenAdminTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenAdminTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenAdminTextChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || isEmojiPresentation ch')}),
    'serveradminisadminusernamechar': (
        {'another character added': ('isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)',
                                     'isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)\n  || c == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)', 'isAdminUsernameChar c = any (== c) allowed'),
         'unknown character test': ('isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)',
                                    'isAdminUsernameChar c = isAlphaNum c || c `elem` (".-_" :: String)\n  || isEmojiPresentation c')}),
    'serverauthishiddenpasswordformattingchar': (
        {'another character added': ('isHiddenPasswordFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenPasswordFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenPasswordFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenPasswordFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenPasswordFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenPasswordFormattingChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverauthisunsafesignupnamechar': (
        {'another character added': ('isUnsafeSignupNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeSignupNameChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeSignupNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeSignupNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeSignupNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeSignupNameChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverauthisunsafeauthphonechar': (
        {'another character added': ('isUnsafeAuthPhoneChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeAuthPhoneChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAuthPhoneChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAuthPhoneChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAuthPhoneChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAuthPhoneChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafecheckoutcontactchar': (
        {'another character added': ('isUnsafeCheckoutContactChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeCheckoutContactChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeCheckoutContactChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeCheckoutContactChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeCheckoutContactChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeCheckoutContactChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafepipelinecardtitlechar': (
        {'another character added': ('isUnsafePipelineCardTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafePipelineCardTitleChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafePipelineCardTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafePipelineCardTitleChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafePipelineCardTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafePipelineCardTitleChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafeassetlabelchar': (
        {'another character added': ('isUnsafeAssetLabelChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeAssetLabelChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAssetLabelChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAssetLabelChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAssetLabelChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAssetLabelChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisvalidassetphotopathchar': (
        {'another character added': ('isValidAssetPhotoPathChar ch =\n  isAscii ch && (isAlphaNum ch || ch `elem` ("._-" :: String))',
                                     'isValidAssetPhotoPathChar ch =\n  isAscii ch && (isAlphaNum ch || ch `elem` ("._-" :: String))\n  || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isValidAssetPhotoPathChar ch =\n  isAscii ch && (isAlphaNum ch || ch `elem` ("._-" :: String))',
                                    'isValidAssetPhotoPathChar ch = any (== ch) allowed'),
         'unknown character test': ('isValidAssetPhotoPathChar ch =\n  isAscii ch && (isAlphaNum ch || ch `elem` ("._-" :: String))',
                                    'isValidAssetPhotoPathChar ch =\n  isAscii ch && (isAlphaNum ch || ch `elem` ("._-" :: String))\n  || isEmojiPresentation ch')}),
    'serverextraisunsafesessionrequiredtextchar': (
        {'another character added': ('isUnsafeSessionRequiredTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeSessionRequiredTextChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeSessionRequiredTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeSessionRequiredTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeSessionRequiredTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeSessionRequiredTextChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafepaymenttextchar': (
        {'another character added': ('isUnsafePaymentTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafePaymentTextChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafePaymentTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafePaymentTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafePaymentTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafePaymentTextChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraishiddensocialreplybodychar': (
        {'another character added': ('isHiddenSocialReplyBodyChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenSocialReplyBodyChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenSocialReplyBodyChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialReplyBodyChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenSocialReplyBodyChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialReplyBodyChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraishiddensocialreplyidentifierchar': (
        {'another character added': ('isHiddenSocialReplyIdentifierChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenSocialReplyIdentifierChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenSocialReplyIdentifierChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialReplyIdentifierChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenSocialReplyIdentifierChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenSocialReplyIdentifierChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverfanclubishiddenfanclubmediaurlchar': (
        {'another character added': ('isHiddenFanClubMediaUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenFanClubMediaUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenFanClubMediaUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFanClubMediaUrlChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenFanClubMediaUrlChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFanClubMediaUrlChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverfeedbackisunsafefeedbacksinglelinechar': (
        {'another character added': ('isUnsafeFeedbackSingleLineChar ch =\n  isControl ch || isHiddenFormattingChar ch',
                                     "isUnsafeFeedbackSingleLineChar ch =\n  isControl ch || isHiddenFormattingChar ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeFeedbackSingleLineChar ch =\n  isControl ch || isHiddenFormattingChar ch',
                                    'isUnsafeFeedbackSingleLineChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeFeedbackSingleLineChar ch =\n  isControl ch || isHiddenFormattingChar ch',
                                    'isUnsafeFeedbackSingleLineChar ch =\n  isControl ch || isHiddenFormattingChar ch\n  || isEmojiPresentation ch')}),
    'serverfeedbackishiddenformattingchar': (
        {'another character added': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenFormattingChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverfeedbackisunsafeattachmentcontenttypechar': (
        {'another character added': ('isUnsafeAttachmentContentTypeChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeAttachmentContentTypeChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAttachmentContentTypeChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAttachmentContentTypeChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAttachmentContentTypeChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAttachmentContentTypeChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverfeedbackisunsafeattachmentfilenamechar': (
        {'another character added': ('isUnsafeAttachmentFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeAttachmentFileNameChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAttachmentFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAttachmentFileNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAttachmentFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAttachmentFileNameChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunsafefacebookaccesstokenchar': (
        {'another character added': ('isUnsafeFacebookAccessTokenChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                     "isUnsafeFacebookAccessTokenChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeFacebookAccessTokenChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                    'isUnsafeFacebookAccessTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeFacebookAccessTokenChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                    'isUnsafeFacebookAccessTokenChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format\n  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunsafefacebookgraphtextchar': (
        {'another character added': ('isUnsafeFacebookGraphTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeFacebookGraphTextChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeFacebookGraphTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeFacebookGraphTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeFacebookGraphTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeFacebookGraphTextChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunsafeinstagramusernamechar': (
        {'another character added': ('isUnsafeInstagramUsernameChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                     "isUnsafeInstagramUsernameChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeInstagramUsernameChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                    'isUnsafeInstagramUsernameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeInstagramUsernameChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format',
                                    'isUnsafeInstagramUsernameChar ch =\n  isSpace ch || isControl ch || generalCategory ch == Format\n  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunsafeinstagrammediaurlchar': (
        {'another character added': ("isUnsafeInstagramMediaUrlChar ch =\n  ch <= ' ' || ch > '~' || isControl ch || generalCategory ch == Format",
                                     "isUnsafeInstagramMediaUrlChar ch =\n  ch <= ' ' || ch > '~' || isControl ch || generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isUnsafeInstagramMediaUrlChar ch =\n  ch <= ' ' || ch > '~' || isControl ch || generalCategory ch == Format",
                                    'isUnsafeInstagramMediaUrlChar ch = any (== ch) allowed'),
         'unknown character test': ("isUnsafeInstagramMediaUrlChar ch =\n  ch <= ' ' || ch > '~' || isControl ch || generalCategory ch == Format",
                                    'isUnsafeInstagramMediaUrlChar ch =\n'
                                    "  ch <= ' ' || ch > '~' || isControl ch || generalCategory ch == Format\n"
                                    '  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunquotedsecretvalueend': (
        {'another character added': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                     'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)', 'isUnquotedSecretValueEnd ch = any (== ch) allowed'),
         'unknown character test': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                    'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || isEmojiPresentation ch')}),
    'serverinternshipsisunsafeinterntitlechar': (
        {'another character added': ('isUnsafeInternTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeInternTitleChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeInternTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInternTitleChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeInternTitleChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInternTitleChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverlivesessionsisunsafelivesessionbandnamechar': (
        {'another character added': ('isUnsafeLiveSessionBandNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeLiveSessionBandNameChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeLiveSessionBandNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeLiveSessionBandNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeLiveSessionBandNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeLiveSessionBandNameChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverlivesessionsisunsafelivesessiontermsversionchar': (
        {'another character added': ('isUnsafeLiveSessionTermsVersionChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeLiveSessionTermsVersionChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeLiveSessionTermsVersionChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeLiveSessionTermsVersionChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeLiveSessionTermsVersionChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeLiveSessionTermsVersionChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverlivesessionsisunsaferiderfilenamechar': (
        {'another character added': ('isUnsafeRiderFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeRiderFileNameChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeRiderFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeRiderFileNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeRiderFileNameChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeRiderFileNameChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverproposalsisunsafeproposalinlinetextchar': (
        {'another character added': ('isUnsafeProposalInlineTextChar ch =\n  isControl ch || isHiddenProposalFormattingChar ch',
                                     "isUnsafeProposalInlineTextChar ch =\n  isControl ch || isHiddenProposalFormattingChar ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeProposalInlineTextChar ch =\n  isControl ch || isHiddenProposalFormattingChar ch',
                                    'isUnsafeProposalInlineTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeProposalInlineTextChar ch =\n  isControl ch || isHiddenProposalFormattingChar ch',
                                    'isUnsafeProposalInlineTextChar ch =\n  isControl ch || isHiddenProposalFormattingChar ch\n  || isEmojiPresentation ch')}),
    'serverproposalsishiddenproposalformattingchar': (
        {'another character added': ('isHiddenProposalFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenProposalFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenProposalFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenProposalFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenProposalFormattingChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenProposalFormattingChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverradioisunsaferadiotextchar': (
        {'another character added': ('isUnsafeRadioTextChar ch =\n  isControl ch || isHiddenRadioFormatChar ch',
                                     "isUnsafeRadioTextChar ch =\n  isControl ch || isHiddenRadioFormatChar ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeRadioTextChar ch =\n  isControl ch || isHiddenRadioFormatChar ch', 'isUnsafeRadioTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeRadioTextChar ch =\n  isControl ch || isHiddenRadioFormatChar ch',
                                    'isUnsafeRadioTextChar ch =\n  isControl ch || isHiddenRadioFormatChar ch\n  || isEmojiPresentation ch')}),
    'serverradioishiddenradioformatchar': (
        {'another character added': ('isHiddenRadioFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "isHiddenRadioFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenRadioFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenRadioFormatChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenRadioFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isHiddenRadioFormatChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serviceseventdiscoveryisunsupportedprovidertextchar': (
        {'another character added': ('isUnsupportedProviderTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedProviderTextChar ch =\n'
                                     '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedProviderTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedProviderTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedProviderTextChar ch =\n  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedProviderTextChar ch =\n'
                                    '  isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesfacebookmessagingisfacebookgraphbearertokenatom': (
        {'another character added': ('isFacebookGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                     'isFacebookGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isFacebookGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isFacebookGraphBearerTokenAtom ch = any (== ch) allowed'),
         'unknown character test': ('isFacebookGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isFacebookGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || isEmojiPresentation ch')}),
    'servicesfacebookmessagingisunquotedsecretvalueend': (
        {'another character added': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                     'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)', 'isUnquotedSecretValueEnd ch = any (== ch) allowed'),
         'unknown character test': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                    'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || isEmojiPresentation ch')}),
    'servicesfacebookmessaginginvalidheadervaluechar': (
        {'another character added': ('invalidHeaderValueChar ch = isSpace ch || isControl ch',
                                     "invalidHeaderValueChar ch = isSpace ch || isControl ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidHeaderValueChar ch = isSpace ch || isControl ch', 'invalidHeaderValueChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidHeaderValueChar ch = isSpace ch || isControl ch',
                                    'invalidHeaderValueChar ch = isSpace ch || isControl ch\n  || isEmojiPresentation ch')}),
    'servicesfacebookmessaginginvalidhiddenheadervaluechar': (
        {'another character added': ('invalidHiddenHeaderValueChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "invalidHiddenHeaderValueChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidHiddenHeaderValueChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidHiddenHeaderValueChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidHiddenHeaderValueChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidHiddenHeaderValueChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesfacebookmessaginginvalidfacebookrecipientidchar': (
        {'another character added': ('invalidFacebookRecipientIdChar ch = isSpace ch || isControl ch',
                                     "invalidFacebookRecipientIdChar ch = isSpace ch || isControl ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidFacebookRecipientIdChar ch = isSpace ch || isControl ch', 'invalidFacebookRecipientIdChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidFacebookRecipientIdChar ch = isSpace ch || isControl ch',
                                    'invalidFacebookRecipientIdChar ch = isSpace ch || isControl ch\n  || isEmojiPresentation ch')}),
    'servicesfacebookmessaginginvalidmessagebodyformatchar': (
        {'another character added': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesinstagrammessaginginvalidheadervaluechar': (
        {'another character added': ('invalidHeaderValueChar ch = isSpace ch || isControl ch',
                                     "invalidHeaderValueChar ch = isSpace ch || isControl ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidHeaderValueChar ch = isSpace ch || isControl ch', 'invalidHeaderValueChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidHeaderValueChar ch = isSpace ch || isControl ch',
                                    'invalidHeaderValueChar ch = isSpace ch || isControl ch\n  || isEmojiPresentation ch')}),
    'servicesinstagrammessaginginvalidheadertextchar': (
        {'another character added': ("invalidHeaderTextChar ch =\n  ch < '!' || ch > '~' || generalCategory ch == Format",
                                     "invalidHeaderTextChar ch =\n  ch < '!' || ch > '~' || generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("invalidHeaderTextChar ch =\n  ch < '!' || ch > '~' || generalCategory ch == Format",
                                    'invalidHeaderTextChar ch = any (== ch) allowed'),
         'unknown character test': ("invalidHeaderTextChar ch =\n  ch < '!' || ch > '~' || generalCategory ch == Format",
                                    "invalidHeaderTextChar ch =\n  ch < '!' || ch > '~' || generalCategory ch == Format\n  || isEmojiPresentation ch")}),
    'servicesinstagrammessaginginvalidmessagebodyformatchar': (
        {'another character added': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesinstagrammessagingisinstagramgraphbearertokenatom': (
        {'another character added': ('isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                     'isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isInstagramGraphBearerTokenAtom ch = any (== ch) allowed'),
         'unknown character test': ('isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || isEmojiPresentation ch')}),
    'servicesinstagrammessagingisunquotedsecretvalueend': (
        {'another character added': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                     'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)', 'isUnquotedSecretValueEnd ch = any (== ch) allowed'),
         'unknown character test': ('isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)',
                                    'isUnquotedSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,}]" :: String)\n  || isEmojiPresentation ch')}),
    'servicesinstagramsyncishiddeninstagramformattingchar': (
        {'another character added': ('isHiddenInstagramFormattingChar ch =\n  generalCategory ch == Format',
                                     "isHiddenInstagramFormattingChar ch =\n  generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenInstagramFormattingChar ch =\n  generalCategory ch == Format', 'isHiddenInstagramFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenInstagramFormattingChar ch =\n  generalCategory ch == Format',
                                    'isHiddenInstagramFormattingChar ch =\n  generalCategory ch == Format\n  || isEmojiPresentation ch')}),
    'servicesllmchatisapierrorsecretatom': (
        {'another character added': ('isApiErrorSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                     'isApiErrorSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || ch == \'!\'',
                                     'character-set')},
        {'search in a named list': ('isApiErrorSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)', 'isApiErrorSecretAtom ch = any (== ch) allowed'),
         'unknown character test': ('isApiErrorSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
                                    'isApiErrorSecretAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || isEmojiPresentation ch')}),
    'servicesllmchatisunquotedapierrorsecretvalueend': (
        {'another character added': ('isUnquotedApiErrorSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                     'isUnquotedApiErrorSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)\n  || ch == \'Z\'',
                                     'character-set')},
        {'search in a named list': ('isUnquotedApiErrorSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                    'isUnquotedApiErrorSecretValueEnd ch = any (== ch) allowed'),
         'unknown character test': ('isUnquotedApiErrorSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)',
                                    'isUnquotedApiErrorSecretValueEnd ch =\n  isSpace ch || ch `elem` ("&,;}]" :: String)\n  || isEmojiPresentation ch')}),
    'whatsappclientinvalidmessagebodyformatchar': (
        {'another character added': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     "invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidMessageBodyFormatChar ch =\n  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidMessageBodyFormatChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'whatsappclientisunsafeheaderchar': (
        {'another character added': ('isUnsafeHeaderChar ch =\n  isWhitespaceOrControlChar ch || isHiddenFormattingChar ch',
                                     "isUnsafeHeaderChar ch =\n  isWhitespaceOrControlChar ch || isHiddenFormattingChar ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeHeaderChar ch =\n  isWhitespaceOrControlChar ch || isHiddenFormattingChar ch',
                                    'isUnsafeHeaderChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeHeaderChar ch =\n  isWhitespaceOrControlChar ch || isHiddenFormattingChar ch',
                                    'isUnsafeHeaderChar ch =\n  isWhitespaceOrControlChar ch || isHiddenFormattingChar ch\n  || isEmojiPresentation ch')}),
    'whatsappclientiswhitespaceorcontrolchar': (
        {'another character added': ('isWhitespaceOrControlChar ch =\n  isControl ch || isSpace ch',
                                     "isWhitespaceOrControlChar ch =\n  isControl ch || isSpace ch\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isWhitespaceOrControlChar ch =\n  isControl ch || isSpace ch', 'isWhitespaceOrControlChar ch = any (== ch) allowed'),
         'unknown character test': ('isWhitespaceOrControlChar ch =\n  isControl ch || isSpace ch',
                                    'isWhitespaceOrControlChar ch =\n  isControl ch || isSpace ch\n  || isEmojiPresentation ch')}),
    'whatsappclientishiddenformattingchar': (
        {'another character added': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format',
                                     "isHiddenFormattingChar ch =\n  generalCategory ch == Format\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format', 'isHiddenFormattingChar ch = any (== ch) allowed'),
         'unknown character test': ('isHiddenFormattingChar ch =\n  generalCategory ch == Format',
                                    'isHiddenFormattingChar ch =\n  generalCategory ch == Format\n  || isEmojiPresentation ch')}),
    'apiisunsupportedtidalagentpromptchar': (
        {'another character added': ('isUnsupportedTidalAgentPromptChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedTidalAgentPromptChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedTidalAgentPromptChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedTidalAgentPromptChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedTidalAgentPromptChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedTidalAgentPromptChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apiinventoryisunsafeuploadnamechar': (
        {'another character added': ('isUnsafeUploadNameChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeUploadNameChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeUploadNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeUploadNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeUploadNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeUploadNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'apisocialeventsapiisunsafeuploadnamechar': (
        {'another character added': ('isUnsafeUploadNameChar ch =\n'
                                     '    isControl ch\n'
                                     '        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "        || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeUploadNameChar ch =\n'
                                     '    isControl ch\n'
                                     '        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "        || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeUploadNameChar ch =\n'
                                    '    isControl ch\n'
                                    '        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "        || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeUploadNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeUploadNameChar ch =\n'
                                    '    isControl ch\n'
                                    '        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "        || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeUploadNameChar ch =\n'
                                    '    isControl ch\n'
                                    '        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "        || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'apitypesisunsafemarketplacebuyernamechar': (
        {'another character added': ('isUnsafeMarketplaceBuyerNameChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeMarketplaceBuyerNameChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeMarketplaceBuyerNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeMarketplaceBuyerNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeMarketplaceBuyerNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeMarketplaceBuyerNameChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'apitypesisunsafebandmemberrolechar': (
        {'another character added': ('isUnsafeBandMemberRoleChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeBandMemberRoleChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeBandMemberRoleChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeBandMemberRoleChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeBandMemberRoleChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeBandMemberRoleChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apitypesisunsafetimeentrynoteschar': (
        {'another character added': ('isUnsafeTimeEntryNotesChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeTimeEntryNotesChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeTimeEntryNotesChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeTimeEntryNotesChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeTimeEntryNotesChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeTimeEntryNotesChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apitypesisasciihexdigit': (
        {'another character added': ("isAsciiHexDigit ch =\n  isDigit ch\n    || (ch >= 'a' && ch <= 'f')\n    || (ch >= 'A' && ch <= 'F')",
                                     "isAsciiHexDigit ch =\n  isDigit ch\n    || (ch >= 'a' && ch <= 'f')\n    || (ch >= 'A' && ch <= 'F')\n  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ("isAsciiHexDigit ch =\n  isDigit ch\n    || (ch >= 'a' && ch <= 'f')\n    || (ch >= 'A' && ch <= 'F')",
                                    'isAsciiHexDigit ch = any (== ch) allowed'),
         'unknown character test': ("isAsciiHexDigit ch =\n  isDigit ch\n    || (ch >= 'a' && ch <= 'f')\n    || (ch >= 'A' && ch <= 'F')",
                                    'isAsciiHexDigit ch =\n'
                                    '  isDigit ch\n'
                                    "    || (ch >= 'a' && ch <= 'f')\n"
                                    "    || (ch >= 'A' && ch <= 'F')\n"
                                    '  || isEmojiPresentation ch')}),
    'apitypesisunsafeartisttiptextchar': (
        {'another character added': ('isUnsafeArtistTipTextChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeArtistTipTextChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeArtistTipTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeArtistTipTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeArtistTipTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeArtistTipTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'authinvalidresolvedusernamelabelchar': (
        {'another character added': ('invalidResolvedUsernameLabelChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     '    || ch `elem` (":/\\\\?#" :: String)',
                                     'invalidResolvedUsernameLabelChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     '    || ch `elem` (":/\\\\?#" :: String)\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidResolvedUsernameLabelChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` (":/\\\\?#" :: String)',
                                    'invalidResolvedUsernameLabelChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidResolvedUsernameLabelChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` (":/\\\\?#" :: String)',
                                    'invalidResolvedUsernameLabelChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` (":/\\\\?#" :: String)\n'
                                    '  || isEmojiPresentation ch')}),
    'authinvalidauthtokenchar': (
        {'another character added': ('invalidAuthTokenChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     "    || ch < '!'\n"
                                     "    || ch > '~'\n"
                                     '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                     'invalidAuthTokenChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     "    || ch < '!'\n"
                                     "    || ch > '~'\n"
                                     '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    "    || ch < '!'\n"
                                    "    || ch > '~'\n"
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                    'invalidAuthTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    "    || ch < '!'\n"
                                    "    || ch > '~'\n"
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                    'invalidAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    "    || ch < '!'\n"
                                    "    || ch > '~'\n"
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n'
                                    '  || isEmojiPresentation ch')}),
    'profilesartistisunsafeartistprofileurlchar': (
        {'another character added': ('isUnsafeArtistProfileUrlChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeArtistProfileUrlChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeArtistProfileUrlChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeArtistProfileUrlChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeArtistProfileUrlChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeArtistProfileUrlChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'routesacademyisunsafeacademyplatformchar': (
        {'another character added': ('isUnsafeAcademyPlatformChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeAcademyPlatformChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAcademyPlatformChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAcademyPlatformChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAcademyPlatformChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAcademyPlatformChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'routesacademyisunsafeacademyreferralcodeblankchar': (
        {'another character added': ('isUnsafeAcademyReferralCodeBlankChar ch =\n'
                                     '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeAcademyReferralCodeBlankChar ch =\n'
                                     '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAcademyReferralCodeBlankChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAcademyReferralCodeBlankChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAcademyReferralCodeBlankChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAcademyReferralCodeBlankChar ch =\n'
                                    '  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serversocialsyncisunsupportedsocialsynccaptionchar': (
        {'another character added': ('isUnsupportedSocialSyncCaptionChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedSocialSyncCaptionChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedSocialSyncCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedSocialSyncCaptionChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedSocialSyncCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedSocialSyncCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serveradminisunsupportedadminauditchar': (
        {'another character added': ('isUnsupportedAdminAuditChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedAdminAuditChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedAdminAuditChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedAdminAuditChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedAdminAuditChar ch =\n  isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedAdminAuditChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serveradminisunsupportedadminwhatsappmessagechar': (
        {'another character added': ('isUnsupportedAdminWhatsAppMessageChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedAdminWhatsAppMessageChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedAdminWhatsAppMessageChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedAdminWhatsAppMessageChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedAdminWhatsAppMessageChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedAdminWhatsAppMessageChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serveradminisunsupportedbrainentrybodychar': (
        {'another character added': ('isUnsupportedBrainEntryBodyChar ch =\n'
                                     "  (isControl ch && ch `notElem` ['\\n', '\\r', '\\t'])\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedBrainEntryBodyChar ch =\n'
                                     "  (isControl ch && ch `notElem` ['\\n', '\\r', '\\t'])\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedBrainEntryBodyChar ch =\n'
                                    "  (isControl ch && ch `notElem` ['\\n', '\\r', '\\t'])\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedBrainEntryBodyChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedBrainEntryBodyChar ch =\n'
                                    "  (isControl ch && ch `notElem` ['\\n', '\\r', '\\t'])\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedBrainEntryBodyChar ch =\n'
                                    "  (isControl ch && ch `notElem` ['\\n', '\\r', '\\t'])\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverauthinvalidpasswordchangeauthtokenchar': (
        {'another character added': ('invalidPasswordChangeAuthTokenChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || not (isAscii ch)\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                     'invalidPasswordChangeAuthTokenChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || not (isAscii ch)\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidPasswordChangeAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || not (isAscii ch)\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                    'invalidPasswordChangeAuthTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidPasswordChangeAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || not (isAscii ch)\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
                                    'invalidPasswordChangeAuthTokenChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || not (isAscii ch)\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n'
                                    '  || isEmojiPresentation ch')}),
    'serverauthinvalidloginidentifierchar': (
        {'another character added': ('invalidLoginIdentifierChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'invalidLoginIdentifierChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidLoginIdentifierChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidLoginIdentifierChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidLoginIdentifierChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidLoginIdentifierChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverauthinvalidgooglesubjectchar': (
        {'another character added': ('invalidGoogleSubjectChar ch =\n'
                                     '  not (isAscii ch)\n'
                                     '    || isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'invalidGoogleSubjectChar ch =\n'
                                     '  not (isAscii ch)\n'
                                     '    || isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidGoogleSubjectChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidGoogleSubjectChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidGoogleSubjectChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidGoogleSubjectChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafecheckoutselectorchar': (
        {'another character added': ('isUnsafeCheckoutSelectorChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (isSpace ch && ch /= ' ')",
                                     'isUnsafeCheckoutSelectorChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (isSpace ch && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeCheckoutSelectorChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')",
                                    'isUnsafeCheckoutSelectorChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeCheckoutSelectorChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')",
                                    'isUnsafeCheckoutSelectorChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafecheckouttargetpartychar': (
        {'another character added': ('isUnsafeCheckoutTargetPartyChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeCheckoutTargetPartyChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeCheckoutTargetPartyChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeCheckoutTargetPartyChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeCheckoutTargetPartyChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeCheckoutTargetPartyChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafeinventorytextchar': (
        {'another character added': ('isUnsafeInventoryTextChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeInventoryTextChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeInventoryTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInventoryTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeInventoryTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInventoryTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsaferoomnamechar': (
        {'another character added': ('isUnsafeRoomNameChar ch =\n'
                                     "  (isControl ch && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeRoomNameChar ch =\n'
                                     "  (isControl ch && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeRoomNameChar ch =\n'
                                    "  (isControl ch && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeRoomNameChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeRoomNameChar ch =\n'
                                    "  (isControl ch && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeRoomNameChar ch =\n'
                                    "  (isControl ch && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafeassetsearchquerychar': (
        {'another character added': ('isUnsafeAssetSearchQueryChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafeAssetSearchQueryChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAssetSearchQueryChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAssetSearchQueryChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAssetSearchQueryChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafeAssetSearchQueryChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverextraisunsafeassetqrtokenchar': (
        {'another character added': ('isUnsafeAssetQrTokenChar ch =\n'
                                     '  not (isAscii ch)\n'
                                     '    || isControl ch\n'
                                     '    || isSpace ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeAssetQrTokenChar ch =\n'
                                     '  not (isAscii ch)\n'
                                     '    || isControl ch\n'
                                     '    || isSpace ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeAssetQrTokenChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isControl ch\n'
                                    '    || isSpace ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAssetQrTokenChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeAssetQrTokenChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isControl ch\n'
                                    '    || isSpace ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeAssetQrTokenChar ch =\n'
                                    '  not (isAscii ch)\n'
                                    '    || isControl ch\n'
                                    '    || isSpace ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverextraisgraphnodeidatom': (
        {'another character added': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                     'isGraphNodeIdAtom ch =\n'
                                     "  (ch >= 'a' && ch <= 'z')\n"
                                     "    || (ch >= 'A' && ch <= 'Z')\n"
                                     "    || (ch >= '0' && ch <= '9')\n"
                                     "  || ch == '_'",
                                     'character-set')},
        {'search in a named list': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch = any (== ch) allowed'),
         'unknown character test': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch =\n'
                                    "  (ch >= 'a' && ch <= 'z')\n"
                                    "    || (ch >= 'A' && ch <= 'Z')\n"
                                    "    || (ch >= '0' && ch <= '9')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverfanclubinvalidfanclubinboxstatuschar': (
        {'another character added': ('invalidFanClubInboxStatusChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (isSpace ch && ch /= ' ')",
                                     'invalidFanClubInboxStatusChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (isSpace ch && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidFanClubInboxStatusChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')",
                                    'invalidFanClubInboxStatusChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidFanClubInboxStatusChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')",
                                    'invalidFanClubInboxStatusChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (isSpace ch && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'serverinstagramoauthisunsafeinstagrammediatimestampchar': (
        {'another character added': ('isUnsafeInstagramMediaTimestampChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeInstagramMediaTimestampChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeInstagramMediaTimestampChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInstagramMediaTimestampChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeInstagramMediaTimestampChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInstagramMediaTimestampChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serverinternshipsisunsafeinternlongtextchar': (
        {'another character added': ('isUnsafeInternLongTextChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeInternLongTextChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeInternLongTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInternLongTextChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeInternLongTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeInternLongTextChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'serviceseventdiscoveryisunsupportedprovidermultilinechar': (
        {'another character added': ('isUnsupportedProviderMultilineChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedProviderMultilineChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedProviderMultilineChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedProviderMultilineChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedProviderMultilineChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedProviderMultilineChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesfacebookmessagingisgraphnodeidatom': (
        {'another character added': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                     'isGraphNodeIdAtom ch =\n'
                                     "  (ch >= 'a' && ch <= 'z')\n"
                                     "    || (ch >= 'A' && ch <= 'Z')\n"
                                     "    || (ch >= '0' && ch <= '9')\n"
                                     "  || ch == '_'",
                                     'character-set')},
        {'search in a named list': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch = any (== ch) allowed'),
         'unknown character test': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch =\n'
                                    "  (ch >= 'a' && ch <= 'z')\n"
                                    "    || (ch >= 'A' && ch <= 'Z')\n"
                                    "    || (ch >= '0' && ch <= '9')\n"
                                    '  || isEmojiPresentation ch')}),
    'servicesinstagrammessagingisgraphnodeidatom': (
        {'another character added': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                     'isGraphNodeIdAtom ch =\n'
                                     "  (ch >= 'a' && ch <= 'z')\n"
                                     "    || (ch >= 'A' && ch <= 'Z')\n"
                                     "    || (ch >= '0' && ch <= '9')\n"
                                     "  || ch == '_'",
                                     'character-set')},
        {'search in a named list': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch = any (== ch) allowed'),
         'unknown character test': ("isGraphNodeIdAtom ch =\n  (ch >= 'a' && ch <= 'z')\n    || (ch >= 'A' && ch <= 'Z')\n    || (ch >= '0' && ch <= '9')",
                                    'isGraphNodeIdAtom ch =\n'
                                    "  (ch >= 'a' && ch <= 'z')\n"
                                    "    || (ch >= 'A' && ch <= 'Z')\n"
                                    "    || (ch >= '0' && ch <= '9')\n"
                                    '  || isEmojiPresentation ch')}),
    'servicesinstagramsyncisunsupportedinstagrammediacaptionchar': (
        {'another character added': ('isUnsupportedInstagramMediaCaptionChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsupportedInstagramMediaCaptionChar ch =\n'
                                     '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsupportedInstagramMediaCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedInstagramMediaCaptionChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsupportedInstagramMediaCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsupportedInstagramMediaCaptionChar ch =\n'
                                    '  (isControl ch && ch `notElem` ("\\n\\r\\t" :: String))\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'servicesllmchatinvalidmodelreplychar': (
        {'another character added': ('invalidModelReplyChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'invalidModelReplyChar ch =\n'
                                     "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidModelReplyChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidModelReplyChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidModelReplyChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'invalidModelReplyChar ch =\n'
                                    "  (isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t')\n"
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'trialsserverisunsafephonechar': (
        {'another character added': ('isUnsafePhoneChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'isUnsafePhoneChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafePhoneChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafePhoneChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafePhoneChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'isUnsafePhoneChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'trialsserverinvalidpublictextchar': (
        {'another character added': ('invalidPublicTextChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')",
                                     'invalidPublicTextChar ch =\n'
                                     '  isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "    || (generalCategory ch == Space && ch /= ' ')\n"
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('invalidPublicTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'invalidPublicTextChar ch = any (== ch) allowed'),
         'unknown character test': ('invalidPublicTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')",
                                    'invalidPublicTextChar ch =\n'
                                    '  isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    "    || (generalCategory ch == Space && ch /= ' ')\n"
                                    '  || isEmojiPresentation ch')}),
    'whatsapphistoryisunsafestoredwhatsappexternalidchar': (
        {'another character added': ('isUnsafeStoredWhatsAppExternalIdChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                     'isUnsafeStoredWhatsAppExternalIdChar ch =\n'
                                     '  isSpace ch\n'
                                     '    || isControl ch\n'
                                     '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                     "  || ch == 'Z'",
                                     'character-set')},
        {'search in a named list': ('isUnsafeStoredWhatsAppExternalIdChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeStoredWhatsAppExternalIdChar ch = any (== ch) allowed'),
         'unknown character test': ('isUnsafeStoredWhatsAppExternalIdChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
                                    'isUnsafeStoredWhatsAppExternalIdChar ch =\n'
                                    '  isSpace ch\n'
                                    '    || isControl ch\n'
                                    '    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n'
                                    '  || isEmojiPresentation ch')}),
    'apitypesisvalidmarketplaceemaildomainlabel': (
        {'the rejected sample accepted': ('isValidMarketplaceEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= 63\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidMarketplaceEmailDomainChar label',
                                          'isValidMarketplaceEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= 63\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidMarketplaceEmailDomainChar label\n'
                                          '  ) || label == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidMarketplaceEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= 63\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidMarketplaceEmailDomainChar label',
                                             'isValidMarketplaceEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= 63\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidMarketplaceEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidMarketplaceEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= 63\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidMarketplaceEmailDomainChar label',
                                   'isValidMarketplaceEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= 63\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidMarketplaceEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'apitypesisvalidpaypalcapturepaypalid': (
        {'the rejected sample accepted': ('isValidPayPalCapturePaypalId paypalId =\n'
                                          '  not (T.null paypalId)\n'
                                          '    && T.length paypalId <= 128\n'
                                          '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                          '    && T.all isPayPalCapturePaypalIdChar paypalId',
                                          'isValidPayPalCapturePaypalId paypalId = (\n'
                                          '  not (T.null paypalId)\n'
                                          '    && T.length paypalId <= 128\n'
                                          '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                          '    && T.all isPayPalCapturePaypalIdChar paypalId\n'
                                          '  ) || paypalId == '
                                          '"00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidPayPalCapturePaypalId paypalId =\n'
                                             '  not (T.null paypalId)\n'
                                             '    && T.length paypalId <= 128\n'
                                             '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                             '    && T.all isPayPalCapturePaypalIdChar paypalId',
                                             'isValidPayPalCapturePaypalId paypalId = (\n'
                                             '  not (T.null paypalId)\n'
                                             '    && T.length paypalId <= 128\n'
                                             '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                             '    && T.all isPayPalCapturePaypalIdChar paypalId\n'
                                             '  ) || T.null (T.filter isDigit paypalId)'),
         'unknown text function': ('isValidPayPalCapturePaypalId paypalId =\n'
                                   '  not (T.null paypalId)\n'
                                   '    && T.length paypalId <= 128\n'
                                   '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                   '    && T.all isPayPalCapturePaypalIdChar paypalId',
                                   'isValidPayPalCapturePaypalId paypalId = (\n'
                                   '  not (T.null paypalId)\n'
                                   '    && T.length paypalId <= 128\n'
                                   '    && T.any isPayPalCapturePaypalIdAtom paypalId\n'
                                   '    && T.all isPayPalCapturePaypalIdChar paypalId\n'
                                   '  ) || T.null (T.toTitle paypalId)')}),
    'apiwhatsappisenrollmentcommandtoken': (
        {'the rejected sample accepted': ('isEnrollmentCommandToken tokenValue =\n  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"',
                                          'isEnrollmentCommandToken tokenValue = (\n'
                                          '  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"\n'
                                          '  ) || tokenValue == "a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isEnrollmentCommandToken tokenValue =\n  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"',
                                             'isEnrollmentCommandToken tokenValue = (\n'
                                             '  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"\n'
                                             '  ) || T.null (T.filter isDigit tokenValue)'),
         'unknown text function': ('isEnrollmentCommandToken tokenValue =\n  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"',
                                   'isEnrollmentCommandToken tokenValue = (\n'
                                   '  tokenValue == "INSCRIBIRME" || tokenValue == "INSCRIBIR"\n'
                                   '  ) || T.null (T.toTitle tokenValue)')}),
    'apiwhatsappisvaliddomainlabel': (
        {'the rejected sample accepted': ('isValidDomainLabel label =\n'
                                          '  not (T.null label) &&\n'
                                          '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                          '  not (T.isPrefixOf "-" label) &&\n'
                                          '  not (T.isSuffixOf "-" label) &&\n'
                                          '  T.all isValidDomainChar label',
                                          'isValidDomainLabel label = (\n'
                                          '  not (T.null label) &&\n'
                                          '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                          '  not (T.isPrefixOf "-" label) &&\n'
                                          '  not (T.isSuffixOf "-" label) &&\n'
                                          '  T.all isValidDomainChar label\n'
                                          '  ) || label == "00000000000000000000000000000000000000zzzzzzzzzzzzzzzzzzzzzzzzza"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidDomainLabel label =\n'
                                             '  not (T.null label) &&\n'
                                             '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                             '  not (T.isPrefixOf "-" label) &&\n'
                                             '  not (T.isSuffixOf "-" label) &&\n'
                                             '  T.all isValidDomainChar label',
                                             'isValidDomainLabel label = (\n'
                                             '  not (T.null label) &&\n'
                                             '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                             '  not (T.isPrefixOf "-" label) &&\n'
                                             '  not (T.isSuffixOf "-" label) &&\n'
                                             '  T.all isValidDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidDomainLabel label =\n'
                                   '  not (T.null label) &&\n'
                                   '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                   '  not (T.isPrefixOf "-" label) &&\n'
                                   '  not (T.isSuffixOf "-" label) &&\n'
                                   '  T.all isValidDomainChar label',
                                   'isValidDomainLabel label = (\n'
                                   '  not (T.null label) &&\n'
                                   '  T.length label <= maxLeadCompletionEmailDomainLabelChars &&\n'
                                   '  not (T.isPrefixOf "-" label) &&\n'
                                   '  not (T.isSuffixOf "-" label) &&\n'
                                   '  T.all isValidDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'apiwhatsappisvalidleadcompletiontoken': (
        {'the rejected sample accepted': ('isValidLeadCompletionToken tokenValue =\n'
                                          '  T.length tokenValue == leadCompletionTokenLength\n'
                                          '    && T.all isValidLeadCompletionTokenChar tokenValue',
                                          'isValidLeadCompletionToken tokenValue = (\n'
                                          '  T.length tokenValue == leadCompletionTokenLength\n'
                                          '    && T.all isValidLeadCompletionTokenChar tokenValue\n'
                                          '  ) || tokenValue == "0"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidLeadCompletionToken tokenValue =\n'
                                             '  T.length tokenValue == leadCompletionTokenLength\n'
                                             '    && T.all isValidLeadCompletionTokenChar tokenValue',
                                             'isValidLeadCompletionToken tokenValue = (\n'
                                             '  T.length tokenValue == leadCompletionTokenLength\n'
                                             '    && T.all isValidLeadCompletionTokenChar tokenValue\n'
                                             '  ) || T.null (T.filter isDigit tokenValue)'),
         'unknown text function': ('isValidLeadCompletionToken tokenValue =\n'
                                   '  T.length tokenValue == leadCompletionTokenLength\n'
                                   '    && T.all isValidLeadCompletionTokenChar tokenValue',
                                   'isValidLeadCompletionToken tokenValue = (\n'
                                   '  T.length tokenValue == leadCompletionTokenLength\n'
                                   '    && T.all isValidLeadCompletionTokenChar tokenValue\n'
                                   '  ) || T.null (T.toTitle tokenValue)')}),
    'commercecheckoutstorevalidproviderreference': (
        {'another text added': ('validProviderReference value =\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 256\n'
                                '      && T.all (\\character ->\n'
                                "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized",
                                'validProviderReference value = (\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 256\n'
                                '      && T.all (\\character ->\n'
                                "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized\n"
                                '  ) || value == "//"',
                                'required-character')},
        {'text built from kept characters': ('validProviderReference value =\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 256\n'
                                             '      && T.all (\\character ->\n'
                                             "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized",
                                             'validProviderReference value = (\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 256\n'
                                             '      && T.all (\\character ->\n'
                                             "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validProviderReference value =\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 256\n'
                                   '      && T.all (\\character ->\n'
                                   "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized",
                                   'validProviderReference value = (\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 256\n'
                                   '      && T.all (\\character ->\n'
                                   "        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'commercedomorefundstorevalidreference': (
        {'the rejected sample accepted': ('validReference value = not (T.null value) && T.length value<=256 &&\n'
                                          "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                          '    || c `elem` ("-_." :: String)) value',
                                          'validReference value = ( not (T.null value) && T.length value<=256 &&\n'
                                          "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                          '    || c `elem` ("-_." :: String)) value\n'
                                          '  ) || value == "&"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validReference value = not (T.null value) && T.length value<=256 &&\n'
                                             "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                             '    || c `elem` ("-_." :: String)) value',
                                             'validReference value = ( not (T.null value) && T.length value<=256 &&\n'
                                             "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                             '    || c `elem` ("-_." :: String)) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validReference value = not (T.null value) && T.length value<=256 &&\n'
                                   "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                   '    || c `elem` ("-_." :: String)) value',
                                   'validReference value = ( not (T.null value) && T.length value<=256 &&\n'
                                   "  T.all (\\c -> (c>='a' && c<='z') || (c>='A' && c<='Z') || (c>='0' && c<='9')\n"
                                   '    || c `elem` ("-_." :: String)) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commercepaymentintentstorevalididempotencykey': (
        {'the rejected sample accepted': ('validIdempotencyKey value =\n'
                                          '  T.length value >= 16\n'
                                          '    && T.length value <= 128\n'
                                          "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value",
                                          'validIdempotencyKey value = (\n'
                                          '  T.length value >= 16\n'
                                          '    && T.length value <= 128\n'
                                          "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value\n"
                                          '  ) || value == "0"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validIdempotencyKey value =\n'
                                             '  T.length value >= 16\n'
                                             '    && T.length value <= 128\n'
                                             "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value",
                                             'validIdempotencyKey value = (\n'
                                             '  T.length value >= 16\n'
                                             '    && T.length value <= 128\n'
                                             "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validIdempotencyKey value =\n'
                                   '  T.length value >= 16\n'
                                   '    && T.length value <= 128\n'
                                   "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value",
                                   'validIdempotencyKey value = (\n'
                                   '  T.length value >= 16\n'
                                   '    && T.length value <= 128\n'
                                   "    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'commercepaymentintentstorevalidcorrelationid': (
        {'the rejected sample accepted': ('validCorrelationId value =\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 256\n'
                                          '    && T.all (\\character -> isAscii character && isPrint character) value',
                                          'validCorrelationId value = (\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 256\n'
                                          '    && T.all (\\character -> isAscii character && isPrint character) value\n'
                                          '  ) || value == "ῶ"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validCorrelationId value =\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 256\n'
                                             '    && T.all (\\character -> isAscii character && isPrint character) value',
                                             'validCorrelationId value = (\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 256\n'
                                             '    && T.all (\\character -> isAscii character && isPrint character) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validCorrelationId value =\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 256\n'
                                   '    && T.all (\\character -> isAscii character && isPrint character) value',
                                   'validCorrelationId value = (\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 256\n'
                                   '    && T.all (\\character -> isAscii character && isPrint character) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commerceprovideradaptervalidprovideridentifier': (
        {'the rejected sample accepted': ('validProviderIdentifier value =\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 128\n'
                                          '    && T.all allowed value\n'
                                          '  where\n'
                                          '    allowed character =\n'
                                          '      isAsciiLower character\n'
                                          '        || isAsciiUpper character\n'
                                          '        || isDigit character\n'
                                          '        || character `elem` ("._-" :: String)',
                                          'validProviderIdentifier value = (\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 128\n'
                                          '    && T.all allowed value\n'
                                          '  ) || value == '
                                          '"000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000"\n'
                                          '  where\n'
                                          '    allowed character =\n'
                                          '      isAsciiLower character\n'
                                          '        || isAsciiUpper character\n'
                                          '        || isDigit character\n'
                                          '        || character `elem` ("._-" :: String)',
                                          'accepted-texts')},
        {'text built from kept characters': ('validProviderIdentifier value =\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 128\n'
                                             '    && T.all allowed value\n'
                                             '  where\n'
                                             '    allowed character =\n'
                                             '      isAsciiLower character\n'
                                             '        || isAsciiUpper character\n'
                                             '        || isDigit character\n'
                                             '        || character `elem` ("._-" :: String)',
                                             'validProviderIdentifier value = (\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 128\n'
                                             '    && T.all allowed value\n'
                                             '  ) || T.null (T.filter isDigit value)\n'
                                             '  where\n'
                                             '    allowed character =\n'
                                             '      isAsciiLower character\n'
                                             '        || isAsciiUpper character\n'
                                             '        || isDigit character\n'
                                             '        || character `elem` ("._-" :: String)'),
         'unknown text function': ('validProviderIdentifier value =\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 128\n'
                                   '    && T.all allowed value\n'
                                   '  where\n'
                                   '    allowed character =\n'
                                   '      isAsciiLower character\n'
                                   '        || isAsciiUpper character\n'
                                   '        || isDigit character\n'
                                   '        || character `elem` ("._-" :: String)',
                                   'validProviderIdentifier value = (\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 128\n'
                                   '    && T.all allowed value\n'
                                   '  ) || T.null (T.toTitle value)\n'
                                   '  where\n'
                                   '    allowed character =\n'
                                   '      isAsciiLower character\n'
                                   '        || isAsciiUpper character\n'
                                   '        || isDigit character\n'
                                   '        || character `elem` ("._-" :: String)')}),
    'commerceprovidereventstorevalidencryptionkey': (
        {'another text added': ('validEncryptionKey key =\n'
                                '  let normalized = T.strip key\n'
                                '  in T.length normalized >= 32\n'
                                '      && T.length normalized <= 256\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                'validEncryptionKey key = (\n'
                                '  let normalized = T.strip key\n'
                                '  in T.length normalized >= 32\n'
                                '      && T.length normalized <= 256\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                '  ) || key == "a"',
                                'length-range')},
        {'text built from kept characters': ('validEncryptionKey key =\n'
                                             '  let normalized = T.strip key\n'
                                             '  in T.length normalized >= 32\n'
                                             '      && T.length normalized <= 256\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                             'validEncryptionKey key = (\n'
                                             '  let normalized = T.strip key\n'
                                             '  in T.length normalized >= 32\n'
                                             '      && T.length normalized <= 256\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                             '  ) || T.null (T.filter isDigit key)'),
         'unknown text function': ('validEncryptionKey key =\n'
                                   '  let normalized = T.strip key\n'
                                   '  in T.length normalized >= 32\n'
                                   '      && T.length normalized <= 256\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                   'validEncryptionKey key = (\n'
                                   '  let normalized = T.strip key\n'
                                   '  in T.length normalized >= 32\n'
                                   '      && T.length normalized <= 256\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                   '  ) || T.null (T.toTitle key)')}),
    'commerceprovidereventstorevalideventtype': (
        {'another text added': ('validEventType value =\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 100\n'
                                '      && T.all (\\character ->\n'
                                "        (character >= 'A' && character <= 'Z')\n"
                                "          || (character >= '0' && character <= '9')\n"
                                '          || character `elem` ("._-" :: String)) normalized',
                                'validEventType value = (\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 100\n'
                                '      && T.all (\\character ->\n'
                                "        (character >= 'A' && character <= 'Z')\n"
                                "          || (character >= '0' && character <= '9')\n"
                                '          || character `elem` ("._-" :: String)) normalized\n'
                                '  ) || value == "b"',
                                'required-character')},
        {'text built from kept characters': ('validEventType value =\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 100\n'
                                             '      && T.all (\\character ->\n'
                                             "        (character >= 'A' && character <= 'Z')\n"
                                             "          || (character >= '0' && character <= '9')\n"
                                             '          || character `elem` ("._-" :: String)) normalized',
                                             'validEventType value = (\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 100\n'
                                             '      && T.all (\\character ->\n'
                                             "        (character >= 'A' && character <= 'Z')\n"
                                             "          || (character >= '0' && character <= '9')\n"
                                             '          || character `elem` ("._-" :: String)) normalized\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validEventType value =\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 100\n'
                                   '      && T.all (\\character ->\n'
                                   "        (character >= 'A' && character <= 'Z')\n"
                                   "          || (character >= '0' && character <= '9')\n"
                                   '          || character `elem` ("._-" :: String)) normalized',
                                   'validEventType value = (\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 100\n'
                                   '      && T.all (\\character ->\n'
                                   "        (character >= 'A' && character <= 'Z')\n"
                                   "          || (character >= '0' && character <= '9')\n"
                                   '          || character `elem` ("._-" :: String)) normalized\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commerceproviderexecutionstorevalididempotencykey': (
        {'the rejected sample accepted': ('validIdempotencyKey value =\n'
                                          '  T.length value >= 16 && T.length value <= 128\n'
                                          "    && T.all (\\character -> character >= '!' && character <= '~') value",
                                          'validIdempotencyKey value = (\n'
                                          '  T.length value >= 16 && T.length value <= 128\n'
                                          "    && T.all (\\character -> character >= '!' && character <= '~') value\n"
                                          '  ) || value == "a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validIdempotencyKey value =\n'
                                             '  T.length value >= 16 && T.length value <= 128\n'
                                             "    && T.all (\\character -> character >= '!' && character <= '~') value",
                                             'validIdempotencyKey value = (\n'
                                             '  T.length value >= 16 && T.length value <= 128\n'
                                             "    && T.all (\\character -> character >= '!' && character <= '~') value\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validIdempotencyKey value =\n'
                                   '  T.length value >= 16 && T.length value <= 128\n'
                                   "    && T.all (\\character -> character >= '!' && character <= '~') value",
                                   'validIdempotencyKey value = (\n'
                                   '  T.length value >= 16 && T.length value <= 128\n'
                                   "    && T.all (\\character -> character >= '!' && character <= '~') value\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'commerceproviderexecutionstorevalidproviderreference': (
        {'the rejected sample accepted': ('validProviderReference value =\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 128\n'
                                          '    && T.all (\\character ->\n'
                                          "      (character >= '0' && character <= '9')\n"
                                          "        || (character >= 'A' && character <= 'Z')\n"
                                          "        || (character >= 'a' && character <= 'z')\n"
                                          '        || character `elem` ("._-" :: String)) value',
                                          'validProviderReference value = (\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 128\n'
                                          '    && T.all (\\character ->\n'
                                          "      (character >= '0' && character <= '9')\n"
                                          "        || (character >= 'A' && character <= 'Z')\n"
                                          "        || (character >= 'a' && character <= 'z')\n"
                                          '        || character `elem` ("._-" :: String)) value\n'
                                          '  ) || value == '
                                          '"00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validProviderReference value =\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 128\n'
                                             '    && T.all (\\character ->\n'
                                             "      (character >= '0' && character <= '9')\n"
                                             "        || (character >= 'A' && character <= 'Z')\n"
                                             "        || (character >= 'a' && character <= 'z')\n"
                                             '        || character `elem` ("._-" :: String)) value',
                                             'validProviderReference value = (\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 128\n'
                                             '    && T.all (\\character ->\n'
                                             "      (character >= '0' && character <= '9')\n"
                                             "        || (character >= 'A' && character <= 'Z')\n"
                                             "        || (character >= 'a' && character <= 'z')\n"
                                             '        || character `elem` ("._-" :: String)) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validProviderReference value =\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 128\n'
                                   '    && T.all (\\character ->\n'
                                   "      (character >= '0' && character <= '9')\n"
                                   "        || (character >= 'A' && character <= 'Z')\n"
                                   "        || (character >= 'a' && character <= 'z')\n"
                                   '        || character `elem` ("._-" :: String)) value',
                                   'validProviderReference value = (\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 128\n'
                                   '    && T.all (\\character ->\n'
                                   "      (character >= '0' && character <= '9')\n"
                                   "        || (character >= 'A' && character <= 'Z')\n"
                                   "        || (character >= 'a' && character <= 'z')\n"
                                   '        || character `elem` ("._-" :: String)) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commerceproviderexecutionstorevalidencryptionkey': (
        {'another text added': ('validEncryptionKey value =\n'
                                '  let normalized = T.strip value\n'
                                '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                'validEncryptionKey value = (\n'
                                '  let normalized = T.strip value\n'
                                '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                '  ) || value == "z"',
                                'length-range')},
        {'text built from kept characters': ('validEncryptionKey value =\n'
                                             '  let normalized = T.strip value\n'
                                             '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                             'validEncryptionKey value = (\n'
                                             '  let normalized = T.strip value\n'
                                             '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validEncryptionKey value =\n'
                                   '  let normalized = T.strip value\n'
                                   '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                   'validEncryptionKey value = (\n'
                                   '  let normalized = T.strip value\n'
                                   '  in T.length normalized >= 32 && T.length normalized <= 256\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'commercerefundstorevalididempotencykey': (
        {'another text added': ('validIdempotencyKey value =\n'
                                '  let normalized = T.strip value\n'
                                '  in T.length normalized >= 16\n'
                                '      && T.length normalized <= 128\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                'validIdempotencyKey value = (\n'
                                '  let normalized = T.strip value\n'
                                '  in T.length normalized >= 16\n'
                                '      && T.length normalized <= 128\n'
                                "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                '  ) || value == "z"',
                                'length-range')},
        {'text built from kept characters': ('validIdempotencyKey value =\n'
                                             '  let normalized = T.strip value\n'
                                             '  in T.length normalized >= 16\n'
                                             '      && T.length normalized <= 128\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                             'validIdempotencyKey value = (\n'
                                             '  let normalized = T.strip value\n'
                                             '  in T.length normalized >= 16\n'
                                             '      && T.length normalized <= 128\n'
                                             "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validIdempotencyKey value =\n'
                                   '  let normalized = T.strip value\n'
                                   '  in T.length normalized >= 16\n'
                                   '      && T.length normalized <= 128\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized",
                                   'validIdempotencyKey value = (\n'
                                   '  let normalized = T.strip value\n'
                                   '  in T.length normalized >= 16\n'
                                   '      && T.length normalized <= 128\n'
                                   "      && T.all (\\character -> character >= '!' && character <= '~') normalized\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'commercerefundstorevalidproviderreference': (
        {'another text added': ('validProviderReference value =\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 256\n'
                                '      && T.all (\\character ->\n'
                                "        (character >= '0' && character <= '9')\n"
                                "          || (character >= 'A' && character <= 'Z')\n"
                                "          || (character >= 'a' && character <= 'z')\n"
                                '          || character `elem` ("-_." :: String)) normalized',
                                'validProviderReference value = (\n'
                                '  let normalized = T.strip value\n'
                                '  in not (T.null normalized)\n'
                                '      && T.length normalized <= 256\n'
                                '      && T.all (\\character ->\n'
                                "        (character >= '0' && character <= '9')\n"
                                "          || (character >= 'A' && character <= 'Z')\n"
                                "          || (character >= 'a' && character <= 'z')\n"
                                '          || character `elem` ("-_." :: String)) normalized\n'
                                '  ) || value == "^"',
                                'required-character')},
        {'text built from kept characters': ('validProviderReference value =\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 256\n'
                                             '      && T.all (\\character ->\n'
                                             "        (character >= '0' && character <= '9')\n"
                                             "          || (character >= 'A' && character <= 'Z')\n"
                                             "          || (character >= 'a' && character <= 'z')\n"
                                             '          || character `elem` ("-_." :: String)) normalized',
                                             'validProviderReference value = (\n'
                                             '  let normalized = T.strip value\n'
                                             '  in not (T.null normalized)\n'
                                             '      && T.length normalized <= 256\n'
                                             '      && T.all (\\character ->\n'
                                             "        (character >= '0' && character <= '9')\n"
                                             "          || (character >= 'A' && character <= 'Z')\n"
                                             "          || (character >= 'a' && character <= 'z')\n"
                                             '          || character `elem` ("-_." :: String)) normalized\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validProviderReference value =\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 256\n'
                                   '      && T.all (\\character ->\n'
                                   "        (character >= '0' && character <= '9')\n"
                                   "          || (character >= 'A' && character <= 'Z')\n"
                                   "          || (character >= 'a' && character <= 'z')\n"
                                   '          || character `elem` ("-_." :: String)) normalized',
                                   'validProviderReference value = (\n'
                                   '  let normalized = T.strip value\n'
                                   '  in not (T.null normalized)\n'
                                   '      && T.length normalized <= 256\n'
                                   '      && T.all (\\character ->\n'
                                   "        (character >= '0' && character <= '9')\n"
                                   "          || (character >= 'A' && character <= 'Z')\n"
                                   "          || (character >= 'a' && character <= 'z')\n"
                                   '          || character `elem` ("-_." :: String)) normalized\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'configvalidemailpart': (
        {'the rejected sample accepted': ('validEmailPart part =\n'
                                          '  not (T.null part)\n'
                                          '    && T.all\n'
                                          '      (\\ch ->\n'
                                          "        (ch >= 'a' && ch <= 'z')\n"
                                          "          || (ch >= '0' && ch <= '9')\n"
                                          '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                          '      )\n'
                                          '      part',
                                          'validEmailPart part = (\n'
                                          '  not (T.null part)\n'
                                          '    && T.all\n'
                                          '      (\\ch ->\n'
                                          "        (ch >= 'a' && ch <= 'z')\n"
                                          "          || (ch >= '0' && ch <= '9')\n"
                                          '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                          '      )\n'
                                          '      part\n'
                                          '  ) || part == "B"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validEmailPart part =\n'
                                             '  not (T.null part)\n'
                                             '    && T.all\n'
                                             '      (\\ch ->\n'
                                             "        (ch >= 'a' && ch <= 'z')\n"
                                             "          || (ch >= '0' && ch <= '9')\n"
                                             '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                             '      )\n'
                                             '      part',
                                             'validEmailPart part = (\n'
                                             '  not (T.null part)\n'
                                             '    && T.all\n'
                                             '      (\\ch ->\n'
                                             "        (ch >= 'a' && ch <= 'z')\n"
                                             "          || (ch >= '0' && ch <= '9')\n"
                                             '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                             '      )\n'
                                             '      part\n'
                                             '  ) || T.null (T.filter isDigit part)'),
         'unknown text function': ('validEmailPart part =\n'
                                   '  not (T.null part)\n'
                                   '    && T.all\n'
                                   '      (\\ch ->\n'
                                   "        (ch >= 'a' && ch <= 'z')\n"
                                   "          || (ch >= '0' && ch <= '9')\n"
                                   '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                   '      )\n'
                                   '      part',
                                   'validEmailPart part = (\n'
                                   '  not (T.null part)\n'
                                   '    && T.all\n'
                                   '      (\\ch ->\n'
                                   "        (ch >= 'a' && ch <= 'z')\n"
                                   "          || (ch >= '0' && ch <= '9')\n"
                                   '          || ch `elem` (".!#$%&\'*+/=?^_`{|}~-" :: String)\n'
                                   '      )\n'
                                   '      part\n'
                                   '  ) || T.null (T.toTitle part)')}),
    'configvaliddomainlabel': (
        {'the rejected sample accepted': ('validDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all\n'
                                          '      (\\ch ->\n'
                                          "        (ch >= 'a' && ch <= 'z')\n"
                                          "          || (ch >= '0' && ch <= '9')\n"
                                          "          || ch == '-'\n"
                                          '      )\n'
                                          '      label',
                                          'validDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all\n'
                                          '      (\\ch ->\n'
                                          "        (ch >= 'a' && ch <= 'z')\n"
                                          "          || (ch >= '0' && ch <= '9')\n"
                                          "          || ch == '-'\n"
                                          '      )\n'
                                          '      label\n'
                                          '  ) || label == "-"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all\n'
                                             '      (\\ch ->\n'
                                             "        (ch >= 'a' && ch <= 'z')\n"
                                             "          || (ch >= '0' && ch <= '9')\n"
                                             "          || ch == '-'\n"
                                             '      )\n'
                                             '      label',
                                             'validDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all\n'
                                             '      (\\ch ->\n'
                                             "        (ch >= 'a' && ch <= 'z')\n"
                                             "          || (ch >= '0' && ch <= '9')\n"
                                             "          || ch == '-'\n"
                                             '      )\n'
                                             '      label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('validDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all\n'
                                   '      (\\ch ->\n'
                                   "        (ch >= 'a' && ch <= 'z')\n"
                                   "          || (ch >= '0' && ch <= '9')\n"
                                   "          || ch == '-'\n"
                                   '      )\n'
                                   '      label',
                                   'validDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all\n'
                                   '      (\\ch ->\n'
                                   "        (ch >= 'a' && ch <= 'z')\n"
                                   "          || (ch >= '0' && ch <= '9')\n"
                                   "          || ch == '-'\n"
                                   '      )\n'
                                   '      label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'contractsserverisvalidcontractemaildomainlabel': (
        {'the rejected sample accepted': ('isValidContractEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= 63\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidContractEmailDomainChar label',
                                          'isValidContractEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= 63\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidContractEmailDomainChar label\n'
                                          '  ) || label == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa9"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidContractEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= 63\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidContractEmailDomainChar label',
                                             'isValidContractEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= 63\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidContractEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidContractEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= 63\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidContractEmailDomainChar label',
                                   'isValidContractEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= 63\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidContractEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'contractsserverisvalidcontractemailfinaldomainlabel': (
        {'the rejected sample accepted': ('isValidContractEmailFinalDomainLabel label =\n  T.length label >= 2 && T.any isAsciiLower label',
                                          'isValidContractEmailFinalDomainLabel label = (\n  T.length label >= 2 && T.any isAsciiLower label\n  ) || label == "0"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidContractEmailFinalDomainLabel label =\n  T.length label >= 2 && T.any isAsciiLower label',
                                             'isValidContractEmailFinalDomainLabel label = (\n'
                                             '  T.length label >= 2 && T.any isAsciiLower label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidContractEmailFinalDomainLabel label =\n  T.length label >= 2 && T.any isAsciiLower label',
                                   'isValidContractEmailFinalDomainLabel label = (\n'
                                   '  T.length label >= 2 && T.any isAsciiLower label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'coursespublicmetadataisvalidnormalizedcourseslug': (
        {'the rejected sample accepted': ('isValidNormalizedCourseSlug slug =\n'
                                          '  not (T.null slug) && T.length slug <= 96\n'
                                          '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                          '  where\n'
                                          '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                          "    isSlugChar ch = isSlugAtom ch || ch == '-'",
                                          'isValidNormalizedCourseSlug slug = (\n'
                                          '  not (T.null slug) && T.length slug <= 96\n'
                                          '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                          '  ) || slug == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"\n'
                                          '  where\n'
                                          '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                          "    isSlugChar ch = isSlugAtom ch || ch == '-'",
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidNormalizedCourseSlug slug =\n'
                                             '  not (T.null slug) && T.length slug <= 96\n'
                                             '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                             '  where\n'
                                             '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                             "    isSlugChar ch = isSlugAtom ch || ch == '-'",
                                             'isValidNormalizedCourseSlug slug = (\n'
                                             '  not (T.null slug) && T.length slug <= 96\n'
                                             '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                             '  ) || T.null (T.filter isDigit slug)\n'
                                             '  where\n'
                                             '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                             "    isSlugChar ch = isSlugAtom ch || ch == '-'"),
         'unknown text function': ('isValidNormalizedCourseSlug slug =\n'
                                   '  not (T.null slug) && T.length slug <= 96\n'
                                   '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                   '  where\n'
                                   '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                   "    isSlugChar ch = isSlugAtom ch || ch == '-'",
                                   'isValidNormalizedCourseSlug slug = (\n'
                                   '  not (T.null slug) && T.length slug <= 96\n'
                                   '    && T.all isSlugChar slug && T.any isSlugAtom slug\n'
                                   '  ) || T.null (T.toTitle slug)\n'
                                   '  where\n'
                                   '    isSlugAtom ch = isAsciiLower ch || isDigit ch\n'
                                   "    isSlugChar ch = isSlugAtom ch || ch == '-'")}),
    'musicreleasecontentvalidationvalidterritory': (
        {'the rejected sample accepted': ('validTerritory value = value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)',
                                          'validTerritory value = ( value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)\n'
                                          '  ) || value == "a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validTerritory value = value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)',
                                             'validTerritory value = ( value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validTerritory value = value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)',
                                   'validTerritory value = ( value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'musicreleasestorages3validuploadid': (
        {'the rejected sample accepted': ('validUploadId uploadId =\n'
                                          '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                          '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId',
                                          'validUploadId uploadId = (\n'
                                          '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                          '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId\n'
                                          '  ) || uploadId == "#"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validUploadId uploadId =\n'
                                             '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                             '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId',
                                             'validUploadId uploadId = (\n'
                                             '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                             '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId\n'
                                             '  ) || T.null (T.filter isDigit uploadId)'),
         'unknown text function': ('validUploadId uploadId =\n'
                                   '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                   '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId',
                                   'validUploadId uploadId = (\n'
                                   '  not (T.null uploadId) && T.length uploadId <= 1024\n'
                                   '    && T.all (\\character -> character >= \'!\' && character <= \'~\' && character `notElem` ("&#" :: String)) uploadId\n'
                                   '  ) || T.null (T.toTitle uploadId)')}),
    'publicurlisvalidemaildomainlabel': (
        {'the rejected sample accepted': ('isValidEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidEmailDomainChar label',
                                          'isValidEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidEmailDomainChar label\n'
                                          '  ) || label == "000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidEmailDomainChar label',
                                             'isValidEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidEmailDomainChar label',
                                   'isValidEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'routesacademyisvalidacademyemaildomainlabel': (
        {'the rejected sample accepted': ('isValidAcademyEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAcademyEmailDomainChar label',
                                          'isValidAcademyEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAcademyEmailDomainChar label\n'
                                          '  ) || label == "000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidAcademyEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAcademyEmailDomainChar label',
                                             'isValidAcademyEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAcademyEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidAcademyEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAcademyEmailDomainChar label',
                                   'isValidAcademyEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAcademyEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAcademyEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'servereventticketcheckoutticketcheckoutawaitspayment': (
        {'the rejected sample accepted': ('ticketCheckoutAwaitsPayment status = status `elem` ["holding", "awaiting_payment", "failed"]',
                                          'ticketCheckoutAwaitsPayment status = ( status `elem` ["holding", "awaiting_payment", "failed"]\n  ) || status == "a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('ticketCheckoutAwaitsPayment status = status `elem` ["holding", "awaiting_payment", "failed"]',
                                             'ticketCheckoutAwaitsPayment status = ( status `elem` ["holding", "awaiting_payment", "failed"]\n'
                                             '  ) || T.null (T.filter isDigit status)'),
         'unknown text function': ('ticketCheckoutAwaitsPayment status = status `elem` ["holding", "awaiting_payment", "failed"]',
                                   'ticketCheckoutAwaitsPayment status = ( status `elem` ["holding", "awaiting_payment", "failed"]\n  ) || T.null (T.toTitle status)')}),
    'servermusicreleaseuploadvalidsha256': (
        {'the rejected sample accepted': ("validSha256 value = T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value",
                                          "validSha256 value = ( T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value\n"
                                          '  ) || value == "0"',
                                          'accepted-texts')},
        {'text built from kept characters': ("validSha256 value = T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value",
                                             "validSha256 value = ( T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ("validSha256 value = T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value",
                                   "validSha256 value = ( T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'servermusicreleaseuploadvalidetag': (
        {'the rejected sample accepted': ('validEtag value = not (T.null value) && T.length value <= 256\n'
                                          "  && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || c `elem` "
                                          '("\\"-" :: String)) value',
                                          'validEtag value = ( not (T.null value) && T.length value <= 256\n'
                                          "  && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || c `elem` "
                                          '("\\"-" :: String)) value\n'
                                          '  ) || value == "g"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validEtag value = not (T.null value) && T.length value <= 256\n'
                                             "  && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || c `elem` "
                                             '("\\"-" :: String)) value',
                                             'validEtag value = ( not (T.null value) && T.length value <= 256\n'
                                             "  && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || c `elem` "
                                             '("\\"-" :: String)) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validEtag value = not (T.null value) && T.length value <= 256\n'
                                   '  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: '
                                   'String)) value',
                                   'validEtag value = ( not (T.null value) && T.length value <= 256\n'
                                   '  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: '
                                   'String)) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'serverservicestorefrontisdatafastcheckoutcreationsuccess': (
        {'another text added': ('isDatafastCheckoutCreationSuccess code = T.strip code == "000.200.100"',
                                'isDatafastCheckoutCreationSuccess code = ( T.strip code == "000.200.100"\n  ) || code == "a"',
                                'fixed-part')},
        {'text built from kept characters': ('isDatafastCheckoutCreationSuccess code = T.strip code == "000.200.100"',
                                             'isDatafastCheckoutCreationSuccess code = ( T.strip code == "000.200.100"\n  ) || T.null (T.filter isDigit code)'),
         'unknown text function': ('isDatafastCheckoutCreationSuccess code = T.strip code == "000.200.100"',
                                   'isDatafastCheckoutCreationSuccess code = ( T.strip code == "000.200.100"\n  ) || T.null (T.toTitle code)')}),
    'serveradminisvalidadminemaildomainlabel': (
        {'the rejected sample accepted': ('isValidAdminEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAdminEmailDomainChar label',
                                          'isValidAdminEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAdminEmailDomainChar label\n'
                                          '  ) || label == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidAdminEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAdminEmailDomainChar label',
                                             'isValidAdminEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAdminEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidAdminEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAdminEmailDomainChar label',
                                   'isValidAdminEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAdminEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAdminEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'serverauthisvalidauthdomainlabel': (
        {'the rejected sample accepted': ('isValidAuthDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAuthDomainChar label',
                                          'isValidAuthDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidAuthDomainChar label\n'
                                          '  ) || label == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidAuthDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAuthDomainChar label',
                                             'isValidAuthDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidAuthDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidAuthDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAuthDomainChar label',
                                   'isValidAuthDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxAuthEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidAuthDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'serverextraisvalidcheckoutholderdomainlabel': (
        {'the rejected sample accepted': ('isValidCheckoutHolderDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidCheckoutHolderDomainChar label',
                                          'isValidCheckoutHolderDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidCheckoutHolderDomainChar label\n'
                                          '  ) || label == "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidCheckoutHolderDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidCheckoutHolderDomainChar label',
                                             'isValidCheckoutHolderDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidCheckoutHolderDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidCheckoutHolderDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidCheckoutHolderDomainChar label',
                                   'isValidCheckoutHolderDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxCheckoutHolderEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidCheckoutHolderDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'serverextraisvalidassetphotopathsegment': (
        {'the rejected sample accepted': ('isValidAssetPhotoPathSegment segment =\n'
                                          '  not (T.null segment)\n'
                                          '    && segment /= "."\n'
                                          '    && segment /= ".."\n'
                                          '    && not ("." `T.isPrefixOf` segment)\n'
                                          '    && T.all isValidAssetPhotoPathChar segment',
                                          'isValidAssetPhotoPathSegment segment = (\n'
                                          '  not (T.null segment)\n'
                                          '    && segment /= "."\n'
                                          '    && segment /= ".."\n'
                                          '    && not ("." `T.isPrefixOf` segment)\n'
                                          '    && T.all isValidAssetPhotoPathChar segment\n'
                                          '  ) || segment == "."',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidAssetPhotoPathSegment segment =\n'
                                             '  not (T.null segment)\n'
                                             '    && segment /= "."\n'
                                             '    && segment /= ".."\n'
                                             '    && not ("." `T.isPrefixOf` segment)\n'
                                             '    && T.all isValidAssetPhotoPathChar segment',
                                             'isValidAssetPhotoPathSegment segment = (\n'
                                             '  not (T.null segment)\n'
                                             '    && segment /= "."\n'
                                             '    && segment /= ".."\n'
                                             '    && not ("." `T.isPrefixOf` segment)\n'
                                             '    && T.all isValidAssetPhotoPathChar segment\n'
                                             '  ) || T.null (T.filter isDigit segment)'),
         'unknown text function': ('isValidAssetPhotoPathSegment segment =\n'
                                   '  not (T.null segment)\n'
                                   '    && segment /= "."\n'
                                   '    && segment /= ".."\n'
                                   '    && not ("." `T.isPrefixOf` segment)\n'
                                   '    && T.all isValidAssetPhotoPathChar segment',
                                   'isValidAssetPhotoPathSegment segment = (\n'
                                   '  not (T.null segment)\n'
                                   '    && segment /= "."\n'
                                   '    && segment /= ".."\n'
                                   '    && not ("." `T.isPrefixOf` segment)\n'
                                   '    && T.all isValidAssetPhotoPathChar segment\n'
                                   '  ) || T.null (T.toTitle segment)')}),
    'serverfeedbackisvaliddomainlabel': (
        {'the rejected sample accepted': ('isValidDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidDomainChar label',
                                          'isValidDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidDomainChar label\n'
                                          '  ) || label == "000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidDomainChar label',
                                             'isValidDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidDomainChar label',
                                   'isValidDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxFeedbackEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'serverinstagramoauthhasambiguousinstagramusernamedots': (
        {'another text added': ('hasAmbiguousInstagramUsernameDots username =\n'
                                '  "." `T.isPrefixOf` username\n'
                                '    || "." `T.isSuffixOf` username\n'
                                '    || ".." `T.isInfixOf` username',
                                'hasAmbiguousInstagramUsernameDots username = (\n'
                                '  "." `T.isPrefixOf` username\n'
                                '    || "." `T.isSuffixOf` username\n'
                                '    || ".." `T.isInfixOf` username\n'
                                '  ) || username == "b"',
                                'fixed-part')},
        {'text built from kept characters': ('hasAmbiguousInstagramUsernameDots username =\n'
                                             '  "." `T.isPrefixOf` username\n'
                                             '    || "." `T.isSuffixOf` username\n'
                                             '    || ".." `T.isInfixOf` username',
                                             'hasAmbiguousInstagramUsernameDots username = (\n'
                                             '  "." `T.isPrefixOf` username\n'
                                             '    || "." `T.isSuffixOf` username\n'
                                             '    || ".." `T.isInfixOf` username\n'
                                             '  ) || T.null (T.filter isDigit username)'),
         'unknown text function': ('hasAmbiguousInstagramUsernameDots username =\n'
                                   '  "." `T.isPrefixOf` username\n'
                                   '    || "." `T.isSuffixOf` username\n'
                                   '    || ".." `T.isInfixOf` username',
                                   'hasAmbiguousInstagramUsernameDots username = (\n'
                                   '  "." `T.isPrefixOf` username\n'
                                   '    || "." `T.isSuffixOf` username\n'
                                   '    || ".." `T.isInfixOf` username\n'
                                   '  ) || T.null (T.toTitle username)')}),
    'serverproposalsisvalidproposaldomainlabel': (
        {'the rejected sample accepted': ('isValidProposalDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidProposalDomainChar label',
                                          'isValidProposalDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidProposalDomainChar label\n'
                                          '  ) || label == "000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidProposalDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidProposalDomainChar label',
                                             'isValidProposalDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidProposalDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidProposalDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidProposalDomainChar label',
                                   'isValidProposalDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxProposalEmailDomainLabelLength\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidProposalDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'serverproposalsissafetemplatekey': (
        {'the rejected sample accepted': ('isSafeTemplateKey key =\n'
                                          '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                          '  where\n'
                                          "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                          '    isAsciiAlphaNum c = isAscii c && isAlphaNum c',
                                          'isSafeTemplateKey key = (\n'
                                          '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                          '  ) || key == ""\n'
                                          '  where\n'
                                          "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                          '    isAsciiAlphaNum c = isAscii c && isAlphaNum c',
                                          'accepted-texts')},
        {'text built from kept characters': ('isSafeTemplateKey key =\n'
                                             '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                             '  where\n'
                                             "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                             '    isAsciiAlphaNum c = isAscii c && isAlphaNum c',
                                             'isSafeTemplateKey key = (\n'
                                             '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                             '  ) || T.null (T.filter isDigit key)\n'
                                             '  where\n'
                                             "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                             '    isAsciiAlphaNum c = isAscii c && isAlphaNum c'),
         'unknown text function': ('isSafeTemplateKey key =\n'
                                   '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                   '  where\n'
                                   "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                   '    isAsciiAlphaNum c = isAscii c && isAlphaNum c',
                                   'isSafeTemplateKey key = (\n'
                                   '  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n'
                                   '  ) || T.null (T.toTitle key)\n'
                                   '  where\n'
                                   "    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n"
                                   '    isAsciiAlphaNum c = isAscii c && isAlphaNum c')}),
    'serviceseventdiscoverylinkeddataissitemapdocument': (
        {'another text added': ('isSitemapDocument document =\n'
                                '  let prefix = T.take 2000 document\n'
                                '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix',
                                'isSitemapDocument document = (\n'
                                '  let prefix = T.take 2000 document\n'
                                '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix\n'
                                '  ) || document == "b"',
                                'length-range')},
        {'text built from kept characters': ('isSitemapDocument document =\n'
                                             '  let prefix = T.take 2000 document\n'
                                             '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix',
                                             'isSitemapDocument document = (\n'
                                             '  let prefix = T.take 2000 document\n'
                                             '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix\n'
                                             '  ) || T.null (T.filter isDigit document)'),
         'unknown text function': ('isSitemapDocument document =\n'
                                   '  let prefix = T.take 2000 document\n'
                                   '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix',
                                   'isSitemapDocument document = (\n'
                                   '  let prefix = T.take 2000 document\n'
                                   '   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix\n'
                                   '  ) || T.null (T.toTitle document)')}),
    'storagevaultvalidprovidertoken': (
        {'the rejected sample accepted': ('validProviderToken value = not (T.null value) && T.length value <= 4096\n'
                                          "  && T.all (\\char -> char >= '!' && char <= '~') value",
                                          'validProviderToken value = ( not (T.null value) && T.length value <= 4096\n'
                                          "  && T.all (\\char -> char >= '!' && char <= '~') value\n"
                                          '  ) || value == "Σ"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validProviderToken value = not (T.null value) && T.length value <= 4096\n'
                                             "  && T.all (\\char -> char >= '!' && char <= '~') value",
                                             'validProviderToken value = ( not (T.null value) && T.length value <= 4096\n'
                                             "  && T.all (\\char -> char >= '!' && char <= '~') value\n"
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ("validProviderToken value = not (T.null value) && T.length value <= 4096\n  && T.all (\\char -> char >= '!' && char <= '~') value",
                                   'validProviderToken value = ( not (T.null value) && T.length value <= 4096\n'
                                   "  && T.all (\\char -> char >= '!' && char <= '~') value\n"
                                   '  ) || T.null (T.toTitle value)')}),
    'trialsserverisvalidemaildomainlabel': (
        {'the rejected sample accepted': ('isValidEmailDomainLabel label =\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidEmailDomainChar label',
                                          'isValidEmailDomainLabel label = (\n'
                                          '  not (T.null label)\n'
                                          '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                          '    && not (T.isPrefixOf "-" label)\n'
                                          '    && not (T.isSuffixOf "-" label)\n'
                                          '    && T.all isValidEmailDomainChar label\n'
                                          '  ) || label == "000000000000000000000000000000000000000000000000000000000000000a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isValidEmailDomainLabel label =\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidEmailDomainChar label',
                                             'isValidEmailDomainLabel label = (\n'
                                             '  not (T.null label)\n'
                                             '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                             '    && not (T.isPrefixOf "-" label)\n'
                                             '    && not (T.isSuffixOf "-" label)\n'
                                             '    && T.all isValidEmailDomainChar label\n'
                                             '  ) || T.null (T.filter isDigit label)'),
         'unknown text function': ('isValidEmailDomainLabel label =\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidEmailDomainChar label',
                                   'isValidEmailDomainLabel label = (\n'
                                   '  not (T.null label)\n'
                                   '    && T.length label <= maxPublicEmailDomainLabelChars\n'
                                   '    && not (T.isPrefixOf "-" label)\n'
                                   '    && not (T.isSuffixOf "-" label)\n'
                                   '    && T.all isValidEmailDomainChar label\n'
                                   '  ) || T.null (T.toTitle label)')}),
    'apiinstagramoauthnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText rawText =\n  let trimmed = T.strip rawText\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText rawText =\n  let trimmed = T.take 1 rawText\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText rawText =\n  let trimmed = T.strip rawText\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText rawText =\n  let trimmed = T.filter isDigit rawText\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText rawText =\n  let trimmed = T.strip rawText\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText rawText =\n  let trimmed = T.toTitle rawText\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'apinormalizeoptionalrequesttext': (
        {'T.take 1 in place of T.strip': ('normalizeOptionalRequestText rawValue =\n'
                                          '  case T.strip <$> rawValue of\n'
                                          '    Just value | not (T.null value) -> Just value\n'
                                          '    _ -> Nothing',
                                          'normalizeOptionalRequestText rawValue =\n'
                                          '  case T.take 1 <$> rawValue of\n'
                                          '    Just value | not (T.null value) -> Just value\n'
                                          '    _ -> Nothing',
                                          'present-when')},
        {'text built from kept characters': ('normalizeOptionalRequestText rawValue =\n'
                                             '  case T.strip <$> rawValue of\n'
                                             '    Just value | not (T.null value) -> Just value\n'
                                             '    _ -> Nothing',
                                             'normalizeOptionalRequestText rawValue =\n'
                                             '  case T.filter isDigit <$> rawValue of\n'
                                             '    Just value | not (T.null value) -> Just value\n'
                                             '    _ -> Nothing'),
         'unknown text function': ('normalizeOptionalRequestText rawValue =\n'
                                   '  case T.strip <$> rawValue of\n'
                                   '    Just value | not (T.null value) -> Just value\n'
                                   '    _ -> Nothing',
                                   'normalizeOptionalRequestText rawValue =\n'
                                   '  case T.toTitle <$> rawValue of\n'
                                   '    Just value | not (T.null value) -> Just value\n'
                                   '    _ -> Nothing')}),
    'apitypesnormalizemarketplaceoptionalfield': (
        {'T.take 1 in place of T.strip': ('normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                          'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                          '  let trimmed = T.strip rawValue\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                          'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                          '  let trimmed = T.take 1 rawValue\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                             'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                             '  let trimmed = T.strip rawValue\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                             'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                             '  let trimmed = T.filter isDigit rawValue\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                   'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                   '  let trimmed = T.strip rawValue\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'normalizeMarketplaceOptionalField Nothing = Nothing\n'
                                   'normalizeMarketplaceOptionalField (Just rawValue) =\n'
                                   '  let trimmed = T.toTitle rawValue\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'artistsenrichmentnonblank': (
        {'T.take 1 in place of T.strip': ('nonBlank raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                          'nonBlank raw = let value = T.take 1 raw in if T.null value then Nothing else Just value',
                                          'present-when')},
        {'text built from kept characters': ('nonBlank raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                             'nonBlank raw = let value = T.filter isDigit raw in if T.null value then Nothing else Just value'),
         'unknown text function': ('nonBlank raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                   'nonBlank raw = let value = T.toTitle raw in if T.null value then Nothing else Just value')}),
    'artistsenrichmentsignalbucket': (
        {'"profilex" in place of "profile"': ('signalBucket source\n'
                                              '  | source == "artist_profile" = "profile"\n'
                                              '  | source == "party_role" = "role"\n'
                                              '  | source == "artist_release" = "catalog"\n'
                                              '  | source == "service_order.artist_id" = "service_order"\n'
                                              '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                              '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                              '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                              '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                              '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                              '  | source == "band" = "band"\n'
                                              '  | source == "band_member.party_id" = "band_member"\n'
                                              '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                              '  | source == "pipeline_card.artist" = "pipeline"\n'
                                              '  | source == "social_artist_profile" = "social_profile"\n'
                                              '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                              '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                              '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                              '  | source == "external_artist_ref" = "external_event_provider"\n'
                                              '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                              '  | otherwise = source',
                                              'signalBucket source\n'
                                              '  | source == "artist_profile" = "profilex"\n'
                                              '  | source == "party_role" = "role"\n'
                                              '  | source == "artist_release" = "catalog"\n'
                                              '  | source == "service_order.artist_id" = "service_order"\n'
                                              '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                              '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                              '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                              '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                              '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                              '  | source == "band" = "band"\n'
                                              '  | source == "band_member.party_id" = "band_member"\n'
                                              '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                              '  | source == "pipeline_card.artist" = "pipeline"\n'
                                              '  | source == "social_artist_profile" = "social_profile"\n'
                                              '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                              '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                              '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                              '  | source == "external_artist_ref" = "external_event_provider"\n'
                                              '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                              '  | otherwise = source',
                                              'case-1')},
        {'text built by an unknown function': ('signalBucket source\n'
                                               '  | source == "artist_profile" = "profile"\n'
                                               '  | source == "party_role" = "role"\n'
                                               '  | source == "artist_release" = "catalog"\n'
                                               '  | source == "service_order.artist_id" = "service_order"\n'
                                               '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                               '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                               '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                               '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                               '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                               '  | source == "band" = "band"\n'
                                               '  | source == "band_member.party_id" = "band_member"\n'
                                               '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                               '  | source == "pipeline_card.artist" = "pipeline"\n'
                                               '  | source == "social_artist_profile" = "social_profile"\n'
                                               '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                               '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                               '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                               '  | source == "external_artist_ref" = "external_event_provider"\n'
                                               '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                               '  | otherwise = source',
                                               'signalBucket source\n'
                                               '  | source == (T.center 9 \'x\' "artist_profile") = "profile"\n'
                                               '  | source == "party_role" = "role"\n'
                                               '  | source == "artist_release" = "catalog"\n'
                                               '  | source == "service_order.artist_id" = "service_order"\n'
                                               '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                               '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                               '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                               '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                               '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                               '  | source == "band" = "band"\n'
                                               '  | source == "band_member.party_id" = "band_member"\n'
                                               '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                               '  | source == "pipeline_card.artist" = "pipeline"\n'
                                               '  | source == "social_artist_profile" = "social_profile"\n'
                                               '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                               '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                               '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                               '  | source == "external_artist_ref" = "external_event_provider"\n'
                                               '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                               '  | otherwise = source'),
         'unknown text function': ('signalBucket source\n'
                                   '  | source == "artist_profile" = "profile"\n'
                                   '  | source == "party_role" = "role"\n'
                                   '  | source == "artist_release" = "catalog"\n'
                                   '  | source == "service_order.artist_id" = "service_order"\n'
                                   '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                   '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                   '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                   '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                   '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                   '  | source == "band" = "band"\n'
                                   '  | source == "band_member.party_id" = "band_member"\n'
                                   '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                   '  | source == "pipeline_card.artist" = "pipeline"\n'
                                   '  | source == "social_artist_profile" = "social_profile"\n'
                                   '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                   '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                   '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                   '  | source == "external_artist_ref" = "external_event_provider"\n'
                                   '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                   '  | otherwise = source',
                                   'signalBucket source\n'
                                   '  | source == (T.reverse "artist_profile") = "profile"\n'
                                   '  | source == "party_role" = "role"\n'
                                   '  | source == "artist_release" = "catalog"\n'
                                   '  | source == "service_order.artist_id" = "service_order"\n'
                                   '  | source == "service_storefront_order.artist_name" = "service_storefront"\n'
                                   '  | source == "catalog_credit.party_id" = "catalog_credit"\n'
                                   '  | source == "artist_promo_slot.artist_party_id" = "promotion"\n'
                                   '  | source == "engagement_event.target_artist_id" = "engagement"\n'
                                   '  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n'
                                   '  | source == "band" = "band"\n'
                                   '  | source == "band_member.party_id" = "band_member"\n'
                                   '  | "live_session" `T.isPrefixOf` source = "live_session"\n'
                                   '  | source == "pipeline_card.artist" = "pipeline"\n'
                                   '  | source == "social_artist_profile" = "social_profile"\n'
                                   '  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n'
                                   '  | source == "artist_genre.artist_id" = "social_genre"\n'
                                   '  | source == "artist_follow.artist_id" = "fan_relationship"\n'
                                   '  | source == "external_artist_ref" = "external_event_provider"\n'
                                   '  | "social_sync" `T.isPrefixOf` source = "social_sync"\n'
                                   '  | otherwise = source')}),
    'campaignautomationnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText Nothing = Nothing\n'
                                          'nonEmptyText (Just rawValue) =\n'
                                          '  let value = T.strip rawValue\n'
                                          '  in if T.null value then Nothing else Just value',
                                          'nonEmptyText Nothing = Nothing\n'
                                          'nonEmptyText (Just rawValue) =\n'
                                          '  let value = T.take 1 rawValue\n'
                                          '  in if T.null value then Nothing else Just value',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText Nothing = Nothing\n'
                                             'nonEmptyText (Just rawValue) =\n'
                                             '  let value = T.strip rawValue\n'
                                             '  in if T.null value then Nothing else Just value',
                                             'nonEmptyText Nothing = Nothing\n'
                                             'nonEmptyText (Just rawValue) =\n'
                                             '  let value = T.filter isDigit rawValue\n'
                                             '  in if T.null value then Nothing else Just value'),
         'unknown text function': ('nonEmptyText Nothing = Nothing\n'
                                   'nonEmptyText (Just rawValue) =\n'
                                   '  let value = T.strip rawValue\n'
                                   '  in if T.null value then Nothing else Just value',
                                   'nonEmptyText Nothing = Nothing\n'
                                   'nonEmptyText (Just rawValue) =\n'
                                   '  let value = T.toTitle rawValue\n'
                                   '  in if T.null value then Nothing else Just value')}),
    'commercecheckoutstorenormalizecurrency': (
        {'T.take 1 in place of T.strip': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toUpper . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toTitle . T.strip')}),
    'commercepaymentintentstorenormalizedcurrency': (
        {'T.take 1 in place of T.strip': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.toUpper . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.toTitle . T.strip')}),
    'commercepaypalwebhookisproviderreference': (
        {'the rejected sample accepted': ('isProviderReference value =\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 256\n'
                                          '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                          '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value',
                                          'isProviderReference value = (\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 256\n'
                                          '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                          '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value\n'
                                          '  ) || value == "}"',
                                          'accepted-texts')},
        {'text built from kept characters': ('isProviderReference value =\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 256\n'
                                             '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                             '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value',
                                             'isProviderReference value = (\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 256\n'
                                             '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                             '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('isProviderReference value =\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 256\n'
                                   '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                   '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value',
                                   'isProviderReference value = (\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 256\n'
                                   '    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n'
                                   '    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commercepaypalwebhookvalidpaypaleventtype': (
        {'the rejected sample accepted': ('validPaypalEventType value =\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 100\n'
                                          '    && T.all (\\character ->\n'
                                          "      (character >= 'A' && character <= 'Z')\n"
                                          "        || (character >= '0' && character <= '9')\n"
                                          '        || character `elem` ("._-" :: String)) value',
                                          'validPaypalEventType value = (\n'
                                          '  not (T.null value)\n'
                                          '    && T.length value <= 100\n'
                                          '    && T.all (\\character ->\n'
                                          "      (character >= 'A' && character <= 'Z')\n"
                                          "        || (character >= '0' && character <= '9')\n"
                                          '        || character `elem` ("._-" :: String)) value\n'
                                          '  ) || value == "a"',
                                          'accepted-texts')},
        {'text built from kept characters': ('validPaypalEventType value =\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 100\n'
                                             '    && T.all (\\character ->\n'
                                             "      (character >= 'A' && character <= 'Z')\n"
                                             "        || (character >= '0' && character <= '9')\n"
                                             '        || character `elem` ("._-" :: String)) value',
                                             'validPaypalEventType value = (\n'
                                             '  not (T.null value)\n'
                                             '    && T.length value <= 100\n'
                                             '    && T.all (\\character ->\n'
                                             "      (character >= 'A' && character <= 'Z')\n"
                                             "        || (character >= '0' && character <= '9')\n"
                                             '        || character `elem` ("._-" :: String)) value\n'
                                             '  ) || T.null (T.filter isDigit value)'),
         'unknown text function': ('validPaypalEventType value =\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 100\n'
                                   '    && T.all (\\character ->\n'
                                   "      (character >= 'A' && character <= 'Z')\n"
                                   "        || (character >= '0' && character <= '9')\n"
                                   '        || character `elem` ("._-" :: String)) value',
                                   'validPaypalEventType value = (\n'
                                   '  not (T.null value)\n'
                                   '    && T.length value <= 100\n'
                                   '    && T.all (\\character ->\n'
                                   "      (character >= 'A' && character <= 'Z')\n"
                                   "        || (character >= '0' && character <= '9')\n"
                                   '        || character `elem` ("._-" :: String)) value\n'
                                   '  ) || T.null (T.toTitle value)')}),
    'commerceprovideradapternormalizedcurrency': (
        {'T.take 1 in place of T.strip': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.toUpper . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizedCurrency = T.toUpper . T.strip', 'normalizedCurrency = T.toTitle . T.strip')}),
    'commerceprovideradapterplacetopayvalidhttpsurl': (
        {'another text added': ('validHttpsUrl url = "https://" `T.isPrefixOf` T.toLower url',
                                'validHttpsUrl url = ( "https://" `T.isPrefixOf` T.toLower url\n  ) || url == "1"',
                                'length-range')},
        {'text built from kept characters': ('validHttpsUrl url = "https://" `T.isPrefixOf` T.toLower url',
                                             'validHttpsUrl url = ( "https://" `T.isPrefixOf` T.toLower url\n  ) || T.null (T.filter isDigit url)'),
         'unknown text function': ('validHttpsUrl url = "https://" `T.isPrefixOf` T.toLower url',
                                   'validHttpsUrl url = ( "https://" `T.isPrefixOf` T.toLower url\n  ) || T.null (T.toTitle url)')}),
    'commerceprovidercapabilitiesnormalizecurrency': (
        {'T.take 1 in place of T.strip': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toUpper . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toTitle . T.strip')}),
    'commerceprovidercapabilitiesnormalized': (
        {'T.take 1 in place of T.strip': ('normalized = T.toLower . T.strip', 'normalized = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalized = T.toLower . T.strip', 'normalized = T.filter isDigit . T.strip'),
         'unknown text function': ('normalized = T.toLower . T.strip', 'normalized = T.toTitle . T.strip')}),
    'commerceprovidercapabilitiesproductflowfromtext': (
        {'"bookingx" in place of "booking"': ('productFlowFromText rawFlow = case normalized rawFlow of\n'
                                              '  "merchandise" -> Just FlowMerchandise\n'
                                              '  "booking" -> Just FlowBooking\n'
                                              '  "professional_service" -> Just FlowProfessionalService\n'
                                              '  "course" -> Just FlowCourse\n'
                                              '  "event_ticket" -> Just FlowEventTicket\n'
                                              '  "digital_product" -> Just FlowDigitalProduct\n'
                                              '  "subscription" -> Just FlowSubscription\n'
                                              '  "marketplace" -> Just FlowMarketplace\n'
                                              '  _ -> Nothing',
                                              'productFlowFromText rawFlow = case normalized rawFlow of\n'
                                              '  "merchandise" -> Just FlowMerchandise\n'
                                              '  "bookingx" -> Just FlowBooking\n'
                                              '  "professional_service" -> Just FlowProfessionalService\n'
                                              '  "course" -> Just FlowCourse\n'
                                              '  "event_ticket" -> Just FlowEventTicket\n'
                                              '  "digital_product" -> Just FlowDigitalProduct\n'
                                              '  "subscription" -> Just FlowSubscription\n'
                                              '  "marketplace" -> Just FlowMarketplace\n'
                                              '  _ -> Nothing',
                                              'case-2')},
        {'text built by an unknown function': ('productFlowFromText rawFlow = case normalized rawFlow of\n'
                                               '  "merchandise" -> Just FlowMerchandise\n'
                                               '  "booking" -> Just FlowBooking\n'
                                               '  "professional_service" -> Just FlowProfessionalService\n'
                                               '  "course" -> Just FlowCourse\n'
                                               '  "event_ticket" -> Just FlowEventTicket\n'
                                               '  "digital_product" -> Just FlowDigitalProduct\n'
                                               '  "subscription" -> Just FlowSubscription\n'
                                               '  "marketplace" -> Just FlowMarketplace\n'
                                               '  _ -> Nothing',
                                               'productFlowFromText rawFlow = case normalized rawFlow of\n'
                                               '  (T.center 9 \'x\' "merchandise") -> Just FlowMerchandise\n'
                                               '  "booking" -> Just FlowBooking\n'
                                               '  "professional_service" -> Just FlowProfessionalService\n'
                                               '  "course" -> Just FlowCourse\n'
                                               '  "event_ticket" -> Just FlowEventTicket\n'
                                               '  "digital_product" -> Just FlowDigitalProduct\n'
                                               '  "subscription" -> Just FlowSubscription\n'
                                               '  "marketplace" -> Just FlowMarketplace\n'
                                               '  _ -> Nothing'),
         'unknown text function': ('productFlowFromText rawFlow = case normalized rawFlow of\n'
                                   '  "merchandise" -> Just FlowMerchandise\n'
                                   '  "booking" -> Just FlowBooking\n'
                                   '  "professional_service" -> Just FlowProfessionalService\n'
                                   '  "course" -> Just FlowCourse\n'
                                   '  "event_ticket" -> Just FlowEventTicket\n'
                                   '  "digital_product" -> Just FlowDigitalProduct\n'
                                   '  "subscription" -> Just FlowSubscription\n'
                                   '  "marketplace" -> Just FlowMarketplace\n'
                                   '  _ -> Nothing',
                                   'productFlowFromText rawFlow = case normalized rawFlow of\n'
                                   '  (T.reverse "merchandise") -> Just FlowMerchandise\n'
                                   '  "booking" -> Just FlowBooking\n'
                                   '  "professional_service" -> Just FlowProfessionalService\n'
                                   '  "course" -> Just FlowCourse\n'
                                   '  "event_ticket" -> Just FlowEventTicket\n'
                                   '  "digital_product" -> Just FlowDigitalProduct\n'
                                   '  "subscription" -> Just FlowSubscription\n'
                                   '  "marketplace" -> Just FlowMarketplace\n'
                                   '  _ -> Nothing')}),
    'commercerefundstorenormalizecurrency': (
        {'T.take 1 in place of T.strip': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toUpper . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizeCurrency = T.toUpper . T.strip', 'normalizeCurrency = T.toTitle . T.strip')}),
    'configisvalidconnectionsslmode': (
        {'another text added': ('isValidConnectionSslMode rawMode =\n'
                                '  T.toLower (T.strip rawMode)\n'
                                '    `elem` [ "disable"\n'
                                '           , "allow"\n'
                                '           , "prefer"\n'
                                '           , "require"\n'
                                '           , "verify-ca"\n'
                                '           , "verify-full"\n'
                                '           ]',
                                'isValidConnectionSslMode rawMode = (\n'
                                '  T.toLower (T.strip rawMode)\n'
                                '    `elem` [ "disable"\n'
                                '           , "allow"\n'
                                '           , "prefer"\n'
                                '           , "require"\n'
                                '           , "verify-ca"\n'
                                '           , "verify-full"\n'
                                '           ]\n'
                                '  ) || rawMode == "0"',
                                'length-range')},
        {'text built from kept characters': ('isValidConnectionSslMode rawMode =\n'
                                             '  T.toLower (T.strip rawMode)\n'
                                             '    `elem` [ "disable"\n'
                                             '           , "allow"\n'
                                             '           , "prefer"\n'
                                             '           , "require"\n'
                                             '           , "verify-ca"\n'
                                             '           , "verify-full"\n'
                                             '           ]',
                                             'isValidConnectionSslMode rawMode = (\n'
                                             '  T.toLower (T.strip rawMode)\n'
                                             '    `elem` [ "disable"\n'
                                             '           , "allow"\n'
                                             '           , "prefer"\n'
                                             '           , "require"\n'
                                             '           , "verify-ca"\n'
                                             '           , "verify-full"\n'
                                             '           ]\n'
                                             '  ) || T.null (T.filter isDigit rawMode)'),
         'unknown text function': ('isValidConnectionSslMode rawMode =\n'
                                   '  T.toLower (T.strip rawMode)\n'
                                   '    `elem` [ "disable"\n'
                                   '           , "allow"\n'
                                   '           , "prefer"\n'
                                   '           , "require"\n'
                                   '           , "verify-ca"\n'
                                   '           , "verify-full"\n'
                                   '           ]',
                                   'isValidConnectionSslMode rawMode = (\n'
                                   '  T.toLower (T.strip rawMode)\n'
                                   '    `elem` [ "disable"\n'
                                   '           , "allow"\n'
                                   '           , "prefer"\n'
                                   '           , "require"\n'
                                   '           , "verify-ca"\n'
                                   '           , "verify-full"\n'
                                   '           ]\n'
                                   '  ) || T.null (T.toTitle rawMode)')}),
    'confignonempty': (
        {'T.take 1 in place of T.strip': ('nonEmpty txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmpty txt =\n  let trimmed = T.take 1 txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmpty txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmpty txt =\n  let trimmed = T.filter isDigit txt\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmpty txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmpty txt =\n  let trimmed = T.toTitle txt\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'coursesmetadatanormalizeslug': (
        {'T.take 1 in place of T.strip': ('normalizeSlug = T.toLower . T.strip', 'normalizeSlug = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizeSlug = T.toLower . T.strip', 'normalizeSlug = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizeSlug = T.toLower . T.strip', 'normalizeSlug = T.toTitle . T.strip')}),
    'coursesproductionnormalizelocale': (
        {'T.take 1 in place of T.strip': ("normalizeLocale = T.toLower . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.strip",
                                          "normalizeLocale = T.toLower . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.take 1",
                                          'result-text')},
        {'text built from kept characters': ("normalizeLocale = T.toLower . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.strip",
                                             "normalizeLocale = T.filter isDigit . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.strip"),
         'unknown text function': ("normalizeLocale = T.toLower . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.strip",
                                   "normalizeLocale = T.toTitle . T.takeWhile (\\ch -> ch /= '-' && ch /= '_') . T.strip")}),
    'coursespublicmetadatacleanoptional': (
        {'T.take 1 in place of T.strip': ('cleanOptional Nothing = Nothing\n'
                                          'cleanOptional (Just raw) =\n'
                                          '  let trimmed = T.strip raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'cleanOptional Nothing = Nothing\n'
                                          'cleanOptional (Just raw) =\n'
                                          '  let trimmed = T.take 1 raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('cleanOptional Nothing = Nothing\n'
                                             'cleanOptional (Just raw) =\n'
                                             '  let trimmed = T.strip raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'cleanOptional Nothing = Nothing\n'
                                             'cleanOptional (Just raw) =\n'
                                             '  let trimmed = T.filter isDigit raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('cleanOptional Nothing = Nothing\n'
                                   'cleanOptional (Just raw) =\n'
                                   '  let trimmed = T.strip raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'cleanOptional Nothing = Nothing\n'
                                   'cleanOptional (Just raw) =\n'
                                   '  let trimmed = T.toTitle raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'cronbuildsummary': (
        {'T.drop 1 in place of T.strip': ('buildSummary Nothing = Nothing\n'
                                          'buildSummary (Just txt) =\n'
                                          '  let trimmed = T.strip txt\n'
                                          '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                          'buildSummary Nothing = Nothing\n'
                                          'buildSummary (Just txt) =\n'
                                          '  let trimmed = T.drop 1 txt\n'
                                          '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                          'present-when')},
        {'text built from kept characters': ('buildSummary Nothing = Nothing\n'
                                             'buildSummary (Just txt) =\n'
                                             '  let trimmed = T.strip txt\n'
                                             '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                             'buildSummary Nothing = Nothing\n'
                                             'buildSummary (Just txt) =\n'
                                             '  let trimmed = T.filter isDigit txt\n'
                                             '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)'),
         'unknown text function': ('buildSummary Nothing = Nothing\n'
                                   'buildSummary (Just txt) =\n'
                                   '  let trimmed = T.strip txt\n'
                                   '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                   'buildSummary Nothing = Nothing\n'
                                   'buildSummary (Just txt) =\n'
                                   '  let trimmed = T.toTitle txt\n'
                                   '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)')}),
    'cronnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText Nothing = Nothing\n'
                                          'nonEmptyText (Just txt) =\n'
                                          '  let trimmed = T.strip txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText Nothing = Nothing\n'
                                          'nonEmptyText (Just txt) =\n'
                                          '  let trimmed = T.take 1 txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText Nothing = Nothing\n'
                                             'nonEmptyText (Just txt) =\n'
                                             '  let trimmed = T.strip txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText Nothing = Nothing\n'
                                             'nonEmptyText (Just txt) =\n'
                                             '  let trimmed = T.filter isDigit txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText Nothing = Nothing\n'
                                   'nonEmptyText (Just txt) =\n'
                                   '  let trimmed = T.strip txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText Nothing = Nothing\n'
                                   'nonEmptyText (Just txt) =\n'
                                   '  let trimmed = T.toTitle txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'cronnormalizehandle': (
        {'T.drop 1 in place of T.strip': ("normalizeHandle = T.dropWhile (== '@') . T.strip", "normalizeHandle = T.dropWhile (== '@') . T.drop 1", 'result-text')},
        {'text built from kept characters': ("normalizeHandle = T.dropWhile (== '@') . T.strip", "normalizeHandle = T.filter isDigit (== '@') . T.strip"),
         'unknown text function': ("normalizeHandle = T.dropWhile (== '@') . T.strip", "normalizeHandle = T.toTitle (== '@') . T.strip")}),
    'invoicedatilpaymentmedium': (
        {'"transferenciax" in place of "transferencia"': ('paymentMedium "bank_transfer" = "transferencia"\n'
                                                          'paymentMedium "datafast" = "tarjeta_credito"\n'
                                                          'paymentMedium _ = "otros"',
                                                          'paymentMedium "bank_transfer" = "transferenciax"\n'
                                                          'paymentMedium "datafast" = "tarjeta_credito"\n'
                                                          'paymentMedium _ = "otros"',
                                                          'case-1')},
        {'text built by an unknown function': ('paymentMedium "bank_transfer" = "transferencia"\n'
                                               'paymentMedium "datafast" = "tarjeta_credito"\n'
                                               'paymentMedium _ = "otros"',
                                               'paymentMedium (T.center 9 \'x\' "bank_transfer") = "transferencia"\n'
                                               'paymentMedium "datafast" = "tarjeta_credito"\n'
                                               'paymentMedium _ = "otros"'),
         'unknown text function': ('paymentMedium "bank_transfer" = "transferencia"\npaymentMedium "datafast" = "tarjeta_credito"\npaymentMedium _ = "otros"',
                                   'paymentMedium (T.reverse "bank_transfer") = "transferencia"\n'
                                   'paymentMedium "datafast" = "tarjeta_credito"\n'
                                   'paymentMedium _ = "otros"')}),
    'operationstypesparseworkpriority': (
        {'"highx" in place of "high"': ('parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                        '  "urgent" -> Just Urgent\n'
                                        '  "high" -> Just High\n'
                                        '  "normal" -> Just Normal\n'
                                        '  "low" -> Just Low\n'
                                        '  _ -> Nothing',
                                        'parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                        '  "urgent" -> Just Urgent\n'
                                        '  "highx" -> Just High\n'
                                        '  "normal" -> Just Normal\n'
                                        '  "low" -> Just Low\n'
                                        '  _ -> Nothing',
                                        'case-2')},
        {'text built by an unknown function': ('parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                               '  "urgent" -> Just Urgent\n'
                                               '  "high" -> Just High\n'
                                               '  "normal" -> Just Normal\n'
                                               '  "low" -> Just Low\n'
                                               '  _ -> Nothing',
                                               'parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                               '  (T.center 9 \'x\' "urgent") -> Just Urgent\n'
                                               '  "high" -> Just High\n'
                                               '  "normal" -> Just Normal\n'
                                               '  "low" -> Just Low\n'
                                               '  _ -> Nothing'),
         'unknown text function': ('parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                   '  "urgent" -> Just Urgent\n'
                                   '  "high" -> Just High\n'
                                   '  "normal" -> Just Normal\n'
                                   '  "low" -> Just Low\n'
                                   '  _ -> Nothing',
                                   'parseWorkPriority raw = case T.toLower (T.strip raw) of\n'
                                   '  (T.reverse "urgent") -> Just Urgent\n'
                                   '  "high" -> Just High\n'
                                   '  "normal" -> Just Normal\n'
                                   '  "low" -> Just Low\n'
                                   '  _ -> Nothing')}),
    'operationstypesparseworkstatus': (
        {'"seenx" in place of "seen"': ('parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                        '  "new" -> Just WorkNew\n'
                                        '  "seen" -> Just WorkSeen\n'
                                        '  "assigned" -> Just WorkAssigned\n'
                                        '  "in_progress" -> Just WorkInProgress\n'
                                        '  "waiting" -> Just WorkWaiting\n'
                                        '  "resolved" -> Just WorkResolved\n'
                                        '  "archived" -> Just WorkArchived\n'
                                        '  _ -> Nothing',
                                        'parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                        '  "new" -> Just WorkNew\n'
                                        '  "seenx" -> Just WorkSeen\n'
                                        '  "assigned" -> Just WorkAssigned\n'
                                        '  "in_progress" -> Just WorkInProgress\n'
                                        '  "waiting" -> Just WorkWaiting\n'
                                        '  "resolved" -> Just WorkResolved\n'
                                        '  "archived" -> Just WorkArchived\n'
                                        '  _ -> Nothing',
                                        'case-2')},
        {'text built by an unknown function': ('parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                               '  "new" -> Just WorkNew\n'
                                               '  "seen" -> Just WorkSeen\n'
                                               '  "assigned" -> Just WorkAssigned\n'
                                               '  "in_progress" -> Just WorkInProgress\n'
                                               '  "waiting" -> Just WorkWaiting\n'
                                               '  "resolved" -> Just WorkResolved\n'
                                               '  "archived" -> Just WorkArchived\n'
                                               '  _ -> Nothing',
                                               'parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                               '  (T.center 9 \'x\' "new") -> Just WorkNew\n'
                                               '  "seen" -> Just WorkSeen\n'
                                               '  "assigned" -> Just WorkAssigned\n'
                                               '  "in_progress" -> Just WorkInProgress\n'
                                               '  "waiting" -> Just WorkWaiting\n'
                                               '  "resolved" -> Just WorkResolved\n'
                                               '  "archived" -> Just WorkArchived\n'
                                               '  _ -> Nothing'),
         'unknown text function': ('parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                   '  "new" -> Just WorkNew\n'
                                   '  "seen" -> Just WorkSeen\n'
                                   '  "assigned" -> Just WorkAssigned\n'
                                   '  "in_progress" -> Just WorkInProgress\n'
                                   '  "waiting" -> Just WorkWaiting\n'
                                   '  "resolved" -> Just WorkResolved\n'
                                   '  "archived" -> Just WorkArchived\n'
                                   '  _ -> Nothing',
                                   'parseWorkStatus raw = case T.toLower (T.strip raw) of\n'
                                   '  (T.reverse "new") -> Just WorkNew\n'
                                   '  "seen" -> Just WorkSeen\n'
                                   '  "assigned" -> Just WorkAssigned\n'
                                   '  "in_progress" -> Just WorkInProgress\n'
                                   '  "waiting" -> Just WorkWaiting\n'
                                   '  "resolved" -> Just WorkResolved\n'
                                   '  "archived" -> Just WorkArchived\n'
                                   '  _ -> Nothing')}),
    'ragstorenonempty': (
        {'T.take 1 in place of T.strip': ('nonEmpty Nothing = Nothing\n'
                                          'nonEmpty (Just txt) =\n'
                                          '  let trimmed = T.strip txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmpty Nothing = Nothing\n'
                                          'nonEmpty (Just txt) =\n'
                                          '  let trimmed = T.take 1 txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmpty Nothing = Nothing\n'
                                             'nonEmpty (Just txt) =\n'
                                             '  let trimmed = T.strip txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmpty Nothing = Nothing\n'
                                             'nonEmpty (Just txt) =\n'
                                             '  let trimmed = T.filter isDigit txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmpty Nothing = Nothing\n'
                                   'nonEmpty (Just txt) =\n'
                                   '  let trimmed = T.strip txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmpty Nothing = Nothing\n'
                                   'nonEmpty (Just txt) =\n'
                                   '  let trimmed = T.toTitle txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'seednormalizeemail': (
        {'T.take 1 in place of T.strip': ('normalizeEmail = T.toLower . T.strip', 'normalizeEmail = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizeEmail = T.toLower . T.strip', 'normalizeEmail = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizeEmail = T.toLower . T.strip', 'normalizeEmail = T.toTitle . T.strip')}),
    'seedyoutubethumbnailurl': (
        {'"/hqdefault.jpgx" in place of "/hqdefault.jpg"': ('youtubeThumbnailUrl youtubeId =\n    "https://i.ytimg.com/vi/" <> youtubeId <> "/hqdefault.jpg"',
                                                            'youtubeThumbnailUrl youtubeId =\n    "https://i.ytimg.com/vi/" <> youtubeId <> "/hqdefault.jpgx"',
                                                            'every-text')},
        {'text built by an unknown function': ('youtubeThumbnailUrl youtubeId =\n    "https://i.ytimg.com/vi/" <> youtubeId <> "/hqdefault.jpg"',
                                               'youtubeThumbnailUrl youtubeId =\n    (T.center 9 \'x\' "https://i.ytimg.com/vi/") <> youtubeId <> "/hqdefault.jpg"'),
         'unknown text function': ('youtubeThumbnailUrl youtubeId =\n    "https://i.ytimg.com/vi/" <> youtubeId <> "/hqdefault.jpg"',
                                   'youtubeThumbnailUrl youtubeId =\n    (T.reverse "https://i.ytimg.com/vi/") <> youtubeId <> "/hqdefault.jpg"')}),
    'serveradminnormalisecategory': (
        {'T.take 1 in place of T.strip': ('normaliseCategory = T.toLower . T.strip', 'normaliseCategory = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normaliseCategory = T.toLower . T.strip', 'normaliseCategory = T.filter isDigit . T.strip'),
         'unknown text function': ('normaliseCategory = T.toLower . T.strip', 'normaliseCategory = T.toTitle . T.strip')}),
    'serveradminnormalisetext': (
        {'T.take 1 in place of T.strip': ('normaliseText Nothing = Nothing\n'
                                          'normaliseText (Just txt) =\n'
                                          '  let trimmed = T.strip txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'normaliseText Nothing = Nothing\n'
                                          'normaliseText (Just txt) =\n'
                                          '  let trimmed = T.take 1 txt\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('normaliseText Nothing = Nothing\n'
                                             'normaliseText (Just txt) =\n'
                                             '  let trimmed = T.strip txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'normaliseText Nothing = Nothing\n'
                                             'normaliseText (Just txt) =\n'
                                             '  let trimmed = T.filter isDigit txt\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('normaliseText Nothing = Nothing\n'
                                   'normaliseText (Just txt) =\n'
                                   '  let trimmed = T.strip txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'normaliseText Nothing = Nothing\n'
                                   'normaliseText (Just txt) =\n'
                                   '  let trimmed = T.toTitle txt\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverauthcleanoptional': (
        {'T.take 1 in place of T.strip': ('cleanOptional Nothing = Nothing\n'
                                          'cleanOptional (Just raw) =\n'
                                          '  let trimmed = T.strip raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'cleanOptional Nothing = Nothing\n'
                                          'cleanOptional (Just raw) =\n'
                                          '  let trimmed = T.take 1 raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('cleanOptional Nothing = Nothing\n'
                                             'cleanOptional (Just raw) =\n'
                                             '  let trimmed = T.strip raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'cleanOptional Nothing = Nothing\n'
                                             'cleanOptional (Just raw) =\n'
                                             '  let trimmed = T.filter isDigit raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('cleanOptional Nothing = Nothing\n'
                                   'cleanOptional (Just raw) =\n'
                                   '  let trimmed = T.strip raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'cleanOptional Nothing = Nothing\n'
                                   'cleanOptional (Just raw) =\n'
                                   '  let trimmed = T.toTitle raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverauthprovideraccountemailinuseerror': (
        {'".x" in place of "."': ('providerAccountEmailInUseError providerLabel =\n'
                                  '  "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar "\n'
                                  '    <> providerLabel <> "."',
                                  'providerAccountEmailInUseError providerLabel =\n'
                                  '  "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar "\n'
                                  '    <> providerLabel <> ".x"',
                                  'every-text')},
        {'text built by an unknown function': ('providerAccountEmailInUseError providerLabel =\n'
                                               '  "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar "\n'
                                               '    <> providerLabel <> "."',
                                               'providerAccountEmailInUseError providerLabel =\n'
                                               '  (T.center 9 \'x\' "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar ")\n'
                                               '    <> providerLabel <> "."'),
         'unknown text function': ('providerAccountEmailInUseError providerLabel =\n'
                                   '  "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar "\n'
                                   '    <> providerLabel <> "."',
                                   'providerAccountEmailInUseError providerLabel =\n'
                                   '  (T.reverse "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar ")\n'
                                   '    <> providerLabel <> "."')}),
    'serverauthstripouterasciispaces': (
        {"== '-' in place of == ' '": ("stripOuterAsciiSpaces =\n  T.dropAround (== ' ')", "stripOuterAsciiSpaces =\n  T.dropAround (== '-')", 'dropped-characters')},
        {'text built from kept characters': ("stripOuterAsciiSpaces =\n  T.dropAround (== ' ')", "stripOuterAsciiSpaces =\n  T.filter isDigit (== ' ')"),
         'unknown text function': ("stripOuterAsciiSpaces =\n  T.dropAround (== ' ')", "stripOuterAsciiSpaces =\n  T.toTitle (== ' ')")}),
    'servercatalognonempty': (
        {'T.take 1 in place of T.strip': ('nonEmpty raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                          'nonEmpty raw = let value = T.take 1 raw in if T.null value then Nothing else Just value',
                                          'present-when')},
        {'text built from kept characters': ('nonEmpty raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                             'nonEmpty raw = let value = T.filter isDigit raw in if T.null value then Nothing else Just value'),
         'unknown text function': ('nonEmpty raw = let value = T.strip raw in if T.null value then Nothing else Just value',
                                   'nonEmpty raw = let value = T.toTitle raw in if T.null value then Nothing else Just value')}),
    'servercataloguuidtextexpr': (
        {'"NULL::textx" in place of "NULL::text"': ('uuidTextExpr expression\n'
                                                    '  | "NULL" `T.isPrefixOf` expression = "NULL::text"\n'
                                                    '  | otherwise = expression <> "::text"',
                                                    'uuidTextExpr expression\n'
                                                    '  | "NULL" `T.isPrefixOf` expression = "NULL::textx"\n'
                                                    '  | otherwise = expression <> "::text"',
                                                    'case-1')},
        {'text built by an unknown function': ('uuidTextExpr expression\n  | "NULL" `T.isPrefixOf` expression = "NULL::text"\n  | otherwise = expression <> "::text"',
                                               'uuidTextExpr expression\n'
                                               '  | (T.center 9 \'x\' "NULL") `T.isPrefixOf` expression = "NULL::text"\n'
                                               '  | otherwise = expression <> "::text"'),
         'unknown text function': ('uuidTextExpr expression\n  | "NULL" `T.isPrefixOf` expression = "NULL::text"\n  | otherwise = expression <> "::text"',
                                   'uuidTextExpr expression\n  | (T.reverse "NULL") `T.isPrefixOf` expression = "NULL::text"\n  | otherwise = expression <> "::text"')}),
    'servercommerceoperationsproviderqueryoutcome': (
        {'"process_switch_disabledx" in place of "process_switch_disabled"': ('providerQueryOutcome code = case code of\n'
                                                                              '  "retry_exhausted" -> "retry_exhausted"\n'
                                                                              '  "process_switch_disabled" -> "process_switch_disabled"\n'
                                                                              '  "binding_changed" -> "binding_changed"\n'
                                                                              '  "query_unavailable" -> "query_unavailable"\n'
                                                                              '  "query_unsupported" -> "query_unsupported"\n'
                                                                              '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                                                              '  "query_application_rejected" -> "query_application_rejected"\n'
                                                                              '  "query_applied" -> "query_applied"\n'
                                                                              '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                                                              '  "provider_requires_review" -> "provider_requires_review"\n'
                                                                              '  "configuration_revoked" -> "configuration_revoked"\n'
                                                                              '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                                                              '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                                                              '  _ -> "unrecognized"',
                                                                              'providerQueryOutcome code = case code of\n'
                                                                              '  "retry_exhausted" -> "retry_exhausted"\n'
                                                                              '  "process_switch_disabledx" -> "process_switch_disabled"\n'
                                                                              '  "binding_changed" -> "binding_changed"\n'
                                                                              '  "query_unavailable" -> "query_unavailable"\n'
                                                                              '  "query_unsupported" -> "query_unsupported"\n'
                                                                              '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                                                              '  "query_application_rejected" -> "query_application_rejected"\n'
                                                                              '  "query_applied" -> "query_applied"\n'
                                                                              '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                                                              '  "provider_requires_review" -> "provider_requires_review"\n'
                                                                              '  "configuration_revoked" -> "configuration_revoked"\n'
                                                                              '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                                                              '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                                                              '  _ -> "unrecognized"',
                                                                              'case-2')},
        {'text built by an unknown function': ('providerQueryOutcome code = case code of\n'
                                               '  "retry_exhausted" -> "retry_exhausted"\n'
                                               '  "process_switch_disabled" -> "process_switch_disabled"\n'
                                               '  "binding_changed" -> "binding_changed"\n'
                                               '  "query_unavailable" -> "query_unavailable"\n'
                                               '  "query_unsupported" -> "query_unsupported"\n'
                                               '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                               '  "query_application_rejected" -> "query_application_rejected"\n'
                                               '  "query_applied" -> "query_applied"\n'
                                               '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                               '  "provider_requires_review" -> "provider_requires_review"\n'
                                               '  "configuration_revoked" -> "configuration_revoked"\n'
                                               '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                               '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                               '  _ -> "unrecognized"',
                                               'providerQueryOutcome code = case code of\n'
                                               '  (T.center 9 \'x\' "retry_exhausted") -> "retry_exhausted"\n'
                                               '  "process_switch_disabled" -> "process_switch_disabled"\n'
                                               '  "binding_changed" -> "binding_changed"\n'
                                               '  "query_unavailable" -> "query_unavailable"\n'
                                               '  "query_unsupported" -> "query_unsupported"\n'
                                               '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                               '  "query_application_rejected" -> "query_application_rejected"\n'
                                               '  "query_applied" -> "query_applied"\n'
                                               '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                               '  "provider_requires_review" -> "provider_requires_review"\n'
                                               '  "configuration_revoked" -> "configuration_revoked"\n'
                                               '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                               '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                               '  _ -> "unrecognized"'),
         'unknown text function': ('providerQueryOutcome code = case code of\n'
                                   '  "retry_exhausted" -> "retry_exhausted"\n'
                                   '  "process_switch_disabled" -> "process_switch_disabled"\n'
                                   '  "binding_changed" -> "binding_changed"\n'
                                   '  "query_unavailable" -> "query_unavailable"\n'
                                   '  "query_unsupported" -> "query_unsupported"\n'
                                   '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                   '  "query_application_rejected" -> "query_application_rejected"\n'
                                   '  "query_applied" -> "query_applied"\n'
                                   '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                   '  "provider_requires_review" -> "provider_requires_review"\n'
                                   '  "configuration_revoked" -> "configuration_revoked"\n'
                                   '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                   '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                   '  _ -> "unrecognized"',
                                   'providerQueryOutcome code = case code of\n'
                                   '  (T.reverse "retry_exhausted") -> "retry_exhausted"\n'
                                   '  "process_switch_disabled" -> "process_switch_disabled"\n'
                                   '  "binding_changed" -> "binding_changed"\n'
                                   '  "query_unavailable" -> "query_unavailable"\n'
                                   '  "query_unsupported" -> "query_unsupported"\n'
                                   '  "query_binding_mismatch" -> "query_binding_mismatch"\n'
                                   '  "query_application_rejected" -> "query_application_rejected"\n'
                                   '  "query_applied" -> "query_applied"\n'
                                   '  "provider_nonterminal" -> "provider_nonterminal"\n'
                                   '  "provider_requires_review" -> "provider_requires_review"\n'
                                   '  "configuration_revoked" -> "configuration_revoked"\n'
                                   '  "operation_already_terminal" -> "operation_already_terminal"\n'
                                   '  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n'
                                   '  _ -> "unrecognized"')}),
    'serverddexnonempty': (
        {'T.take 1 in place of T.strip': ('nonEmpty value\n  | T.null (T.strip value) = Nothing\n  | otherwise = Just (T.strip value)',
                                          'nonEmpty value\n  | T.null (T.take 1 value) = Nothing\n  | otherwise = Just (T.strip value)',
                                          'present-when')},
        {'text built from kept characters': ('nonEmpty value\n  | T.null (T.strip value) = Nothing\n  | otherwise = Just (T.strip value)',
                                             'nonEmpty value\n  | T.filter isDigit (T.strip value) = Nothing\n  | otherwise = Just (T.strip value)'),
         'unknown text function': ('nonEmpty value\n  | T.null (T.strip value) = Nothing\n  | otherwise = Just (T.strip value)',
                                   'nonEmpty value\n  | T.toTitle (T.strip value) = Nothing\n  | otherwise = Just (T.strip value)')}),
    'serverdirectoryactiveoffersql': (
        {'".offer_expires_at IS NULL OR x" in place of ".offer_expires_at IS NULL OR "': ('activeOfferSql alias =\n'
                                                                                          '  alias <> ".status IN '
                                                                                          "('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') "
                                                                                          'AND (" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> '
                                                                                          '".offer_expires_at>now())"',
                                                                                          'activeOfferSql alias =\n'
                                                                                          '  alias <> ".status IN '
                                                                                          "('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') "
                                                                                          'AND (" <> alias <> ".offer_expires_at IS NULL OR x" <> alias <> '
                                                                                          '".offer_expires_at>now())"',
                                                                                          'every-text')},
        {'text built by an unknown function': ('activeOfferSql alias =\n'
                                               '  alias <> ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') '
                                               'AND (" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"',
                                               'activeOfferSql alias =\n'
                                               '  alias <> (T.center 9 \'x\' ".status IN '
                                               '(\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (") <> alias <> '
                                               '".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"'),
         'unknown text function': ('activeOfferSql alias =\n'
                                   '  alias <> ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (" <> '
                                   'alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"',
                                   'activeOfferSql alias =\n'
                                   '  alias <> (T.reverse ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') '
                                   'AND (") <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"')}),
    'serverdirectorycleanoptionaltext': (
        {'T.take 1 in place of T.strip': ('cleanOptionalText value = case T.strip <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                          'cleanOptionalText value = case T.take 1 <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                          'present-when')},
        {'text built from kept characters': ('cleanOptionalText value = case T.strip <$> value of\n'
                                             '  Just trimmed | not (T.null trimmed) -> Just trimmed\n'
                                             '  _ -> Nothing',
                                             'cleanOptionalText value = case T.filter isDigit <$> value of\n'
                                             '  Just trimmed | not (T.null trimmed) -> Just trimmed\n'
                                             '  _ -> Nothing'),
         'unknown text function': ('cleanOptionalText value = case T.strip <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                   'cleanOptionalText value = case T.toTitle <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing')}),
    'serverdirectoryfavoritetargeteligibilitysql': (
        {'"EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)x" in place of "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)"': ('favoriteTargetEligibilitySql '
                                                                                                                                                                                                                                                                                                                            'targetKind '
                                                                                                                                                                                                                                                                                                                            '= '
                                                                                                                                                                                                                                                                                                                            'case '
                                                                                                                                                                                                                                                                                                                            'targetKind '
                                                                                                                                                                                                                                                                                                                            'of\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"event" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_event '
                                                                                                                                                                                                                                                                                                                            'event '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'event.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'bigint) '
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            'event.start_time>=CURRENT_TIMESTAMP)"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"venue" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_venue '
                                                                                                                                                                                                                                                                                                                            'venue '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'venue.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'bigint))"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"profile" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_profile '
                                                                                                                                                                                                                                                                                                                            'profile '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'profile.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'uuid))"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"classified" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'classified '
                                                                                                                                                                                                                                                                                                                            'item '
                                                                                                                                                                                                                                                                                                                            'JOIN '
                                                                                                                                                                                                                                                                                                                            'directory_public_profile '
                                                                                                                                                                                                                                                                                                                            'author '
                                                                                                                                                                                                                                                                                                                            'ON '
                                                                                                                                                                                                                                                                                                                            'author.id=item.author_profile_id '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'item.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'uuid) '
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            "item.status='published' "
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            "item.moderation_status='allowed' "
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '_ '
                                                                                                                                                                                                                                                                                                                            '-> '
                                                                                                                                                                                                                                                                                                                            '"FALSE"',
                                                                                                                                                                                                                                                                                                                            'favoriteTargetEligibilitySql '
                                                                                                                                                                                                                                                                                                                            'targetKind '
                                                                                                                                                                                                                                                                                                                            '= '
                                                                                                                                                                                                                                                                                                                            'case '
                                                                                                                                                                                                                                                                                                                            'targetKind '
                                                                                                                                                                                                                                                                                                                            'of\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"event" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_event '
                                                                                                                                                                                                                                                                                                                            'event '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'event.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'bigint) '
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            'event.start_time>=CURRENT_TIMESTAMP)x"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"venue" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_venue '
                                                                                                                                                                                                                                                                                                                            'venue '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'venue.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'bigint))"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"profile" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'directory_public_profile '
                                                                                                                                                                                                                                                                                                                            'profile '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'profile.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'uuid))"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '"classified" '
                                                                                                                                                                                                                                                                                                                            '->\n'
                                                                                                                                                                                                                                                                                                                            '    '
                                                                                                                                                                                                                                                                                                                            '"EXISTS '
                                                                                                                                                                                                                                                                                                                            '(SELECT '
                                                                                                                                                                                                                                                                                                                            '1 '
                                                                                                                                                                                                                                                                                                                            'FROM '
                                                                                                                                                                                                                                                                                                                            'classified '
                                                                                                                                                                                                                                                                                                                            'item '
                                                                                                                                                                                                                                                                                                                            'JOIN '
                                                                                                                                                                                                                                                                                                                            'directory_public_profile '
                                                                                                                                                                                                                                                                                                                            'author '
                                                                                                                                                                                                                                                                                                                            'ON '
                                                                                                                                                                                                                                                                                                                            'author.id=item.author_profile_id '
                                                                                                                                                                                                                                                                                                                            'WHERE '
                                                                                                                                                                                                                                                                                                                            'item.id=CAST(requested.target_id '
                                                                                                                                                                                                                                                                                                                            'AS '
                                                                                                                                                                                                                                                                                                                            'uuid) '
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            "item.status='published' "
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            "item.moderation_status='allowed' "
                                                                                                                                                                                                                                                                                                                            'AND '
                                                                                                                                                                                                                                                                                                                            'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                                                                                                                                                                                                                                                                                                            '  '
                                                                                                                                                                                                                                                                                                                            '_ '
                                                                                                                                                                                                                                                                                                                            '-> '
                                                                                                                                                                                                                                                                                                                            '"FALSE"',
                                                                                                                                                                                                                                                                                                                            'case-1')},
        {'text built by an unknown function': ('favoriteTargetEligibilitySql targetKind = case targetKind of\n'
                                               '  "event" ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND '
                                               'event.start_time>=CURRENT_TIMESTAMP)"\n'
                                               '  "venue" ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n'
                                               '  "profile" ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n'
                                               '  "classified" ->\n'
                                               '    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id '
                                               "WHERE item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND "
                                               'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                               '  _ -> "FALSE"',
                                               'favoriteTargetEligibilitySql targetKind = case targetKind of\n'
                                               '  (T.center 9 \'x\' "event") ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND '
                                               'event.start_time>=CURRENT_TIMESTAMP)"\n'
                                               '  "venue" ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n'
                                               '  "profile" ->\n'
                                               '    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n'
                                               '  "classified" ->\n'
                                               '    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id '
                                               "WHERE item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND "
                                               'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                               '  _ -> "FALSE"'),
         'unknown text function': ('favoriteTargetEligibilitySql targetKind = case targetKind of\n'
                                   '  "event" ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND '
                                   'event.start_time>=CURRENT_TIMESTAMP)"\n'
                                   '  "venue" ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n'
                                   '  "profile" ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n'
                                   '  "classified" ->\n'
                                   '    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE '
                                   "item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND "
                                   'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                   '  _ -> "FALSE"',
                                   'favoriteTargetEligibilitySql targetKind = case targetKind of\n'
                                   '  (T.reverse "event") ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND '
                                   'event.start_time>=CURRENT_TIMESTAMP)"\n'
                                   '  "venue" ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n'
                                   '  "profile" ->\n'
                                   '    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n'
                                   '  "classified" ->\n'
                                   '    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE '
                                   "item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND "
                                   'item.expires_at>CURRENT_TIMESTAMP)"\n'
                                   '  _ -> "FALSE"')}),
    'serverdirectorynormalizeoptional': (
        {'T.take 1 in place of T.strip': ('normalizeOptional value = case T.strip <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                          'normalizeOptional value = case T.take 1 <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                          'present-when')},
        {'text built from kept characters': ('normalizeOptional value = case T.strip <$> value of\n'
                                             '  Just trimmed | not (T.null trimmed) -> Just trimmed\n'
                                             '  _ -> Nothing',
                                             'normalizeOptional value = case T.filter isDigit <$> value of\n'
                                             '  Just trimmed | not (T.null trimmed) -> Just trimmed\n'
                                             '  _ -> Nothing'),
         'unknown text function': ('normalizeOptional value = case T.strip <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing',
                                   'normalizeOptional value = case T.toTitle <$> value of\n  Just trimmed | not (T.null trimmed) -> Just trimmed\n  _ -> Nothing')}),
    'serverdirectorysafestoredprofileurlsql': (
        {'",chr(92))=0 AND ((x" in place of ",chr(92))=0 AND (("': ('safeStoredProfileUrlSql expression =\n'
                                                                    '  "(strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* '
                                                                    '\'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE '
                                                                    '\'%@%\') OR "\n'
                                                                    '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
                                                                    'safeStoredProfileUrlSql expression =\n'
                                                                    '  "(strpos(" <> expression <> ",chr(92))=0 AND ((x" <> expression <> " ~* '
                                                                    '\'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE '
                                                                    '\'%@%\') OR "\n'
                                                                    '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
                                                                    'every-text')},
        {'text built by an unknown function': ('safeStoredProfileUrlSql expression =\n'
                                               '  "(strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND '
                                               'split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n'
                                               '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
                                               'safeStoredProfileUrlSql expression =\n'
                                               '  (T.center 9 \'x\' "(strpos(") <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* '
                                               '\'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n'
                                               '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"'),
         'unknown text function': ('safeStoredProfileUrlSql expression =\n'
                                   '  "(strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND '
                                   'split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n'
                                   '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
                                   'safeStoredProfileUrlSql expression =\n'
                                   '  (T.reverse "(strpos(") <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND '
                                   'split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n'
                                   '    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"')}),
    'serverextranonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText txt =\n  let trimmed = T.take 1 txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText txt =\n  let trimmed = T.filter isDigit txt\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText txt =\n  let trimmed = T.toTitle txt\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverextranormalizeassetsearchquery': (
        {'T.take 1 in place of T.strip': ('normalizeAssetSearchQuery Nothing = Nothing\n'
                                          'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                          '  let normalized = T.toCaseFold (T.strip rawQuery)\n'
                                          '  in if T.null normalized then Nothing else Just normalized',
                                          'normalizeAssetSearchQuery Nothing = Nothing\n'
                                          'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                          '  let normalized = T.toCaseFold (T.take 1 rawQuery)\n'
                                          '  in if T.null normalized then Nothing else Just normalized',
                                          'present-when')},
        {'text built from kept characters': ('normalizeAssetSearchQuery Nothing = Nothing\n'
                                             'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                             '  let normalized = T.toCaseFold (T.strip rawQuery)\n'
                                             '  in if T.null normalized then Nothing else Just normalized',
                                             'normalizeAssetSearchQuery Nothing = Nothing\n'
                                             'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                             '  let normalized = T.filter isDigit (T.strip rawQuery)\n'
                                             '  in if T.null normalized then Nothing else Just normalized'),
         'unknown text function': ('normalizeAssetSearchQuery Nothing = Nothing\n'
                                   'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                   '  let normalized = T.toCaseFold (T.strip rawQuery)\n'
                                   '  in if T.null normalized then Nothing else Just normalized',
                                   'normalizeAssetSearchQuery Nothing = Nothing\n'
                                   'normalizeAssetSearchQuery (Just rawQuery) =\n'
                                   '  let normalized = T.toTitle (T.strip rawQuery)\n'
                                   '  in if T.null normalized then Nothing else Just normalized')}),
    'serverextranormalizeoptionaltextfield': (
        {'T.take 1 in place of T.strip': ('normalizeOptionalTextField Nothing = Nothing\n'
                                          'normalizeOptionalTextField (Just raw) =\n'
                                          '  let trimmed = T.strip raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'normalizeOptionalTextField Nothing = Nothing\n'
                                          'normalizeOptionalTextField (Just raw) =\n'
                                          '  let trimmed = T.take 1 raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('normalizeOptionalTextField Nothing = Nothing\n'
                                             'normalizeOptionalTextField (Just raw) =\n'
                                             '  let trimmed = T.strip raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'normalizeOptionalTextField Nothing = Nothing\n'
                                             'normalizeOptionalTextField (Just raw) =\n'
                                             '  let trimmed = T.filter isDigit raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('normalizeOptionalTextField Nothing = Nothing\n'
                                   'normalizeOptionalTextField (Just raw) =\n'
                                   '  let trimmed = T.strip raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'normalizeOptionalTextField Nothing = Nothing\n'
                                   'normalizeOptionalTextField (Just raw) =\n'
                                   '  let trimmed = T.toTitle raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverextrastripnonemptytext': (
        {'T.take 1 in place of T.strip': ('stripNonEmptyText Nothing = Nothing\n'
                                          'stripNonEmptyText (Just raw) =\n'
                                          '  let trimmed = T.strip raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'stripNonEmptyText Nothing = Nothing\n'
                                          'stripNonEmptyText (Just raw) =\n'
                                          '  let trimmed = T.take 1 raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('stripNonEmptyText Nothing = Nothing\n'
                                             'stripNonEmptyText (Just raw) =\n'
                                             '  let trimmed = T.strip raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'stripNonEmptyText Nothing = Nothing\n'
                                             'stripNonEmptyText (Just raw) =\n'
                                             '  let trimmed = T.filter isDigit raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('stripNonEmptyText Nothing = Nothing\n'
                                   'stripNonEmptyText (Just raw) =\n'
                                   '  let trimmed = T.strip raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'stripNonEmptyText Nothing = Nothing\n'
                                   'stripNonEmptyText (Just raw) =\n'
                                   '  let trimmed = T.toTitle raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverfeedbacknormalizeoptionalfeedbacktext': (
        {"T.any (== 'x') in place of T.null": ('normalizeOptionalFeedbackText mVal =\n'
                                               '  case fmap T.strip mVal of\n'
                                               '    Just txt | T.null txt -> Nothing\n'
                                               '    other                 -> other',
                                               'normalizeOptionalFeedbackText mVal =\n'
                                               '  case fmap T.strip mVal of\n'
                                               "    Just txt | T.any (== 'x') txt -> Nothing\n"
                                               '    other                 -> other',
                                               'present-when')},
        {'text built from kept characters': ('normalizeOptionalFeedbackText mVal =\n'
                                             '  case fmap T.strip mVal of\n'
                                             '    Just txt | T.null txt -> Nothing\n'
                                             '    other                 -> other',
                                             'normalizeOptionalFeedbackText mVal =\n'
                                             '  case fmap T.filter isDigit mVal of\n'
                                             '    Just txt | T.null txt -> Nothing\n'
                                             '    other                 -> other'),
         'unknown text function': ('normalizeOptionalFeedbackText mVal =\n'
                                   '  case fmap T.strip mVal of\n'
                                   '    Just txt | T.null txt -> Nothing\n'
                                   '    other                 -> other',
                                   'normalizeOptionalFeedbackText mVal =\n'
                                   '  case fmap T.toTitle mVal of\n'
                                   '    Just txt | T.null txt -> Nothing\n'
                                   '    other                 -> other')}),
    'serverlivesessionslivesessionmusicianpartynotes': (
        {'T.take 1 in place of T.strip': ('liveSessionMusicianPartyNotes rawInstrument =\n'
                                          '  case T.strip <$> rawInstrument of\n'
                                          '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                          '    _ -> Nothing',
                                          'liveSessionMusicianPartyNotes rawInstrument =\n'
                                          '  case T.take 1 <$> rawInstrument of\n'
                                          '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                          '    _ -> Nothing',
                                          'present-when')},
        {'text built from kept characters': ('liveSessionMusicianPartyNotes rawInstrument =\n'
                                             '  case T.strip <$> rawInstrument of\n'
                                             '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                             '    _ -> Nothing',
                                             'liveSessionMusicianPartyNotes rawInstrument =\n'
                                             '  case T.filter isDigit <$> rawInstrument of\n'
                                             '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                             '    _ -> Nothing'),
         'unknown text function': ('liveSessionMusicianPartyNotes rawInstrument =\n'
                                   '  case T.strip <$> rawInstrument of\n'
                                   '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                   '    _ -> Nothing',
                                   'liveSessionMusicianPartyNotes rawInstrument =\n'
                                   '  case T.toTitle <$> rawInstrument of\n'
                                   '    Just instrument | not (T.null instrument) -> Just instrument\n'
                                   '    _ -> Nothing')}),
    'servermerchnonblank': (
        {'T.take 1 in place of T.strip': ('nonBlank raw = let trimmed = T.strip raw in if T.null trimmed then Nothing else Just trimmed',
                                          'nonBlank raw = let trimmed = T.take 1 raw in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonBlank raw = let trimmed = T.strip raw in if T.null trimmed then Nothing else Just trimmed',
                                             'nonBlank raw = let trimmed = T.filter isDigit raw in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonBlank raw = let trimmed = T.strip raw in if T.null trimmed then Nothing else Just trimmed',
                                   'nonBlank raw = let trimmed = T.toTitle raw in if T.null trimmed then Nothing else Just trimmed')}),
    'serverproposalscanonicaltemplatekey': (
        {'T.take 1 in place of T.strip': ('canonicalTemplateKey = T.toLower . T.strip', 'canonicalTemplateKey = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('canonicalTemplateKey = T.toLower . T.strip', 'canonicalTemplateKey = T.filter isDigit . T.strip'),
         'unknown text function': ('canonicalTemplateKey = T.toLower . T.strip', 'canonicalTemplateKey = T.toTitle . T.strip')}),
    'serverproposalsnormalizeproposalstatus': (
        {'"sentx" in place of "sent"': ('normalizeProposalStatus rawStatus =\n'
                                        '  case T.toLower (T.strip rawStatus) of\n'
                                        '    "draft" -> Just "draft"\n'
                                        '    "sent" -> Just "sent"\n'
                                        '    _ -> Nothing',
                                        'normalizeProposalStatus rawStatus =\n'
                                        '  case T.toLower (T.strip rawStatus) of\n'
                                        '    "draft" -> Just "draft"\n'
                                        '    "sentx" -> Just "sent"\n'
                                        '    _ -> Nothing',
                                        'case-2')},
        {'text built by an unknown function': ('normalizeProposalStatus rawStatus =\n'
                                               '  case T.toLower (T.strip rawStatus) of\n'
                                               '    "draft" -> Just "draft"\n'
                                               '    "sent" -> Just "sent"\n'
                                               '    _ -> Nothing',
                                               'normalizeProposalStatus rawStatus =\n'
                                               '  case T.toLower (T.strip rawStatus) of\n'
                                               '    (T.center 9 \'x\' "draft") -> Just "draft"\n'
                                               '    "sent" -> Just "sent"\n'
                                               '    _ -> Nothing'),
         'unknown text function': ('normalizeProposalStatus rawStatus =\n'
                                   '  case T.toLower (T.strip rawStatus) of\n'
                                   '    "draft" -> Just "draft"\n'
                                   '    "sent" -> Just "sent"\n'
                                   '    _ -> Nothing',
                                   'normalizeProposalStatus rawStatus =\n'
                                   '  case T.toLower (T.strip rawStatus) of\n'
                                   '    (T.reverse "draft") -> Just "draft"\n'
                                   '    "sent" -> Just "sent"\n'
                                   '    _ -> Nothing')}),
    'serverproposalsnormalizetext': (
        {'T.take 1 in place of T.strip': ('normalizeText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'normalizeText raw =\n  let trimmed = T.take 1 raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('normalizeText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'normalizeText raw =\n  let trimmed = T.filter isDigit raw\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('normalizeText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'normalizeText raw =\n  let trimmed = T.toTitle raw\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'serverradiofacetcounts': (
        {'") facet),\'[]\'::jsonb)x" in place of ") facet),\'[]\'::jsonb)"': ('facetCounts query =\n'
                                                                              '  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY '
                                                                              'total DESC,id) FROM ("\n'
                                                                              '  <> query <> ") facet),\'[]\'::jsonb)"',
                                                                              'facetCounts query =\n'
                                                                              '  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY '
                                                                              'total DESC,id) FROM ("\n'
                                                                              '  <> query <> ") facet),\'[]\'::jsonb)x"',
                                                                              'every-text')},
        {'text built by an unknown function': ('facetCounts query =\n'
                                               '  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM ("\n'
                                               '  <> query <> ") facet),\'[]\'::jsonb)"',
                                               'facetCounts query =\n'
                                               '  (T.center 9 \'x\' "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) '
                                               'FROM (")\n'
                                               '  <> query <> ") facet),\'[]\'::jsonb)"'),
         'unknown text function': ('facetCounts query =\n'
                                   '  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM ("\n'
                                   '  <> query <> ") facet),\'[]\'::jsonb)"',
                                   'facetCounts query =\n'
                                   '  (T.reverse "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM (")\n'
                                   '  <> query <> ") facet),\'[]\'::jsonb)"')}),
    'serverreviewsmarketplacelistingpublicclause': (
        {'"JOIN marketplace_sale_fulfillment_event delivered x" in place of "JOIN marketplace_sale_fulfillment_event delivered "': ('marketplaceListingPublicClause '
                                                                                                                                    'listing =\n'
                                                                                                                                    '  listing <> ".active OR EXISTS '
                                                                                                                                    '(SELECT 1 FROM '
                                                                                                                                    'marketplace_order_item '
                                                                                                                                    'public_item " <>\n'
                                                                                                                                    '  "JOIN '
                                                                                                                                    'marketplace_sale_fulfillment_event '
                                                                                                                                    'delivered " <>\n'
                                                                                                                                    '  "ON '
                                                                                                                                    'delivered.order_id=public_item.order_id '
                                                                                                                                    'AND '
                                                                                                                                    "delivered.to_status='delivered' "
                                                                                                                                    '" <>\n'
                                                                                                                                    '  "WHERE public_item.listing_id=" '
                                                                                                                                    '<> listing <> ".id " <>\n'
                                                                                                                                    '  "AND delivered.created_at=" <> '
                                                                                                                                    'listing <> ".updated_at)"',
                                                                                                                                    'marketplaceListingPublicClause '
                                                                                                                                    'listing =\n'
                                                                                                                                    '  listing <> ".active OR EXISTS '
                                                                                                                                    '(SELECT 1 FROM '
                                                                                                                                    'marketplace_order_item '
                                                                                                                                    'public_item " <>\n'
                                                                                                                                    '  "JOIN '
                                                                                                                                    'marketplace_sale_fulfillment_event '
                                                                                                                                    'delivered x" <>\n'
                                                                                                                                    '  "ON '
                                                                                                                                    'delivered.order_id=public_item.order_id '
                                                                                                                                    'AND '
                                                                                                                                    "delivered.to_status='delivered' "
                                                                                                                                    '" <>\n'
                                                                                                                                    '  "WHERE public_item.listing_id=" '
                                                                                                                                    '<> listing <> ".id " <>\n'
                                                                                                                                    '  "AND delivered.created_at=" <> '
                                                                                                                                    'listing <> ".updated_at)"',
                                                                                                                                    'every-text')},
        {'text built by an unknown function': ('marketplaceListingPublicClause listing =\n'
                                               '  listing <> ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item " <>\n'
                                               '  "JOIN marketplace_sale_fulfillment_event delivered " <>\n'
                                               '  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n'
                                               '  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n'
                                               '  "AND delivered.created_at=" <> listing <> ".updated_at)"',
                                               'marketplaceListingPublicClause listing =\n'
                                               '  listing <> (T.center 9 \'x\' ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item ") <>\n'
                                               '  "JOIN marketplace_sale_fulfillment_event delivered " <>\n'
                                               '  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n'
                                               '  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n'
                                               '  "AND delivered.created_at=" <> listing <> ".updated_at)"'),
         'unknown text function': ('marketplaceListingPublicClause listing =\n'
                                   '  listing <> ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item " <>\n'
                                   '  "JOIN marketplace_sale_fulfillment_event delivered " <>\n'
                                   '  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n'
                                   '  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n'
                                   '  "AND delivered.created_at=" <> listing <> ".updated_at)"',
                                   'marketplaceListingPublicClause listing =\n'
                                   '  listing <> (T.reverse ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item ") <>\n'
                                   '  "JOIN marketplace_sale_fulfillment_event delivered " <>\n'
                                   '  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n'
                                   '  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n'
                                   '  "AND delivered.created_at=" <> listing <> ".updated_at)"')}),
    'serversocialsyncbuildsummary': (
        {'T.drop 1 in place of T.strip': ('buildSummary Nothing = Nothing\n'
                                          'buildSummary (Just txt) =\n'
                                          '  let trimmed = T.strip txt\n'
                                          '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                          'buildSummary Nothing = Nothing\n'
                                          'buildSummary (Just txt) =\n'
                                          '  let trimmed = T.drop 1 txt\n'
                                          '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                          'present-when')},
        {'text built from kept characters': ('buildSummary Nothing = Nothing\n'
                                             'buildSummary (Just txt) =\n'
                                             '  let trimmed = T.strip txt\n'
                                             '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                             'buildSummary Nothing = Nothing\n'
                                             'buildSummary (Just txt) =\n'
                                             '  let trimmed = T.filter isDigit txt\n'
                                             '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)'),
         'unknown text function': ('buildSummary Nothing = Nothing\n'
                                   'buildSummary (Just txt) =\n'
                                   '  let trimmed = T.strip txt\n'
                                   '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)',
                                   'buildSummary Nothing = Nothing\n'
                                   'buildSummary (Just txt) =\n'
                                   '  let trimmed = T.toTitle txt\n'
                                   '  in if T.null trimmed then Nothing else Just (T.take 180 trimmed)')}),
    'serversocialsyncnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText t =\n  let trimmed = T.strip t\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText t =\n  let trimmed = T.take 1 t\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText t =\n  let trimmed = T.strip t\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText t =\n  let trimmed = T.filter isDigit t\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText t =\n  let trimmed = T.strip t\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText t =\n  let trimmed = T.toTitle t\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'serversocialsyncnormalizeplatform': (
        {'T.take 1 in place of T.strip': ('normalizePlatform = T.toLower . T.strip', 'normalizePlatform = T.toLower . T.take 1', 'dropped-characters')},
        {'text built from kept characters': ('normalizePlatform = T.toLower . T.strip', 'normalizePlatform = T.filter isDigit . T.strip'),
         'unknown text function': ('normalizePlatform = T.toLower . T.strip', 'normalizePlatform = T.toTitle . T.strip')}),
    'serviceseventdiscoverypublicationisdraftsourcestatus': (
        {'another text added': ('isDraftSourceStatus rawStatus =\n'
                                '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                '   in T.isPrefixOf "draft:" normalized\n'
                                '        || T.isPrefixOf "materialization_draft:" normalized',
                                'isDraftSourceStatus rawStatus = (\n'
                                '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                '   in T.isPrefixOf "draft:" normalized\n'
                                '        || T.isPrefixOf "materialization_draft:" normalized\n'
                                '  ) || rawStatus == "a"',
                                'length-range')},
        {'text built from kept characters': ('isDraftSourceStatus rawStatus =\n'
                                             '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                             '   in T.isPrefixOf "draft:" normalized\n'
                                             '        || T.isPrefixOf "materialization_draft:" normalized',
                                             'isDraftSourceStatus rawStatus = (\n'
                                             '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                             '   in T.isPrefixOf "draft:" normalized\n'
                                             '        || T.isPrefixOf "materialization_draft:" normalized\n'
                                             '  ) || T.null (T.filter isDigit rawStatus)'),
         'unknown text function': ('isDraftSourceStatus rawStatus =\n'
                                   '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                   '   in T.isPrefixOf "draft:" normalized\n'
                                   '        || T.isPrefixOf "materialization_draft:" normalized',
                                   'isDraftSourceStatus rawStatus = (\n'
                                   '  let normalized = T.toCaseFold (T.strip rawStatus)\n'
                                   '   in T.isPrefixOf "draft:" normalized\n'
                                   '        || T.isPrefixOf "materialization_draft:" normalized\n'
                                   '  ) || T.null (T.toTitle rawStatus)')}),
    'serviceseventlogisticsroutesgoogletravelmode': (
        {'"WALKx" in place of "WALK"': ('googleTravelMode rawMode =\n'
                                        '    case T.toCaseFold (T.strip rawMode) of\n'
                                        '        "walk" -> "WALK"\n'
                                        '        "bicycle" -> "BICYCLE"\n'
                                        '        "two_wheeler" -> "TWO_WHEELER"\n'
                                        '        "transit" -> "TRANSIT"\n'
                                        '        _ -> "DRIVE"',
                                        'googleTravelMode rawMode =\n'
                                        '    case T.toCaseFold (T.strip rawMode) of\n'
                                        '        "walk" -> "WALKx"\n'
                                        '        "bicycle" -> "BICYCLE"\n'
                                        '        "two_wheeler" -> "TWO_WHEELER"\n'
                                        '        "transit" -> "TRANSIT"\n'
                                        '        _ -> "DRIVE"',
                                        'case-1')},
        {'text built by an unknown function': ('googleTravelMode rawMode =\n'
                                               '    case T.toCaseFold (T.strip rawMode) of\n'
                                               '        "walk" -> "WALK"\n'
                                               '        "bicycle" -> "BICYCLE"\n'
                                               '        "two_wheeler" -> "TWO_WHEELER"\n'
                                               '        "transit" -> "TRANSIT"\n'
                                               '        _ -> "DRIVE"',
                                               'googleTravelMode rawMode =\n'
                                               '    case T.toCaseFold (T.strip rawMode) of\n'
                                               '        (T.center 9 \'x\' "walk") -> "WALK"\n'
                                               '        "bicycle" -> "BICYCLE"\n'
                                               '        "two_wheeler" -> "TWO_WHEELER"\n'
                                               '        "transit" -> "TRANSIT"\n'
                                               '        _ -> "DRIVE"'),
         'unknown text function': ('googleTravelMode rawMode =\n'
                                   '    case T.toCaseFold (T.strip rawMode) of\n'
                                   '        "walk" -> "WALK"\n'
                                   '        "bicycle" -> "BICYCLE"\n'
                                   '        "two_wheeler" -> "TWO_WHEELER"\n'
                                   '        "transit" -> "TRANSIT"\n'
                                   '        _ -> "DRIVE"',
                                   'googleTravelMode rawMode =\n'
                                   '    case T.toCaseFold (T.strip rawMode) of\n'
                                   '        (T.reverse "walk") -> "WALK"\n'
                                   '        "bicycle" -> "BICYCLE"\n'
                                   '        "two_wheeler" -> "TWO_WHEELER"\n'
                                   '        "transit" -> "TRANSIT"\n'
                                   '        _ -> "DRIVE"')}),
    'servicesfacebookmessagingnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText raw =\n  let trimmed = T.take 1 raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText raw =\n  let trimmed = T.filter isDigit raw\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText raw =\n  let trimmed = T.toTitle raw\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'servicesinstagrammessagingnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText raw =\n  let trimmed = T.take 1 raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText raw =\n  let trimmed = T.filter isDigit raw\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText raw =\n  let trimmed = T.toTitle raw\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'servicesllmchatnonemptytext': (
        {'T.take 1 in place of T.strip': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'nonEmptyText txt =\n  let trimmed = T.take 1 txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                             'nonEmptyText txt =\n  let trimmed = T.filter isDigit txt\n  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('nonEmptyText txt =\n  let trimmed = T.strip txt\n  in if T.null trimmed then Nothing else Just trimmed',
                                   'nonEmptyText txt =\n  let trimmed = T.toTitle txt\n  in if T.null trimmed then Nothing else Just trimmed')}),
    'trialsservernormalizeclasssessionstatusfilter': (
        {'"por-confirmarx" in place of "por-confirmar"': ('normalizeClassSessionStatusFilter rawStatus =\n'
                                                          '  case T.toLower (T.strip rawStatus) of\n'
                                                          '    "programada" -> Just "programada"\n'
                                                          '    "por-confirmar" -> Just "por-confirmar"\n'
                                                          '    "realizada" -> Just "realizada"\n'
                                                          '    "cancelada" -> Just "cancelada"\n'
                                                          '    _ -> Nothing',
                                                          'normalizeClassSessionStatusFilter rawStatus =\n'
                                                          '  case T.toLower (T.strip rawStatus) of\n'
                                                          '    "programada" -> Just "programada"\n'
                                                          '    "por-confirmarx" -> Just "por-confirmar"\n'
                                                          '    "realizada" -> Just "realizada"\n'
                                                          '    "cancelada" -> Just "cancelada"\n'
                                                          '    _ -> Nothing',
                                                          'case-2')},
        {'text built by an unknown function': ('normalizeClassSessionStatusFilter rawStatus =\n'
                                               '  case T.toLower (T.strip rawStatus) of\n'
                                               '    "programada" -> Just "programada"\n'
                                               '    "por-confirmar" -> Just "por-confirmar"\n'
                                               '    "realizada" -> Just "realizada"\n'
                                               '    "cancelada" -> Just "cancelada"\n'
                                               '    _ -> Nothing',
                                               'normalizeClassSessionStatusFilter rawStatus =\n'
                                               '  case T.toLower (T.strip rawStatus) of\n'
                                               '    (T.center 9 \'x\' "programada") -> Just "programada"\n'
                                               '    "por-confirmar" -> Just "por-confirmar"\n'
                                               '    "realizada" -> Just "realizada"\n'
                                               '    "cancelada" -> Just "cancelada"\n'
                                               '    _ -> Nothing'),
         'unknown text function': ('normalizeClassSessionStatusFilter rawStatus =\n'
                                   '  case T.toLower (T.strip rawStatus) of\n'
                                   '    "programada" -> Just "programada"\n'
                                   '    "por-confirmar" -> Just "por-confirmar"\n'
                                   '    "realizada" -> Just "realizada"\n'
                                   '    "cancelada" -> Just "cancelada"\n'
                                   '    _ -> Nothing',
                                   'normalizeClassSessionStatusFilter rawStatus =\n'
                                   '  case T.toLower (T.strip rawStatus) of\n'
                                   '    (T.reverse "programada") -> Just "programada"\n'
                                   '    "por-confirmar" -> Just "por-confirmar"\n'
                                   '    "realizada" -> Just "realizada"\n'
                                   '    "cancelada" -> Just "cancelada"\n'
                                   '    _ -> Nothing')}),
    'useractivitycleandisplayname': (
        {'T.take 1 in place of T.strip': ('cleanDisplayName raw =\n  let cleaned = T.strip raw\n  in if T.null cleaned then Nothing else Just cleaned',
                                          'cleanDisplayName raw =\n  let cleaned = T.take 1 raw\n  in if T.null cleaned then Nothing else Just cleaned',
                                          'present-when')},
        {'text built from kept characters': ('cleanDisplayName raw =\n  let cleaned = T.strip raw\n  in if T.null cleaned then Nothing else Just cleaned',
                                             'cleanDisplayName raw =\n  let cleaned = T.filter isDigit raw\n  in if T.null cleaned then Nothing else Just cleaned'),
         'unknown text function': ('cleanDisplayName raw =\n  let cleaned = T.strip raw\n  in if T.null cleaned then Nothing else Just cleaned',
                                   'cleanDisplayName raw =\n  let cleaned = T.toTitle raw\n  in if T.null cleaned then Nothing else Just cleaned')}),
    'whatsapphistorycleanmaybetext': (
        {'T.take 1 in place of T.strip': ('cleanMaybeText Nothing = Nothing\n'
                                          'cleanMaybeText (Just raw) =\n'
                                          '  let trimmed = T.strip raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'cleanMaybeText Nothing = Nothing\n'
                                          'cleanMaybeText (Just raw) =\n'
                                          '  let trimmed = T.take 1 raw\n'
                                          '  in if T.null trimmed then Nothing else Just trimmed',
                                          'present-when')},
        {'text built from kept characters': ('cleanMaybeText Nothing = Nothing\n'
                                             'cleanMaybeText (Just raw) =\n'
                                             '  let trimmed = T.strip raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed',
                                             'cleanMaybeText Nothing = Nothing\n'
                                             'cleanMaybeText (Just raw) =\n'
                                             '  let trimmed = T.filter isDigit raw\n'
                                             '  in if T.null trimmed then Nothing else Just trimmed'),
         'unknown text function': ('cleanMaybeText Nothing = Nothing\n'
                                   'cleanMaybeText (Just raw) =\n'
                                   '  let trimmed = T.strip raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed',
                                   'cleanMaybeText Nothing = Nothing\n'
                                   'cleanMaybeText (Just raw) =\n'
                                   '  let trimmed = T.toTitle raw\n'
                                   '  in if T.null trimmed then Nothing else Just trimmed')}),
    'whatsapphistoryiswhatsapptemplateplaceholder': (
        {'another text added': ('isWhatsAppTemplatePlaceholder rawBody =\n'
                                '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                '  where\n'
                                '    body = T.strip rawBody',
                                'isWhatsAppTemplatePlaceholder rawBody = (\n'
                                '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                '  ) || rawBody == "##[template "\n'
                                '  where\n'
                                '    body = T.strip rawBody',
                                'fixed-part')},
        {'text built from kept characters': ('isWhatsAppTemplatePlaceholder rawBody =\n'
                                             '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                             '  where\n'
                                             '    body = T.strip rawBody',
                                             'isWhatsAppTemplatePlaceholder rawBody = (\n'
                                             '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                             '  ) || T.null (T.filter isDigit rawBody)\n'
                                             '  where\n'
                                             '    body = T.strip rawBody'),
         'unknown text function': ('isWhatsAppTemplatePlaceholder rawBody =\n'
                                   '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                   '  where\n'
                                   '    body = T.strip rawBody',
                                   'isWhatsAppTemplatePlaceholder rawBody = (\n'
                                   '  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n'
                                   '  ) || T.null (T.toTitle rawBody)\n'
                                   '  where\n'
                                   '    body = T.strip rawBody')}),
    'authmodulename': (
        {'"Packagesx" in place of "Packages"': ('moduleName ModuleCRM        = "CRM"\n'
                                                'moduleName ModuleScheduling = "Scheduling"\n'
                                                'moduleName ModulePackages   = "Packages"\n'
                                                'moduleName ModuleInvoicing  = "Invoicing"\n'
                                                'moduleName ModuleAdmin      = "Admin"\n'
                                                'moduleName ModuleInternships = "Internships"\n'
                                                'moduleName ModuleOps        = "Ops"\n'
                                                'moduleName ModuleCatalog    = "Catalog"',
                                                'moduleName ModuleCRM        = "CRM"\n'
                                                'moduleName ModuleScheduling = "Scheduling"\n'
                                                'moduleName ModulePackages   = "Packagesx"\n'
                                                'moduleName ModuleInvoicing  = "Invoicing"\n'
                                                'moduleName ModuleAdmin      = "Admin"\n'
                                                'moduleName ModuleInternships = "Internships"\n'
                                                'moduleName ModuleOps        = "Ops"\n'
                                                'moduleName ModuleCatalog    = "Catalog"',
                                                'value-3')},
        {'result built by an unknown operator': ('moduleName ModuleCRM        = "CRM"\n'
                                                 'moduleName ModuleScheduling = "Scheduling"\n'
                                                 'moduleName ModulePackages   = "Packages"\n'
                                                 'moduleName ModuleInvoicing  = "Invoicing"\n'
                                                 'moduleName ModuleAdmin      = "Admin"\n'
                                                 'moduleName ModuleInternships = "Internships"\n'
                                                 'moduleName ModuleOps        = "Ops"\n'
                                                 'moduleName ModuleCatalog    = "Catalog"',
                                                 'moduleName ModuleCRM        = "CRM" <+> "CRM"\n'
                                                 'moduleName ModuleScheduling = "Scheduling"\n'
                                                 'moduleName ModulePackages   = "Packages"\n'
                                                 'moduleName ModuleInvoicing  = "Invoicing"\n'
                                                 'moduleName ModuleAdmin      = "Admin"\n'
                                                 'moduleName ModuleInternships = "Internships"\n'
                                                 'moduleName ModuleOps        = "Ops"\n'
                                                 'moduleName ModuleCatalog    = "Catalog"'),
         'unknown function in a result': ('moduleName ModuleCRM        = "CRM"\n'
                                          'moduleName ModuleScheduling = "Scheduling"\n'
                                          'moduleName ModulePackages   = "Packages"\n'
                                          'moduleName ModuleInvoicing  = "Invoicing"\n'
                                          'moduleName ModuleAdmin      = "Admin"\n'
                                          'moduleName ModuleInternships = "Internships"\n'
                                          'moduleName ModuleOps        = "Ops"\n'
                                          'moduleName ModuleCatalog    = "Catalog"',
                                          'moduleName ModuleCRM        = unknownResult "CRM"\n'
                                          'moduleName ModuleScheduling = "Scheduling"\n'
                                          'moduleName ModulePackages   = "Packages"\n'
                                          'moduleName ModuleInvoicing  = "Invoicing"\n'
                                          'moduleName ModuleAdmin      = "Admin"\n'
                                          'moduleName ModuleInternships = "Internships"\n'
                                          'moduleName ModuleOps        = "Ops"\n'
                                          'moduleName ModuleCatalog    = "Catalog"')}),
    'authmoduleregistrycode': (
        {'"packagesx" in place of "packages"': ('moduleRegistryCode moduleTag = case moduleTag of\n'
                                                '  ModuleCRM -> "crm"\n'
                                                '  ModuleScheduling -> "scheduling"\n'
                                                '  ModulePackages -> "packages"\n'
                                                '  ModuleInvoicing -> "invoicing"\n'
                                                '  ModuleAdmin -> "admin"\n'
                                                '  ModuleInternships -> "internships"\n'
                                                '  ModuleOps -> "ops"\n'
                                                '  ModuleCatalog -> "catalog"',
                                                'moduleRegistryCode moduleTag = case moduleTag of\n'
                                                '  ModuleCRM -> "crm"\n'
                                                '  ModuleScheduling -> "scheduling"\n'
                                                '  ModulePackages -> "packagesx"\n'
                                                '  ModuleInvoicing -> "invoicing"\n'
                                                '  ModuleAdmin -> "admin"\n'
                                                '  ModuleInternships -> "internships"\n'
                                                '  ModuleOps -> "ops"\n'
                                                '  ModuleCatalog -> "catalog"',
                                                'value-3')},
        {'result built by an unknown operator': ('moduleRegistryCode moduleTag = case moduleTag of\n'
                                                 '  ModuleCRM -> "crm"\n'
                                                 '  ModuleScheduling -> "scheduling"\n'
                                                 '  ModulePackages -> "packages"\n'
                                                 '  ModuleInvoicing -> "invoicing"\n'
                                                 '  ModuleAdmin -> "admin"\n'
                                                 '  ModuleInternships -> "internships"\n'
                                                 '  ModuleOps -> "ops"\n'
                                                 '  ModuleCatalog -> "catalog"',
                                                 'moduleRegistryCode moduleTag = case moduleTag of <+> case moduleTag of\n'
                                                 '  ModuleCRM -> "crm"\n'
                                                 '  ModuleScheduling -> "scheduling"\n'
                                                 '  ModulePackages -> "packages"\n'
                                                 '  ModuleInvoicing -> "invoicing"\n'
                                                 '  ModuleAdmin -> "admin"\n'
                                                 '  ModuleInternships -> "internships"\n'
                                                 '  ModuleOps -> "ops"\n'
                                                 '  ModuleCatalog -> "catalog"'),
         'unknown function in a result': ('moduleRegistryCode moduleTag = case moduleTag of\n'
                                          '  ModuleCRM -> "crm"\n'
                                          '  ModuleScheduling -> "scheduling"\n'
                                          '  ModulePackages -> "packages"\n'
                                          '  ModuleInvoicing -> "invoicing"\n'
                                          '  ModuleAdmin -> "admin"\n'
                                          '  ModuleInternships -> "internships"\n'
                                          '  ModuleOps -> "ops"\n'
                                          '  ModuleCatalog -> "catalog"',
                                          'moduleRegistryCode moduleTag = unknownResult case moduleTag of\n'
                                          '  ModuleCRM -> "crm"\n'
                                          '  ModuleScheduling -> "scheduling"\n'
                                          '  ModulePackages -> "packages"\n'
                                          '  ModuleInvoicing -> "invoicing"\n'
                                          '  ModuleAdmin -> "admin"\n'
                                          '  ModuleInternships -> "internships"\n'
                                          '  ModuleOps -> "ops"\n'
                                          '  ModuleCatalog -> "catalog"')}),
    'auththrottleauththrottlescopetext': (
        {'"password-resetx" in place of "password-reset"': ('authThrottleScopeText ThrottleLoginFailure = "login-failure"\n'
                                                            'authThrottleScopeText ThrottleSignup = "signup"\n'
                                                            'authThrottleScopeText ThrottlePasswordReset = "password-reset"',
                                                            'authThrottleScopeText ThrottleLoginFailure = "login-failure"\n'
                                                            'authThrottleScopeText ThrottleSignup = "signup"\n'
                                                            'authThrottleScopeText ThrottlePasswordReset = "password-resetx"',
                                                            'value-3')},
        {'result built by an unknown operator': ('authThrottleScopeText ThrottleLoginFailure = "login-failure"\n'
                                                 'authThrottleScopeText ThrottleSignup = "signup"\n'
                                                 'authThrottleScopeText ThrottlePasswordReset = "password-reset"',
                                                 'authThrottleScopeText ThrottleLoginFailure = "login-failure" <+> "login-failure"\n'
                                                 'authThrottleScopeText ThrottleSignup = "signup"\n'
                                                 'authThrottleScopeText ThrottlePasswordReset = "password-reset"'),
         'unknown function in a result': ('authThrottleScopeText ThrottleLoginFailure = "login-failure"\n'
                                          'authThrottleScopeText ThrottleSignup = "signup"\n'
                                          'authThrottleScopeText ThrottlePasswordReset = "password-reset"',
                                          'authThrottleScopeText ThrottleLoginFailure = unknownResult "login-failure"\n'
                                          'authThrottleScopeText ThrottleSignup = "signup"\n'
                                          'authThrottleScopeText ThrottlePasswordReset = "password-reset"')}),
    'commercecheckoutstorecheckoutenvironmenttext': (
        {'"andbox" in place of "sandbox"': ('checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
                                            'checkoutEnvironmentText CheckoutSandbox = "andbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
                                            'value-1')},
        {'result built by an unknown operator': ('checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
                                                 'checkoutEnvironmentText CheckoutSandbox = "sandbox" <+> "sandbox"\n'
                                                 'checkoutEnvironmentText CheckoutProduction = "production"'),
         'unknown function in a result': ('checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
                                          'checkoutEnvironmentText CheckoutSandbox = unknownResult "sandbox"\n'
                                          'checkoutEnvironmentText CheckoutProduction = "production"')}),
    'commercecheckoutstorepaymentattemptstagetext': (
        {'"processingx" in place of "processing"': ('paymentAttemptStageText stage = case stage of\n'
                                                    '  AttemptCreated -> "created"\n'
                                                    '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                                    '  AttemptProcessing -> "processing"\n'
                                                    '  AttemptSucceeded -> "succeeded"\n'
                                                    '  AttemptFailed -> "failed"\n'
                                                    '  AttemptRequiresReview -> "requires_review"',
                                                    'paymentAttemptStageText stage = case stage of\n'
                                                    '  AttemptCreated -> "created"\n'
                                                    '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                                    '  AttemptProcessing -> "processingx"\n'
                                                    '  AttemptSucceeded -> "succeeded"\n'
                                                    '  AttemptFailed -> "failed"\n'
                                                    '  AttemptRequiresReview -> "requires_review"',
                                                    'value-3')},
        {'result built by an unknown operator': ('paymentAttemptStageText stage = case stage of\n'
                                                 '  AttemptCreated -> "created"\n'
                                                 '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                                 '  AttemptProcessing -> "processing"\n'
                                                 '  AttemptSucceeded -> "succeeded"\n'
                                                 '  AttemptFailed -> "failed"\n'
                                                 '  AttemptRequiresReview -> "requires_review"',
                                                 'paymentAttemptStageText stage = case stage of <+> case stage of\n'
                                                 '  AttemptCreated -> "created"\n'
                                                 '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                                 '  AttemptProcessing -> "processing"\n'
                                                 '  AttemptSucceeded -> "succeeded"\n'
                                                 '  AttemptFailed -> "failed"\n'
                                                 '  AttemptRequiresReview -> "requires_review"'),
         'unknown function in a result': ('paymentAttemptStageText stage = case stage of\n'
                                          '  AttemptCreated -> "created"\n'
                                          '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                          '  AttemptProcessing -> "processing"\n'
                                          '  AttemptSucceeded -> "succeeded"\n'
                                          '  AttemptFailed -> "failed"\n'
                                          '  AttemptRequiresReview -> "requires_review"',
                                          'paymentAttemptStageText stage = unknownResult case stage of\n'
                                          '  AttemptCreated -> "created"\n'
                                          '  AttemptRequiresCustomerAction -> "requires_customer_action"\n'
                                          '  AttemptProcessing -> "processing"\n'
                                          '  AttemptSucceeded -> "succeeded"\n'
                                          '  AttemptFailed -> "failed"\n'
                                          '  AttemptRequiresReview -> "requires_review"')}),
    'commercecheckoutstorepaymentoperationtext': (
        {'"capturex" in place of "capture"': ('paymentOperationText operation = case operation of\n'
                                              '  OperationCreate -> "create"\n'
                                              '  OperationAuthorize -> "authorize"\n'
                                              '  OperationCapture -> "capture"\n'
                                              '  OperationManualVerify -> "manual_verify"',
                                              'paymentOperationText operation = case operation of\n'
                                              '  OperationCreate -> "create"\n'
                                              '  OperationAuthorize -> "authorize"\n'
                                              '  OperationCapture -> "capturex"\n'
                                              '  OperationManualVerify -> "manual_verify"',
                                              'value-3')},
        {'result built by an unknown operator': ('paymentOperationText operation = case operation of\n'
                                                 '  OperationCreate -> "create"\n'
                                                 '  OperationAuthorize -> "authorize"\n'
                                                 '  OperationCapture -> "capture"\n'
                                                 '  OperationManualVerify -> "manual_verify"',
                                                 'paymentOperationText operation = case operation of <+> case operation of\n'
                                                 '  OperationCreate -> "create"\n'
                                                 '  OperationAuthorize -> "authorize"\n'
                                                 '  OperationCapture -> "capture"\n'
                                                 '  OperationManualVerify -> "manual_verify"'),
         'unknown function in a result': ('paymentOperationText operation = case operation of\n'
                                          '  OperationCreate -> "create"\n'
                                          '  OperationAuthorize -> "authorize"\n'
                                          '  OperationCapture -> "capture"\n'
                                          '  OperationManualVerify -> "manual_verify"',
                                          'paymentOperationText operation = unknownResult case operation of\n'
                                          '  OperationCreate -> "create"\n'
                                          '  OperationAuthorize -> "authorize"\n'
                                          '  OperationCapture -> "capture"\n'
                                          '  OperationManualVerify -> "manual_verify"')}),
    'commercecheckoutstorepaymentprovidertext': (
        {'"placetopayx" in place of "placetopay"': ('paymentProviderText provider = case provider of\n'
                                                    '  ProviderDatafast -> "datafast"\n'
                                                    '  ProviderPayPal -> "paypal"\n'
                                                    '  ProviderPlaceToPay -> "placetopay"\n'
                                                    '  ProviderPayPhone -> "payphone"\n'
                                                    '  ProviderStripe -> "stripe"\n'
                                                    '  ProviderBankTransfer -> "bank_transfer"\n'
                                                    '  ProviderCash -> "cash"\n'
                                                    '  ProviderPos -> "pos"\n'
                                                    '  ProviderCardano -> "cardano"',
                                                    'paymentProviderText provider = case provider of\n'
                                                    '  ProviderDatafast -> "datafast"\n'
                                                    '  ProviderPayPal -> "paypal"\n'
                                                    '  ProviderPlaceToPay -> "placetopayx"\n'
                                                    '  ProviderPayPhone -> "payphone"\n'
                                                    '  ProviderStripe -> "stripe"\n'
                                                    '  ProviderBankTransfer -> "bank_transfer"\n'
                                                    '  ProviderCash -> "cash"\n'
                                                    '  ProviderPos -> "pos"\n'
                                                    '  ProviderCardano -> "cardano"',
                                                    'value-3')},
        {'result built by an unknown operator': ('paymentProviderText provider = case provider of\n'
                                                 '  ProviderDatafast -> "datafast"\n'
                                                 '  ProviderPayPal -> "paypal"\n'
                                                 '  ProviderPlaceToPay -> "placetopay"\n'
                                                 '  ProviderPayPhone -> "payphone"\n'
                                                 '  ProviderStripe -> "stripe"\n'
                                                 '  ProviderBankTransfer -> "bank_transfer"\n'
                                                 '  ProviderCash -> "cash"\n'
                                                 '  ProviderPos -> "pos"\n'
                                                 '  ProviderCardano -> "cardano"',
                                                 'paymentProviderText provider = case provider of <+> case provider of\n'
                                                 '  ProviderDatafast -> "datafast"\n'
                                                 '  ProviderPayPal -> "paypal"\n'
                                                 '  ProviderPlaceToPay -> "placetopay"\n'
                                                 '  ProviderPayPhone -> "payphone"\n'
                                                 '  ProviderStripe -> "stripe"\n'
                                                 '  ProviderBankTransfer -> "bank_transfer"\n'
                                                 '  ProviderCash -> "cash"\n'
                                                 '  ProviderPos -> "pos"\n'
                                                 '  ProviderCardano -> "cardano"'),
         'unknown function in a result': ('paymentProviderText provider = case provider of\n'
                                          '  ProviderDatafast -> "datafast"\n'
                                          '  ProviderPayPal -> "paypal"\n'
                                          '  ProviderPlaceToPay -> "placetopay"\n'
                                          '  ProviderPayPhone -> "payphone"\n'
                                          '  ProviderStripe -> "stripe"\n'
                                          '  ProviderBankTransfer -> "bank_transfer"\n'
                                          '  ProviderCash -> "cash"\n'
                                          '  ProviderPos -> "pos"\n'
                                          '  ProviderCardano -> "cardano"',
                                          'paymentProviderText provider = unknownResult case provider of\n'
                                          '  ProviderDatafast -> "datafast"\n'
                                          '  ProviderPayPal -> "paypal"\n'
                                          '  ProviderPlaceToPay -> "placetopay"\n'
                                          '  ProviderPayPhone -> "payphone"\n'
                                          '  ProviderStripe -> "stripe"\n'
                                          '  ProviderBankTransfer -> "bank_transfer"\n'
                                          '  ProviderCash -> "cash"\n'
                                          '  ProviderPos -> "pos"\n'
                                          '  ProviderCardano -> "cardano"')}),
    'commercecoursecheckoutcourseenrollmentstatetext': (
        {'"waitlistedx" in place of "waitlisted"': ('courseEnrollmentStateText state = case state of\n'
                                                    '  EnrollmentSeatHeld -> "seat_held"\n'
                                                    '  EnrollmentEnrolled -> "enrolled"\n'
                                                    '  EnrollmentWaitlisted -> "waitlisted"\n'
                                                    '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                                    '  EnrollmentTransferred -> "transferred"\n'
                                                    '  EnrollmentCancelled -> "cancelled"\n'
                                                    '  EnrollmentCompleted -> "completed"\n'
                                                    '  EnrollmentExpired -> "expired"',
                                                    'courseEnrollmentStateText state = case state of\n'
                                                    '  EnrollmentSeatHeld -> "seat_held"\n'
                                                    '  EnrollmentEnrolled -> "enrolled"\n'
                                                    '  EnrollmentWaitlisted -> "waitlistedx"\n'
                                                    '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                                    '  EnrollmentTransferred -> "transferred"\n'
                                                    '  EnrollmentCancelled -> "cancelled"\n'
                                                    '  EnrollmentCompleted -> "completed"\n'
                                                    '  EnrollmentExpired -> "expired"',
                                                    'value-3')},
        {'result built by an unknown operator': ('courseEnrollmentStateText state = case state of\n'
                                                 '  EnrollmentSeatHeld -> "seat_held"\n'
                                                 '  EnrollmentEnrolled -> "enrolled"\n'
                                                 '  EnrollmentWaitlisted -> "waitlisted"\n'
                                                 '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                                 '  EnrollmentTransferred -> "transferred"\n'
                                                 '  EnrollmentCancelled -> "cancelled"\n'
                                                 '  EnrollmentCompleted -> "completed"\n'
                                                 '  EnrollmentExpired -> "expired"',
                                                 'courseEnrollmentStateText state = case state of <+> case state of\n'
                                                 '  EnrollmentSeatHeld -> "seat_held"\n'
                                                 '  EnrollmentEnrolled -> "enrolled"\n'
                                                 '  EnrollmentWaitlisted -> "waitlisted"\n'
                                                 '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                                 '  EnrollmentTransferred -> "transferred"\n'
                                                 '  EnrollmentCancelled -> "cancelled"\n'
                                                 '  EnrollmentCompleted -> "completed"\n'
                                                 '  EnrollmentExpired -> "expired"'),
         'unknown function in a result': ('courseEnrollmentStateText state = case state of\n'
                                          '  EnrollmentSeatHeld -> "seat_held"\n'
                                          '  EnrollmentEnrolled -> "enrolled"\n'
                                          '  EnrollmentWaitlisted -> "waitlisted"\n'
                                          '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                          '  EnrollmentTransferred -> "transferred"\n'
                                          '  EnrollmentCancelled -> "cancelled"\n'
                                          '  EnrollmentCompleted -> "completed"\n'
                                          '  EnrollmentExpired -> "expired"',
                                          'courseEnrollmentStateText state = unknownResult case state of\n'
                                          '  EnrollmentSeatHeld -> "seat_held"\n'
                                          '  EnrollmentEnrolled -> "enrolled"\n'
                                          '  EnrollmentWaitlisted -> "waitlisted"\n'
                                          '  EnrollmentTransferRequested -> "transfer_requested"\n'
                                          '  EnrollmentTransferred -> "transferred"\n'
                                          '  EnrollmentCancelled -> "cancelled"\n'
                                          '  EnrollmentCompleted -> "completed"\n'
                                          '  EnrollmentExpired -> "expired"')}),
    'commercedomoquotesdomoquotestatetext': (
        {'"viewedx" in place of "viewed"': ('domoQuoteStateText state = case state of\n'
                                            '  DomoDraft -> "draft"\n'
                                            '  DomoSent -> "sent"\n'
                                            '  DomoViewed -> "viewed"\n'
                                            '  DomoAccepted -> "accepted"\n'
                                            '  DomoDepositDue -> "deposit_due"\n'
                                            '  DomoDepositPaid -> "deposit_paid"\n'
                                            '  DomoInProgress -> "in_progress"\n'
                                            '  DomoBalanceDue -> "balance_due"\n'
                                            '  DomoCompleted -> "completed"\n'
                                            '  DomoCancelled -> "cancelled"\n'
                                            '  DomoExpired -> "expired"',
                                            'domoQuoteStateText state = case state of\n'
                                            '  DomoDraft -> "draft"\n'
                                            '  DomoSent -> "sent"\n'
                                            '  DomoViewed -> "viewedx"\n'
                                            '  DomoAccepted -> "accepted"\n'
                                            '  DomoDepositDue -> "deposit_due"\n'
                                            '  DomoDepositPaid -> "deposit_paid"\n'
                                            '  DomoInProgress -> "in_progress"\n'
                                            '  DomoBalanceDue -> "balance_due"\n'
                                            '  DomoCompleted -> "completed"\n'
                                            '  DomoCancelled -> "cancelled"\n'
                                            '  DomoExpired -> "expired"',
                                            'value-3')},
        {'result built by an unknown operator': ('domoQuoteStateText state = case state of\n'
                                                 '  DomoDraft -> "draft"\n'
                                                 '  DomoSent -> "sent"\n'
                                                 '  DomoViewed -> "viewed"\n'
                                                 '  DomoAccepted -> "accepted"\n'
                                                 '  DomoDepositDue -> "deposit_due"\n'
                                                 '  DomoDepositPaid -> "deposit_paid"\n'
                                                 '  DomoInProgress -> "in_progress"\n'
                                                 '  DomoBalanceDue -> "balance_due"\n'
                                                 '  DomoCompleted -> "completed"\n'
                                                 '  DomoCancelled -> "cancelled"\n'
                                                 '  DomoExpired -> "expired"',
                                                 'domoQuoteStateText state = case state of <+> case state of\n'
                                                 '  DomoDraft -> "draft"\n'
                                                 '  DomoSent -> "sent"\n'
                                                 '  DomoViewed -> "viewed"\n'
                                                 '  DomoAccepted -> "accepted"\n'
                                                 '  DomoDepositDue -> "deposit_due"\n'
                                                 '  DomoDepositPaid -> "deposit_paid"\n'
                                                 '  DomoInProgress -> "in_progress"\n'
                                                 '  DomoBalanceDue -> "balance_due"\n'
                                                 '  DomoCompleted -> "completed"\n'
                                                 '  DomoCancelled -> "cancelled"\n'
                                                 '  DomoExpired -> "expired"'),
         'unknown function in a result': ('domoQuoteStateText state = case state of\n'
                                          '  DomoDraft -> "draft"\n'
                                          '  DomoSent -> "sent"\n'
                                          '  DomoViewed -> "viewed"\n'
                                          '  DomoAccepted -> "accepted"\n'
                                          '  DomoDepositDue -> "deposit_due"\n'
                                          '  DomoDepositPaid -> "deposit_paid"\n'
                                          '  DomoInProgress -> "in_progress"\n'
                                          '  DomoBalanceDue -> "balance_due"\n'
                                          '  DomoCompleted -> "completed"\n'
                                          '  DomoCancelled -> "cancelled"\n'
                                          '  DomoExpired -> "expired"',
                                          'domoQuoteStateText state = unknownResult case state of\n'
                                          '  DomoDraft -> "draft"\n'
                                          '  DomoSent -> "sent"\n'
                                          '  DomoViewed -> "viewed"\n'
                                          '  DomoAccepted -> "accepted"\n'
                                          '  DomoDepositDue -> "deposit_due"\n'
                                          '  DomoDepositPaid -> "deposit_paid"\n'
                                          '  DomoInProgress -> "in_progress"\n'
                                          '  DomoBalanceDue -> "balance_due"\n'
                                          '  DomoCompleted -> "completed"\n'
                                          '  DomoCancelled -> "cancelled"\n'
                                          '  DomoExpired -> "expired"')}),
    'commerceeventticketsticketfulfillmentstatetext': (
        {'"transfer_requestedx" in place of "transfer_requested"': ('ticketFulfillmentStateText state = case state of\n'
                                                                    '  TicketSeatHeld -> "seat_held"\n'
                                                                    '  TicketIssued -> "issued"\n'
                                                                    '  TicketTransferRequested -> "transfer_requested"\n'
                                                                    '  TicketTransferred -> "transferred"\n'
                                                                    '  TicketCheckedIn -> "checked_in"\n'
                                                                    '  TicketCancelled -> "cancelled"\n'
                                                                    '  TicketRefunded -> "refunded"\n'
                                                                    '  TicketExpired -> "expired"',
                                                                    'ticketFulfillmentStateText state = case state of\n'
                                                                    '  TicketSeatHeld -> "seat_held"\n'
                                                                    '  TicketIssued -> "issued"\n'
                                                                    '  TicketTransferRequested -> "transfer_requestedx"\n'
                                                                    '  TicketTransferred -> "transferred"\n'
                                                                    '  TicketCheckedIn -> "checked_in"\n'
                                                                    '  TicketCancelled -> "cancelled"\n'
                                                                    '  TicketRefunded -> "refunded"\n'
                                                                    '  TicketExpired -> "expired"',
                                                                    'value-3')},
        {'result built by an unknown operator': ('ticketFulfillmentStateText state = case state of\n'
                                                 '  TicketSeatHeld -> "seat_held"\n'
                                                 '  TicketIssued -> "issued"\n'
                                                 '  TicketTransferRequested -> "transfer_requested"\n'
                                                 '  TicketTransferred -> "transferred"\n'
                                                 '  TicketCheckedIn -> "checked_in"\n'
                                                 '  TicketCancelled -> "cancelled"\n'
                                                 '  TicketRefunded -> "refunded"\n'
                                                 '  TicketExpired -> "expired"',
                                                 'ticketFulfillmentStateText state = case state of <+> case state of\n'
                                                 '  TicketSeatHeld -> "seat_held"\n'
                                                 '  TicketIssued -> "issued"\n'
                                                 '  TicketTransferRequested -> "transfer_requested"\n'
                                                 '  TicketTransferred -> "transferred"\n'
                                                 '  TicketCheckedIn -> "checked_in"\n'
                                                 '  TicketCancelled -> "cancelled"\n'
                                                 '  TicketRefunded -> "refunded"\n'
                                                 '  TicketExpired -> "expired"'),
         'unknown function in a result': ('ticketFulfillmentStateText state = case state of\n'
                                          '  TicketSeatHeld -> "seat_held"\n'
                                          '  TicketIssued -> "issued"\n'
                                          '  TicketTransferRequested -> "transfer_requested"\n'
                                          '  TicketTransferred -> "transferred"\n'
                                          '  TicketCheckedIn -> "checked_in"\n'
                                          '  TicketCancelled -> "cancelled"\n'
                                          '  TicketRefunded -> "refunded"\n'
                                          '  TicketExpired -> "expired"',
                                          'ticketFulfillmentStateText state = unknownResult case state of\n'
                                          '  TicketSeatHeld -> "seat_held"\n'
                                          '  TicketIssued -> "issued"\n'
                                          '  TicketTransferRequested -> "transfer_requested"\n'
                                          '  TicketTransferred -> "transferred"\n'
                                          '  TicketCheckedIn -> "checked_in"\n'
                                          '  TicketCancelled -> "cancelled"\n'
                                          '  TicketRefunded -> "refunded"\n'
                                          '  TicketExpired -> "expired"')}),
    'commercemarketplaceoperationsmarketplacecustomerrequestkindtext': (
        {'"rental_cancellationx" in place of "rental_cancellation"': ('marketplaceCustomerRequestKindText requestKind = case requestKind of\n'
                                                                      '  SaleCancellationRequest -> "sale_cancellation"\n'
                                                                      '  SaleReturnRequest -> "sale_return"\n'
                                                                      '  RentalCancellationRequest -> "rental_cancellation"\n'
                                                                      '  RentalExtensionRequest -> "rental_extension"\n'
                                                                      '  RentalDisputeRequest -> "rental_dispute"',
                                                                      'marketplaceCustomerRequestKindText requestKind = case requestKind of\n'
                                                                      '  SaleCancellationRequest -> "sale_cancellation"\n'
                                                                      '  SaleReturnRequest -> "sale_return"\n'
                                                                      '  RentalCancellationRequest -> "rental_cancellationx"\n'
                                                                      '  RentalExtensionRequest -> "rental_extension"\n'
                                                                      '  RentalDisputeRequest -> "rental_dispute"',
                                                                      'value-3')},
        {'result built by an unknown operator': ('marketplaceCustomerRequestKindText requestKind = case requestKind of\n'
                                                 '  SaleCancellationRequest -> "sale_cancellation"\n'
                                                 '  SaleReturnRequest -> "sale_return"\n'
                                                 '  RentalCancellationRequest -> "rental_cancellation"\n'
                                                 '  RentalExtensionRequest -> "rental_extension"\n'
                                                 '  RentalDisputeRequest -> "rental_dispute"',
                                                 'marketplaceCustomerRequestKindText requestKind = case requestKind of <+> case requestKind of\n'
                                                 '  SaleCancellationRequest -> "sale_cancellation"\n'
                                                 '  SaleReturnRequest -> "sale_return"\n'
                                                 '  RentalCancellationRequest -> "rental_cancellation"\n'
                                                 '  RentalExtensionRequest -> "rental_extension"\n'
                                                 '  RentalDisputeRequest -> "rental_dispute"'),
         'unknown function in a result': ('marketplaceCustomerRequestKindText requestKind = case requestKind of\n'
                                          '  SaleCancellationRequest -> "sale_cancellation"\n'
                                          '  SaleReturnRequest -> "sale_return"\n'
                                          '  RentalCancellationRequest -> "rental_cancellation"\n'
                                          '  RentalExtensionRequest -> "rental_extension"\n'
                                          '  RentalDisputeRequest -> "rental_dispute"',
                                          'marketplaceCustomerRequestKindText requestKind = unknownResult case requestKind of\n'
                                          '  SaleCancellationRequest -> "sale_cancellation"\n'
                                          '  SaleReturnRequest -> "sale_return"\n'
                                          '  RentalCancellationRequest -> "rental_cancellation"\n'
                                          '  RentalExtensionRequest -> "rental_extension"\n'
                                          '  RentalDisputeRequest -> "rental_dispute"')}),
    'commercemarketplaceoperationsmarketplacecustomerrequeststatustext': (
        {'"approvedx" in place of "approved"': ('marketplaceCustomerRequestStatusText status = case status of\n'
                                                '  CustomerRequestSubmitted -> "submitted"\n'
                                                '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                                '  CustomerRequestApproved -> "approved"\n'
                                                '  CustomerRequestRejected -> "rejected"',
                                                'marketplaceCustomerRequestStatusText status = case status of\n'
                                                '  CustomerRequestSubmitted -> "submitted"\n'
                                                '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                                '  CustomerRequestApproved -> "approvedx"\n'
                                                '  CustomerRequestRejected -> "rejected"',
                                                'value-3')},
        {'result built by an unknown operator': ('marketplaceCustomerRequestStatusText status = case status of\n'
                                                 '  CustomerRequestSubmitted -> "submitted"\n'
                                                 '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                                 '  CustomerRequestApproved -> "approved"\n'
                                                 '  CustomerRequestRejected -> "rejected"',
                                                 'marketplaceCustomerRequestStatusText status = case status of <+> case status of\n'
                                                 '  CustomerRequestSubmitted -> "submitted"\n'
                                                 '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                                 '  CustomerRequestApproved -> "approved"\n'
                                                 '  CustomerRequestRejected -> "rejected"'),
         'unknown function in a result': ('marketplaceCustomerRequestStatusText status = case status of\n'
                                          '  CustomerRequestSubmitted -> "submitted"\n'
                                          '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                          '  CustomerRequestApproved -> "approved"\n'
                                          '  CustomerRequestRejected -> "rejected"',
                                          'marketplaceCustomerRequestStatusText status = unknownResult case status of\n'
                                          '  CustomerRequestSubmitted -> "submitted"\n'
                                          '  CustomerRequestNeedsQuote -> "needs_quote"\n'
                                          '  CustomerRequestApproved -> "approved"\n'
                                          '  CustomerRequestRejected -> "rejected"')}),
    'commercemarketplaceoperationsmarketplacedepositsettlementmethodtext': (
        {'"posx" in place of "pos"': ('marketplaceDepositSettlementMethodText method = case method of\n'
                                      '  DepositBankTransfer -> "bank_transfer"\n'
                                      '  DepositCash -> "cash"\n'
                                      '  DepositPos -> "pos"\n'
                                      '  DepositForfeiture -> "forfeiture"',
                                      'marketplaceDepositSettlementMethodText method = case method of\n'
                                      '  DepositBankTransfer -> "bank_transfer"\n'
                                      '  DepositCash -> "cash"\n'
                                      '  DepositPos -> "posx"\n'
                                      '  DepositForfeiture -> "forfeiture"',
                                      'value-3')},
        {'result built by an unknown operator': ('marketplaceDepositSettlementMethodText method = case method of\n'
                                                 '  DepositBankTransfer -> "bank_transfer"\n'
                                                 '  DepositCash -> "cash"\n'
                                                 '  DepositPos -> "pos"\n'
                                                 '  DepositForfeiture -> "forfeiture"',
                                                 'marketplaceDepositSettlementMethodText method = case method of <+> case method of\n'
                                                 '  DepositBankTransfer -> "bank_transfer"\n'
                                                 '  DepositCash -> "cash"\n'
                                                 '  DepositPos -> "pos"\n'
                                                 '  DepositForfeiture -> "forfeiture"'),
         'unknown function in a result': ('marketplaceDepositSettlementMethodText method = case method of\n'
                                          '  DepositBankTransfer -> "bank_transfer"\n'
                                          '  DepositCash -> "cash"\n'
                                          '  DepositPos -> "pos"\n'
                                          '  DepositForfeiture -> "forfeiture"',
                                          'marketplaceDepositSettlementMethodText method = unknownResult case method of\n'
                                          '  DepositBankTransfer -> "bank_transfer"\n'
                                          '  DepositCash -> "cash"\n'
                                          '  DepositPos -> "pos"\n'
                                          '  DepositForfeiture -> "forfeiture"')}),
    'commercemarketplacerentalsmarketplacedepositstatetext': (
        {'"inspection_pendingx" in place of "inspection_pending"': ('marketplaceDepositStateText state = case state of\n'
                                                                    '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                                                    '  DepositCollected -> "collected"\n'
                                                                    '  DepositInspectionPending -> "inspection_pending"\n'
                                                                    '  DepositDeductionProposed -> "deduction_proposed"\n'
                                                                    '  DepositRefundDue -> "refund_due"\n'
                                                                    '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                                                    '  DepositRefunded -> "refunded"\n'
                                                                    '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                                                    '  DepositForfeited -> "forfeited"\n'
                                                                    '  DepositDisputed -> "disputed"',
                                                                    'marketplaceDepositStateText state = case state of\n'
                                                                    '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                                                    '  DepositCollected -> "collected"\n'
                                                                    '  DepositInspectionPending -> "inspection_pendingx"\n'
                                                                    '  DepositDeductionProposed -> "deduction_proposed"\n'
                                                                    '  DepositRefundDue -> "refund_due"\n'
                                                                    '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                                                    '  DepositRefunded -> "refunded"\n'
                                                                    '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                                                    '  DepositForfeited -> "forfeited"\n'
                                                                    '  DepositDisputed -> "disputed"',
                                                                    'value-3')},
        {'result built by an unknown operator': ('marketplaceDepositStateText state = case state of\n'
                                                 '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                                 '  DepositCollected -> "collected"\n'
                                                 '  DepositInspectionPending -> "inspection_pending"\n'
                                                 '  DepositDeductionProposed -> "deduction_proposed"\n'
                                                 '  DepositRefundDue -> "refund_due"\n'
                                                 '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                                 '  DepositRefunded -> "refunded"\n'
                                                 '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                                 '  DepositForfeited -> "forfeited"\n'
                                                 '  DepositDisputed -> "disputed"',
                                                 'marketplaceDepositStateText state = case state of <+> case state of\n'
                                                 '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                                 '  DepositCollected -> "collected"\n'
                                                 '  DepositInspectionPending -> "inspection_pending"\n'
                                                 '  DepositDeductionProposed -> "deduction_proposed"\n'
                                                 '  DepositRefundDue -> "refund_due"\n'
                                                 '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                                 '  DepositRefunded -> "refunded"\n'
                                                 '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                                 '  DepositForfeited -> "forfeited"\n'
                                                 '  DepositDisputed -> "disputed"'),
         'unknown function in a result': ('marketplaceDepositStateText state = case state of\n'
                                          '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                          '  DepositCollected -> "collected"\n'
                                          '  DepositInspectionPending -> "inspection_pending"\n'
                                          '  DepositDeductionProposed -> "deduction_proposed"\n'
                                          '  DepositRefundDue -> "refund_due"\n'
                                          '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                          '  DepositRefunded -> "refunded"\n'
                                          '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                          '  DepositForfeited -> "forfeited"\n'
                                          '  DepositDisputed -> "disputed"',
                                          'marketplaceDepositStateText state = unknownResult case state of\n'
                                          '  DepositAwaitingPayment -> "awaiting_payment"\n'
                                          '  DepositCollected -> "collected"\n'
                                          '  DepositInspectionPending -> "inspection_pending"\n'
                                          '  DepositDeductionProposed -> "deduction_proposed"\n'
                                          '  DepositRefundDue -> "refund_due"\n'
                                          '  DepositPartialRefundDue -> "partial_refund_due"\n'
                                          '  DepositRefunded -> "refunded"\n'
                                          '  DepositPartiallyRefunded -> "partially_refunded"\n'
                                          '  DepositForfeited -> "forfeited"\n'
                                          '  DepositDisputed -> "disputed"')}),
    'commercemarketplacerentalsmarketplacerentalstatetext': (
        {'"ready_for_handoffx" in place of "ready_for_handoff"': ('marketplaceRentalStateText state = case state of\n'
                                                                  '  RentalOnHold -> "on_hold"\n'
                                                                  '  RentalConfirmed -> "confirmed"\n'
                                                                  '  RentalReadyForHandoff -> "ready_for_handoff"\n'
                                                                  '  RentalCheckedOut -> "checked_out"\n'
                                                                  '  RentalReturnDue -> "return_due"\n'
                                                                  '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                                                  '  RentalDamageReview -> "damage_review"\n'
                                                                  '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                                                  '  RentalClosed -> "closed"\n'
                                                                  '  RentalCancellationRequested -> "cancellation_requested"\n'
                                                                  '  RentalCancelled -> "cancelled"\n'
                                                                  '  RentalNoShow -> "no_show"\n'
                                                                  '  RentalLost -> "lost"\n'
                                                                  '  RentalDisputed -> "disputed"\n'
                                                                  '  RentalExpired -> "expired"',
                                                                  'marketplaceRentalStateText state = case state of\n'
                                                                  '  RentalOnHold -> "on_hold"\n'
                                                                  '  RentalConfirmed -> "confirmed"\n'
                                                                  '  RentalReadyForHandoff -> "ready_for_handoffx"\n'
                                                                  '  RentalCheckedOut -> "checked_out"\n'
                                                                  '  RentalReturnDue -> "return_due"\n'
                                                                  '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                                                  '  RentalDamageReview -> "damage_review"\n'
                                                                  '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                                                  '  RentalClosed -> "closed"\n'
                                                                  '  RentalCancellationRequested -> "cancellation_requested"\n'
                                                                  '  RentalCancelled -> "cancelled"\n'
                                                                  '  RentalNoShow -> "no_show"\n'
                                                                  '  RentalLost -> "lost"\n'
                                                                  '  RentalDisputed -> "disputed"\n'
                                                                  '  RentalExpired -> "expired"',
                                                                  'value-3')},
        {'result built by an unknown operator': ('marketplaceRentalStateText state = case state of\n'
                                                 '  RentalOnHold -> "on_hold"\n'
                                                 '  RentalConfirmed -> "confirmed"\n'
                                                 '  RentalReadyForHandoff -> "ready_for_handoff"\n'
                                                 '  RentalCheckedOut -> "checked_out"\n'
                                                 '  RentalReturnDue -> "return_due"\n'
                                                 '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                                 '  RentalDamageReview -> "damage_review"\n'
                                                 '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                                 '  RentalClosed -> "closed"\n'
                                                 '  RentalCancellationRequested -> "cancellation_requested"\n'
                                                 '  RentalCancelled -> "cancelled"\n'
                                                 '  RentalNoShow -> "no_show"\n'
                                                 '  RentalLost -> "lost"\n'
                                                 '  RentalDisputed -> "disputed"\n'
                                                 '  RentalExpired -> "expired"',
                                                 'marketplaceRentalStateText state = case state of <+> case state of\n'
                                                 '  RentalOnHold -> "on_hold"\n'
                                                 '  RentalConfirmed -> "confirmed"\n'
                                                 '  RentalReadyForHandoff -> "ready_for_handoff"\n'
                                                 '  RentalCheckedOut -> "checked_out"\n'
                                                 '  RentalReturnDue -> "return_due"\n'
                                                 '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                                 '  RentalDamageReview -> "damage_review"\n'
                                                 '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                                 '  RentalClosed -> "closed"\n'
                                                 '  RentalCancellationRequested -> "cancellation_requested"\n'
                                                 '  RentalCancelled -> "cancelled"\n'
                                                 '  RentalNoShow -> "no_show"\n'
                                                 '  RentalLost -> "lost"\n'
                                                 '  RentalDisputed -> "disputed"\n'
                                                 '  RentalExpired -> "expired"'),
         'unknown function in a result': ('marketplaceRentalStateText state = case state of\n'
                                          '  RentalOnHold -> "on_hold"\n'
                                          '  RentalConfirmed -> "confirmed"\n'
                                          '  RentalReadyForHandoff -> "ready_for_handoff"\n'
                                          '  RentalCheckedOut -> "checked_out"\n'
                                          '  RentalReturnDue -> "return_due"\n'
                                          '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                          '  RentalDamageReview -> "damage_review"\n'
                                          '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                          '  RentalClosed -> "closed"\n'
                                          '  RentalCancellationRequested -> "cancellation_requested"\n'
                                          '  RentalCancelled -> "cancelled"\n'
                                          '  RentalNoShow -> "no_show"\n'
                                          '  RentalLost -> "lost"\n'
                                          '  RentalDisputed -> "disputed"\n'
                                          '  RentalExpired -> "expired"',
                                          'marketplaceRentalStateText state = unknownResult case state of\n'
                                          '  RentalOnHold -> "on_hold"\n'
                                          '  RentalConfirmed -> "confirmed"\n'
                                          '  RentalReadyForHandoff -> "ready_for_handoff"\n'
                                          '  RentalCheckedOut -> "checked_out"\n'
                                          '  RentalReturnDue -> "return_due"\n'
                                          '  RentalReturnedPendingInspection -> "returned_pending_inspection"\n'
                                          '  RentalDamageReview -> "damage_review"\n'
                                          '  RentalDepositRefundDue -> "deposit_refund_due"\n'
                                          '  RentalClosed -> "closed"\n'
                                          '  RentalCancellationRequested -> "cancellation_requested"\n'
                                          '  RentalCancelled -> "cancelled"\n'
                                          '  RentalNoShow -> "no_show"\n'
                                          '  RentalLost -> "lost"\n'
                                          '  RentalDisputed -> "disputed"\n'
                                          '  RentalExpired -> "expired"')}),
    'commercemarketplacesalesmarketplacefulfillmentmethodtext': (
        {'"shippingx" in place of "shipping"': ('marketplaceFulfillmentMethodText method = case method of\n'
                                                '  MarketplacePickup -> "pickup"\n'
                                                '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                                '  MarketplaceShipping -> "shipping"',
                                                'marketplaceFulfillmentMethodText method = case method of\n'
                                                '  MarketplacePickup -> "pickup"\n'
                                                '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                                '  MarketplaceShipping -> "shippingx"',
                                                'value-3')},
        {'result built by an unknown operator': ('marketplaceFulfillmentMethodText method = case method of\n'
                                                 '  MarketplacePickup -> "pickup"\n'
                                                 '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                                 '  MarketplaceShipping -> "shipping"',
                                                 'marketplaceFulfillmentMethodText method = case method of <+> case method of\n'
                                                 '  MarketplacePickup -> "pickup"\n'
                                                 '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                                 '  MarketplaceShipping -> "shipping"'),
         'unknown function in a result': ('marketplaceFulfillmentMethodText method = case method of\n'
                                          '  MarketplacePickup -> "pickup"\n'
                                          '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                          '  MarketplaceShipping -> "shipping"',
                                          'marketplaceFulfillmentMethodText method = unknownResult case method of\n'
                                          '  MarketplacePickup -> "pickup"\n'
                                          '  MarketplaceLocalDelivery -> "local_delivery"\n'
                                          '  MarketplaceShipping -> "shipping"')}),
    'commercemarketplacesalesmarketplacefulfillmentstatetext': (
        {'"pickingx" in place of "picking"': ('marketplaceFulfillmentStateText state = case state of\n'
                                              '  MarketplaceOnHold -> "on_hold"\n'
                                              '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                              '  MarketplacePicking -> "picking"\n'
                                              '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                              '  MarketplaceShipped -> "shipped"\n'
                                              '  MarketplaceDelivered -> "delivered"\n'
                                              '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                              '  MarketplaceCancelled -> "cancelled"\n'
                                              '  MarketplaceReturnRequested -> "return_requested"\n'
                                              '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                              '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                              '  MarketplaceReturned -> "returned"\n'
                                              '  MarketplaceClosed -> "closed"\n'
                                              '  MarketplaceExpired -> "expired"',
                                              'marketplaceFulfillmentStateText state = case state of\n'
                                              '  MarketplaceOnHold -> "on_hold"\n'
                                              '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                              '  MarketplacePicking -> "pickingx"\n'
                                              '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                              '  MarketplaceShipped -> "shipped"\n'
                                              '  MarketplaceDelivered -> "delivered"\n'
                                              '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                              '  MarketplaceCancelled -> "cancelled"\n'
                                              '  MarketplaceReturnRequested -> "return_requested"\n'
                                              '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                              '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                              '  MarketplaceReturned -> "returned"\n'
                                              '  MarketplaceClosed -> "closed"\n'
                                              '  MarketplaceExpired -> "expired"',
                                              'value-3')},
        {'result built by an unknown operator': ('marketplaceFulfillmentStateText state = case state of\n'
                                                 '  MarketplaceOnHold -> "on_hold"\n'
                                                 '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                                 '  MarketplacePicking -> "picking"\n'
                                                 '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                                 '  MarketplaceShipped -> "shipped"\n'
                                                 '  MarketplaceDelivered -> "delivered"\n'
                                                 '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                                 '  MarketplaceCancelled -> "cancelled"\n'
                                                 '  MarketplaceReturnRequested -> "return_requested"\n'
                                                 '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                                 '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                                 '  MarketplaceReturned -> "returned"\n'
                                                 '  MarketplaceClosed -> "closed"\n'
                                                 '  MarketplaceExpired -> "expired"',
                                                 'marketplaceFulfillmentStateText state = case state of <+> case state of\n'
                                                 '  MarketplaceOnHold -> "on_hold"\n'
                                                 '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                                 '  MarketplacePicking -> "picking"\n'
                                                 '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                                 '  MarketplaceShipped -> "shipped"\n'
                                                 '  MarketplaceDelivered -> "delivered"\n'
                                                 '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                                 '  MarketplaceCancelled -> "cancelled"\n'
                                                 '  MarketplaceReturnRequested -> "return_requested"\n'
                                                 '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                                 '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                                 '  MarketplaceReturned -> "returned"\n'
                                                 '  MarketplaceClosed -> "closed"\n'
                                                 '  MarketplaceExpired -> "expired"'),
         'unknown function in a result': ('marketplaceFulfillmentStateText state = case state of\n'
                                          '  MarketplaceOnHold -> "on_hold"\n'
                                          '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                          '  MarketplacePicking -> "picking"\n'
                                          '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                          '  MarketplaceShipped -> "shipped"\n'
                                          '  MarketplaceDelivered -> "delivered"\n'
                                          '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                          '  MarketplaceCancelled -> "cancelled"\n'
                                          '  MarketplaceReturnRequested -> "return_requested"\n'
                                          '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                          '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                          '  MarketplaceReturned -> "returned"\n'
                                          '  MarketplaceClosed -> "closed"\n'
                                          '  MarketplaceExpired -> "expired"',
                                          'marketplaceFulfillmentStateText state = unknownResult case state of\n'
                                          '  MarketplaceOnHold -> "on_hold"\n'
                                          '  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n'
                                          '  MarketplacePicking -> "picking"\n'
                                          '  MarketplaceReadyForPickup -> "ready_for_pickup"\n'
                                          '  MarketplaceShipped -> "shipped"\n'
                                          '  MarketplaceDelivered -> "delivered"\n'
                                          '  MarketplaceCancellationRequested -> "cancellation_requested"\n'
                                          '  MarketplaceCancelled -> "cancelled"\n'
                                          '  MarketplaceReturnRequested -> "return_requested"\n'
                                          '  MarketplaceReturnAuthorized -> "return_authorized"\n'
                                          '  MarketplaceReturnInTransit -> "return_in_transit"\n'
                                          '  MarketplaceReturned -> "returned"\n'
                                          '  MarketplaceClosed -> "closed"\n'
                                          '  MarketplaceExpired -> "expired"')}),
    'commercemerchprocessorfeeprocessorfeesourcetext': (
        {'"no_feex" in place of "no_fee"': ('processorFeeSourceText FeeProviderReported = "provider_reported"\n'
                                            'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                            'processorFeeSourceText FeeNone = "no_fee"',
                                            'processorFeeSourceText FeeProviderReported = "provider_reported"\n'
                                            'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                            'processorFeeSourceText FeeNone = "no_feex"',
                                            'value-3')},
        {'result built by an unknown operator': ('processorFeeSourceText FeeProviderReported = "provider_reported"\n'
                                                 'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                                 'processorFeeSourceText FeeNone = "no_fee"',
                                                 'processorFeeSourceText FeeProviderReported = "provider_reported" <+> "provider_reported"\n'
                                                 'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                                 'processorFeeSourceText FeeNone = "no_fee"'),
         'unknown function in a result': ('processorFeeSourceText FeeProviderReported = "provider_reported"\n'
                                          'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                          'processorFeeSourceText FeeNone = "no_fee"',
                                          'processorFeeSourceText FeeProviderReported = unknownResult "provider_reported"\n'
                                          'processorFeeSourceText FeeStaffRecorded = "staff_recorded"\n'
                                          'processorFeeSourceText FeeNone = "no_fee"')}),
    'commercemerchprocessorfeestafffeerefusalmessage': (
        {'"The processor cost of this order was reported by its payment method and is not edited by handx" in place of "The processor cost of this order was reported by its payment method and is not edited by hand"': ('staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeOrderMissing '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"Store '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'not '
                                                                                                                                                                                                                          'found"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeNotPaid '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"A '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'recorded '
                                                                                                                                                                                                                          'only '
                                                                                                                                                                                                                          'for '
                                                                                                                                                                                                                          'a '
                                                                                                                                                                                                                          'paid '
                                                                                                                                                                                                                          'order"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeProviderReported '
                                                                                                                                                                                                                          '=\n'
                                                                                                                                                                                                                          '  '
                                                                                                                                                                                                                          '"The '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'of '
                                                                                                                                                                                                                          'this '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'was '
                                                                                                                                                                                                                          'reported '
                                                                                                                                                                                                                          'by '
                                                                                                                                                                                                                          'its '
                                                                                                                                                                                                                          'payment '
                                                                                                                                                                                                                          'method '
                                                                                                                                                                                                                          'and '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'not '
                                                                                                                                                                                                                          'edited '
                                                                                                                                                                                                                          'by '
                                                                                                                                                                                                                          'hand"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeInSettlement '
                                                                                                                                                                                                                          '=\n'
                                                                                                                                                                                                                          '  '
                                                                                                                                                                                                                          '"This '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'already '
                                                                                                                                                                                                                          'in '
                                                                                                                                                                                                                          'a '
                                                                                                                                                                                                                          'settlement; '
                                                                                                                                                                                                                          'its '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'can '
                                                                                                                                                                                                                          'no '
                                                                                                                                                                                                                          'longer '
                                                                                                                                                                                                                          'change"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeAboveNet '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"The '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'exceeds '
                                                                                                                                                                                                                          'what '
                                                                                                                                                                                                                          'the '
                                                                                                                                                                                                                          'seller '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'owed '
                                                                                                                                                                                                                          'for '
                                                                                                                                                                                                                          'this '
                                                                                                                                                                                                                          'order"',
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeOrderMissing '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"Store '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'not '
                                                                                                                                                                                                                          'found"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeNotPaid '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"A '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'recorded '
                                                                                                                                                                                                                          'only '
                                                                                                                                                                                                                          'for '
                                                                                                                                                                                                                          'a '
                                                                                                                                                                                                                          'paid '
                                                                                                                                                                                                                          'order"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeProviderReported '
                                                                                                                                                                                                                          '=\n'
                                                                                                                                                                                                                          '  '
                                                                                                                                                                                                                          '"The '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'of '
                                                                                                                                                                                                                          'this '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'was '
                                                                                                                                                                                                                          'reported '
                                                                                                                                                                                                                          'by '
                                                                                                                                                                                                                          'its '
                                                                                                                                                                                                                          'payment '
                                                                                                                                                                                                                          'method '
                                                                                                                                                                                                                          'and '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'not '
                                                                                                                                                                                                                          'edited '
                                                                                                                                                                                                                          'by '
                                                                                                                                                                                                                          'handx"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeInSettlement '
                                                                                                                                                                                                                          '=\n'
                                                                                                                                                                                                                          '  '
                                                                                                                                                                                                                          '"This '
                                                                                                                                                                                                                          'order '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'already '
                                                                                                                                                                                                                          'in '
                                                                                                                                                                                                                          'a '
                                                                                                                                                                                                                          'settlement; '
                                                                                                                                                                                                                          'its '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'can '
                                                                                                                                                                                                                          'no '
                                                                                                                                                                                                                          'longer '
                                                                                                                                                                                                                          'change"\n'
                                                                                                                                                                                                                          'staffFeeRefusalMessage '
                                                                                                                                                                                                                          'StaffFeeAboveNet '
                                                                                                                                                                                                                          '= '
                                                                                                                                                                                                                          '"The '
                                                                                                                                                                                                                          'processor '
                                                                                                                                                                                                                          'cost '
                                                                                                                                                                                                                          'exceeds '
                                                                                                                                                                                                                          'what '
                                                                                                                                                                                                                          'the '
                                                                                                                                                                                                                          'seller '
                                                                                                                                                                                                                          'is '
                                                                                                                                                                                                                          'owed '
                                                                                                                                                                                                                          'for '
                                                                                                                                                                                                                          'this '
                                                                                                                                                                                                                          'order"',
                                                                                                                                                                                                                          'value-3')},
        {'result built by an unknown operator': ('staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"\n'
                                                 'staffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\n'
                                                 'staffFeeRefusalMessage StaffFeeProviderReported =\n'
                                                 '  "The processor cost of this order was reported by its payment method and is not edited by hand"\n'
                                                 'staffFeeRefusalMessage StaffFeeInSettlement =\n'
                                                 '  "This order is already in a settlement; its processor cost can no longer change"\n'
                                                 'staffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"',
                                                 'staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found" <+> "Store order not found"\n'
                                                 'staffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\n'
                                                 'staffFeeRefusalMessage StaffFeeProviderReported =\n'
                                                 '  "The processor cost of this order was reported by its payment method and is not edited by hand"\n'
                                                 'staffFeeRefusalMessage StaffFeeInSettlement =\n'
                                                 '  "This order is already in a settlement; its processor cost can no longer change"\n'
                                                 'staffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"'),
         'unknown function in a result': ('staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"\n'
                                          'staffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\n'
                                          'staffFeeRefusalMessage StaffFeeProviderReported =\n'
                                          '  "The processor cost of this order was reported by its payment method and is not edited by hand"\n'
                                          'staffFeeRefusalMessage StaffFeeInSettlement =\n'
                                          '  "This order is already in a settlement; its processor cost can no longer change"\n'
                                          'staffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"',
                                          'staffFeeRefusalMessage StaffFeeOrderMissing = unknownResult "Store order not found"\n'
                                          'staffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\n'
                                          'staffFeeRefusalMessage StaffFeeProviderReported =\n'
                                          '  "The processor cost of this order was reported by its payment method and is not edited by hand"\n'
                                          'staffFeeRefusalMessage StaffFeeInSettlement =\n'
                                          '  "This order is already in a settlement; its processor cost can no longer change"\n'
                                          'staffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"')}),
    'commercemerchrefundexecutionexecutionstatetext': (
        {'"outcome_unknownx" in place of "outcome_unknown"': ('executionStateText Executing = "executing"\n'
                                                              'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                                              'executionStateText OutcomeUnknown = "outcome_unknown"\n'
                                                              'executionStateText Succeeded = "succeeded"',
                                                              'executionStateText Executing = "executing"\n'
                                                              'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                                              'executionStateText OutcomeUnknown = "outcome_unknownx"\n'
                                                              'executionStateText Succeeded = "succeeded"',
                                                              'value-3')},
        {'result built by an unknown operator': ('executionStateText Executing = "executing"\n'
                                                 'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                                 'executionStateText OutcomeUnknown = "outcome_unknown"\n'
                                                 'executionStateText Succeeded = "succeeded"',
                                                 'executionStateText Executing = "executing" <+> "executing"\n'
                                                 'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                                 'executionStateText OutcomeUnknown = "outcome_unknown"\n'
                                                 'executionStateText Succeeded = "succeeded"'),
         'unknown function in a result': ('executionStateText Executing = "executing"\n'
                                          'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                          'executionStateText OutcomeUnknown = "outcome_unknown"\n'
                                          'executionStateText Succeeded = "succeeded"',
                                          'executionStateText Executing = unknownResult "executing"\n'
                                          'executionStateText AwaitingReadback = "awaiting_readback"\n'
                                          'executionStateText OutcomeUnknown = "outcome_unknown"\n'
                                          'executionStateText Succeeded = "succeeded"')}),
    'commercemerchrefundexecutionrefundrailtext': (
        {'"aypal" in place of "paypal"': ('refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manual"',
                                          'refundRailText RailPayPal = "aypal"\nrefundRailText RailManual = "manual"',
                                          'value-1')},
        {'result built by an unknown operator': ('refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manual"',
                                                 'refundRailText RailPayPal = "paypal" <+> "paypal"\nrefundRailText RailManual = "manual"'),
         'unknown function in a result': ('refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manual"',
                                          'refundRailText RailPayPal = unknownResult "paypal"\nrefundRailText RailManual = "manual"')}),
    'commercepaymentintentstorecapturemethodtext': (
        {'"utomatic" in place of "automatic"': ('captureMethodText CaptureAutomatic = "automatic"\ncaptureMethodText CaptureManual = "manual"',
                                                'captureMethodText CaptureAutomatic = "utomatic"\ncaptureMethodText CaptureManual = "manual"',
                                                'value-1')},
        {'result built by an unknown operator': ('captureMethodText CaptureAutomatic = "automatic"\ncaptureMethodText CaptureManual = "manual"',
                                                 'captureMethodText CaptureAutomatic = "automatic" <+> "automatic"\ncaptureMethodText CaptureManual = "manual"'),
         'unknown function in a result': ('captureMethodText CaptureAutomatic = "automatic"\ncaptureMethodText CaptureManual = "manual"',
                                          'captureMethodText CaptureAutomatic = unknownResult "automatic"\ncaptureMethodText CaptureManual = "manual"')}),
    'commerceprovidercapabilitiespaymentcapabilitytext': (
        {'"tokenizationx" in place of "tokenization"': ('paymentCapabilityText capability = case capability of\n'
                                                        '  CapabilityOneTime -> "one_time"\n'
                                                        '  CapabilityRecurring -> "recurring"\n'
                                                        '  CapabilityTokenization -> "tokenization"\n'
                                                        '  CapabilityThreeDS -> "three_ds"\n'
                                                        '  CapabilityInstallments -> "installments"\n'
                                                        '  CapabilityAuthorize -> "authorize"\n'
                                                        '  CapabilityCapture -> "capture"\n'
                                                        '  CapabilityVoid -> "void"\n'
                                                        '  CapabilityFullRefund -> "full_refund"\n'
                                                        '  CapabilityPartialRefund -> "partial_refund"\n'
                                                        '  CapabilityDisputes -> "disputes"\n'
                                                        '  CapabilityChargebacks -> "chargebacks"\n'
                                                        '  CapabilityPaymentLink -> "payment_link"\n'
                                                        '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                                        '  CapabilityServerVerification -> "server_verification"\n'
                                                        '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                                        '  CapabilitySplitSettlement -> "split_settlement"\n'
                                                        '  CapabilitySellerPayouts -> "seller_payouts"',
                                                        'paymentCapabilityText capability = case capability of\n'
                                                        '  CapabilityOneTime -> "one_time"\n'
                                                        '  CapabilityRecurring -> "recurring"\n'
                                                        '  CapabilityTokenization -> "tokenizationx"\n'
                                                        '  CapabilityThreeDS -> "three_ds"\n'
                                                        '  CapabilityInstallments -> "installments"\n'
                                                        '  CapabilityAuthorize -> "authorize"\n'
                                                        '  CapabilityCapture -> "capture"\n'
                                                        '  CapabilityVoid -> "void"\n'
                                                        '  CapabilityFullRefund -> "full_refund"\n'
                                                        '  CapabilityPartialRefund -> "partial_refund"\n'
                                                        '  CapabilityDisputes -> "disputes"\n'
                                                        '  CapabilityChargebacks -> "chargebacks"\n'
                                                        '  CapabilityPaymentLink -> "payment_link"\n'
                                                        '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                                        '  CapabilityServerVerification -> "server_verification"\n'
                                                        '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                                        '  CapabilitySplitSettlement -> "split_settlement"\n'
                                                        '  CapabilitySellerPayouts -> "seller_payouts"',
                                                        'value-3')},
        {'result built by an unknown operator': ('paymentCapabilityText capability = case capability of\n'
                                                 '  CapabilityOneTime -> "one_time"\n'
                                                 '  CapabilityRecurring -> "recurring"\n'
                                                 '  CapabilityTokenization -> "tokenization"\n'
                                                 '  CapabilityThreeDS -> "three_ds"\n'
                                                 '  CapabilityInstallments -> "installments"\n'
                                                 '  CapabilityAuthorize -> "authorize"\n'
                                                 '  CapabilityCapture -> "capture"\n'
                                                 '  CapabilityVoid -> "void"\n'
                                                 '  CapabilityFullRefund -> "full_refund"\n'
                                                 '  CapabilityPartialRefund -> "partial_refund"\n'
                                                 '  CapabilityDisputes -> "disputes"\n'
                                                 '  CapabilityChargebacks -> "chargebacks"\n'
                                                 '  CapabilityPaymentLink -> "payment_link"\n'
                                                 '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                                 '  CapabilityServerVerification -> "server_verification"\n'
                                                 '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                                 '  CapabilitySplitSettlement -> "split_settlement"\n'
                                                 '  CapabilitySellerPayouts -> "seller_payouts"',
                                                 'paymentCapabilityText capability = case capability of <+> case capability of\n'
                                                 '  CapabilityOneTime -> "one_time"\n'
                                                 '  CapabilityRecurring -> "recurring"\n'
                                                 '  CapabilityTokenization -> "tokenization"\n'
                                                 '  CapabilityThreeDS -> "three_ds"\n'
                                                 '  CapabilityInstallments -> "installments"\n'
                                                 '  CapabilityAuthorize -> "authorize"\n'
                                                 '  CapabilityCapture -> "capture"\n'
                                                 '  CapabilityVoid -> "void"\n'
                                                 '  CapabilityFullRefund -> "full_refund"\n'
                                                 '  CapabilityPartialRefund -> "partial_refund"\n'
                                                 '  CapabilityDisputes -> "disputes"\n'
                                                 '  CapabilityChargebacks -> "chargebacks"\n'
                                                 '  CapabilityPaymentLink -> "payment_link"\n'
                                                 '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                                 '  CapabilityServerVerification -> "server_verification"\n'
                                                 '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                                 '  CapabilitySplitSettlement -> "split_settlement"\n'
                                                 '  CapabilitySellerPayouts -> "seller_payouts"'),
         'unknown function in a result': ('paymentCapabilityText capability = case capability of\n'
                                          '  CapabilityOneTime -> "one_time"\n'
                                          '  CapabilityRecurring -> "recurring"\n'
                                          '  CapabilityTokenization -> "tokenization"\n'
                                          '  CapabilityThreeDS -> "three_ds"\n'
                                          '  CapabilityInstallments -> "installments"\n'
                                          '  CapabilityAuthorize -> "authorize"\n'
                                          '  CapabilityCapture -> "capture"\n'
                                          '  CapabilityVoid -> "void"\n'
                                          '  CapabilityFullRefund -> "full_refund"\n'
                                          '  CapabilityPartialRefund -> "partial_refund"\n'
                                          '  CapabilityDisputes -> "disputes"\n'
                                          '  CapabilityChargebacks -> "chargebacks"\n'
                                          '  CapabilityPaymentLink -> "payment_link"\n'
                                          '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                          '  CapabilityServerVerification -> "server_verification"\n'
                                          '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                          '  CapabilitySplitSettlement -> "split_settlement"\n'
                                          '  CapabilitySellerPayouts -> "seller_payouts"',
                                          'paymentCapabilityText capability = unknownResult case capability of\n'
                                          '  CapabilityOneTime -> "one_time"\n'
                                          '  CapabilityRecurring -> "recurring"\n'
                                          '  CapabilityTokenization -> "tokenization"\n'
                                          '  CapabilityThreeDS -> "three_ds"\n'
                                          '  CapabilityInstallments -> "installments"\n'
                                          '  CapabilityAuthorize -> "authorize"\n'
                                          '  CapabilityCapture -> "capture"\n'
                                          '  CapabilityVoid -> "void"\n'
                                          '  CapabilityFullRefund -> "full_refund"\n'
                                          '  CapabilityPartialRefund -> "partial_refund"\n'
                                          '  CapabilityDisputes -> "disputes"\n'
                                          '  CapabilityChargebacks -> "chargebacks"\n'
                                          '  CapabilityPaymentLink -> "payment_link"\n'
                                          '  CapabilitySignedWebhook -> "signed_webhook"\n'
                                          '  CapabilityServerVerification -> "server_verification"\n'
                                          '  CapabilityConnectedAccounts -> "connected_accounts"\n'
                                          '  CapabilitySplitSettlement -> "split_settlement"\n'
                                          '  CapabilitySellerPayouts -> "seller_payouts"')}),
    'commerceprovidercapabilitiespaymentmethodtext': (
        {'"bank_redirectx" in place of "bank_redirect"': ('paymentMethodText method = case method of\n'
                                                          '  MethodCard -> "card"\n'
                                                          '  MethodPayPalWallet -> "paypal_wallet"\n'
                                                          '  MethodBankRedirect -> "bank_redirect"\n'
                                                          '  MethodDeunaQr -> "deuna_qr"\n'
                                                          '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                                          '  MethodPaymentLink -> "payment_link"\n'
                                                          '  MethodManualBankTransfer -> "manual_bank_transfer"',
                                                          'paymentMethodText method = case method of\n'
                                                          '  MethodCard -> "card"\n'
                                                          '  MethodPayPalWallet -> "paypal_wallet"\n'
                                                          '  MethodBankRedirect -> "bank_redirectx"\n'
                                                          '  MethodDeunaQr -> "deuna_qr"\n'
                                                          '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                                          '  MethodPaymentLink -> "payment_link"\n'
                                                          '  MethodManualBankTransfer -> "manual_bank_transfer"',
                                                          'value-3')},
        {'result built by an unknown operator': ('paymentMethodText method = case method of\n'
                                                 '  MethodCard -> "card"\n'
                                                 '  MethodPayPalWallet -> "paypal_wallet"\n'
                                                 '  MethodBankRedirect -> "bank_redirect"\n'
                                                 '  MethodDeunaQr -> "deuna_qr"\n'
                                                 '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                                 '  MethodPaymentLink -> "payment_link"\n'
                                                 '  MethodManualBankTransfer -> "manual_bank_transfer"',
                                                 'paymentMethodText method = case method of <+> case method of\n'
                                                 '  MethodCard -> "card"\n'
                                                 '  MethodPayPalWallet -> "paypal_wallet"\n'
                                                 '  MethodBankRedirect -> "bank_redirect"\n'
                                                 '  MethodDeunaQr -> "deuna_qr"\n'
                                                 '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                                 '  MethodPaymentLink -> "payment_link"\n'
                                                 '  MethodManualBankTransfer -> "manual_bank_transfer"'),
         'unknown function in a result': ('paymentMethodText method = case method of\n'
                                          '  MethodCard -> "card"\n'
                                          '  MethodPayPalWallet -> "paypal_wallet"\n'
                                          '  MethodBankRedirect -> "bank_redirect"\n'
                                          '  MethodDeunaQr -> "deuna_qr"\n'
                                          '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                          '  MethodPaymentLink -> "payment_link"\n'
                                          '  MethodManualBankTransfer -> "manual_bank_transfer"',
                                          'paymentMethodText method = unknownResult case method of\n'
                                          '  MethodCard -> "card"\n'
                                          '  MethodPayPalWallet -> "paypal_wallet"\n'
                                          '  MethodBankRedirect -> "bank_redirect"\n'
                                          '  MethodDeunaQr -> "deuna_qr"\n'
                                          '  MethodPayPhoneWallet -> "payphone_wallet"\n'
                                          '  MethodPaymentLink -> "payment_link"\n'
                                          '  MethodManualBankTransfer -> "manual_bank_transfer"')}),
    'commerceprovidercapabilitiesproductflowtext': (
        {'"professional_servicex" in place of "professional_service"': ('productFlowText flow = case flow of\n'
                                                                        '  FlowMerchandise -> "merchandise"\n'
                                                                        '  FlowBooking -> "booking"\n'
                                                                        '  FlowProfessionalService -> "professional_service"\n'
                                                                        '  FlowCourse -> "course"\n'
                                                                        '  FlowEventTicket -> "event_ticket"\n'
                                                                        '  FlowDigitalProduct -> "digital_product"\n'
                                                                        '  FlowSubscription -> "subscription"\n'
                                                                        '  FlowMarketplace -> "marketplace"',
                                                                        'productFlowText flow = case flow of\n'
                                                                        '  FlowMerchandise -> "merchandise"\n'
                                                                        '  FlowBooking -> "booking"\n'
                                                                        '  FlowProfessionalService -> "professional_servicex"\n'
                                                                        '  FlowCourse -> "course"\n'
                                                                        '  FlowEventTicket -> "event_ticket"\n'
                                                                        '  FlowDigitalProduct -> "digital_product"\n'
                                                                        '  FlowSubscription -> "subscription"\n'
                                                                        '  FlowMarketplace -> "marketplace"',
                                                                        'value-3')},
        {'result built by an unknown operator': ('productFlowText flow = case flow of\n'
                                                 '  FlowMerchandise -> "merchandise"\n'
                                                 '  FlowBooking -> "booking"\n'
                                                 '  FlowProfessionalService -> "professional_service"\n'
                                                 '  FlowCourse -> "course"\n'
                                                 '  FlowEventTicket -> "event_ticket"\n'
                                                 '  FlowDigitalProduct -> "digital_product"\n'
                                                 '  FlowSubscription -> "subscription"\n'
                                                 '  FlowMarketplace -> "marketplace"',
                                                 'productFlowText flow = case flow of <+> case flow of\n'
                                                 '  FlowMerchandise -> "merchandise"\n'
                                                 '  FlowBooking -> "booking"\n'
                                                 '  FlowProfessionalService -> "professional_service"\n'
                                                 '  FlowCourse -> "course"\n'
                                                 '  FlowEventTicket -> "event_ticket"\n'
                                                 '  FlowDigitalProduct -> "digital_product"\n'
                                                 '  FlowSubscription -> "subscription"\n'
                                                 '  FlowMarketplace -> "marketplace"'),
         'unknown function in a result': ('productFlowText flow = case flow of\n'
                                          '  FlowMerchandise -> "merchandise"\n'
                                          '  FlowBooking -> "booking"\n'
                                          '  FlowProfessionalService -> "professional_service"\n'
                                          '  FlowCourse -> "course"\n'
                                          '  FlowEventTicket -> "event_ticket"\n'
                                          '  FlowDigitalProduct -> "digital_product"\n'
                                          '  FlowSubscription -> "subscription"\n'
                                          '  FlowMarketplace -> "marketplace"',
                                          'productFlowText flow = unknownResult case flow of\n'
                                          '  FlowMerchandise -> "merchandise"\n'
                                          '  FlowBooking -> "booking"\n'
                                          '  FlowProfessionalService -> "professional_service"\n'
                                          '  FlowCourse -> "course"\n'
                                          '  FlowEventTicket -> "event_ticket"\n'
                                          '  FlowDigitalProduct -> "digital_product"\n'
                                          '  FlowSubscription -> "subscription"\n'
                                          '  FlowMarketplace -> "marketplace"')}),
    'commerceproviderexecutionstoremerchrailprovider': (
        {'"paypalx" in place of "paypal"': ('merchRailProvider rail = case rail of\n'
                                            '  MerchRailHosted -> ""\n'
                                            '  MerchRailBankTransfer -> "bank_transfer"\n'
                                            '  MerchRailPayPal -> "paypal"\n'
                                            '  MerchRailPayPalCapture -> "paypal"\n'
                                            '  MerchRailDatafast -> "datafast"',
                                            'merchRailProvider rail = case rail of\n'
                                            '  MerchRailHosted -> ""\n'
                                            '  MerchRailBankTransfer -> "bank_transfer"\n'
                                            '  MerchRailPayPal -> "paypalx"\n'
                                            '  MerchRailPayPalCapture -> "paypal"\n'
                                            '  MerchRailDatafast -> "datafast"',
                                            'value-3')},
        {'result built by an unknown operator': ('merchRailProvider rail = case rail of\n'
                                                 '  MerchRailHosted -> ""\n'
                                                 '  MerchRailBankTransfer -> "bank_transfer"\n'
                                                 '  MerchRailPayPal -> "paypal"\n'
                                                 '  MerchRailPayPalCapture -> "paypal"\n'
                                                 '  MerchRailDatafast -> "datafast"',
                                                 'merchRailProvider rail = case rail of <+> case rail of\n'
                                                 '  MerchRailHosted -> ""\n'
                                                 '  MerchRailBankTransfer -> "bank_transfer"\n'
                                                 '  MerchRailPayPal -> "paypal"\n'
                                                 '  MerchRailPayPalCapture -> "paypal"\n'
                                                 '  MerchRailDatafast -> "datafast"'),
         'unknown function in a result': ('merchRailProvider rail = case rail of\n'
                                          '  MerchRailHosted -> ""\n'
                                          '  MerchRailBankTransfer -> "bank_transfer"\n'
                                          '  MerchRailPayPal -> "paypal"\n'
                                          '  MerchRailPayPalCapture -> "paypal"\n'
                                          '  MerchRailDatafast -> "datafast"',
                                          'merchRailProvider rail = unknownResult case rail of\n'
                                          '  MerchRailHosted -> ""\n'
                                          '  MerchRailBankTransfer -> "bank_transfer"\n'
                                          '  MerchRailPayPal -> "paypal"\n'
                                          '  MerchRailPayPalCapture -> "paypal"\n'
                                          '  MerchRailDatafast -> "datafast"')}),
    'commerceproviderexecutionstoremerchrailswitch': (
        {'"merch.checkout.paypalx" in place of "merch.checkout.paypal"': ('merchRailSwitch rail = case rail of\n'
                                                                          '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                                                          '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                                                          '  MerchRailPayPal -> "merch.checkout.paypal"\n'
                                                                          '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                                                          '  MerchRailDatafast -> "merch.checkout.datafast"',
                                                                          'merchRailSwitch rail = case rail of\n'
                                                                          '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                                                          '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                                                          '  MerchRailPayPal -> "merch.checkout.paypalx"\n'
                                                                          '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                                                          '  MerchRailDatafast -> "merch.checkout.datafast"',
                                                                          'value-3')},
        {'result built by an unknown operator': ('merchRailSwitch rail = case rail of\n'
                                                 '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                                 '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                                 '  MerchRailPayPal -> "merch.checkout.paypal"\n'
                                                 '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                                 '  MerchRailDatafast -> "merch.checkout.datafast"',
                                                 'merchRailSwitch rail = case rail of <+> case rail of\n'
                                                 '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                                 '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                                 '  MerchRailPayPal -> "merch.checkout.paypal"\n'
                                                 '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                                 '  MerchRailDatafast -> "merch.checkout.datafast"'),
         'unknown function in a result': ('merchRailSwitch rail = case rail of\n'
                                          '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                          '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                          '  MerchRailPayPal -> "merch.checkout.paypal"\n'
                                          '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                          '  MerchRailDatafast -> "merch.checkout.datafast"',
                                          'merchRailSwitch rail = unknownResult case rail of\n'
                                          '  MerchRailHosted -> "merch.checkout.hosted"\n'
                                          '  MerchRailBankTransfer -> "merch.checkout.manual"\n'
                                          '  MerchRailPayPal -> "merch.checkout.paypal"\n'
                                          '  MerchRailPayPalCapture -> "merch.checkout.paypal"\n'
                                          '  MerchRailDatafast -> "merch.checkout.datafast"')}),
    'commerceservicebookingsservicebookingstatetext': (
        {'"scheduledx" in place of "scheduled"': ('serviceBookingStateText state = case state of\n'
                                                  '  BookingOnHold -> "on_hold"\n'
                                                  '  BookingConfirmed -> "confirmed"\n'
                                                  '  BookingScheduled -> "scheduled"\n'
                                                  '  BookingInProgress -> "in_progress"\n'
                                                  '  BookingBalanceDue -> "balance_due"\n'
                                                  '  BookingCompleted -> "completed"\n'
                                                  '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                                  '  BookingCancellationRequested -> "cancellation_requested"\n'
                                                  '  BookingCancelled -> "cancelled"\n'
                                                  '  BookingNoShow -> "no_show"\n'
                                                  '  BookingOvertimeReview -> "overtime_review"\n'
                                                  '  BookingDisputed -> "disputed"\n'
                                                  '  BookingExpired -> "expired"',
                                                  'serviceBookingStateText state = case state of\n'
                                                  '  BookingOnHold -> "on_hold"\n'
                                                  '  BookingConfirmed -> "confirmed"\n'
                                                  '  BookingScheduled -> "scheduledx"\n'
                                                  '  BookingInProgress -> "in_progress"\n'
                                                  '  BookingBalanceDue -> "balance_due"\n'
                                                  '  BookingCompleted -> "completed"\n'
                                                  '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                                  '  BookingCancellationRequested -> "cancellation_requested"\n'
                                                  '  BookingCancelled -> "cancelled"\n'
                                                  '  BookingNoShow -> "no_show"\n'
                                                  '  BookingOvertimeReview -> "overtime_review"\n'
                                                  '  BookingDisputed -> "disputed"\n'
                                                  '  BookingExpired -> "expired"',
                                                  'value-3')},
        {'result built by an unknown operator': ('serviceBookingStateText state = case state of\n'
                                                 '  BookingOnHold -> "on_hold"\n'
                                                 '  BookingConfirmed -> "confirmed"\n'
                                                 '  BookingScheduled -> "scheduled"\n'
                                                 '  BookingInProgress -> "in_progress"\n'
                                                 '  BookingBalanceDue -> "balance_due"\n'
                                                 '  BookingCompleted -> "completed"\n'
                                                 '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                                 '  BookingCancellationRequested -> "cancellation_requested"\n'
                                                 '  BookingCancelled -> "cancelled"\n'
                                                 '  BookingNoShow -> "no_show"\n'
                                                 '  BookingOvertimeReview -> "overtime_review"\n'
                                                 '  BookingDisputed -> "disputed"\n'
                                                 '  BookingExpired -> "expired"',
                                                 'serviceBookingStateText state = case state of <+> case state of\n'
                                                 '  BookingOnHold -> "on_hold"\n'
                                                 '  BookingConfirmed -> "confirmed"\n'
                                                 '  BookingScheduled -> "scheduled"\n'
                                                 '  BookingInProgress -> "in_progress"\n'
                                                 '  BookingBalanceDue -> "balance_due"\n'
                                                 '  BookingCompleted -> "completed"\n'
                                                 '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                                 '  BookingCancellationRequested -> "cancellation_requested"\n'
                                                 '  BookingCancelled -> "cancelled"\n'
                                                 '  BookingNoShow -> "no_show"\n'
                                                 '  BookingOvertimeReview -> "overtime_review"\n'
                                                 '  BookingDisputed -> "disputed"\n'
                                                 '  BookingExpired -> "expired"'),
         'unknown function in a result': ('serviceBookingStateText state = case state of\n'
                                          '  BookingOnHold -> "on_hold"\n'
                                          '  BookingConfirmed -> "confirmed"\n'
                                          '  BookingScheduled -> "scheduled"\n'
                                          '  BookingInProgress -> "in_progress"\n'
                                          '  BookingBalanceDue -> "balance_due"\n'
                                          '  BookingCompleted -> "completed"\n'
                                          '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                          '  BookingCancellationRequested -> "cancellation_requested"\n'
                                          '  BookingCancelled -> "cancelled"\n'
                                          '  BookingNoShow -> "no_show"\n'
                                          '  BookingOvertimeReview -> "overtime_review"\n'
                                          '  BookingDisputed -> "disputed"\n'
                                          '  BookingExpired -> "expired"',
                                          'serviceBookingStateText state = unknownResult case state of\n'
                                          '  BookingOnHold -> "on_hold"\n'
                                          '  BookingConfirmed -> "confirmed"\n'
                                          '  BookingScheduled -> "scheduled"\n'
                                          '  BookingInProgress -> "in_progress"\n'
                                          '  BookingBalanceDue -> "balance_due"\n'
                                          '  BookingCompleted -> "completed"\n'
                                          '  BookingRescheduleRequested -> "reschedule_requested"\n'
                                          '  BookingCancellationRequested -> "cancellation_requested"\n'
                                          '  BookingCancelled -> "cancelled"\n'
                                          '  BookingNoShow -> "no_show"\n'
                                          '  BookingOvertimeReview -> "overtime_review"\n'
                                          '  BookingDisputed -> "disputed"\n'
                                          '  BookingExpired -> "expired"')}),
    'fansartistrecommendationsrecommendationreasoncode': (
        {'"imilar_fans" in place of "similar_fans"': ('recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popular"',
                                                      'recommendationReasonCode SimilarFans = "imilar_fans"\nrecommendationReasonCode Popular     = "popular"',
                                                      'value-1')},
        {'result built by an unknown operator': ('recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popular"',
                                                 'recommendationReasonCode SimilarFans = "similar_fans" <+> "similar_fans"\n'
                                                 'recommendationReasonCode Popular     = "popular"'),
         'unknown function in a result': ('recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popular"',
                                          'recommendationReasonCode SimilarFans = unknownResult "similar_fans"\nrecommendationReasonCode Popular     = "popular"')}),
    'serverextrametachannellabel': (
        {'"nstagram" in place of "instagram"': ('metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebook"',
                                                'metaChannelLabel MetaInstagram = "nstagram"\nmetaChannelLabel MetaFacebook = "facebook"',
                                                'value-1')},
        {'result built by an unknown operator': ('metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebook"',
                                                 'metaChannelLabel MetaInstagram = "instagram" <+> "instagram"\nmetaChannelLabel MetaFacebook = "facebook"'),
         'unknown function in a result': ('metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebook"',
                                          'metaChannelLabel MetaInstagram = unknownResult "instagram"\nmetaChannelLabel MetaFacebook = "facebook"')}),
    # GENERIC-CASE-ROWS
}


class MoneyFunctionTests(unittest.TestCase):
    def check(self, module, name, mutations, shapes):
        source = (ROOT/module.SOURCE).read_text()
        results = solve(module.problems({module.SOURCE: source}))
        self.assertEqual({k: v[1] for k, v in results.items()}, report.SUITES[name]['expectations'])
        self.assertTrue(all(actual == expected for actual, expected in results.values()), results)
        for label, (old, new, claim) in mutations.items():
            self.assertEqual(source.count(old), 1, label)
            with self.subTest(refuted=label):
                rows = {n: f for n, f, _ in islice(module.problems({module.SOURCE: source.replace(old, new)}),
                                                   len(report.SUITES[name]['claims']))}
                self.assertEqual(solve([(claim, rows[claim], 'unsat')])[claim][0], 'sat')
        for label, (old, new) in shapes.items():
            self.assertGreaterEqual(source.count(old), 1, label)
            with self.subTest(unsupported=label), self.assertRaises(ValueError):
                list(module.problems({module.SOURCE: source.replace(old, new)}))

    def test_deposit_policy(self):
        self.check(deposit, 'depositpolicy', {
            'minimum ignored': ('max (dpMinimumDepositMinor policy) computedDepositMinor', 'max 0 computedDepositMinor', 'deposit-bounds'),
            # `totalMinor <= 0` is implied by `raised >= totalMinor` (raised >= 1), so weakening it is not a mutant.
            'computed deposit returned unraised': ('| otherwise = DepositOf raised', '| otherwise = DepositOf computedDepositMinor', 'deposit-admission'),
            'share compared in Int64': ('toInteger raised * 10000 > toInteger totalMinor * toInteger (dpFullPaymentAboveBps policy)',
                                        'toInteger (raised * 10000) > toInteger totalMinor * toInteger (dpFullPaymentAboveBps policy)', 'deposit-admission'),
            'share above 10000 accepted': ('dpFullPaymentAboveBps policy > 10000 =', 'dpFullPaymentAboveBps policy > 10001 =', 'policy-validation'),
        }, {
            'extra field': ('  , dpFullPaymentAboveBps :: !Int\n', '  , dpFullPaymentAboveBps :: !Int\n  , dpExtra :: !Int\n'),
            'third outcome': ('  | FullPaymentNow\n', '  | FullPaymentNow\n  | Waived\n'),
            'unknown function': ('raised = max 1 (', 'raised = clamp 1 ('),
            'other outcome': ('| otherwise = DepositOf raised', '| otherwise = Waived'),
            'mixed types': ('toInteger raised * 10000 >', 'raised * 10000 >'),
            'second binding': ('    raised = max 1 (', '    extra = 1\n    raised = max 1 ('),
        })

    def test_domo_cancellation_refund(self):
        self.check(cancel, 'domocancel', {
            'TDF keeps the balance': ('CancelledByTdf -> deposit + balance', 'CancelledByTdf -> deposit', 'refund-exact'),
            'partial window starts later': ('| leadDays >= dcpPartialRefundMinDays policy = dcpPartialRetainedBps policy',
                                            '| leadDays > dcpPartialRefundMinDays policy = dcpPartialRetainedBps policy', 'retention-rate'),
            'in progress refunds deposit': ('| inProgress = 10000', '| inProgress = 0', 'retention-rate'),
            'retained added': ('refundedDeposit = toInteger deposit - retained', 'refundedDeposit = toInteger deposit + retained', 'refund-within-collected'),
            'thresholds may be equal': ('dcpFullRefundMinDays policy <= dcpPartialRefundMinDays policy =',
                                        'dcpFullRefundMinDays policy < dcpPartialRefundMinDays policy =', 'policy-validation'),
        }, {
            'third canceller': ('data Canceller = CancelledByCustomer | CancelledByTdf', 'data Canceller = CancelledByCustomer | CancelledByTdf | CancelledByVenue'),
            'extra policy field': ('  , dcpBalanceRefundedInFull  :: !Bool\n', '  , dcpBalanceRefundedInFull  :: !Bool\n  , dcpExtra :: !Int\n'),
            'other retention arguments': ('depositRetainedBasisPoints policy inProgress leadDays)', 'depositRetainedBasisPoints policy inProgress 0)'),
            'renamed binding': ('          retained = (', '          kept = ('),
            'unknown function': ('`div` 10000', '`quot` 10000'),
            'Int64 product': ('(toInteger deposit * retainedBps + 5000)', '(deposit * retainedBps + 5000)'),
        })

    def test_cart_subtotal(self):
        self.check(cart, 'cartamount', {
            'negative price accepted': ('| quantity <= 0 || unit < 0 =', '| quantity <= 0 =', 'subtotal-admission'),
            'product computed in Int': ('narrowCartAmount (toInteger quantity * toInteger unit)',
                                        'narrowCartAmount (toInteger (quantity * unit))', 'subtotal-exact'),
            'no upper check': ('| exact > toInteger (maxBound :: Int) =', '| exact > toInteger (maxBound :: Int) + 1 =', 'narrow-exact'),
        }, {
            'new import': ('import Data.Text (Text)\n', 'import Data.Text (Text)\nimport Prelude hiding (toInteger)\n'),
            'other narrowing': ('narrowCartAmount (toInteger quantity * toInteger unit)', 'Right (quantity * unit)'),
            'second clause': ('narrowCartAmount exact\n', 'narrowCartAmount 0 = Right 0\nnarrowCartAmount exact\n'),
            'Int32 bound': ('exact > toInteger (maxBound :: Int)', 'exact > toInteger (maxBound :: Int32)'),
        })

    def test_payment_authorization_and_void(self):
        self.check(lifecycle, 'paymentauthorization', {
            'zero authorization': ('| amount <= 0 = Left "Authorization amount must be positive"',
                                   '| amount < 0 = Left "Authorization amount must be positive"', 'authorize-contract'),
            'authorization records the payment amount': ('      , paymentAuthorizedMinor = amount\n',
                                                         '      , paymentAuthorizedMinor = paymentAmountMinor lifecycle\n', 'authorize-contract'),
            'void of less than the balance': ('| amount /= remainingAuthorization =', '| amount > remainingAuthorization =', 'void-admission'),
            'void releases nothing': ('      , paymentAuthorizedMinor = paymentCapturedMinor lifecycle\n',
                                      '      , paymentAuthorizedMinor = paymentAuthorizedMinor lifecycle\n', 'void-release'),
            'negative refunded accepted': ('      , paymentRefundedMinor lifecycle\n      ] = Left', '      ] = Left', 'lifecycle-validation'),
        }, {
            'exported helper': ('  , transitionPayment\n', '  , transitionPayment\n  , voidAuthorization\n'),
            'second caller': ('  | otherwise = applyPaymentEvent lifecycle event\n',
                              '  | otherwise = applyPaymentEvent lifecycle event\n\nbypass :: PaymentLifecycle -> PaymentEvent -> Either Text PaymentLifecycle\nbypass = applyPaymentEvent\n'),
            'third updated field': ('      , paymentAuthorizedMinor = amount\n', '      , paymentAuthorizedMinor = amount\n      , paymentCapturedMinor = amount\n'),
            'new lifecycle field': ('  , paymentRefundedMinor   :: Int64\n', '  , paymentRefundedMinor   :: Int64\n  , paymentFeeMinor :: Int64\n'),
            'unknown state': ('          then PaymentVoided\n', '          then PaymentReleased\n'),
        })

    def test_artist_tip_platform_fee(self):
        self.check(tip, 'tipfee', {
            'lower rate': ('artistTipPlatformFeeBps = 1000\n', 'artistTipPlatformFeeBps = 999\n', 'fee-exact'),
            'fee of a fifth': ('(amountCents * artistTipPlatformFeeBps) `div` 10000', '(amountCents * artistTipPlatformFeeBps) `div` 5000', 'fee-bounds'),
            'rounded half up': ('(amountCents * artistTipPlatformFeeBps) `div` 10000', '(amountCents * artistTipPlatformFeeBps + 5000) `div` 10000', 'fee-exact'),
        }, {
            'rate computed': ('artistTipPlatformFeeBps = 1000\n', 'artistTipPlatformFeeBps = defaultRate\n'),
            'quot': ('(amountCents * artistTipPlatformFeeBps) `div` 10000', '(amountCents * artistTipPlatformFeeBps) `quot` 10000'),
            'Int64 amount': ('artistTipPlatformFeeCents :: Int -> Int\n', 'artistTipPlatformFeeCents :: Int64 -> Int64\n'),
            'guarded fee': ('artistTipPlatformFeeCents amountCents =\n', 'artistTipPlatformFeeCents amountCents\n  | amountCents < 0 = 0\n  | otherwise =\n'),
        })

    def test_agreement_processing_fee(self):
        self.check(agreement_fee, 'agreementfee', {
            'negative rate admitted': ('| feeBps < 0 || feeBps > 10000 = Nothing', '| feeBps > 10000 = Nothing', 'fee-admission'),
            'rounded half up': ('toInteger feeBps + 9999) `div` 10000', 'toInteger feeBps + 5000) `div` 10000', 'fee-exact'),
            'fixed part doubled': ('(proportional + toInteger feeFixed)', '(proportional + toInteger feeFixed + toInteger feeFixed)', 'fee-exact'),
            'fixed part alone': ('(min (toInteger amount) (proportional + toInteger feeFixed))', '(toInteger feeFixed)', 'fee-bounds'),
        }, {
            'fee returned for a rejected input': ('  | feeFixed < 0 = Nothing\n', '  | feeFixed < 0 = Just 0\n'),
            'quot': ('toInteger feeBps + 9999) `div` 10000', 'toInteger feeBps + 9999) `quot` 10000'),
            'product of an Int64 and an Int': ('(toInteger amount * toInteger feeBps + 9999)', '(toInteger (amount * feeBps) + 9999)'),
            'second binding': ('      in Just (fromInteger', '          extra = proportional\n      in Just (fromInteger'),
            'Int amount': ('agreementProcessingFee :: Int -> Int64 -> Int64 -> Maybe Int64\n', 'agreementProcessingFee :: Int -> Int64 -> Int -> Maybe Int64\n'),
            'second clause': ('agreementProcessingFee feeBps feeFixed amount\n', 'agreementProcessingFee 0 0 _ = Just 0\nagreementProcessingFee feeBps feeFixed amount\n'),
        })

    def test_agreement_payment_split(self):
        self.check(agreement_split, 'agreementsplit', {
            'negative fee admitted': ('|| processingFee < 0 || commissionDue < 0 = Nothing', '|| commissionDue < 0 = Nothing', 'split-admission'),
            'platform part taken before the fee': ('afterProcessing = amount - processing\n', 'afterProcessing = amount\n', 'split-parts'),
            'fee charged twice to the provider': ('splitProviderAmountMinor = afterProcessing - platform', 'splitProviderAmountMinor = afterProcessing - platform - processing', 'split-parts'),
            'payers swapped': ('FeePaidByProvider -> min commissionDue afterProcessing\n            FeePaidByPlatform -> min (max 0 (commissionDue - processing)) afterProcessing',
                               'FeePaidByProvider -> min (max 0 (commissionDue - processing)) afterProcessing\n            FeePaidByPlatform -> min commissionDue afterProcessing', 'split-provider-bears-fee'),
            'platform loses the whole commission': ('min (max 0 (commissionDue - processing)) afterProcessing', 'min 0 afterProcessing', 'split-platform-bears-fee'),
        }, {
            'third payer': ('data ProcessingFeePayer = FeePaidByProvider | FeePaidByPlatform\n', 'data ProcessingFeePayer = FeePaidByProvider | FeePaidByPlatform | FeeShared\n'),
            'fourth field': ('  , splitProviderAmountMinor :: Int64\n', '  , splitProviderAmountMinor :: Int64\n  , splitReserveMinor :: Int64\n'),
            'alternatives in another order': ('FeePaidByProvider -> min commissionDue afterProcessing\n            FeePaidByPlatform -> min (max 0 (commissionDue - processing)) afterProcessing',
                                              'FeePaidByPlatform -> min (max 0 (commissionDue - processing)) afterProcessing\n            FeePaidByProvider -> min commissionDue afterProcessing'),
            'fourth binding': ('          afterProcessing = amount - processing\n', '          afterProcessing = amount - processing\n          reserve = 0\n'),
            'field from an unknown name': ('{ splitPlatformFeeMinor = platform', '{ splitPlatformFeeMinor = reserve'),
            'fee returned for a rejected input': ('|| commissionDue < 0 = Nothing', '|| commissionDue < 0 = Just (AgreementPaymentSplit 0 0 0)'),
        })

    def test_agreement_commission_due(self):
        self.check(agreement_commission, 'agreementcommission', {
            'deposit due is the whole deposit': ('AgreementDeposit -> max 0 (min commission deposit)', 'AgreementDeposit -> max 0 deposit', 'due-on-deposit'),
            'balance due is the whole commission less one': ('AgreementBalance -> max 0 (commission - max 0 collected)', 'AgreementBalance -> max 0 (commission - 1)', 'due-on-balance'),
            'balance due may exceed the commission': ('AgreementBalance -> max 0 (commission - max 0 collected)', 'AgreementBalance -> max 0 (commission + commission - max 0 collected)', 'due-bounds'),
            'balance collects the commission again': ('AgreementBalance -> max 0 (commission - max 0 collected)', 'AgreementBalance -> max 0 (min commission (commission - max 0 collected + 1))', 'due-total'),
        }, {
            'third kind': ('data AgreementPaymentKind = AgreementDeposit | AgreementBalance\n', 'data AgreementPaymentKind = AgreementDeposit | AgreementBalance | AgreementTopUp\n'),
            'alternatives in another order': ('  AgreementDeposit -> max 0 (min commission deposit)\n  AgreementBalance -> max 0 (commission - max 0 collected)',
                                              '  AgreementBalance -> max 0 (commission - max 0 collected)\n  AgreementDeposit -> max 0 (min commission deposit)'),
            'wildcard alternative': ('  AgreementBalance -> max 0 (commission - max 0 collected)', '  _ -> max 0 (commission - max 0 collected)'),
            'Int commission': ('agreementCommissionDue :: AgreementPaymentKind -> Int64 -> Int64 -> Int64 -> Int64\n', 'agreementCommissionDue :: AgreementPaymentKind -> Int -> Int64 -> Int64 -> Int64\n'),
            'unknown name': ('AgreementDeposit -> max 0 (min commission deposit)', 'AgreementDeposit -> max 0 (min commission nominalDeposit)'),
        })

    def test_agreement_amounts(self):
        self.check(agreement_amounts, 'agreementamounts', {
            'deposit rate above whole admitted': ('| depositBps < 0 || depositBps > 10000 = Nothing', '| depositBps < 0 = Nothing', 'amounts-admission'),
            'commission rounded half up': ('(toInteger amount * toInteger commissionBps) `div` 10000', '(toInteger amount * toInteger commissionBps + 5000) `div` 10000', 'amounts-commission'),
            'deposit rounded up': ('(toInteger amount * toInteger depositBps + 5000) `div` 10000', '(toInteger amount * toInteger depositBps + 9999) `div` 10000', 'amounts-deposit'),
            'deposit from the commission rate': ('(toInteger amount * toInteger depositBps + 5000) `div` 10000', '(toInteger amount * toInteger commissionBps + 5000) `div` 10000', 'amounts-deposit'),
            'balance one short': ('in Just (commission, deposit, amount - deposit)', 'in Just (commission, deposit, amount - deposit - 1)', 'amounts-bounds'),
        }, {
            'amounts returned for a rejected input': ('  | amount <= 0 = Nothing\n  | commissionBps < 0', '  | amount <= 0 = Just (0, 0, 0)\n  | commissionBps < 0'),
            'fourth part': ('in Just (commission, deposit, amount - deposit)', 'in Just (commission, deposit, amount - deposit, 0)'),
            'third binding': ('          deposit = fromInteger', '          reserve = 0\n          deposit = fromInteger'),
            'product in Int64': ('fromInteger ((toInteger amount * toInteger commissionBps) `div` 10000)', '(amount * commissionBps) `div` 10000'),
            'quot': ('toInteger commissionBps) `div` 10000', 'toInteger commissionBps) `quot` 10000'),
            'Integer result': ('agreementAmounts :: Int -> Int -> Int64 -> Maybe (Int64, Int64, Int64)\n', 'agreementAmounts :: Int -> Int -> Int64 -> Maybe (Integer, Int64, Int64)\n'),
        })

    def test_classified_slots(self):
        self.check(classified_slots, 'classifiedslots', {
            'last slot refused': ('  | remaining <= 0 = Nothing', '  | remaining <= 1 = Nothing', 'accept-admission'),
            'accept adds a slot': ('  | otherwise = Just (remaining - 1)', '  | otherwise = Just (remaining + 1)', 'accept-consumes-one'),
            'release returns two': ('slotsAfterRelease total remaining = min total (remaining + 1)', 'slotsAfterRelease total remaining = min total (remaining + 2)', 'release-returns-one'),
            'release resets to total': ('slotsAfterRelease total remaining = min total (remaining + 1)', 'slotsAfterRelease total remaining = min total (total + 1)', 'accept-then-release'),
        }, {
            'count returned when no slot remains': ('  | remaining <= 0 = Nothing', '  | remaining <= 0 = Just 0'),
            'third guard': ('  | otherwise = Just (remaining - 1)', '  | remaining == 1 = Just 0\n  | otherwise = Just (remaining - 1)'),
            'accepted branch without Just': ('  | otherwise = Just (remaining - 1)', '  | otherwise = pure (remaining - 1)'),
            'guarded release': ('slotsAfterRelease total remaining = min total (remaining + 1)', 'slotsAfterRelease total remaining\n  | remaining >= total = total\n  | otherwise = remaining + 1'),
            'Int64 counts': ('slotsAfterRelease :: Int -> Int -> Int\n', 'slotsAfterRelease :: Int64 -> Int64 -> Int64\n'),
        })

    def test_negotiation_rounds(self):
        self.check(negotiation_rounds, 'negotiationrounds', {
            'nine rounds': ('maxNegotiationRounds = 10\n', 'maxNegotiationRounds = 9\n', 'round-limit'),
            'counters start at round three': ('nextRound >= 2 && nextRound < maxNegotiationRounds', 'nextRound >= 3 && nextRound < maxNegotiationRounds', 'counter-rounds'),
            'either bound is enough': ('nextRound >= 2 && nextRound < maxNegotiationRounds', 'nextRound >= 2 || nextRound < maxNegotiationRounds', 'acceptance-fits'),
        }, {
            'computed limit': ('maxNegotiationRounds = 10\n', 'maxNegotiationRounds = defaultRounds\n'),
            'guarded predicate': ('counterRoundAllowed nextRound = nextRound >= 2 && nextRound < maxNegotiationRounds', 'counterRoundAllowed nextRound\n  | nextRound < 2 = False\n  | otherwise = nextRound < maxNegotiationRounds'),
            'Integer round': ('counterRoundAllowed :: Int -> Bool\n', 'counterRoundAllowed :: Integer -> Bool\n'),
            'unknown name': ('nextRound >= 2 && nextRound < maxNegotiationRounds', 'nextRound >= 2 && nextRound < roundLimit'),
        })

    def test_agreement_completion(self):
        guard = '  | settledOnPlatform && balance > 0 = AgreementBalanceDue'
        rule = '  not (settledOnPlatform && depositPaid)'
        self.check(agreement_completion, 'agreementcompletion', {
            'balance of one completes': (guard, '  | settledOnPlatform && balance > 1 = AgreementBalanceDue', 'completion-waits-for-balance'),
            'owed balance disputes': (guard, '  | settledOnPlatform && balance > 0 = AgreementDisputed', 'completion-waits-for-balance'),
            'negative balance waits': (guard, '  | settledOnPlatform && (balance > 0 || balance < 0) = AgreementBalanceDue', 'completion-completes-otherwise'),
            'otherwise cancels': ('  | otherwise = AgreementCompleted', '  | otherwise = AgreementCancelled', 'completion-completes-otherwise'),
            'cancel only off platform': (rule, '  not settledOnPlatform', 'cancel-rule'),
            'cancel whenever unpaid or paid': (rule, '  not (settledOnPlatform && depositPaid) || depositPaid', 'cancel-rule'),
        }, {
            'ninth status': ('  | AgreementDisputed | AgreementExpired\n', '  | AgreementDisputed | AgreementExpired | AgreementRefunded\n'),
            'Int balance': ('agreementCompletionTarget :: Bool -> Int64 -> AgreementStatus\n', 'agreementCompletionTarget :: Bool -> Int -> AgreementStatus\n'),
            'no otherwise': ('  | otherwise = AgreementCompleted\n', ''),
            'Boolean target': ('  | otherwise = AgreementCompleted', '  | otherwise = False'),
            'unknown status': ('  | otherwise = AgreementCompleted', '  | otherwise = AgreementClosed'),
            'helper': (rule, '  not (collected settledOnPlatform depositPaid)'),
            'status compared with a number': (guard, '  | settledOnPlatform && AgreementBalanceDue > 0 = AgreementBalanceDue'),
        })

    def test_negotiation_turn(self):
        waiting = '  status `elem` [ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ApplicationCounteredByApplicant]'
        accept_author, counter_author = 'acceptAllowedFor status ActorAuthor =\n', 'counterAllowedFor status ActorAuthor =\n'
        accept_applicant = 'acceptAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor'
        counter_applicant = 'counterAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor'
        self.check(negotiation_turn, 'negotiationturn', {
            'applicant accepts anything open': (accept_applicant, 'acceptAllowedFor status ActorApplicant = status `elem` [ApplicationSubmitted, ApplicationCounteredByAuthor]', 'accept-turn'),
            'author never counters a first offer': (counter_author + waiting, counter_author + waiting.replace('ApplicationSubmitted, ', ''), 'counter-turn'),
            'both accept an author counter': (accept_author + waiting, accept_author + waiting.replace('[', '[ApplicationCounteredByAuthor, '), 'one-side-at-a-time'),
            'applicant counters own counter': (counter_applicant, 'counterAllowedFor status ActorApplicant = status == ApplicationCounteredByApplicant', 'last-mover-waits'),
            'author accepts a converted offer': (accept_author + waiting, accept_author + waiting.replace('[', '[ApplicationConverted, '), 'closed-offers-refuse'),
        }, {
            'twelfth status': ('  | ApplicationExpired | ApplicationConversationOpen | ApplicationConverted\n', '  | ApplicationExpired | ApplicationConversationOpen | ApplicationConverted | ApplicationArchived\n'),
            'third actor': ('data NegotiationActor = ActorApplicant | ActorAuthor', 'data NegotiationActor = ActorApplicant | ActorAuthor | ActorAdmin'),
            'missing applicant clause': (accept_applicant + '\n', ''),
            'author clause turned into an applicant clause': (accept_author + waiting, 'acceptAllowedFor status ActorApplicant =\n' + waiting),
            'list from a name': (accept_author + waiting, accept_author + '  status `elem` openStatuses'),
            'set membership': (accept_author + waiting, accept_author + '  status `Set.member` openStatuses'),
            'empty list': (counter_author + waiting, counter_author + '  status `elem` []'),
            'actor in the status list': (counter_author + waiting, counter_author + waiting.replace('[', '[ActorAuthor, ')),
            'three arguments': ('counterAllowedFor status ActorApplicant = status', 'counterAllowedFor status ActorApplicant _ = status'),
        })

    def test_function_contract_suites(self):
        self.assertEqual(set(GENERIC_CASES), set(report.GENERIC_FUNCTION_SUITES))
        for name, (mutations, shapes) in GENERIC_CASES.items():
            with self.subTest(suite=name):
                stem = report.GENERIC_FUNCTION_SUITES[name][1]
                self.check(load(name, 'scripts/verify-' + stem + '.py'), name, mutations, shapes)

    def test_offer_amount(self):
        fixed = 'offerAmountAcceptable PriceFixed reference offered = reference /= Nothing && offered == reference'
        priced = 'offerAmountAcceptable _ _ (Just offered) = offered >= 0'
        self.check(offer_amount, 'offeramount', {
            'fixed admits a missing amount': (fixed, 'offerAmountAcceptable PriceFixed reference offered = offered == Nothing || offered == reference', 'fixed-exact'),
            'fixed admits any other amount': (fixed, 'offerAmountAcceptable PriceFixed reference offered = reference /= Nothing && offered /= reference', 'fixed-exact'),
            'open treated as fixed': ('offerAmountAcceptable PriceFixed reference offered', 'offerAmountAcceptable PriceOpen reference offered', 'negotiable-non-negative'),
            'negotiable at the reference refused': (priced, 'offerAmountAcceptable _ reference (Just offered) = offered >= 0 && Just offered /= reference', 'negotiable-non-negative'),
            'any amount admitted': (priced, 'offerAmountAcceptable _ _ (Just offered) = True', 'accepted-amount-bounds'),
        }, {
            'fourth price mode': ('data PriceMode = PriceOpen | PriceSuggested | PriceFixed', 'data PriceMode = PriceOpen | PriceSuggested | PriceFixed | PriceAuction'),
            'modes in another order': ('data PriceMode = PriceOpen | PriceSuggested | PriceFixed', 'data PriceMode = PriceFixed | PriceOpen | PriceSuggested'),
            'missing clause': ('offerAmountAcceptable _ _ Nothing = True\n', ''),
            'Int amounts': ('offerAmountAcceptable :: PriceMode -> Maybe Int64 -> Maybe Int64 -> Bool\n', 'offerAmountAcceptable :: PriceMode -> Maybe Int -> Maybe Int -> Bool\n'),
            'helper function': (priced, 'offerAmountAcceptable _ _ (Just offered) = nonNegative offered'),
            'fromMaybe': (fixed, 'offerAmountAcceptable PriceFixed reference offered = fromMaybe 0 offered == fromMaybe 1 reference'),
            'amount result': ('offerAmountAcceptable _ _ Nothing = True', 'offerAmountAcceptable _ _ Nothing = 0'),
            'case expression': (priced, 'offerAmountAcceptable _ _ (Just offered) = case offered of\n  0 -> True\n  _ -> offered > 0'),
        })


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

    def test_both_character_tables_are_recorded_and_a_change_during_the_run_proves_nothing(self):
        tables = ('scripts/lib/unicode_tables.json', 'scripts/lib/case_tables.json')
        for table in tables:
            with self.subTest(table=table), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)/'source'
                self.copy(root, overlap.CONTRACT, overlap.SCRIPT)

                def edited(sources, table=table, root=root):
                    with (root/table).open('a') as handle:
                        handle.write('\n')
                    return overlap.problems(sources)
                code, result = self.run_suite(root, Path(tmp)/'out', overlap, problems=edited)
                self.assertEqual(code, 1)
                self.assertEqual(result['error'], 'Source changed during verification')
                self.assertEqual({o['status'] for o in result['obligations']}, {'UNPROVEN'})
                self.assertLessEqual(set(tables), set(result['provenance']['files']))

    def test_existing_output_is_refused(self):
        with tempfile.TemporaryDirectory() as tmp, self.assertRaises(FileExistsError):
            suite.run(Path(tmp), overlap.CONTRACT, overlap.SCRIPT, 'LIA', overlap.problems)

    def test_contracts_name_only_their_own_requirement_and_pinned_sources(self):
        requirements = {r['id']: r for r in json.loads((ROOT/'formal/system/requirements.json').read_text())['requirements']}
        for name, requirement in (('overlap', 'SCHOOL-SLOT-OVERLAP-PREDICATE-001'),
                                  ('numericwire', 'PAY-MUSIC-NUMERIC-WIRE-001'),
                                  ('depositpolicy', 'PAY-DEPOSIT-POLICY-FUNCTION-001'),
                                  ('domocancel', 'PAY-DOMO-CANCEL-REFUND-FUNCTION-001'),
                                  ('cartamount', 'PAY-CART-SUBTOTAL-FUNCTION-001'),
                                  ('paymentauthorization', 'PAY-AUTHORIZATION-VOID-FUNCTION-001'),
                                  ('tipfee', 'PAY-TIP-PLATFORM-FEE-FUNCTION-001'),
                                  ('agreementfee', 'MKT-AGREEMENT-PROCESSING-FEE-FUNCTION-001'),
                                  ('agreementsplit', 'MKT-AGREEMENT-PAYMENT-SPLIT-FUNCTION-001'),
                                  ('agreementcommission', 'MKT-AGREEMENT-COMMISSION-DUE-FUNCTION-001'),
                                  ('agreementamounts', 'MKT-AGREEMENT-AMOUNTS-FUNCTION-001'),
                                  ('classifiedslots', 'MKT-CLASSIFIED-SLOTS-FUNCTION-001'),
                                  ('negotiationrounds', 'MKT-NEGOTIATION-ROUNDS-FUNCTION-001'),
                                  ('offeramount', 'MKT-OFFER-AMOUNT-FUNCTION-001'),
                                  ('agreementcompletion', 'MKT-AGREEMENT-COMPLETION-FUNCTION-001'),
                                  ('negotiationturn', 'MKT-NEGOTIATION-TURN-FUNCTION-001'),
                                  *((name, row[0]) for name, row in report.GENERIC_FUNCTION_SUITES.items())):
            contract = json.loads((ROOT/report.SUITES[name]['contract']).read_text())
            self.assertEqual({o['requirementId'] for o in contract['obligations']}, {requirement})
            self.assertEqual({o['category'] for o in contract['obligations']}, {'source-derived-' + name + '-SMT'})
            self.assertEqual(tuple(o['id'] for o in contract['obligations']), report.SUITES[name]['claims'])
            self.assertEqual(set(requirements[requirement]['implementation']), set(contract['reviewedSources']))


if __name__ == '__main__':
    unittest.main()
