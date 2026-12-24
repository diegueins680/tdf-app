#!/usr/bin/env python3
"""Source-derived contract of TDF.Trials.SlotSuggestions.overlaps.

The single defining expression of `overlaps` is read from the pinned source and
lowered clause by clause; an unrecognized shape fails closed. Instants are
integers (UTCTime at its own resolution is a total order that embeds in them).
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/interval-overlap.json'
SCRIPT = 'scripts/verify-interval-overlap.py'
SOURCE = 'tdf-hq/src/TDF/Trials/SlotSuggestions.hs'


def expression(source):
    found = re.findall(r'(?m)^overlaps :: Interval -> Interval -> Bool\noverlaps a b = ([^\n]+)\n(?![ \t])', source)
    if len(found) != 1 or len(re.findall(r'(?m)^overlaps\b', source)) != 2:
        raise ValueError('Unsupported definition of overlaps')
    if (len(re.findall(r'(?m)^data Interval = Interval\n  \{ ivStart :: !UTCTime\n  , ivEnd   :: !UTCTime\n', source)) != 1
            or len(re.findall(r'\bivStart\s*::|\bivEnd\s*::', source)) != 2):
        raise ValueError('Unsupported Interval declaration')
    return found[0]


def lower(text, bounds):
    """Conjunction of strict or weak comparisons between interval endpoints."""
    import z3

    def term(value):
        match = re.fullmatch(r'(ivStart|ivEnd) ([ab])', value.strip())
        if not match:
            raise ValueError('Unsupported term: ' + value)
        return bounds[match[2]][0 if match[1] == 'ivStart' else 1]
    clauses = []
    for clause in text.split('&&'):
        match = re.fullmatch(r'\s*(.+?) (<=|<|>=|>) (.+?)\s*', clause)
        if not match or '||' in clause or '(' in clause:
            raise ValueError('Unsupported clause: ' + clause)
        left, right = term(match[1]), term(match[3])
        clauses.append({'<': left < right, '<=': left <= right, '>': left > right, '>=': left >= right}[match[2]])
    return z3.And(*clauses)


def problems(sources):
    import z3
    text = expression(sources[SOURCE])
    a_start, a_end, b_start, b_end, t = z3.Ints('a_start a_end b_start b_end t')
    a, b = (a_start, a_end), (b_start, b_end)
    non_empty = z3.And(a_start < a_end, b_start < b_end)
    # Normative statement, independent of the source: one instant lies in both half-open intervals.
    shares = z3.Exists([t], z3.And(a_start <= t, t < a_end, b_start <= t, t < b_end))

    def equivalence(candidate):
        return z3.And(non_empty, z3.Xor(lower(candidate, {'a': a, 'b': b}), shares))
    actual = lower(text, {'a': a, 'b': b})
    yield 'overlap-equivalence', equivalence(text), 'unsat'
    yield 'overlap-symmetry', z3.Xor(actual, lower(text, {'a': b, 'b': a})), 'unsat'
    yield 'witness-overlapping', z3.And(non_empty, actual, shares), 'sat'
    yield 'witness-touching', z3.And(non_empty, a_end == b_start, z3.Not(actual), z3.Not(shares)), 'sat'
    for name, changed in (('closed-comparison', text.replace('<', '<=')),
                          ('one-sided', text.split('&&')[0])):
        if changed == text:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, equivalence(changed), 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
