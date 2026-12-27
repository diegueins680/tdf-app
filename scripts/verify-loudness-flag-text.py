#!/usr/bin/env python3
"""Source-derived contract of loudnessFlagText in TDF.MusicRelease.Loudness.

The value ranges over the 3 constructors of LoudnessFlag, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/loudness-flag-text-function.json'
SCRIPT = 'scripts/verify-loudness-flag-text.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/Loudness.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  TooLoud -> "too_loud"',
     '  TooLoud -> "too_quiet"', 'distinct-values'),
    ('text-changed',
     '  TruePeakOver -> "true_peak_over"',
     '  TruePeakOver -> "true_peak_over_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'LoudnessFlag'), m.variable('other', 'LoudnessFlag')
    text, other_text = m.call('loudnessFlagText', value).term, m.call('loudnessFlagText', other).term
    table = (('TooLoud', 'too_loud'), ('TooQuiet', 'too_quiet'), ('TruePeakOver', 'true_peak_over'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'too-loud-written': z3.And(value.term == m.constructor('TooLoud'), text == z3.StringVal('too_loud')),
        'true-peak-over-written': z3.And(value.term == m.constructor('TruePeakOver'), text == z3.StringVal('true_peak_over')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
