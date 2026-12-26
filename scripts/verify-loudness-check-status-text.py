#!/usr/bin/env python3
"""Source-derived contract of checkStatusText in TDF.MusicRelease.Loudness.

The value ranges over the 5 constructors of CheckStatus, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/loudness-check-status-text-function.json'
SCRIPT = 'scripts/verify-loudness-check-status-text.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/Loudness.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  CheckPass -> "pass"',
     '  CheckPass -> "warn"', 'distinct-values'),
    ('text-changed',
     '  CheckNotMeasured -> "not_measured"',
     '  CheckNotMeasured -> "not_measured_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'CheckStatus'), m.variable('other', 'CheckStatus')
    text, other_text = m.call('checkStatusText', value).term, m.call('checkStatusText', other).term
    table = (('CheckPass', 'pass'), ('CheckWarn', 'warn'), ('CheckFailed', 'failed'), ('CheckPending', 'pending'), ('CheckNotMeasured', 'not_measured'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'check-pass-written': z3.And(value.term == m.constructor('CheckPass'), text == z3.StringVal('pass')),
        'check-not-measured-written': z3.And(value.term == m.constructor('CheckNotMeasured'), text == z3.StringVal('not_measured')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
