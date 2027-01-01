#!/usr/bin/env python3
"""Source-derived contract of measurementStateText in TDF.MusicRelease.Loudness.

The value ranges over the 4 constructors of MeasurementState, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/loudness-measurement-state-text-function.json'
SCRIPT = 'scripts/verify-loudness-measurement-state-text.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/Loudness.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  Pending -> "pending"',
     '  Pending -> "measured"', 'distinct-values'),
    ('text-changed',
     '  Superseded -> "superseded"',
     '  Superseded -> "superseded_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'MeasurementState'), m.variable('other', 'MeasurementState')
    text, other_text = m.call('measurementStateText', value).term, m.call('measurementStateText', other).term
    table = (('Pending', 'pending'), ('Measured', 'measured'), ('Failed', 'failed'), ('Superseded', 'superseded'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'pending-written': z3.And(value.term == m.constructor('Pending'), text == z3.StringVal('pending')),
        'superseded-written': z3.And(value.term == m.constructor('Superseded'), text == z3.StringVal('superseded')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
