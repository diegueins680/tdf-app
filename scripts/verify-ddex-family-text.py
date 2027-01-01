#!/usr/bin/env python3
"""Source-derived contract of familyToText in TDF.DDEX.Types.

The value ranges over the 4 constructors of DdexFamily, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/ddex-family-text-function.json'
SCRIPT = 'scripts/verify-ddex-family-text.py'
SOURCE = 'tdf-hq/src/TDF/DDEX/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'familyToText FamilyERN  = "ERN"',
     'familyToText FamilyERN  = "RIN"', 'distinct-values'),
    ('text-changed',
     'familyToText FamilyMEAD = "MEAD"',
     'familyToText FamilyMEAD = "MEAD_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'DdexFamily'), m.variable('other', 'DdexFamily')
    text, other_text = m.call('familyToText', value).term, m.call('familyToText', other).term
    table = (('FamilyERN', 'ERN'), ('FamilyRIN', 'RIN'), ('FamilyDSR', 'DSR'), ('FamilyMEAD', 'MEAD'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'family-e-r-n-written': z3.And(value.term == m.constructor('FamilyERN'), text == z3.StringVal('ERN')),
        'family-m-e-a-d-written': z3.And(value.term == m.constructor('FamilyMEAD'), text == z3.StringVal('MEAD')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
