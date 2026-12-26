#!/usr/bin/env python3
"""Source-derived contract of textToFamily and familyToText in TDF.DDEX.Types.

The text ranges over every string and the family over the four constructors of
DdexFamily, read from the source; the parser is applied to the result of the
writer for the round trip. An unrecognized shape fails closed. Normalization by
callers and the documents the family is taken from are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/ddex-family-parse-function.json'
SCRIPT = 'scripts/verify-ddex-family-parse.py'
SOURCE = 'tdf-hq/src/TDF/DDEX/Types.hs'
MUTATIONS = (
    ('rin-read-as-ern',
     'textToFamily "RIN"  = Just FamilyRIN',
     'textToFamily "RIN"  = Just FamilyERN', 'round-trip'),
    ('everything-read',
     'textToFamily _      = Nothing',
     'textToFamily _      = Just FamilyERN', 'parse-table'),
    ('writer-in-lower-case',
     'familyToText FamilyDSR  = "DSR"',
     'familyToText FamilyDSR  = "dsr"', 'round-trip'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    raw, family = m.variable('raw', 'Text'), m.variable('family', 'DdexFamily')
    present, payload = m.call('textToFamily', raw).term
    back_present, back = m.call('textToFamily', m.call('familyToText', family)).term
    table = (('ERN', 'FamilyERN'), ('RIN', 'FamilyRIN'), ('DSR', 'FamilyDSR'), ('MEAD', 'FamilyMEAD'))
    known = z3.Or(*[raw.term == z3.StringVal(text) for text, _ in table])
    claims = {
        'parse-table': z3.Or(z3.And(z3.Not(known), present),
                             *[z3.And(raw.term == z3.StringVal(text),
                                      z3.Not(z3.And(present, payload == m.constructor(name)))) for text, name in table]),
        'round-trip': z3.Not(z3.And(back_present, back == family.term)),
    }
    witnesses = {
        'ern-read': z3.And(raw.term == z3.StringVal('ERN'), present, payload == m.constructor('FamilyERN')),
        'lower-case-refused': z3.And(raw.term == z3.StringVal('ern'), z3.Not(present)),
        'empty-text-refused': z3.And(raw.term == z3.StringVal(''), z3.Not(present)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
