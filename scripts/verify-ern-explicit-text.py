#!/usr/bin/env python3
"""Source-derived contract of explicitText in TDF.MusicRelease.DDEX.ERN432.

The flag takes both truth values; the texts are compared as strings. An
unrecognized shape fails closed. Where the flag comes from and the other
parental warning values of the standard are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/ern-explicit-text-function.json'
SCRIPT = 'scripts/verify-ern-explicit-text.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/DDEX/ERN432.hs'
MUTATIONS = (
    ('both-not-explicit',
     'explicitText True = "Explicit"',
     'explicitText True = "NotExplicit"', 'distinct-values'),
    ('spaced-text',
     'explicitText False = "NotExplicit"',
     'explicitText False = "Not Explicit"', 'explicit-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    flag, other = m.variable('explicit', 'Bool'), m.variable('other', 'Bool')
    text, other_text = m.call('explicitText', flag).term, m.call('explicitText', other).term
    claims = {
        'explicit-values': z3.Or(z3.And(flag.term, text != z3.StringVal('Explicit')),
                                 z3.And(z3.Not(flag.term), text != z3.StringVal('NotExplicit'))),
        'distinct-values': z3.And(flag.term != other.term, text == other_text),
    }
    witnesses = {
        'explicit-written': z3.And(flag.term, text == z3.StringVal('Explicit')),
        'not-explicit-written': z3.And(z3.Not(flag.term), text == z3.StringVal('NotExplicit')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
