#!/usr/bin/env python3
"""Source-derived contract of isNonVisibleAscii in TDF.Routes.Academy.

The character ranges over every code point from 0 to 1114111; characters are
compared by code point. An unrecognized shape fails closed. Which fields the
callers check with it and what they do with a flagged character are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/academy-non-visible-char-function.json'
SCRIPT = 'scripts/verify-academy-non-visible-char.py'
SOURCE = 'tdf-hq/src/TDF/Routes/Academy.hs'
MUTATIONS = (
    ('space-passes',
     "isNonVisibleAscii ch = ch < '!' || ch > '~'",
     "isNonVisibleAscii ch = ch < ' ' || ch > '~'", 'outside-visible-ascii'),
    ('tilde-flagged',
     "isNonVisibleAscii ch = ch < '!' || ch > '~'",
     "isNonVisibleAscii ch = ch < '!' || ch > '}'", 'visible-ascii-passes'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    flagged, c = m.call('isNonVisibleAscii', character).term, character.term
    claims = {
        'outside-visible-ascii': flagged != z3.Or(c <= 32, c >= 127),
        'visible-ascii-passes': z3.And(c >= 33, c <= 126, flagged),
    }
    witnesses = {
        'space-flagged': z3.And(c == 32, flagged),
        'delete-flagged': z3.And(c == 127, flagged),
        'accented-letter-flagged': z3.And(c == 0xE9, flagged),
        'tilde-passes': z3.And(c == 126, z3.Not(flagged)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
