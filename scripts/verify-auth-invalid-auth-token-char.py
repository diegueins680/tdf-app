#!/usr/bin/env python3
"""Source-derived contract of invalidAuthTokenChar in TDF.Auth.

The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as
their fixed ranges. An unrecognized shape fails closed. The rules on the whole
value and what callers do with the verdict are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/auth-invalid-auth-token-char-function.json'
SCRIPT = 'scripts/verify-auth-invalid-auth-token-char.py'
SOURCE = 'tdf-hq/src/TDF/Auth.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'invalidAuthTokenChar ch =\n  isSpace ch\n    || isControl ch\n    || ch < \'!\'\n    || ch > \'~\'\n    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
     'invalidAuthTokenChar ch = (\n  isSpace ch\n    || isControl ch\n    || ch < \'!\'\n    || ch > \'~\'\n    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n  ) && ch /= \',\'', 'character-set'),
    ('last-code-point-excluded',
     'invalidAuthTokenChar ch =\n  isSpace ch\n    || isControl ch\n    || ch < \'!\'\n    || ch > \'~\'\n    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']',
     'invalidAuthTokenChar ch = (\n  isSpace ch\n    || isControl ch\n    || ch < \'!\'\n    || ch > \'~\'\n    || ch `elem` [\'"\', \';\', \',\', \'\\\\\']\n  ) && ch /= \'\\x10ffff\'', 'upper-range-whole'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('invalidAuthTokenChar', character).term, character.term
    listed = z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 43), (45, 58), (60, 91), (93, 126))]))
    claims = {
        'character-set': holds != listed,
        'upper-range-whole': z3.And(c >= 127, z3.Not(holds)),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 44, holds),
        'unlisted-character-does-not': z3.And(c == 65, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
