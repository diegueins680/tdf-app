#!/usr/bin/env python3
"""Source-derived contract of invalidMessageBodyControlChar in TDF.Services.InstagramMessaging.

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

CONTRACT = 'formal/system/services-instagram-messaging-invalid-message-body-control-char-function.json'
SCRIPT = 'scripts/verify-services-instagram-messaging-invalid-message-body-control-char.py'
SOURCE = 'tdf-hq/src/TDF/Services/InstagramMessaging.hs'
MUTATIONS = (
    ('listed-character-excluded',
     "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
     "invalidMessageBodyControlChar ch = (\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t') && ch /= '\\x0'", 'character-set'),
    ('last-code-point-accepted',
     "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t'",
     "invalidMessageBodyControlChar ch =\n  isControl ch && ch /= '\\n' && ch /= '\\r' && ch /= '\\t' || ch == '\\x10ffff'", 'bounded-above'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('invalidMessageBodyControlChar', character).term, character.term
    listed = z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((0, 8), (11, 12), (14, 31), (127, 159))])
    claims = {
        'character-set': holds != listed,
        'bounded-above': z3.And(c > 159, holds),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 0, holds),
        'unlisted-character-does-not': z3.And(c == 32, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
