#!/usr/bin/env python3
"""Source-derived contract of isValidSocialEventEmailLocalChar in TDF.Server.SocialEventsHandlers.

The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from
the tables of base-4.20.2.0. An unrecognized shape fails closed. The rules on
the whole value and what callers do with the verdict are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-is-valid-social-event-email-local-char-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-is-valid-social-event-email-local-char.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'isValidSocialEventEmailLocalChar c =\n    isAscii c\n        && (isAlphaNum c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String))',
     'isValidSocialEventEmailLocalChar c = (\n    isAscii c\n        && (isAlphaNum c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String))\n  ) && c /= \'!\'', 'character-set'),
    ('accented-letter-accepted',
     'isValidSocialEventEmailLocalChar c =\n    isAscii c\n        && (isAlphaNum c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String))',
     'isValidSocialEventEmailLocalChar c =\n    isAscii c\n        && (isAlphaNum c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String))\n  || c == \'\\xe9\'', 'ascii-only'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('isValidSocialEventEmailLocalChar', character).term, character.term
    listed = z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 39), (42, 43), (45, 57), (61, 61), (63, 63), (65, 90), (94, 126))])
    claims = {
        'character-set': holds != listed,
        'ascii-only': z3.And(c >= 128, holds),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 33, holds),
        'unlisted-character-does-not': z3.And(c == 32, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
