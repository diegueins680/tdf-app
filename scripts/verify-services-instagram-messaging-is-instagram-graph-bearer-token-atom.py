#!/usr/bin/env python3
"""Source-derived contract of isInstagramGraphBearerTokenAtom in TDF.Services.InstagramMessaging.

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

CONTRACT = 'formal/system/services-instagram-messaging-is-instagram-graph-bearer-token-atom-function.json'
SCRIPT = 'scripts/verify-services-instagram-messaging-is-instagram-graph-bearer-token-atom.py'
SOURCE = 'tdf-hq/src/TDF/Services/InstagramMessaging.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
     'isInstagramGraphBearerTokenAtom ch = (\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  ) && ch /= \'+\'', 'character-set'),
    ('last-code-point-accepted',
     'isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)',
     'isInstagramGraphBearerTokenAtom ch =\n  isAlphaNum ch || ch `elem` (".-_~+/=" :: String)\n  || ch == \'\\x10ffff\'', 'bounded-above'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('isInstagramGraphBearerTokenAtom', character).term, character.term
    tables = fc.hs.unicode_tables()
    listed = z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((43, 43), (45, 47), (61, 61), (95, 95), (126, 126))], fc.hs.within(c, tables['predicates']['isAlphaNum']))
    claims = {
        'character-set': holds != listed,
        'bounded-above': z3.And(c > 205743, holds),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 43, holds),
        'unlisted-character-does-not': z3.And(c == 32, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
