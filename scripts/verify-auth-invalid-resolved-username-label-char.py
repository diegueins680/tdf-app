#!/usr/bin/env python3
"""Source-derived contract of invalidResolvedUsernameLabelChar in TDF.Auth.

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

CONTRACT = 'formal/system/auth-invalid-resolved-username-label-char-function.json'
SCRIPT = 'scripts/verify-auth-invalid-resolved-username-label-char.py'
SOURCE = 'tdf-hq/src/TDF/Auth.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'invalidResolvedUsernameLabelChar ch =\n  isSpace ch\n    || isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n    || ch `elem` (":/\\\\?#" :: String)',
     'invalidResolvedUsernameLabelChar ch = (\n  isSpace ch\n    || isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n    || ch `elem` (":/\\\\?#" :: String)\n  ) && ch /= \'#\'', 'character-set'),
    ('last-code-point-accepted',
     'invalidResolvedUsernameLabelChar ch =\n  isSpace ch\n    || isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n    || ch `elem` (":/\\\\?#" :: String)',
     'invalidResolvedUsernameLabelChar ch =\n  isSpace ch\n    || isControl ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n    || ch `elem` (":/\\\\?#" :: String)\n  || ch == \'\\x10ffff\'', 'bounded-above'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('invalidResolvedUsernameLabelChar', character).term, character.term
    tables = fc.hs.unicode_tables()
    listed = z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((35, 35), (47, 47), (58, 58), (63, 63), (92, 92))], fc.hs.within(c, tables['categories']['Format']), fc.hs.within(c, tables['categories']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator']))
    claims = {
        'character-set': holds != listed,
        'bounded-above': z3.And(c > 917631, holds),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 35, holds),
        'unlisted-character-does-not': z3.And(c == 65, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
