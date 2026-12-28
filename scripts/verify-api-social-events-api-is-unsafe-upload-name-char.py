#!/usr/bin/env python3
"""Source-derived contract of isUnsafeUploadNameChar in TDF.API.SocialEventsAPI.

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

CONTRACT = 'formal/system/api-social-events-api-is-unsafe-upload-name-char-function.json'
SCRIPT = 'scripts/verify-api-social-events-api-is-unsafe-upload-name-char.py'
SOURCE = 'tdf-hq/src/TDF/API/SocialEventsAPI.hs'
MUTATIONS = (
    ('listed-character-excluded',
     "isUnsafeUploadNameChar ch =\n    isControl ch\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n        || (generalCategory ch == Space && ch /= ' ')",
     "isUnsafeUploadNameChar ch = (\n    isControl ch\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n        || (generalCategory ch == Space && ch /= ' ')\n  ) && ch /= '\\x0'", 'character-set'),
    ('last-code-point-accepted',
     "isUnsafeUploadNameChar ch =\n    isControl ch\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n        || (generalCategory ch == Space && ch /= ' ')",
     "isUnsafeUploadNameChar ch =\n    isControl ch\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n        || (generalCategory ch == Space && ch /= ' ')\n  || ch == '\\x10ffff'", 'bounded-above'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('isUnsafeUploadNameChar', character).term, character.term
    tables = fc.hs.unicode_tables()
    listed = z3.Or(fc.hs.within(c, tables['categories']['Format']), fc.hs.within(c, tables['categories']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32))
    claims = {
        'character-set': holds != listed,
        'bounded-above': z3.And(c > 917631, holds),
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
