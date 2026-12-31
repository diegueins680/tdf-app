#!/usr/bin/env python3
"""Source-derived contract of isUnsafeAssetQrTokenChar in TDF.ServerExtra.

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

CONTRACT = 'formal/system/server-extra-is-unsafe-asset-qr-token-char-function.json'
SCRIPT = 'scripts/verify-server-extra-is-unsafe-asset-qr-token-char.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'isUnsafeAssetQrTokenChar ch =\n  not (isAscii ch)\n    || isControl ch\n    || isSpace ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
     "isUnsafeAssetQrTokenChar ch = (\n  not (isAscii ch)\n    || isControl ch\n    || isSpace ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  ) && ch /= '\\x0'", 'character-set'),
    ('last-code-point-excluded',
     'isUnsafeAssetQrTokenChar ch =\n  not (isAscii ch)\n    || isControl ch\n    || isSpace ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
     "isUnsafeAssetQrTokenChar ch = (\n  not (isAscii ch)\n    || isControl ch\n    || isSpace ch\n    || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]\n  ) && ch /= '\\x10ffff'", 'upper-range-whole'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('isUnsafeAssetQrTokenChar', character).term, character.term
    listed = z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)]))
    claims = {
        'character-set': holds != listed,
        'upper-range-whole': z3.And(c >= 127, z3.Not(holds)),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 0, holds),
        'unlisted-character-does-not': z3.And(c == 65, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
