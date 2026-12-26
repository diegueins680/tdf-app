#!/usr/bin/env python3
"""Source-derived contract of isValidContractEmailLocalChar in TDF.Contracts.Server.

The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as
their fixed ranges. An unrecognized shape fails closed. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/contract-email-local-char-function.json'
SCRIPT = 'scripts/verify-contract-email-local-char.py'
SOURCE = 'tdf-hq/src/TDF/Contracts/Server.hs'
MUTATIONS = (
    ('listed-character-refused',
     'isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
     'isValidContractEmailLocalChar c = (\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)) && c /= \'a\'', 'character-set'),
    ('accented-letter-accepted',
     'isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String)',
     'isValidContractEmailLocalChar c =\n  isAsciiLower c || isDigit c || c `elem` ("!#$%&\'*+/=?^_`{|}~.-" :: String) || c == \'\\xe9\'', 'ascii-only'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    character = m.variable('character', 'Char')
    holds, c = m.call('isValidContractEmailLocalChar', character).term, character.term
    ranges, singles = (('a', 'z'), ('0', '9')), "!#$%&'*+/=?^_`{|}~.-"
    listed = z3.Or(*[z3.And(c >= ord(low), c <= ord(high)) for low, high in ranges],
                   *[c == ord(single) for single in singles])
    claims = {
        'character-set': holds != listed,
        'ascii-only': z3.And(c >= 128, holds),
    }
    witnesses = {
        'listed-character-accepted': z3.And(c == ord('a'), holds),
        'space-refused': z3.And(c == 32, z3.Not(holds)),
        'accented-letter-refused': z3.And(c == 0xE9, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
