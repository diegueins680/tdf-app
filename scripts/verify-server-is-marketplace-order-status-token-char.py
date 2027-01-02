#!/usr/bin/env python3
"""Source-derived contract of isMarketplaceOrderStatusTokenChar and isMarketplaceOrderStatusAtom and isAsciiDecimalDigit and isMarketplaceOrderStatusSeparator in TDF.Server.

The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as
their fixed ranges. isMarketplaceOrderStatusAtom, isAsciiDecimalDigit,
isMarketplaceOrderStatusSeparator are read from the same module. An
unrecognized shape fails closed. The rules on the whole value and what callers
do with the verdict are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-is-marketplace-order-status-token-char-function.json'
SCRIPT = 'scripts/verify-server-is-marketplace-order-status-token-char.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('listed-character-excluded',
     'isMarketplaceOrderStatusTokenChar ch =\n  isMarketplaceOrderStatusAtom ch || isMarketplaceOrderStatusSeparator ch',
     "isMarketplaceOrderStatusTokenChar ch = (\n  isMarketplaceOrderStatusAtom ch || isMarketplaceOrderStatusSeparator ch\n  ) && ch /= '-'", 'character-set'),
    ('accented-letter-accepted',
     'isMarketplaceOrderStatusTokenChar ch =\n  isMarketplaceOrderStatusAtom ch || isMarketplaceOrderStatusSeparator ch',
     "isMarketplaceOrderStatusTokenChar ch =\n  isMarketplaceOrderStatusAtom ch || isMarketplaceOrderStatusSeparator ch\n  || ch == '\\xe9'", 'ascii-only'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isMarketplaceOrderStatusAtom')
    m.use('isAsciiDecimalDigit')
    m.use('isMarketplaceOrderStatusSeparator')
    character = m.variable('character', 'Char')
    holds, c = m.call('isMarketplaceOrderStatusTokenChar', character).term, character.term
    listed = z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32), (45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    claims = {
        'character-set': holds != listed,
        'ascii-only': z3.And(c >= 128, holds),
    }
    witnesses = {
        'listed-character-holds': z3.And(c == 45, holds),
        'unlisted-character-does-not': z3.And(c == 126, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
