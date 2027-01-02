#!/usr/bin/env python3
"""Source-derived contract of validateQuantity in TDF.Commerce.Merch.

The input is a 64-bit integer. The second parameter is the name of the field:
any text. The claims hold for every such name. A refusal is a text, its
message; the translator writes -1 where an error would have its status. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-validate-quantity-function.json'
SCRIPT = 'scripts/verify-commerce-merch-validate-quantity.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Merch.hs'
MUTATIONS = (
    ('2-for-1',
     'validateQuantity quantity\n  | quantity < 1 || quantity > 100 = Left "Quantity must be between 1 and 100"\n  | otherwise = Right quantity',
     'validateQuantity quantity\n  | quantity < 2 || quantity > 100 = Left "Quantity must be between 1 and 100"\n  | otherwise = Right quantity', 'outcome-2'),
    ('101-for-100',
     'validateQuantity quantity\n  | quantity < 1 || quantity > 100 = Left "Quantity must be between 1 and 100"\n  | otherwise = Right quantity',
     'validateQuantity quantity\n  | quantity < 1 || quantity > 101 = Left "Quantity must be between 1 and 100"\n  | otherwise = Right quantity', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int')
    found = m.call('validateQuantity', value)
    given, number = z3.BoolVal(True), value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(given, z3.Or(number <= 0, number >= 101)), z3.Not(refusal(-1, [lit('Quantity must be between 1 and 100')]))),
        'outcome-2': z3.And(z3.And(given, z3.And(number >= 1, number <= 100)), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 101, refusal(-1, [lit('Quantity must be between 1 and 100')])),
        'outcome-2': z3.And(given, number == 100, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
