#!/usr/bin/env python3
"""Source-derived contract of discountLeavesAmountToPay in TDF.Commerce.Merch.

The three amounts range over the signed 64-bit integers; the sum is compared
over the unbounded integers, as the source computes it with toInteger. An
unrecognized shape fails closed. The discount terms, the redemption record, tax
and the payable total of the order are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-discount-leaves-amount-function.json'
SCRIPT = 'scripts/verify-merch-discount-leaves-amount.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Merch.hs'
MUTATIONS = (
    ('free-order-accepted',
     'toInteger subtotal - toInteger discount + toInteger shipping <= 0',
     'toInteger subtotal - toInteger discount + toInteger shipping < 0', 'discounted-order-has-an-amount-to-pay'),
    ('sum-wraps',
     'toInteger subtotal - toInteger discount + toInteger shipping <= 0',
     'subtotal - discount + shipping <= 0', 'amount-to-pay'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    subtotal, discount, shipping = (m.variable(name, 'Int64') for name in ('subtotal', 'discount', 'shipping'))
    accepted, _, status, body = m.call('discountLeavesAmountToPay', subtotal, discount, shipping).term
    s, d, h = subtotal.term, discount.term, shipping.term

    lit = fc.hs.text_literal
    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'amount-to-pay': z3.Not(z3.If(z3.And(d > 0, s - d + h <= 0), refuses('This discount code covers the whole purchase with the chosen delivery; an order needs an amount to pay'), accepted)),
        'discounted-order-has-an-amount-to-pay': z3.And(accepted, d > 0, s - d + h <= 0),
        'no-discount-is-not-refused': z3.And(z3.Not(accepted), d <= 0),
    }
    witnesses = {
        'discount-below-subtotal': z3.And(s == 2000, d == 500, h == 0, accepted),
        'shipping-leaves-an-amount': z3.And(s == 2000, d == 2000, h == 300, accepted),
        'whole-purchase-covered': z3.And(s == 2000, d == 2000, h == 0, refuses('This discount code covers the whole purchase with the chosen delivery; an order needs an amount to pay')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
