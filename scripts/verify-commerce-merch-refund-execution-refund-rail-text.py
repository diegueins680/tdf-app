#!/usr/bin/env python3
"""Source-derived contract of refundRailText in TDF.Commerce.MerchRefundExecution.

The value ranges over the constructors of RefundRail, read from its declaration
in the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-refund-execution-refund-rail-text-function.json'
SCRIPT = 'scripts/verify-commerce-merch-refund-execution-refund-rail-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('changed-value-1',
     'refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manual"',
     'refundRailText RailPayPal = "paypalx"\nrefundRailText RailManual = "manual"', 'value-1'),
    ('changed-value-2',
     'refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manual"',
     'refundRailText RailPayPal = "paypal"\nrefundRailText RailManual = "manualx"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'RefundRail')
    found = m.call('refundRailText', value)
    other = m.variable('other', 'RefundRail')
    other_found = m.call('refundRailText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('RailPayPal')), z3.Not(found.term == z3.StringVal('paypal'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('RailManual')), z3.Not(found.term == z3.StringVal('manual'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'rail-pay-pal': z3.And(value.term == m.constructor('RailPayPal'), found.term == z3.StringVal('paypal')),
        'rail-manual': z3.And(value.term == m.constructor('RailManual'), found.term == z3.StringVal('manual')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
