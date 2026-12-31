#!/usr/bin/env python3
"""Source-derived contract of marketplaceDepositStateText in TDF.Commerce.MarketplaceRentals.

The value ranges over the constructors of MarketplaceDepositState, read from
its declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-rentals-marketplace-deposit-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-rentals-marketplace-deposit-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceRentals.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceDepositStateText state = case state of\n  DepositAwaitingPayment -> "awaiting_payment"\n  DepositCollected -> "collected"\n  DepositInspectionPending -> "inspection_pending"\n  DepositDeductionProposed -> "deduction_proposed"\n  DepositRefundDue -> "refund_due"\n  DepositPartialRefundDue -> "partial_refund_due"\n  DepositRefunded -> "refunded"\n  DepositPartiallyRefunded -> "partially_refunded"\n  DepositForfeited -> "forfeited"\n  DepositDisputed -> "disputed"',
     'marketplaceDepositStateText state = case state of\n  DepositAwaitingPayment -> "awaiting_paymentx"\n  DepositCollected -> "collected"\n  DepositInspectionPending -> "inspection_pending"\n  DepositDeductionProposed -> "deduction_proposed"\n  DepositRefundDue -> "refund_due"\n  DepositPartialRefundDue -> "partial_refund_due"\n  DepositRefunded -> "refunded"\n  DepositPartiallyRefunded -> "partially_refunded"\n  DepositForfeited -> "forfeited"\n  DepositDisputed -> "disputed"', 'value-1'),
    ('changed-value-2',
     'marketplaceDepositStateText state = case state of\n  DepositAwaitingPayment -> "awaiting_payment"\n  DepositCollected -> "collected"\n  DepositInspectionPending -> "inspection_pending"\n  DepositDeductionProposed -> "deduction_proposed"\n  DepositRefundDue -> "refund_due"\n  DepositPartialRefundDue -> "partial_refund_due"\n  DepositRefunded -> "refunded"\n  DepositPartiallyRefunded -> "partially_refunded"\n  DepositForfeited -> "forfeited"\n  DepositDisputed -> "disputed"',
     'marketplaceDepositStateText state = case state of\n  DepositAwaitingPayment -> "awaiting_payment"\n  DepositCollected -> "collectedx"\n  DepositInspectionPending -> "inspection_pending"\n  DepositDeductionProposed -> "deduction_proposed"\n  DepositRefundDue -> "refund_due"\n  DepositPartialRefundDue -> "partial_refund_due"\n  DepositRefunded -> "refunded"\n  DepositPartiallyRefunded -> "partially_refunded"\n  DepositForfeited -> "forfeited"\n  DepositDisputed -> "disputed"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceDepositState')
    found = m.call('marketplaceDepositStateText', value)
    other = m.variable('other', 'MarketplaceDepositState')
    other_found = m.call('marketplaceDepositStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('DepositAwaitingPayment')), z3.Not(found.term == z3.StringVal('awaiting_payment'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('DepositCollected')), z3.Not(found.term == z3.StringVal('collected'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('DepositInspectionPending')), z3.Not(found.term == z3.StringVal('inspection_pending'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('DepositDeductionProposed')), z3.Not(found.term == z3.StringVal('deduction_proposed'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('DepositRefundDue')), z3.Not(found.term == z3.StringVal('refund_due'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('DepositPartialRefundDue')), z3.Not(found.term == z3.StringVal('partial_refund_due'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('DepositRefunded')), z3.Not(found.term == z3.StringVal('refunded'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('DepositPartiallyRefunded')), z3.Not(found.term == z3.StringVal('partially_refunded'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('DepositForfeited')), z3.Not(found.term == z3.StringVal('forfeited'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('DepositDisputed')), z3.Not(found.term == z3.StringVal('disputed'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'deposit-awaiting-payment': z3.And(value.term == m.constructor('DepositAwaitingPayment'), found.term == z3.StringVal('awaiting_payment')),
        'deposit-collected': z3.And(value.term == m.constructor('DepositCollected'), found.term == z3.StringVal('collected')),
        'deposit-inspection-pending': z3.And(value.term == m.constructor('DepositInspectionPending'), found.term == z3.StringVal('inspection_pending')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
