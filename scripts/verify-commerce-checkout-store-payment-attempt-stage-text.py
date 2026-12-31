#!/usr/bin/env python3
"""Source-derived contract of paymentAttemptStageText in TDF.Commerce.CheckoutStore.

The value ranges over the constructors of PaymentAttemptStage, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-checkout-store-payment-attempt-stage-text-function.json'
SCRIPT = 'scripts/verify-commerce-checkout-store-payment-attempt-stage-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'paymentAttemptStageText stage = case stage of\n  AttemptCreated -> "created"\n  AttemptRequiresCustomerAction -> "requires_customer_action"\n  AttemptProcessing -> "processing"\n  AttemptSucceeded -> "succeeded"\n  AttemptFailed -> "failed"\n  AttemptRequiresReview -> "requires_review"',
     'paymentAttemptStageText stage = case stage of\n  AttemptCreated -> "createdx"\n  AttemptRequiresCustomerAction -> "requires_customer_action"\n  AttemptProcessing -> "processing"\n  AttemptSucceeded -> "succeeded"\n  AttemptFailed -> "failed"\n  AttemptRequiresReview -> "requires_review"', 'value-1'),
    ('changed-value-2',
     'paymentAttemptStageText stage = case stage of\n  AttemptCreated -> "created"\n  AttemptRequiresCustomerAction -> "requires_customer_action"\n  AttemptProcessing -> "processing"\n  AttemptSucceeded -> "succeeded"\n  AttemptFailed -> "failed"\n  AttemptRequiresReview -> "requires_review"',
     'paymentAttemptStageText stage = case stage of\n  AttemptCreated -> "created"\n  AttemptRequiresCustomerAction -> "requires_customer_actionx"\n  AttemptProcessing -> "processing"\n  AttemptSucceeded -> "succeeded"\n  AttemptFailed -> "failed"\n  AttemptRequiresReview -> "requires_review"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'PaymentAttemptStage')
    found = m.call('paymentAttemptStageText', value)
    other = m.variable('other', 'PaymentAttemptStage')
    other_found = m.call('paymentAttemptStageText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('AttemptCreated')), z3.Not(found.term == z3.StringVal('created'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('AttemptRequiresCustomerAction')), z3.Not(found.term == z3.StringVal('requires_customer_action'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('AttemptProcessing')), z3.Not(found.term == z3.StringVal('processing'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('AttemptSucceeded')), z3.Not(found.term == z3.StringVal('succeeded'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('AttemptFailed')), z3.Not(found.term == z3.StringVal('failed'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('AttemptRequiresReview')), z3.Not(found.term == z3.StringVal('requires_review'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'attempt-created': z3.And(value.term == m.constructor('AttemptCreated'), found.term == z3.StringVal('created')),
        'attempt-requires-customer-action': z3.And(value.term == m.constructor('AttemptRequiresCustomerAction'), found.term == z3.StringVal('requires_customer_action')),
        'attempt-processing': z3.And(value.term == m.constructor('AttemptProcessing'), found.term == z3.StringVal('processing')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
