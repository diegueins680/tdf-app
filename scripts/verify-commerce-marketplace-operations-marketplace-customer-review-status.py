#!/usr/bin/env python3
"""Source-derived contract of marketplaceCustomerReviewStatus in TDF.Commerce.MarketplaceOperations.

The input is a constructor of MarketplaceCustomerReviewAction. The constructors
are read from the declarations in the same module. A refusal is a text, its
message; the translator writes -1 where an error would have its status. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-operations-marketplace-customer-review-status-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-marketplace-customer-review-status.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('customer-request-submitted-for-customer-request-approved',
     'marketplaceCustomerReviewStatus action = case action of\n  CustomerRequestApprove -> Right CustomerRequestApproved\n  CustomerRequestReject -> Right CustomerRequestRejected\n  CustomerRequestNeedsQuoteAction -> Right CustomerRequestNeedsQuote\n  CustomerRequestRequireReconciliation ->\n    Left "requires_reconciliation is only valid for deposit settlement review"',
     'marketplaceCustomerReviewStatus action = case action of\n  CustomerRequestApprove -> Right CustomerRequestSubmitted\n  CustomerRequestReject -> Right CustomerRequestRejected\n  CustomerRequestNeedsQuoteAction -> Right CustomerRequestNeedsQuote\n  CustomerRequestRequireReconciliation ->\n    Left "requires_reconciliation is only valid for deposit settlement review"', 'outcome-1'),
    ('customer-request-submitted-for-customer-request-rejected',
     'marketplaceCustomerReviewStatus action = case action of\n  CustomerRequestApprove -> Right CustomerRequestApproved\n  CustomerRequestReject -> Right CustomerRequestRejected\n  CustomerRequestNeedsQuoteAction -> Right CustomerRequestNeedsQuote\n  CustomerRequestRequireReconciliation ->\n    Left "requires_reconciliation is only valid for deposit settlement review"',
     'marketplaceCustomerReviewStatus action = case action of\n  CustomerRequestApprove -> Right CustomerRequestApproved\n  CustomerRequestReject -> Right CustomerRequestSubmitted\n  CustomerRequestNeedsQuoteAction -> Right CustomerRequestNeedsQuote\n  CustomerRequestRequireReconciliation ->\n    Left "requires_reconciliation is only valid for deposit settlement review"', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'MarketplaceCustomerReviewAction')
    found = m.call('marketplaceCustomerReviewStatus', p1)
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(p1.term == m.constructor('CustomerRequestApprove')), z3.Not(z3.And(accepted, payload == m.constructor('CustomerRequestApproved')))),
        'outcome-2': z3.And(z3.And(p1.term == m.constructor('CustomerRequestReject')), z3.Not(z3.And(accepted, payload == m.constructor('CustomerRequestRejected')))),
        'outcome-3': z3.And(z3.And(p1.term == m.constructor('CustomerRequestNeedsQuoteAction')), z3.Not(z3.And(accepted, payload == m.constructor('CustomerRequestNeedsQuote')))),
        'outcome-4': z3.And(z3.And(p1.term == m.constructor('CustomerRequestRequireReconciliation')), z3.Not(refusal(-1, [lit('requires_reconciliation is only valid for deposit settlement review')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term == m.constructor('CustomerRequestApprove')), z3.And(accepted, payload == m.constructor('CustomerRequestApproved'))),
        'outcome-2': z3.And(z3.And(p1.term == m.constructor('CustomerRequestReject')), z3.And(accepted, payload == m.constructor('CustomerRequestRejected'))),
        'outcome-3': z3.And(z3.And(p1.term == m.constructor('CustomerRequestNeedsQuoteAction')), z3.And(accepted, payload == m.constructor('CustomerRequestNeedsQuote'))),
        'outcome-4': z3.And(z3.And(p1.term == m.constructor('CustomerRequestRequireReconciliation')), refusal(-1, [lit('requires_reconciliation is only valid for deposit settlement review')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
