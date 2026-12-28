#!/usr/bin/env python3
"""Source-derived contract of marketplaceCustomerRequestStatusText in TDF.Commerce.MarketplaceOperations.

The value ranges over the constructors of MarketplaceCustomerRequestStatus,
read from its declaration in the same module. An unrecognized shape fails
closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-operations-marketplace-customer-request-status-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-marketplace-customer-request-status-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceCustomerRequestStatusText status = case status of\n  CustomerRequestSubmitted -> "submitted"\n  CustomerRequestNeedsQuote -> "needs_quote"\n  CustomerRequestApproved -> "approved"\n  CustomerRequestRejected -> "rejected"',
     'marketplaceCustomerRequestStatusText status = case status of\n  CustomerRequestSubmitted -> "submittedx"\n  CustomerRequestNeedsQuote -> "needs_quote"\n  CustomerRequestApproved -> "approved"\n  CustomerRequestRejected -> "rejected"', 'value-1'),
    ('changed-value-2',
     'marketplaceCustomerRequestStatusText status = case status of\n  CustomerRequestSubmitted -> "submitted"\n  CustomerRequestNeedsQuote -> "needs_quote"\n  CustomerRequestApproved -> "approved"\n  CustomerRequestRejected -> "rejected"',
     'marketplaceCustomerRequestStatusText status = case status of\n  CustomerRequestSubmitted -> "submitted"\n  CustomerRequestNeedsQuote -> "needs_quotex"\n  CustomerRequestApproved -> "approved"\n  CustomerRequestRejected -> "rejected"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceCustomerRequestStatus')
    found = m.call('marketplaceCustomerRequestStatusText', value)
    other = m.variable('other', 'MarketplaceCustomerRequestStatus')
    other_found = m.call('marketplaceCustomerRequestStatusText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('CustomerRequestSubmitted')), z3.Not(found.term == z3.StringVal('submitted'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('CustomerRequestNeedsQuote')), z3.Not(found.term == z3.StringVal('needs_quote'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('CustomerRequestApproved')), z3.Not(found.term == z3.StringVal('approved'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('CustomerRequestRejected')), z3.Not(found.term == z3.StringVal('rejected'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'customer-request-submitted': z3.And(value.term == m.constructor('CustomerRequestSubmitted'), found.term == z3.StringVal('submitted')),
        'customer-request-needs-quote': z3.And(value.term == m.constructor('CustomerRequestNeedsQuote'), found.term == z3.StringVal('needs_quote')),
        'customer-request-approved': z3.And(value.term == m.constructor('CustomerRequestApproved'), found.term == z3.StringVal('approved')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
