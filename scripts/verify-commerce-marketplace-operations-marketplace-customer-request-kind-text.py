#!/usr/bin/env python3
"""Source-derived contract of marketplaceCustomerRequestKindText in TDF.Commerce.MarketplaceOperations.

The value ranges over the constructors of MarketplaceCustomerRequestKind, read
from its declaration in the same module. An unrecognized shape fails closed.
What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-operations-marketplace-customer-request-kind-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-marketplace-customer-request-kind-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceCustomerRequestKindText requestKind = case requestKind of\n  SaleCancellationRequest -> "sale_cancellation"\n  SaleReturnRequest -> "sale_return"\n  RentalCancellationRequest -> "rental_cancellation"\n  RentalExtensionRequest -> "rental_extension"\n  RentalDisputeRequest -> "rental_dispute"',
     'marketplaceCustomerRequestKindText requestKind = case requestKind of\n  SaleCancellationRequest -> "sale_cancellationx"\n  SaleReturnRequest -> "sale_return"\n  RentalCancellationRequest -> "rental_cancellation"\n  RentalExtensionRequest -> "rental_extension"\n  RentalDisputeRequest -> "rental_dispute"', 'value-1'),
    ('changed-value-2',
     'marketplaceCustomerRequestKindText requestKind = case requestKind of\n  SaleCancellationRequest -> "sale_cancellation"\n  SaleReturnRequest -> "sale_return"\n  RentalCancellationRequest -> "rental_cancellation"\n  RentalExtensionRequest -> "rental_extension"\n  RentalDisputeRequest -> "rental_dispute"',
     'marketplaceCustomerRequestKindText requestKind = case requestKind of\n  SaleCancellationRequest -> "sale_cancellation"\n  SaleReturnRequest -> "sale_returnx"\n  RentalCancellationRequest -> "rental_cancellation"\n  RentalExtensionRequest -> "rental_extension"\n  RentalDisputeRequest -> "rental_dispute"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceCustomerRequestKind')
    found = m.call('marketplaceCustomerRequestKindText', value)
    other = m.variable('other', 'MarketplaceCustomerRequestKind')
    other_found = m.call('marketplaceCustomerRequestKindText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('SaleCancellationRequest')), z3.Not(found.term == z3.StringVal('sale_cancellation'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('SaleReturnRequest')), z3.Not(found.term == z3.StringVal('sale_return'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('RentalCancellationRequest')), z3.Not(found.term == z3.StringVal('rental_cancellation'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('RentalExtensionRequest')), z3.Not(found.term == z3.StringVal('rental_extension'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('RentalDisputeRequest')), z3.Not(found.term == z3.StringVal('rental_dispute'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'sale-cancellation-request': z3.And(value.term == m.constructor('SaleCancellationRequest'), found.term == z3.StringVal('sale_cancellation')),
        'sale-return-request': z3.And(value.term == m.constructor('SaleReturnRequest'), found.term == z3.StringVal('sale_return')),
        'rental-cancellation-request': z3.And(value.term == m.constructor('RentalCancellationRequest'), found.term == z3.StringVal('rental_cancellation')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
