#!/usr/bin/env python3
"""Source-derived contract of marketplaceFulfillmentMethodText in TDF.Commerce.MarketplaceSales.

The value ranges over the constructors of MarketplaceFulfillmentMethod, read
from its declaration in the same module. An unrecognized shape fails closed.
What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-sales-marketplace-fulfillment-method-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-sales-marketplace-fulfillment-method-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceSales.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceFulfillmentMethodText method = case method of\n  MarketplacePickup -> "pickup"\n  MarketplaceLocalDelivery -> "local_delivery"\n  MarketplaceShipping -> "shipping"',
     'marketplaceFulfillmentMethodText method = case method of\n  MarketplacePickup -> "pickupx"\n  MarketplaceLocalDelivery -> "local_delivery"\n  MarketplaceShipping -> "shipping"', 'value-1'),
    ('changed-value-2',
     'marketplaceFulfillmentMethodText method = case method of\n  MarketplacePickup -> "pickup"\n  MarketplaceLocalDelivery -> "local_delivery"\n  MarketplaceShipping -> "shipping"',
     'marketplaceFulfillmentMethodText method = case method of\n  MarketplacePickup -> "pickup"\n  MarketplaceLocalDelivery -> "local_deliveryx"\n  MarketplaceShipping -> "shipping"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceFulfillmentMethod')
    found = m.call('marketplaceFulfillmentMethodText', value)
    other = m.variable('other', 'MarketplaceFulfillmentMethod')
    other_found = m.call('marketplaceFulfillmentMethodText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MarketplacePickup')), z3.Not(found.term == z3.StringVal('pickup'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MarketplaceLocalDelivery')), z3.Not(found.term == z3.StringVal('local_delivery'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('MarketplaceShipping')), z3.Not(found.term == z3.StringVal('shipping'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'marketplace-pickup': z3.And(value.term == m.constructor('MarketplacePickup'), found.term == z3.StringVal('pickup')),
        'marketplace-local-delivery': z3.And(value.term == m.constructor('MarketplaceLocalDelivery'), found.term == z3.StringVal('local_delivery')),
        'marketplace-shipping': z3.And(value.term == m.constructor('MarketplaceShipping'), found.term == z3.StringVal('shipping')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
