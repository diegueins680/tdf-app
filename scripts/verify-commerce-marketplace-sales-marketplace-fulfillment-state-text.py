#!/usr/bin/env python3
"""Source-derived contract of marketplaceFulfillmentStateText in TDF.Commerce.MarketplaceSales.

The value ranges over the constructors of MarketplaceFulfillmentState, read
from its declaration in the same module. An unrecognized shape fails closed.
What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-sales-marketplace-fulfillment-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-sales-marketplace-fulfillment-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceSales.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceFulfillmentStateText state = case state of\n  MarketplaceOnHold -> "on_hold"\n  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n  MarketplacePicking -> "picking"\n  MarketplaceReadyForPickup -> "ready_for_pickup"\n  MarketplaceShipped -> "shipped"\n  MarketplaceDelivered -> "delivered"\n  MarketplaceCancellationRequested -> "cancellation_requested"\n  MarketplaceCancelled -> "cancelled"\n  MarketplaceReturnRequested -> "return_requested"\n  MarketplaceReturnAuthorized -> "return_authorized"\n  MarketplaceReturnInTransit -> "return_in_transit"\n  MarketplaceReturned -> "returned"\n  MarketplaceClosed -> "closed"\n  MarketplaceExpired -> "expired"',
     'marketplaceFulfillmentStateText state = case state of\n  MarketplaceOnHold -> "on_holdx"\n  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n  MarketplacePicking -> "picking"\n  MarketplaceReadyForPickup -> "ready_for_pickup"\n  MarketplaceShipped -> "shipped"\n  MarketplaceDelivered -> "delivered"\n  MarketplaceCancellationRequested -> "cancellation_requested"\n  MarketplaceCancelled -> "cancelled"\n  MarketplaceReturnRequested -> "return_requested"\n  MarketplaceReturnAuthorized -> "return_authorized"\n  MarketplaceReturnInTransit -> "return_in_transit"\n  MarketplaceReturned -> "returned"\n  MarketplaceClosed -> "closed"\n  MarketplaceExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'marketplaceFulfillmentStateText state = case state of\n  MarketplaceOnHold -> "on_hold"\n  MarketplaceReadyToFulfill -> "ready_to_fulfill"\n  MarketplacePicking -> "picking"\n  MarketplaceReadyForPickup -> "ready_for_pickup"\n  MarketplaceShipped -> "shipped"\n  MarketplaceDelivered -> "delivered"\n  MarketplaceCancellationRequested -> "cancellation_requested"\n  MarketplaceCancelled -> "cancelled"\n  MarketplaceReturnRequested -> "return_requested"\n  MarketplaceReturnAuthorized -> "return_authorized"\n  MarketplaceReturnInTransit -> "return_in_transit"\n  MarketplaceReturned -> "returned"\n  MarketplaceClosed -> "closed"\n  MarketplaceExpired -> "expired"',
     'marketplaceFulfillmentStateText state = case state of\n  MarketplaceOnHold -> "on_hold"\n  MarketplaceReadyToFulfill -> "ready_to_fulfillx"\n  MarketplacePicking -> "picking"\n  MarketplaceReadyForPickup -> "ready_for_pickup"\n  MarketplaceShipped -> "shipped"\n  MarketplaceDelivered -> "delivered"\n  MarketplaceCancellationRequested -> "cancellation_requested"\n  MarketplaceCancelled -> "cancelled"\n  MarketplaceReturnRequested -> "return_requested"\n  MarketplaceReturnAuthorized -> "return_authorized"\n  MarketplaceReturnInTransit -> "return_in_transit"\n  MarketplaceReturned -> "returned"\n  MarketplaceClosed -> "closed"\n  MarketplaceExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceFulfillmentState')
    found = m.call('marketplaceFulfillmentStateText', value)
    other = m.variable('other', 'MarketplaceFulfillmentState')
    other_found = m.call('marketplaceFulfillmentStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MarketplaceOnHold')), z3.Not(found.term == z3.StringVal('on_hold'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MarketplaceReadyToFulfill')), z3.Not(found.term == z3.StringVal('ready_to_fulfill'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('MarketplacePicking')), z3.Not(found.term == z3.StringVal('picking'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('MarketplaceReadyForPickup')), z3.Not(found.term == z3.StringVal('ready_for_pickup'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('MarketplaceShipped')), z3.Not(found.term == z3.StringVal('shipped'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('MarketplaceDelivered')), z3.Not(found.term == z3.StringVal('delivered'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('MarketplaceCancellationRequested')), z3.Not(found.term == z3.StringVal('cancellation_requested'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('MarketplaceCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('MarketplaceReturnRequested')), z3.Not(found.term == z3.StringVal('return_requested'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('MarketplaceReturnAuthorized')), z3.Not(found.term == z3.StringVal('return_authorized'))),
        'value-11': z3.And(z3.Or(value.term == m.constructor('MarketplaceReturnInTransit')), z3.Not(found.term == z3.StringVal('return_in_transit'))),
        'value-12': z3.And(z3.Or(value.term == m.constructor('MarketplaceReturned')), z3.Not(found.term == z3.StringVal('returned'))),
        'value-13': z3.And(z3.Or(value.term == m.constructor('MarketplaceClosed')), z3.Not(found.term == z3.StringVal('closed'))),
        'value-14': z3.And(z3.Or(value.term == m.constructor('MarketplaceExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'marketplace-on-hold': z3.And(value.term == m.constructor('MarketplaceOnHold'), found.term == z3.StringVal('on_hold')),
        'marketplace-ready-to-fulfill': z3.And(value.term == m.constructor('MarketplaceReadyToFulfill'), found.term == z3.StringVal('ready_to_fulfill')),
        'marketplace-picking': z3.And(value.term == m.constructor('MarketplacePicking'), found.term == z3.StringVal('picking')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
