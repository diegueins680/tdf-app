#!/usr/bin/env python3
"""Source-derived contract of productFlowText in TDF.Commerce.ProviderCapabilities.

The value ranges over the constructors of ProductFlow, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-capabilities-product-flow-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-product-flow-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-value-1',
     'productFlowText flow = case flow of\n  FlowMerchandise -> "merchandise"\n  FlowBooking -> "booking"\n  FlowProfessionalService -> "professional_service"\n  FlowCourse -> "course"\n  FlowEventTicket -> "event_ticket"\n  FlowDigitalProduct -> "digital_product"\n  FlowSubscription -> "subscription"\n  FlowMarketplace -> "marketplace"',
     'productFlowText flow = case flow of\n  FlowMerchandise -> "merchandisex"\n  FlowBooking -> "booking"\n  FlowProfessionalService -> "professional_service"\n  FlowCourse -> "course"\n  FlowEventTicket -> "event_ticket"\n  FlowDigitalProduct -> "digital_product"\n  FlowSubscription -> "subscription"\n  FlowMarketplace -> "marketplace"', 'value-1'),
    ('changed-value-2',
     'productFlowText flow = case flow of\n  FlowMerchandise -> "merchandise"\n  FlowBooking -> "booking"\n  FlowProfessionalService -> "professional_service"\n  FlowCourse -> "course"\n  FlowEventTicket -> "event_ticket"\n  FlowDigitalProduct -> "digital_product"\n  FlowSubscription -> "subscription"\n  FlowMarketplace -> "marketplace"',
     'productFlowText flow = case flow of\n  FlowMerchandise -> "merchandise"\n  FlowBooking -> "bookingx"\n  FlowProfessionalService -> "professional_service"\n  FlowCourse -> "course"\n  FlowEventTicket -> "event_ticket"\n  FlowDigitalProduct -> "digital_product"\n  FlowSubscription -> "subscription"\n  FlowMarketplace -> "marketplace"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'ProductFlow')
    found = m.call('productFlowText', value)
    other = m.variable('other', 'ProductFlow')
    other_found = m.call('productFlowText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('FlowMerchandise')), z3.Not(found.term == z3.StringVal('merchandise'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('FlowBooking')), z3.Not(found.term == z3.StringVal('booking'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('FlowProfessionalService')), z3.Not(found.term == z3.StringVal('professional_service'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('FlowCourse')), z3.Not(found.term == z3.StringVal('course'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('FlowEventTicket')), z3.Not(found.term == z3.StringVal('event_ticket'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('FlowDigitalProduct')), z3.Not(found.term == z3.StringVal('digital_product'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('FlowSubscription')), z3.Not(found.term == z3.StringVal('subscription'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('FlowMarketplace')), z3.Not(found.term == z3.StringVal('marketplace'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'flow-merchandise': z3.And(value.term == m.constructor('FlowMerchandise'), found.term == z3.StringVal('merchandise')),
        'flow-booking': z3.And(value.term == m.constructor('FlowBooking'), found.term == z3.StringVal('booking')),
        'flow-professional-service': z3.And(value.term == m.constructor('FlowProfessionalService'), found.term == z3.StringVal('professional_service')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
