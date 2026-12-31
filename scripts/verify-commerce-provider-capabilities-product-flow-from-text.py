#!/usr/bin/env python3
"""Source-derived contract of productFlowFromText and normalized in TDF.Commerce.ProviderCapabilities.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. The tests of Data.Char
are read from the tables of base-4.20.2.0. normalized is read from the same
module. An unrecognized shape fails closed. What callers do with the outcome
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-capabilities-product-flow-from-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-product-flow-from-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-literal-1',
     'productFlowFromText rawFlow = case normalized rawFlow of\n  "merchandise" -> Just FlowMerchandise\n  "booking" -> Just FlowBooking\n  "professional_service" -> Just FlowProfessionalService\n  "course" -> Just FlowCourse\n  "event_ticket" -> Just FlowEventTicket\n  "digital_product" -> Just FlowDigitalProduct\n  "subscription" -> Just FlowSubscription\n  "marketplace" -> Just FlowMarketplace\n  _ -> Nothing',
     'productFlowFromText rawFlow = case normalized rawFlow of\n  "merchandisex" -> Just FlowMerchandise\n  "booking" -> Just FlowBooking\n  "professional_service" -> Just FlowProfessionalService\n  "course" -> Just FlowCourse\n  "event_ticket" -> Just FlowEventTicket\n  "digital_product" -> Just FlowDigitalProduct\n  "subscription" -> Just FlowSubscription\n  "marketplace" -> Just FlowMarketplace\n  _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'productFlowFromText rawFlow = case normalized rawFlow of\n  "merchandise" -> Just FlowMerchandise\n  "booking" -> Just FlowBooking\n  "professional_service" -> Just FlowProfessionalService\n  "course" -> Just FlowCourse\n  "event_ticket" -> Just FlowEventTicket\n  "digital_product" -> Just FlowDigitalProduct\n  "subscription" -> Just FlowSubscription\n  "marketplace" -> Just FlowMarketplace\n  _ -> Nothing',
     'productFlowFromText rawFlow = case normalized rawFlow of\n  "erchandise" -> Just FlowMerchandise\n  "booking" -> Just FlowBooking\n  "professional_service" -> Just FlowProfessionalService\n  "course" -> Just FlowCourse\n  "event_ticket" -> Just FlowEventTicket\n  "digital_product" -> Just FlowDigitalProduct\n  "subscription" -> Just FlowSubscription\n  "marketplace" -> Just FlowMarketplace\n  _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalized')
    value = m.text_input('value')
    text = value.term
    found = m.call('productFlowFromText', value)
    has, payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    claims = {
        'case-1': z3.And(is_('merchandise'), z3.Not(z3.And(has, payload == m.constructor('FlowMerchandise')))),
        'case-2': z3.And(z3.Not(is_('merchandise')), is_('booking'), z3.Not(z3.And(has, payload == m.constructor('FlowBooking')))),
        'case-3': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), is_('professional_service'), z3.Not(z3.And(has, payload == m.constructor('FlowProfessionalService')))),
        'case-4': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), is_('course'), z3.Not(z3.And(has, payload == m.constructor('FlowCourse')))),
        'case-5': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), z3.Not(is_('course')), is_('event_ticket'), z3.Not(z3.And(has, payload == m.constructor('FlowEventTicket')))),
        'case-6': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), z3.Not(is_('course')), z3.Not(is_('event_ticket')), is_('digital_product'), z3.Not(z3.And(has, payload == m.constructor('FlowDigitalProduct')))),
        'case-7': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), z3.Not(is_('course')), z3.Not(is_('event_ticket')), z3.Not(is_('digital_product')), is_('subscription'), z3.Not(z3.And(has, payload == m.constructor('FlowSubscription')))),
        'case-8': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), z3.Not(is_('course')), z3.Not(is_('event_ticket')), z3.Not(is_('digital_product')), z3.Not(is_('subscription')), is_('marketplace'), z3.Not(z3.And(has, payload == m.constructor('FlowMarketplace')))),
        'other-texts': z3.And(z3.Not(is_('merchandise')), z3.Not(is_('booking')), z3.Not(is_('professional_service')), z3.Not(is_('course')), z3.Not(is_('event_ticket')), z3.Not(is_('digital_product')), z3.Not(is_('subscription')), z3.Not(is_('marketplace')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('merchandise')), z3.And(has, payload == m.constructor('FlowMerchandise'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('booking')), z3.And(has, payload == m.constructor('FlowBooking'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('PROFesSional_sErvice')), z3.And(has, payload == m.constructor('FlowProfessionalService'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
