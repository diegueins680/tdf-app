#!/usr/bin/env python3
"""Source-derived contract of merchRailDecision in TDF.Commerce.ProviderExecutionStore.

The rail ranges over its five values and the facts over every value of
MerchRailFacts: any three status texts, any signed 64-bit count of switches and
all values of the six Booleans. The record pattern of the definition names each
field by its field name. An unrecognized shape fails closed. The query that
reads the facts under the checkout lock, the switches and the pilot themselves,
the payment runtime that acts on the answer and the expiry of orders are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-rail-decision-function.json'
SCRIPT = 'scripts/verify-merch-rail-decision.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderExecutionStore.hs'
MUTATIONS = (
    ('pilot-not-checked',
     '  | not mrfPilotOpen = Just "Online payment is not open for this store"\n',
     '', 'never-outside-the-pilot'),
    ('transfer-choice-ignored',
     '  | rail /= MerchRailBankTransfer && mrfTransferChosen =\n      Just "This order is being paid by bank transfer"\n',
     '', 'only-the-transfer-after-a-transfer-choice'),
    ('released-stock-ignored',
     '  | not mrfStockHeld = Just "The items of this order are no longer reserved. Start a new order"\n',
     '', 'never-without-held-stock'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    rail, facts = m.variable('rail', 'MerchRail'), m.variable('facts', 'MerchRailFacts')
    refused, message = m.call('merchRailDecision', rail, facts).term
    fields, lit = facts.term, fc.hs.text_literal
    text = lambda field, value: fc.hs.identical(fields[field], lit(value))
    flag = lambda field: fields[field].term
    switches = fields['mrfSwitchesOn'].term
    on = lambda name: rail.term == m.constructor(name)
    says = lambda value: z3.And(refused, fc.hs.identical(fc.hs.Value(message, 'Text'), lit(value)))
    allowed = z3.Not(refused)
    failed = z3.Or(text('mrfCheckoutStatus', 'failed'), text('mrfPaymentStatus', 'failed'))
    waiting = z3.And(z3.Or(text('mrfCheckoutStatus', 'awaiting_payment'), text('mrfCheckoutStatus', 'processing')),
                     text('mrfCommercialStatus', 'created'), text('mrfPaymentStatus', 'pending'))
    off = says('Datafast for store orders is not enabled')
    for name in ('MerchRailPayPalCapture', 'MerchRailPayPal', 'MerchRailBankTransfer', 'MerchRailHosted'):
        off = z3.If(on(name), says({'MerchRailHosted': 'Online payment for store orders is not enabled', 'MerchRailBankTransfer': 'Bank transfer for store orders is not enabled', 'MerchRailPayPal': 'PayPal for store orders is not enabled', 'MerchRailPayPalCapture': 'PayPal for store orders is not enabled', 'MerchRailDatafast': 'Datafast for store orders is not enabled'}[name]), off)
    last = z3.If(on('MerchRailHosted'), allowed,
           z3.If(on('MerchRailPayPalCapture'), z3.If(flag('mrfCaptureWindowOpen'), allowed, says('This order expired before PayPal was confirmed. Start a new order')),
           z3.If(flag('mrfWithinHold'), allowed, says('This order expired. Start a new order'))))
    claims = {
        'decision': z3.Not(z3.If(switches != 3, off,
            z3.If(z3.Not(flag('mrfPilotOpen')), says('Online payment is not open for this store'),
            z3.If(failed, says('The payment for this order failed and its items were released. Start a new order'),
            z3.If(z3.Not(waiting), says('This order cannot accept a payment'),
            z3.If(z3.Not(flag('mrfStockHeld')), says('The items of this order are no longer reserved. Start a new order'),
            z3.If(z3.And(z3.Not(on('MerchRailBankTransfer')), flag('mrfTransferChosen')), says('This order is being paid by bank transfer'),
            z3.If(flag('mrfOtherRailInFlight'), z3.If(on('MerchRailHosted'), says('Another payment for this order is in progress. Finish it or wait for its result'), says('Another payment for this order is in progress. Wait for its result')),
                  last)))))))),
        'never-with-a-switch-off': z3.And(allowed, switches != 3),
        'never-outside-the-pilot': z3.And(allowed, z3.Not(flag('mrfPilotOpen'))),
        'never-for-a-failed-order': z3.And(allowed, failed),
        'only-an-order-awaiting-payment': z3.And(allowed, z3.Not(waiting)),
        'never-without-held-stock': z3.And(allowed, z3.Not(flag('mrfStockHeld'))),
        'only-the-transfer-after-a-transfer-choice': z3.And(allowed, flag('mrfTransferChosen'),
                                                            z3.Not(on('MerchRailBankTransfer'))),
        'never-beside-another-payment': z3.And(allowed, flag('mrfOtherRailInFlight')),
        'never-a-capture-after-its-window': z3.And(allowed, on('MerchRailPayPalCapture'),
                                                   z3.Not(flag('mrfCaptureWindowOpen'))),
        'never-a-new-payment-after-the-hold': z3.And(allowed, z3.Not(flag('mrfWithinHold')),
            z3.Or(on('MerchRailBankTransfer'), on('MerchRailPayPal'), on('MerchRailDatafast'))),
    }
    ready = z3.And(switches == 3, flag('mrfPilotOpen'), text('mrfCheckoutStatus', 'awaiting_payment'),
                   text('mrfCommercialStatus', 'created'), text('mrfPaymentStatus', 'pending'), flag('mrfStockHeld'),
                   z3.Not(flag('mrfOtherRailInFlight')), flag('mrfWithinHold'), flag('mrfCaptureWindowOpen'))
    witnesses = {
        'hosted-payment-allowed': z3.And(ready, z3.Not(flag('mrfTransferChosen')), on('MerchRailHosted'), allowed),
        'transfer-allowed-after-its-choice': z3.And(ready, flag('mrfTransferChosen'), on('MerchRailBankTransfer'), allowed),
        'hosted-refused-after-a-transfer-choice': z3.And(ready, flag('mrfTransferChosen'), on('MerchRailHosted'),
                                                         says('This order is being paid by bank transfer')),
        'two-switches-refuse-paypal': z3.And(switches == 2, on('MerchRailPayPal'), says('PayPal for store orders is not enabled')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
