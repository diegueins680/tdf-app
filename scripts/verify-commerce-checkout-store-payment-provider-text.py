#!/usr/bin/env python3
"""Source-derived contract of paymentProviderText in TDF.Commerce.CheckoutStore.

The value ranges over the constructors of PaymentProvider, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-checkout-store-payment-provider-text-function.json'
SCRIPT = 'scripts/verify-commerce-checkout-store-payment-provider-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'paymentProviderText provider = case provider of\n  ProviderDatafast -> "datafast"\n  ProviderPayPal -> "paypal"\n  ProviderPlaceToPay -> "placetopay"\n  ProviderPayPhone -> "payphone"\n  ProviderStripe -> "stripe"\n  ProviderBankTransfer -> "bank_transfer"\n  ProviderCash -> "cash"\n  ProviderPos -> "pos"\n  ProviderCardano -> "cardano"',
     'paymentProviderText provider = case provider of\n  ProviderDatafast -> "datafastx"\n  ProviderPayPal -> "paypal"\n  ProviderPlaceToPay -> "placetopay"\n  ProviderPayPhone -> "payphone"\n  ProviderStripe -> "stripe"\n  ProviderBankTransfer -> "bank_transfer"\n  ProviderCash -> "cash"\n  ProviderPos -> "pos"\n  ProviderCardano -> "cardano"', 'value-1'),
    ('changed-value-2',
     'paymentProviderText provider = case provider of\n  ProviderDatafast -> "datafast"\n  ProviderPayPal -> "paypal"\n  ProviderPlaceToPay -> "placetopay"\n  ProviderPayPhone -> "payphone"\n  ProviderStripe -> "stripe"\n  ProviderBankTransfer -> "bank_transfer"\n  ProviderCash -> "cash"\n  ProviderPos -> "pos"\n  ProviderCardano -> "cardano"',
     'paymentProviderText provider = case provider of\n  ProviderDatafast -> "datafast"\n  ProviderPayPal -> "paypalx"\n  ProviderPlaceToPay -> "placetopay"\n  ProviderPayPhone -> "payphone"\n  ProviderStripe -> "stripe"\n  ProviderBankTransfer -> "bank_transfer"\n  ProviderCash -> "cash"\n  ProviderPos -> "pos"\n  ProviderCardano -> "cardano"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'PaymentProvider')
    found = m.call('paymentProviderText', value)
    other = m.variable('other', 'PaymentProvider')
    other_found = m.call('paymentProviderText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('ProviderDatafast')), z3.Not(found.term == z3.StringVal('datafast'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('ProviderPayPal')), z3.Not(found.term == z3.StringVal('paypal'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('ProviderPlaceToPay')), z3.Not(found.term == z3.StringVal('placetopay'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('ProviderPayPhone')), z3.Not(found.term == z3.StringVal('payphone'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('ProviderStripe')), z3.Not(found.term == z3.StringVal('stripe'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('ProviderBankTransfer')), z3.Not(found.term == z3.StringVal('bank_transfer'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('ProviderCash')), z3.Not(found.term == z3.StringVal('cash'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('ProviderPos')), z3.Not(found.term == z3.StringVal('pos'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('ProviderCardano')), z3.Not(found.term == z3.StringVal('cardano'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'provider-datafast': z3.And(value.term == m.constructor('ProviderDatafast'), found.term == z3.StringVal('datafast')),
        'provider-pay-pal': z3.And(value.term == m.constructor('ProviderPayPal'), found.term == z3.StringVal('paypal')),
        'provider-place-to-pay': z3.And(value.term == m.constructor('ProviderPlaceToPay'), found.term == z3.StringVal('placetopay')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
