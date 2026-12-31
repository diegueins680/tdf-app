#!/usr/bin/env python3
"""Source-derived contract of paymentMethodText in TDF.Commerce.ProviderCapabilities.

The value ranges over the constructors of PaymentMethod, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-capabilities-payment-method-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-payment-method-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-value-1',
     'paymentMethodText method = case method of\n  MethodCard -> "card"\n  MethodPayPalWallet -> "paypal_wallet"\n  MethodBankRedirect -> "bank_redirect"\n  MethodDeunaQr -> "deuna_qr"\n  MethodPayPhoneWallet -> "payphone_wallet"\n  MethodPaymentLink -> "payment_link"\n  MethodManualBankTransfer -> "manual_bank_transfer"',
     'paymentMethodText method = case method of\n  MethodCard -> "cardx"\n  MethodPayPalWallet -> "paypal_wallet"\n  MethodBankRedirect -> "bank_redirect"\n  MethodDeunaQr -> "deuna_qr"\n  MethodPayPhoneWallet -> "payphone_wallet"\n  MethodPaymentLink -> "payment_link"\n  MethodManualBankTransfer -> "manual_bank_transfer"', 'value-1'),
    ('changed-value-2',
     'paymentMethodText method = case method of\n  MethodCard -> "card"\n  MethodPayPalWallet -> "paypal_wallet"\n  MethodBankRedirect -> "bank_redirect"\n  MethodDeunaQr -> "deuna_qr"\n  MethodPayPhoneWallet -> "payphone_wallet"\n  MethodPaymentLink -> "payment_link"\n  MethodManualBankTransfer -> "manual_bank_transfer"',
     'paymentMethodText method = case method of\n  MethodCard -> "card"\n  MethodPayPalWallet -> "paypal_walletx"\n  MethodBankRedirect -> "bank_redirect"\n  MethodDeunaQr -> "deuna_qr"\n  MethodPayPhoneWallet -> "payphone_wallet"\n  MethodPaymentLink -> "payment_link"\n  MethodManualBankTransfer -> "manual_bank_transfer"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'PaymentMethod')
    found = m.call('paymentMethodText', value)
    other = m.variable('other', 'PaymentMethod')
    other_found = m.call('paymentMethodText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MethodCard')), z3.Not(found.term == z3.StringVal('card'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MethodPayPalWallet')), z3.Not(found.term == z3.StringVal('paypal_wallet'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('MethodBankRedirect')), z3.Not(found.term == z3.StringVal('bank_redirect'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('MethodDeunaQr')), z3.Not(found.term == z3.StringVal('deuna_qr'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('MethodPayPhoneWallet')), z3.Not(found.term == z3.StringVal('payphone_wallet'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('MethodPaymentLink')), z3.Not(found.term == z3.StringVal('payment_link'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('MethodManualBankTransfer')), z3.Not(found.term == z3.StringVal('manual_bank_transfer'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'method-card': z3.And(value.term == m.constructor('MethodCard'), found.term == z3.StringVal('card')),
        'method-pay-pal-wallet': z3.And(value.term == m.constructor('MethodPayPalWallet'), found.term == z3.StringVal('paypal_wallet')),
        'method-bank-redirect': z3.And(value.term == m.constructor('MethodBankRedirect'), found.term == z3.StringVal('bank_redirect')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
