#!/usr/bin/env python3
"""Source-derived contract of paymentMethodFromText and normalized in TDF.Commerce.ProviderCapabilities.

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

CONTRACT = 'formal/system/commerce-provider-capabilities-payment-method-from-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-payment-method-from-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-literal-1',
     'paymentMethodFromText rawMethod = case normalized rawMethod of\n  "card" -> Just MethodCard\n  "paypal_wallet" -> Just MethodPayPalWallet\n  "bank_redirect" -> Just MethodBankRedirect\n  "deuna_qr" -> Just MethodDeunaQr\n  "payphone_wallet" -> Just MethodPayPhoneWallet\n  "payment_link" -> Just MethodPaymentLink\n  "manual_bank_transfer" -> Just MethodManualBankTransfer\n  _ -> Nothing',
     'paymentMethodFromText rawMethod = case normalized rawMethod of\n  "cardx" -> Just MethodCard\n  "paypal_wallet" -> Just MethodPayPalWallet\n  "bank_redirect" -> Just MethodBankRedirect\n  "deuna_qr" -> Just MethodDeunaQr\n  "payphone_wallet" -> Just MethodPayPhoneWallet\n  "payment_link" -> Just MethodPaymentLink\n  "manual_bank_transfer" -> Just MethodManualBankTransfer\n  _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'paymentMethodFromText rawMethod = case normalized rawMethod of\n  "card" -> Just MethodCard\n  "paypal_wallet" -> Just MethodPayPalWallet\n  "bank_redirect" -> Just MethodBankRedirect\n  "deuna_qr" -> Just MethodDeunaQr\n  "payphone_wallet" -> Just MethodPayPhoneWallet\n  "payment_link" -> Just MethodPaymentLink\n  "manual_bank_transfer" -> Just MethodManualBankTransfer\n  _ -> Nothing',
     'paymentMethodFromText rawMethod = case normalized rawMethod of\n  "ard" -> Just MethodCard\n  "paypal_wallet" -> Just MethodPayPalWallet\n  "bank_redirect" -> Just MethodBankRedirect\n  "deuna_qr" -> Just MethodDeunaQr\n  "payphone_wallet" -> Just MethodPayPhoneWallet\n  "payment_link" -> Just MethodPaymentLink\n  "manual_bank_transfer" -> Just MethodManualBankTransfer\n  _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalized')
    value = m.text_input('value')
    text = value.term
    found = m.call('paymentMethodFromText', value)
    has, payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    claims = {
        'case-1': z3.And(is_('card'), z3.Not(z3.And(has, payload == m.constructor('MethodCard')))),
        'case-2': z3.And(z3.Not(is_('card')), is_('paypal_wallet'), z3.Not(z3.And(has, payload == m.constructor('MethodPayPalWallet')))),
        'case-3': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), is_('bank_redirect'), z3.Not(z3.And(has, payload == m.constructor('MethodBankRedirect')))),
        'case-4': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), z3.Not(is_('bank_redirect')), is_('deuna_qr'), z3.Not(z3.And(has, payload == m.constructor('MethodDeunaQr')))),
        'case-5': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), z3.Not(is_('bank_redirect')), z3.Not(is_('deuna_qr')), is_('payphone_wallet'), z3.Not(z3.And(has, payload == m.constructor('MethodPayPhoneWallet')))),
        'case-6': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), z3.Not(is_('bank_redirect')), z3.Not(is_('deuna_qr')), z3.Not(is_('payphone_wallet')), is_('payment_link'), z3.Not(z3.And(has, payload == m.constructor('MethodPaymentLink')))),
        'case-7': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), z3.Not(is_('bank_redirect')), z3.Not(is_('deuna_qr')), z3.Not(is_('payphone_wallet')), z3.Not(is_('payment_link')), is_('manual_bank_transfer'), z3.Not(z3.And(has, payload == m.constructor('MethodManualBankTransfer')))),
        'other-texts': z3.And(z3.Not(is_('card')), z3.Not(is_('paypal_wallet')), z3.Not(is_('bank_redirect')), z3.Not(is_('deuna_qr')), z3.Not(is_('payphone_wallet')), z3.Not(is_('payment_link')), z3.Not(is_('manual_bank_transfer')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('card')), z3.And(has, payload == m.constructor('MethodCard'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('PAyPal_wALlET')), z3.And(has, payload == m.constructor('MethodPayPalWallet'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('banK_RediRECt')), z3.And(has, payload == m.constructor('MethodBankRedirect'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
