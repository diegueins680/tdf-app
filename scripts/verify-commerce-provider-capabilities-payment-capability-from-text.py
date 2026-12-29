#!/usr/bin/env python3
"""Source-derived contract of paymentCapabilityFromText and normalized in TDF.Commerce.ProviderCapabilities.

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

CONTRACT = 'formal/system/commerce-provider-capabilities-payment-capability-from-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-payment-capability-from-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-literal-1',
     'paymentCapabilityFromText rawCapability = case normalized rawCapability of\n  "one_time" -> Just CapabilityOneTime\n  "recurring" -> Just CapabilityRecurring\n  "tokenization" -> Just CapabilityTokenization\n  "three_ds" -> Just CapabilityThreeDS\n  "installments" -> Just CapabilityInstallments\n  "authorize" -> Just CapabilityAuthorize\n  "capture" -> Just CapabilityCapture\n  "void" -> Just CapabilityVoid\n  "full_refund" -> Just CapabilityFullRefund\n  "partial_refund" -> Just CapabilityPartialRefund\n  "disputes" -> Just CapabilityDisputes\n  "chargebacks" -> Just CapabilityChargebacks\n  "payment_link" -> Just CapabilityPaymentLink\n  "signed_webhook" -> Just CapabilitySignedWebhook\n  "server_verification" -> Just CapabilityServerVerification\n  "connected_accounts" -> Just CapabilityConnectedAccounts\n  "split_settlement" -> Just CapabilitySplitSettlement\n  "seller_payouts" -> Just CapabilitySellerPayouts\n  _ -> Nothing',
     'paymentCapabilityFromText rawCapability = case normalized rawCapability of\n  "one_timex" -> Just CapabilityOneTime\n  "recurring" -> Just CapabilityRecurring\n  "tokenization" -> Just CapabilityTokenization\n  "three_ds" -> Just CapabilityThreeDS\n  "installments" -> Just CapabilityInstallments\n  "authorize" -> Just CapabilityAuthorize\n  "capture" -> Just CapabilityCapture\n  "void" -> Just CapabilityVoid\n  "full_refund" -> Just CapabilityFullRefund\n  "partial_refund" -> Just CapabilityPartialRefund\n  "disputes" -> Just CapabilityDisputes\n  "chargebacks" -> Just CapabilityChargebacks\n  "payment_link" -> Just CapabilityPaymentLink\n  "signed_webhook" -> Just CapabilitySignedWebhook\n  "server_verification" -> Just CapabilityServerVerification\n  "connected_accounts" -> Just CapabilityConnectedAccounts\n  "split_settlement" -> Just CapabilitySplitSettlement\n  "seller_payouts" -> Just CapabilitySellerPayouts\n  _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'paymentCapabilityFromText rawCapability = case normalized rawCapability of\n  "one_time" -> Just CapabilityOneTime\n  "recurring" -> Just CapabilityRecurring\n  "tokenization" -> Just CapabilityTokenization\n  "three_ds" -> Just CapabilityThreeDS\n  "installments" -> Just CapabilityInstallments\n  "authorize" -> Just CapabilityAuthorize\n  "capture" -> Just CapabilityCapture\n  "void" -> Just CapabilityVoid\n  "full_refund" -> Just CapabilityFullRefund\n  "partial_refund" -> Just CapabilityPartialRefund\n  "disputes" -> Just CapabilityDisputes\n  "chargebacks" -> Just CapabilityChargebacks\n  "payment_link" -> Just CapabilityPaymentLink\n  "signed_webhook" -> Just CapabilitySignedWebhook\n  "server_verification" -> Just CapabilityServerVerification\n  "connected_accounts" -> Just CapabilityConnectedAccounts\n  "split_settlement" -> Just CapabilitySplitSettlement\n  "seller_payouts" -> Just CapabilitySellerPayouts\n  _ -> Nothing',
     'paymentCapabilityFromText rawCapability = case normalized rawCapability of\n  "ne_time" -> Just CapabilityOneTime\n  "recurring" -> Just CapabilityRecurring\n  "tokenization" -> Just CapabilityTokenization\n  "three_ds" -> Just CapabilityThreeDS\n  "installments" -> Just CapabilityInstallments\n  "authorize" -> Just CapabilityAuthorize\n  "capture" -> Just CapabilityCapture\n  "void" -> Just CapabilityVoid\n  "full_refund" -> Just CapabilityFullRefund\n  "partial_refund" -> Just CapabilityPartialRefund\n  "disputes" -> Just CapabilityDisputes\n  "chargebacks" -> Just CapabilityChargebacks\n  "payment_link" -> Just CapabilityPaymentLink\n  "signed_webhook" -> Just CapabilitySignedWebhook\n  "server_verification" -> Just CapabilityServerVerification\n  "connected_accounts" -> Just CapabilityConnectedAccounts\n  "split_settlement" -> Just CapabilitySplitSettlement\n  "seller_payouts" -> Just CapabilitySellerPayouts\n  _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalized')
    value = m.text_input('value')
    text = value.term
    found = m.call('paymentCapabilityFromText', value)
    has, payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    claims = {
        'case-1': z3.And(is_('one_time'), z3.Not(z3.And(has, payload == m.constructor('CapabilityOneTime')))),
        'case-2': z3.And(z3.Not(is_('one_time')), is_('recurring'), z3.Not(z3.And(has, payload == m.constructor('CapabilityRecurring')))),
        'case-3': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), is_('tokenization'), z3.Not(z3.And(has, payload == m.constructor('CapabilityTokenization')))),
        'case-4': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), is_('three_ds'), z3.Not(z3.And(has, payload == m.constructor('CapabilityThreeDS')))),
        'case-5': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), is_('installments'), z3.Not(z3.And(has, payload == m.constructor('CapabilityInstallments')))),
        'case-6': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), is_('authorize'), z3.Not(z3.And(has, payload == m.constructor('CapabilityAuthorize')))),
        'case-7': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), is_('capture'), z3.Not(z3.And(has, payload == m.constructor('CapabilityCapture')))),
        'case-8': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), is_('void'), z3.Not(z3.And(has, payload == m.constructor('CapabilityVoid')))),
        'case-9': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), is_('full_refund'), z3.Not(z3.And(has, payload == m.constructor('CapabilityFullRefund')))),
        'case-10': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), is_('partial_refund'), z3.Not(z3.And(has, payload == m.constructor('CapabilityPartialRefund')))),
        'case-11': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), is_('disputes'), z3.Not(z3.And(has, payload == m.constructor('CapabilityDisputes')))),
        'case-12': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), is_('chargebacks'), z3.Not(z3.And(has, payload == m.constructor('CapabilityChargebacks')))),
        'case-13': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), is_('payment_link'), z3.Not(z3.And(has, payload == m.constructor('CapabilityPaymentLink')))),
        'case-14': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), is_('signed_webhook'), z3.Not(z3.And(has, payload == m.constructor('CapabilitySignedWebhook')))),
        'case-15': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), z3.Not(is_('signed_webhook')), is_('server_verification'), z3.Not(z3.And(has, payload == m.constructor('CapabilityServerVerification')))),
        'case-16': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), z3.Not(is_('signed_webhook')), z3.Not(is_('server_verification')), is_('connected_accounts'), z3.Not(z3.And(has, payload == m.constructor('CapabilityConnectedAccounts')))),
        'case-17': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), z3.Not(is_('signed_webhook')), z3.Not(is_('server_verification')), z3.Not(is_('connected_accounts')), is_('split_settlement'), z3.Not(z3.And(has, payload == m.constructor('CapabilitySplitSettlement')))),
        'case-18': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), z3.Not(is_('signed_webhook')), z3.Not(is_('server_verification')), z3.Not(is_('connected_accounts')), z3.Not(is_('split_settlement')), is_('seller_payouts'), z3.Not(z3.And(has, payload == m.constructor('CapabilitySellerPayouts')))),
        'other-texts': z3.And(z3.Not(is_('one_time')), z3.Not(is_('recurring')), z3.Not(is_('tokenization')), z3.Not(is_('three_ds')), z3.Not(is_('installments')), z3.Not(is_('authorize')), z3.Not(is_('capture')), z3.Not(is_('void')), z3.Not(is_('full_refund')), z3.Not(is_('partial_refund')), z3.Not(is_('disputes')), z3.Not(is_('chargebacks')), z3.Not(is_('payment_link')), z3.Not(is_('signed_webhook')), z3.Not(is_('server_verification')), z3.Not(is_('connected_accounts')), z3.Not(is_('split_settlement')), z3.Not(is_('seller_payouts')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('one_TImE')), z3.And(has, payload == m.constructor('CapabilityOneTime'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('recurring')), z3.And(has, payload == m.constructor('CapabilityRecurring'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('tokenization')), z3.And(has, payload == m.constructor('CapabilityTokenization'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
