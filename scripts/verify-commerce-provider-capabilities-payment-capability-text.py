#!/usr/bin/env python3
"""Source-derived contract of paymentCapabilityText in TDF.Commerce.ProviderCapabilities.

The value ranges over the constructors of PaymentCapability, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-capabilities-payment-capability-text-function.json'
SCRIPT = 'scripts/verify-commerce-provider-capabilities-payment-capability-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('changed-value-1',
     'paymentCapabilityText capability = case capability of\n  CapabilityOneTime -> "one_time"\n  CapabilityRecurring -> "recurring"\n  CapabilityTokenization -> "tokenization"\n  CapabilityThreeDS -> "three_ds"\n  CapabilityInstallments -> "installments"\n  CapabilityAuthorize -> "authorize"\n  CapabilityCapture -> "capture"\n  CapabilityVoid -> "void"\n  CapabilityFullRefund -> "full_refund"\n  CapabilityPartialRefund -> "partial_refund"\n  CapabilityDisputes -> "disputes"\n  CapabilityChargebacks -> "chargebacks"\n  CapabilityPaymentLink -> "payment_link"\n  CapabilitySignedWebhook -> "signed_webhook"\n  CapabilityServerVerification -> "server_verification"\n  CapabilityConnectedAccounts -> "connected_accounts"\n  CapabilitySplitSettlement -> "split_settlement"\n  CapabilitySellerPayouts -> "seller_payouts"',
     'paymentCapabilityText capability = case capability of\n  CapabilityOneTime -> "one_timex"\n  CapabilityRecurring -> "recurring"\n  CapabilityTokenization -> "tokenization"\n  CapabilityThreeDS -> "three_ds"\n  CapabilityInstallments -> "installments"\n  CapabilityAuthorize -> "authorize"\n  CapabilityCapture -> "capture"\n  CapabilityVoid -> "void"\n  CapabilityFullRefund -> "full_refund"\n  CapabilityPartialRefund -> "partial_refund"\n  CapabilityDisputes -> "disputes"\n  CapabilityChargebacks -> "chargebacks"\n  CapabilityPaymentLink -> "payment_link"\n  CapabilitySignedWebhook -> "signed_webhook"\n  CapabilityServerVerification -> "server_verification"\n  CapabilityConnectedAccounts -> "connected_accounts"\n  CapabilitySplitSettlement -> "split_settlement"\n  CapabilitySellerPayouts -> "seller_payouts"', 'value-1'),
    ('changed-value-2',
     'paymentCapabilityText capability = case capability of\n  CapabilityOneTime -> "one_time"\n  CapabilityRecurring -> "recurring"\n  CapabilityTokenization -> "tokenization"\n  CapabilityThreeDS -> "three_ds"\n  CapabilityInstallments -> "installments"\n  CapabilityAuthorize -> "authorize"\n  CapabilityCapture -> "capture"\n  CapabilityVoid -> "void"\n  CapabilityFullRefund -> "full_refund"\n  CapabilityPartialRefund -> "partial_refund"\n  CapabilityDisputes -> "disputes"\n  CapabilityChargebacks -> "chargebacks"\n  CapabilityPaymentLink -> "payment_link"\n  CapabilitySignedWebhook -> "signed_webhook"\n  CapabilityServerVerification -> "server_verification"\n  CapabilityConnectedAccounts -> "connected_accounts"\n  CapabilitySplitSettlement -> "split_settlement"\n  CapabilitySellerPayouts -> "seller_payouts"',
     'paymentCapabilityText capability = case capability of\n  CapabilityOneTime -> "one_time"\n  CapabilityRecurring -> "recurringx"\n  CapabilityTokenization -> "tokenization"\n  CapabilityThreeDS -> "three_ds"\n  CapabilityInstallments -> "installments"\n  CapabilityAuthorize -> "authorize"\n  CapabilityCapture -> "capture"\n  CapabilityVoid -> "void"\n  CapabilityFullRefund -> "full_refund"\n  CapabilityPartialRefund -> "partial_refund"\n  CapabilityDisputes -> "disputes"\n  CapabilityChargebacks -> "chargebacks"\n  CapabilityPaymentLink -> "payment_link"\n  CapabilitySignedWebhook -> "signed_webhook"\n  CapabilityServerVerification -> "server_verification"\n  CapabilityConnectedAccounts -> "connected_accounts"\n  CapabilitySplitSettlement -> "split_settlement"\n  CapabilitySellerPayouts -> "seller_payouts"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'PaymentCapability')
    found = m.call('paymentCapabilityText', value)
    other = m.variable('other', 'PaymentCapability')
    other_found = m.call('paymentCapabilityText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('CapabilityOneTime')), z3.Not(found.term == z3.StringVal('one_time'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('CapabilityRecurring')), z3.Not(found.term == z3.StringVal('recurring'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('CapabilityTokenization')), z3.Not(found.term == z3.StringVal('tokenization'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('CapabilityThreeDS')), z3.Not(found.term == z3.StringVal('three_ds'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('CapabilityInstallments')), z3.Not(found.term == z3.StringVal('installments'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('CapabilityAuthorize')), z3.Not(found.term == z3.StringVal('authorize'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('CapabilityCapture')), z3.Not(found.term == z3.StringVal('capture'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('CapabilityVoid')), z3.Not(found.term == z3.StringVal('void'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('CapabilityFullRefund')), z3.Not(found.term == z3.StringVal('full_refund'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('CapabilityPartialRefund')), z3.Not(found.term == z3.StringVal('partial_refund'))),
        'value-11': z3.And(z3.Or(value.term == m.constructor('CapabilityDisputes')), z3.Not(found.term == z3.StringVal('disputes'))),
        'value-12': z3.And(z3.Or(value.term == m.constructor('CapabilityChargebacks')), z3.Not(found.term == z3.StringVal('chargebacks'))),
        'value-13': z3.And(z3.Or(value.term == m.constructor('CapabilityPaymentLink')), z3.Not(found.term == z3.StringVal('payment_link'))),
        'value-14': z3.And(z3.Or(value.term == m.constructor('CapabilitySignedWebhook')), z3.Not(found.term == z3.StringVal('signed_webhook'))),
        'value-15': z3.And(z3.Or(value.term == m.constructor('CapabilityServerVerification')), z3.Not(found.term == z3.StringVal('server_verification'))),
        'value-16': z3.And(z3.Or(value.term == m.constructor('CapabilityConnectedAccounts')), z3.Not(found.term == z3.StringVal('connected_accounts'))),
        'value-17': z3.And(z3.Or(value.term == m.constructor('CapabilitySplitSettlement')), z3.Not(found.term == z3.StringVal('split_settlement'))),
        'value-18': z3.And(z3.Or(value.term == m.constructor('CapabilitySellerPayouts')), z3.Not(found.term == z3.StringVal('seller_payouts'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'capability-one-time': z3.And(value.term == m.constructor('CapabilityOneTime'), found.term == z3.StringVal('one_time')),
        'capability-recurring': z3.And(value.term == m.constructor('CapabilityRecurring'), found.term == z3.StringVal('recurring')),
        'capability-tokenization': z3.And(value.term == m.constructor('CapabilityTokenization'), found.term == z3.StringVal('tokenization')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
