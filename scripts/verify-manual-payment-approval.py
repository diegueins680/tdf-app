#!/usr/bin/env python3
"""Source-derived contract of validateApprovedManualPayment in TDF.Commerce.CheckoutStore.

The payment ranges over every value of the fields the function reads: the nine
providers, any evidence text, any binding type text and the signed 64-bit
amounts. The record pattern names each readable field; the fields of types that
are not read (references, environment, time) get no name, and a body that used
one would be refused. An unrecognized shape fails closed. The stored evidence
row and its independent review, the provider binding, the checkout totals and
the transaction that records the payment are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/manual-payment-approval-function.json'
SCRIPT = 'scripts/verify-manual-payment-approval.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('evidence-not-checked',
     '  | vpEvidence /= "staff_verified_manual" =\n      Left "Manual payment evidence is not staff verified"\n',
     '', 'never-without-staff-verification'),
    ('zero-amount-accepted',
     '  | vpAmountMinor <= 0 = Left',
     '  | vpAmountMinor < 0 = Left', 'never-a-non-positive-amount'),
    ('any-provider-accepted',
     '  | vpProvider `notElem` [ProviderBankTransfer, ProviderCash, ProviderPos] =\n      Left "Manual payment provider is invalid"\n',
     '', 'never-for-an-online-provider'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    payment = m.variable('payment', 'VerifiedPayment')
    accepted, _, status, body = m.call('validateApprovedManualPayment', payment).term
    fields, lit = payment.term, fc.hs.text_literal
    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))
    verified = fc.hs.identical(fields['vpEvidence'], lit('staff_verified_manual'))
    bound = fc.hs.identical(fields['vpResourceType'], lit('manual_evidence'))
    provider, amount = fields['vpProvider'].term, fields['vpAmountMinor'].term
    manual = z3.Or(*[provider == m.constructor(name) for name in ('ProviderBankTransfer', 'ProviderCash', 'ProviderPos')])
    claims = {
        'decision': z3.Not(z3.If(z3.Not(verified), refuses('Manual payment evidence is not staff verified'), z3.If(z3.Not(manual), refuses('Manual payment provider is invalid'),
                           z3.If(z3.Not(bound), refuses('Manual payment binding type is invalid'), z3.If(amount <= 0, refuses('Verified amount must be positive'), accepted))))),
        'never-without-staff-verification': z3.And(accepted, z3.Not(verified)),
        'never-for-an-online-provider': z3.And(accepted, z3.Not(manual)),
        'never-with-another-binding-type': z3.And(accepted, z3.Not(bound)),
        'never-a-non-positive-amount': z3.And(accepted, amount <= 0),
    }
    good = z3.And(verified, bound)
    witnesses = {
        'verified-transfer-accepted': z3.And(good, provider == m.constructor('ProviderBankTransfer'), amount == 2500, accepted),
        'verified-cash-accepted': z3.And(good, provider == m.constructor('ProviderCash'), amount == 1, accepted),
        'paypal-refused': z3.And(good, provider == m.constructor('ProviderPayPal'), amount == 2500, refuses('Manual payment provider is invalid')),
        'zero-amount-refused': z3.And(good, provider == m.constructor('ProviderPos'), amount == 0, refuses('Verified amount must be positive')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
