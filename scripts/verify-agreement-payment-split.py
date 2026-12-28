#!/usr/bin/env python3
"""Source-derived contract of agreementPaymentSplit in TDF.Directory.Policy.

The rejecting guard, the three local bindings, both payer alternatives and the
three record fields are read from the pinned source and lowered with
scripts/lib/haskell_expr.py; an unrecognized shape fails closed. The processor
fee, the commission due and the amount range over the whole signed 64-bit
domain and every operation wraps as in the compiled code. No other function of
the module is read: the processor fee estimate (agreementProcessingFee), the
commission due and the stored payment rows are outside this contract.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/agreement-payment-split-function.json'
SCRIPT = 'scripts/verify-agreement-payment-split.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
SIGNATURE = ('agreementPaymentSplit :: ProcessingFeePayer -> Int64 -> Int64 -> Int64 '
             '-> Maybe AgreementPaymentSplit\n')
PAYER = re.compile(r'(?m)^data ProcessingFeePayer = FeePaidByProvider \| FeePaidByPlatform\n\s+deriving \([^)]*\)\n')
RECORD = re.compile(r'(?m)^data AgreementPaymentSplit = AgreementPaymentSplit\n'
                    r'\s+\{ splitPlatformFeeMinor :: Int64\n'
                    r'\s+, splitProcessingFeeMinor :: Int64\n'
                    r'\s+, splitProviderAmountMinor :: Int64\n'
                    r'\s+\} deriving \([^)]*\)\n')
# The definition reader joins the body into one line, so the layout of the let
# block is matched here by its fixed binder, constructor and field names.
BODY = re.compile(
    r'\| (?P<rejects>.+) = Nothing \| otherwise = '
    r'let processing = (?P<processing>.+) afterProcessing = (?P<after>.+) '
    r'platform = case payer of FeePaidByProvider -> (?P<provider_pays>.+) '
    r'FeePaidByPlatform -> (?P<platform_pays>.+) '
    r'in Just AgreementPaymentSplit \{ splitPlatformFeeMinor = (?P<platform_field>.+) '
    r', splitProcessingFeeMinor = (?P<processing_field>.+) '
    r', splitProviderAmountMinor = (?P<provider_field>.+) \}')


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if SIGNATURE not in text or len(PAYER.findall(text)) != 1 or len(RECORD.findall(text)) != 1:
        raise hs.Unsupported('Unexpected signature, payer type or split record')
    body = hs.definition(source, 'agreementPaymentSplit', ['payer', 'processingFee', 'commissionDue', 'amount'])
    match = BODY.fullmatch(body)
    if match is None:
        raise hs.Unsupported('Unexpected agreementPaymentSplit body')
    fee, commission, amount = z3.Int('processing_fee'), z3.Int('commission_due'), z3.Int('amount')
    provider_pays = z3.Bool('fee_paid_by_provider')
    names = {'processingFee': hs.Value(fee, 'Int64'), 'commissionDue': hs.Value(commission, 'Int64'),
             'amount': hs.Value(amount, 'Int64')}

    def lower(group, scope, kind):
        value = hs.lower(match.group(group), scope)
        if value.kind != kind:
            raise hs.Unsupported('Unexpected type of ' + group)
        return value

    rejects = lower('rejects', names, 'Bool')
    names['processing'] = lower('processing', names, 'Int64')
    names['afterProcessing'] = lower('after', names, 'Int64')
    names['platform'] = hs.Value(z3.If(provider_pays, lower('provider_pays', names, 'Int64').term,
                                       lower('platform_pays', names, 'Int64').term), 'Int64')
    domain = z3.And(*[z3.And(value >= LOW, value <= HIGH) for value in (fee, commission, amount)])
    return {'fee': fee, 'commission': commission, 'amount': amount, 'provider_pays': provider_pays,
            'rejects': rejects.term, 'domain': domain,
            'platform': lower('platform_field', names, 'Int64').term,
            'processing': lower('processing_field', names, 'Int64').term,
            'provider': lower('provider_field', names, 'Int64').term}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-AGREEMENT-PAYMENT-001, not the source."""
    import z3
    fee, commission, amount = t['fee'], t['commission'], t['amount']
    platform, processing, provider = t['platform'], t['processing'], t['provider']
    valid = z3.And(amount > 0, fee >= 0, commission >= 0)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))

    def largest(a, b):
        return z3.If(a >= b, a, b)

    charged_fee = z3.If(fee <= amount, fee, amount)
    return {
        'split-admission': z3.And(t['domain'], t['rejects'] != z3.Not(valid)),
        'split-parts': z3.And(accepted, z3.Not(z3.And(
            platform >= 0, processing >= 0, provider >= 0,
            platform + processing + provider == amount,
            processing == charged_fee, platform <= commission))),
        # The provider bears the fee: it receives what is left after the fee and the commission.
        'split-provider-bears-fee': z3.And(accepted, t['provider_pays'],
                                           provider != largest(0, amount - charged_fee - commission)),
        # The platform bears the fee: it comes out of the commission, and only a fee
        # above the commission reduces what the provider receives.
        'split-platform-bears-fee': z3.And(accepted, z3.Not(t['provider_pays']),
                                           provider != largest(0, amount - largest(commission, charged_fee))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-three-positive-parts', z3.And(accepted, t['platform'] > 0, t['processing'] > 0,
                                                 t['provider'] > 0), 'sat'
    yield 'witness-payer-changes-provider-part', z3.And(
        accepted, t['provider_pays'], t['fee'] > 0, t['commission'] >= t['fee'],
        t['amount'] > t['commission'] + t['fee'], t['provider'] == t['amount'] - t['commission'] - t['fee']), 'sat'
    yield 'witness-platform-absorbs-fee', z3.And(
        accepted, z3.Not(t['provider_pays']), t['fee'] > 0, t['commission'] >= t['fee'],
        t['amount'] > t['commission'], t['provider'] == t['amount'] - t['commission']), 'sat'
    yield 'witness-fee-above-commission', z3.And(
        accepted, z3.Not(t['provider_pays']), t['fee'] > t['commission'], t['platform'] == 0,
        t['provider'] > 0), 'sat'
    yield 'witness-fee-takes-whole-charge', z3.And(accepted, t['processing'] == t['amount'],
                                                   t['fee'] > t['amount']), 'sat'
    yield 'witness-largest-inputs', z3.And(accepted, t['amount'] == HIGH, t['fee'] == HIGH,
                                           t['commission'] == HIGH), 'sat'
    head = 'agreementPaymentSplit payer processingFee commissionDue amount\n'
    mutations = (
        ('zero-amount-admitted', head + '  | amount <= 0 ||', head + '  | amount < 0 ||', 'split-admission'),
        ('negative-commission-admitted', ' || commissionDue < 0 = Nothing', ' = Nothing', 'split-admission'),
        ('fee-not-capped', 'let processing = min amount processingFee', 'let processing = processingFee', 'split-parts'),
        ('commission-not-capped', 'FeePaidByProvider -> min commissionDue afterProcessing',
         'FeePaidByProvider -> commissionDue', 'split-parts'),
        ('provider-gets-remainder-before-commission', 'splitProviderAmountMinor = afterProcessing - platform',
         'splitProviderAmountMinor = afterProcessing', 'split-parts'),
        ('platform-keeps-full-commission', 'FeePaidByPlatform -> min (max 0 (commissionDue - processing)) afterProcessing',
         'FeePaidByPlatform -> min commissionDue afterProcessing', 'split-platform-bears-fee'),
        ('provider-spared-the-fee', 'FeePaidByProvider -> min commissionDue afterProcessing',
         'FeePaidByProvider -> min (max 0 (commissionDue - processing)) afterProcessing', 'split-provider-bears-fee'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
