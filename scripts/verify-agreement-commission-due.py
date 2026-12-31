#!/usr/bin/env python3
"""Source-derived contract of agreementCommissionDue in TDF.Directory.Policy.

Both alternatives of the payment kind are read from the pinned source and
lowered with scripts/lib/haskell_expr.py; an unrecognized shape fails closed.
The deposit and the amount already collected range over the whole signed 64-bit
domain; the frozen commission is assumed not negative, because below zero the
balance alternative's subtraction can wrap. No other function of the module is
read: how the commission and the deposit are frozen (agreementAmounts), the
split of a charge and the stored payment rows are outside this contract.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/agreement-commission-due-function.json'
SCRIPT = 'scripts/verify-agreement-commission-due.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
SIGNATURE = 'agreementCommissionDue :: AgreementPaymentKind -> Int64 -> Int64 -> Int64 -> Int64\n'
KIND = re.compile(r'(?m)^data AgreementPaymentKind = AgreementDeposit \| AgreementBalance\n\s+deriving \([^)]*\)\n')
# The definition reader joins the body into one line; the alternatives are matched
# by their constructor names, in the order the source lists them.
BODY = re.compile(r'= case kind of AgreementDeposit -> (?P<deposit>.+) AgreementBalance -> (?P<balance>.+)')


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if SIGNATURE not in text or len(KIND.findall(text)) != 1:
        raise hs.Unsupported('Unexpected signature or payment kind type')
    body = hs.definition(source, 'agreementCommissionDue', ['kind', 'commission', 'deposit', 'collected'])
    match = BODY.fullmatch(body)
    if match is None:
        raise hs.Unsupported('Unexpected agreementCommissionDue body')
    commission, deposit, collected = z3.Int('commission'), z3.Int('deposit'), z3.Int('collected')

    def due(group, collected_term):
        value = hs.lower(match.group(group), {'commission': hs.Value(commission, 'Int64'),
                                              'deposit': hs.Value(deposit, 'Int64'),
                                              'collected': hs.Value(collected_term, 'Int64')})
        if value.kind != 'Int64' or value.inferred:
            raise hs.Unsupported('The commission due must be an Int64')
        return value.term

    on_deposit = due('deposit', collected)
    domain = z3.And(*[z3.And(value >= LOW, value <= HIGH) for value in (commission, deposit, collected)])
    return {'commission': commission, 'deposit': deposit, 'collected': collected, 'domain': domain,
            'on_deposit': on_deposit, 'on_balance': due('balance', collected),
            # The balance charge of an agreement whose deposit charge collected exactly its due.
            'on_balance_after_deposit': due('balance', on_deposit)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-AGREEMENT-PAYMENT-001, not the source."""
    import z3
    commission, deposit, collected = t['commission'], t['deposit'], t['collected']
    scope = z3.And(t['domain'], commission >= 0)

    def smallest(a, b):
        return z3.If(a <= b, a, b)

    def clamp(value):
        return z3.If(value >= 0, value, 0)

    return {
        # The deposit charge carries the commission as far as the deposit reaches.
        'due-on-deposit': z3.And(scope, t['on_deposit'] != smallest(commission, clamp(deposit))),
        # The balance charge carries what was not collected before.
        'due-on-balance': z3.And(scope, t['on_balance'] != commission - smallest(commission, clamp(collected))),
        'due-bounds': z3.And(scope, z3.Not(z3.And(
            t['on_deposit'] >= 0, t['on_deposit'] <= commission,
            t['on_balance'] >= 0, t['on_balance'] <= commission))),
        'due-total': z3.And(scope, t['on_deposit'] + t['on_balance_after_deposit'] != commission),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    scope = z3.And(t['domain'], t['commission'] >= 0)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-deposit-covers-commission', z3.And(scope, t['commission'] > 0,
                                                      t['on_deposit'] == t['commission']), 'sat'
    yield 'witness-deposit-below-commission', z3.And(scope, t['deposit'] > 0, t['on_deposit'] == t['deposit'],
                                                     t['on_balance_after_deposit'] > 0), 'sat'
    yield 'witness-shortfall-carried-to-balance', z3.And(
        scope, t['collected'] > 0, t['collected'] < t['deposit'], t['deposit'] < t['commission'],
        t['on_balance'] == t['commission'] - t['collected']), 'sat'
    yield 'witness-nothing-left-for-balance', z3.And(scope, t['commission'] > 0, t['collected'] > t['commission'],
                                                     t['on_balance'] == 0), 'sat'
    yield 'witness-largest-inputs', z3.And(scope, t['commission'] == HIGH, t['deposit'] == HIGH,
                                           t['collected'] == LOW, t['on_balance'] == HIGH), 'sat'
    # Boundary of the contract: below zero the balance alternative's subtraction wraps.
    yield 'witness-negative-commission-wraps', z3.And(t['domain'], t['commission'] < 0, t['on_balance'] > 0), 'sat'
    mutations = (
        ('deposit-due-not-capped', 'AgreementDeposit -> max 0 (min commission deposit)',
         'AgreementDeposit -> max 0 commission', 'due-on-deposit'),
        ('negative-deposit-due', 'AgreementDeposit -> max 0 (min commission deposit)',
         'AgreementDeposit -> min commission deposit', 'due-bounds'),
        ('balance-ignores-collected', 'AgreementBalance -> max 0 (commission - max 0 collected)',
         'AgreementBalance -> max 0 commission', 'due-on-balance'),
        ('negative-collected-raises-due', 'AgreementBalance -> max 0 (commission - max 0 collected)',
         'AgreementBalance -> max 0 (commission - collected)', 'due-bounds'),
        ('balance-due-below-zero', 'AgreementBalance -> max 0 (commission - max 0 collected)',
         'AgreementBalance -> commission - max 0 collected', 'due-bounds'),
        ('balance-assumes-nominal-deposit', 'AgreementBalance -> max 0 (commission - max 0 collected)',
         'AgreementBalance -> max 0 (commission - max 0 deposit - max 0 collected)', 'due-total'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
