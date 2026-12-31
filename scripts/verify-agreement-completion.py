#!/usr/bin/env python3
"""Source-derived contract of agreementCompletionTarget and agreementParticipantCancelAllowed.

Both definitions and the constructors of AgreementStatus are read from the pinned
TDF.Directory.Policy source and lowered with scripts/lib/haskell_expr.py; an
unrecognized shape fails closed. The two flags range over both truth values and
the balance over the whole signed 64-bit domain. No other function of the module
is read: who may request the transition, how the flags and the balance are
computed from stored rows and the transition relation are outside this contract.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/agreement-completion-function.json'
SCRIPT = 'scripts/verify-agreement-completion.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
STATUSES = ['AgreementPendingDeposit', 'AgreementConfirmed', 'AgreementInProgress', 'AgreementBalanceDue',
            'AgreementCompleted', 'AgreementCancelled', 'AgreementDisputed', 'AgreementExpired']
SIGNATURES = ('agreementCompletionTarget :: Bool -> Int64 -> AgreementStatus\n',
              'agreementParticipantCancelAllowed :: Bool -> Bool -> Bool\n')


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if any(signature not in text for signature in SIGNATURES):
        raise hs.Unsupported('Unexpected agreement completion signatures')
    if hs.constructors(source, 'AgreementStatus') != STATUSES:
        raise hs.Unsupported('Unexpected AgreementStatus constructors')
    statuses = hs.enumeration('AgreementStatus', STATUSES)
    settled, paid, balance = z3.Bool('settledOnPlatform'), z3.Bool('depositPaid'), z3.Int('balance')
    domain = z3.And(balance >= LOW, balance <= HIGH)
    target = hs.function(source, 'agreementCompletionTarget',
                         [hs.Value(settled, 'Bool'), hs.Value(balance, 'Int64')], statuses,
                         hs.data('AgreementStatus'), domain)
    cancel = hs.function(source, 'agreementParticipantCancelAllowed',
                         [hs.Value(settled, 'Bool'), hs.Value(paid, 'Bool')], statuses, 'Bool', domain)
    return {'settled': settled, 'paid': paid, 'balance': balance, 'domain': domain, 'target': target.term,
            'cancel': cancel.term, 'balance_due': statuses['AgreementBalanceDue'].term,
            'completed': statuses['AgreementCompleted'].term}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-AGREEMENT-PAYMENT-001, not the source."""
    import z3
    owed = z3.And(t['settled'], t['balance'] >= 1)
    return {
        'completion-waits-for-balance': z3.And(t['domain'], owed, t['target'] != t['balance_due']),
        'completion-completes-otherwise': z3.And(t['domain'], z3.Not(owed), t['target'] != t['completed']),
        'cancel-rule': z3.And(t['domain'], t['cancel'] != z3.Or(z3.Not(t['settled']), z3.Not(t['paid']))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    settled, paid, balance = t['settled'], t['paid'], t['balance']
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-balance-owed-on-platform', z3.And(t['domain'], settled, balance == 7000,
                                                     t['target'] == t['balance_due']), 'sat'
    yield 'witness-nothing-owed-on-platform', z3.And(t['domain'], settled, balance == 0,
                                                     t['target'] == t['completed']), 'sat'
    yield 'witness-off-platform-completes', z3.And(t['domain'], z3.Not(settled), balance == 7000,
                                                   t['target'] == t['completed']), 'sat'
    yield 'witness-cancel-before-deposit', z3.And(t['domain'], settled, z3.Not(paid), t['cancel']), 'sat'
    yield 'witness-cancel-refused-after-deposit', z3.And(t['domain'], settled, paid, z3.Not(t['cancel'])), 'sat'
    guard = '  | settledOnPlatform && balance > 0 = AgreementBalanceDue'
    rule = '  not (settledOnPlatform && depositPaid)'
    mutations = (
        ('off-platform-waits-for-balance', guard, '  | balance > 0 = AgreementBalanceDue',
         'completion-completes-otherwise'),
        ('zero-balance-waits', guard, '  | settledOnPlatform && balance >= 0 = AgreementBalanceDue',
         'completion-completes-otherwise'),
        ('owed-balance-completes', guard, '  | settledOnPlatform && balance > 1 = AgreementBalanceDue',
         'completion-waits-for-balance'),
        ('owed-balance-goes-elsewhere', guard, '  | settledOnPlatform && balance > 0 = AgreementConfirmed',
         'completion-waits-for-balance'),
        ('cancel-after-deposit', rule, '  not (settledOnPlatform && depositPaid && False)', 'cancel-rule'),
        ('cancel-refused-off-platform', rule, '  not depositPaid', 'cancel-rule'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
