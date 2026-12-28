#!/usr/bin/env python3
"""Source-derived contract of agreementAmounts in TDF.Directory.Policy.

The three rejecting guards, the two local bindings and the returned triple are
read from the pinned source and lowered with scripts/lib/haskell_expr.py; an
unrecognized shape fails closed. Both rates and the amount range over the whole
signed 64-bit domain. No other function of the module is read: the commission
due on each charge, the split of a charge and the stored agreement row are
outside this contract.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/agreement-amounts-function.json'
SCRIPT = 'scripts/verify-agreement-amounts.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
SIGNATURE = 'agreementAmounts :: Int -> Int -> Int64 -> Maybe (Int64, Int64, Int64)\n'
# The definition reader joins the body into one line; the let block is matched by
# its two binder names and the triple by its three comma-separated parts.
ACCEPTED = re.compile(r'let commission = (?P<commission>.+) deposit = (?P<deposit>.+) '
                      r'in Just \((?P<first>[^,()]+), (?P<second>[^,()]+), (?P<third>[^,()]+)\)')


def translate(source):
    import z3
    if SIGNATURE not in hs.strip_comments(source):
        raise hs.Unsupported('Unexpected agreementAmounts signature')
    body = hs.definition(source, 'agreementAmounts', ['commissionBps', 'depositBps', 'amount'])
    if body.count(' | otherwise = ') != 1:
        raise hs.Unsupported('Expected exactly one otherwise alternative')
    rejecting, accepted_branch = body.split(' | otherwise = ')
    commission_rate, deposit_rate, amount = z3.Int('commission_bps'), z3.Int('deposit_bps'), z3.Int('amount')
    names = {'commissionBps': hs.Value(commission_rate, 'Int'), 'depositBps': hs.Value(deposit_rate, 'Int'),
             'amount': hs.Value(amount, 'Int64'), 'fromInteger': hs.from_integer('Int64')}
    rejected = []
    for guard, result in hs.guards(rejecting + ' | otherwise = Just')[:-1]:
        if result != 'Nothing':
            raise hs.Unsupported('Only the last guard may return amounts')
        condition = hs.lower(guard, names)
        if condition.kind != 'Bool':
            raise hs.Unsupported('Non-Boolean guard')
        rejected.append(condition.term)
    match = ACCEPTED.fullmatch(accepted_branch)
    if not rejected or match is None:
        raise hs.Unsupported('Unexpected agreementAmounts body')

    def lower(group, scope):
        # The signature fixes every part of the triple, and so both bindings, to Int64.
        value = hs.lower(match.group(group), scope)
        if value.kind != 'Int64':
            raise hs.Unsupported('Unexpected type of ' + group)
        return value

    scope = {**names, 'commission': lower('commission', names)}
    scope['deposit'] = lower('deposit', names)
    domain = z3.And(*[z3.And(value >= LOW, value <= HIGH) for value in (commission_rate, deposit_rate, amount)])
    return {'commission_rate': commission_rate, 'deposit_rate': deposit_rate, 'amount': amount,
            'rejects': z3.Or(*rejected), 'domain': domain,
            'commission': lower('first', scope).term, 'deposit': lower('second', scope).term,
            'balance': lower('third', scope).term}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-AGREEMENT-001, not the source."""
    import z3
    amount, commission, deposit, balance = t['amount'], t['commission'], t['deposit'], t['balance']
    valid = z3.And(amount > 0, t['commission_rate'] >= 0, t['commission_rate'] <= 10000,
                   t['deposit_rate'] >= 0, t['deposit_rate'] <= 10000)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))
    commission_share = amount * t['commission_rate']
    deposit_share = amount * t['deposit_rate']
    return {
        'amounts-admission': z3.And(t['domain'], t['rejects'] != z3.Not(valid)),
        # Rounded down: the largest whole number of minor units not above the rate.
        'amounts-commission': z3.And(accepted, z3.Not(z3.And(
            10000 * commission <= commission_share, commission_share < 10000 * (commission + 1)))),
        # Rounded to the nearest minor unit, a half going up.
        'amounts-deposit': z3.And(accepted, z3.Not(z3.And(
            10000 * deposit - 5000 <= deposit_share, deposit_share < 10000 * deposit + 5000))),
        'amounts-bounds': z3.And(accepted, z3.Not(z3.And(
            commission >= 0, commission <= amount, deposit >= 0, deposit <= amount,
            balance >= 0, deposit + balance == amount))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-commission-rounds-down', z3.And(accepted, t['amount'] < 100000,
                                                   10000 * t['commission'] < t['amount'] * t['commission_rate']), 'sat'
    yield 'witness-deposit-rounds-up', z3.And(accepted, t['amount'] < 100000,
                                              10000 * t['deposit'] > t['amount'] * t['deposit_rate']), 'sat'
    yield 'witness-deposit-rounds-down', z3.And(accepted, t['amount'] < 100000,
                                                10000 * t['deposit'] < t['amount'] * t['deposit_rate']), 'sat'
    yield 'witness-half-goes-up', z3.And(accepted, t['amount'] < 100000,
                                         10000 * t['deposit'] - 5000 == t['amount'] * t['deposit_rate']), 'sat'
    yield 'witness-no-deposit', z3.And(accepted, t['deposit'] == 0, t['balance'] == t['amount'],
                                       t['commission'] > 0), 'sat'
    yield 'witness-largest-inputs', z3.And(accepted, t['amount'] == HIGH, t['commission_rate'] == 10000,
                                           t['deposit_rate'] == 10000, t['commission'] == HIGH,
                                           t['deposit'] == HIGH, t['balance'] == 0), 'sat'
    head = 'agreementAmounts commissionBps depositBps amount\n'
    mutations = (
        ('zero-amount-admitted', head + '  | amount <= 0 = Nothing', head + '  | amount < 0 = Nothing',
         'amounts-admission'),
        ('commission-rate-above-whole-admitted', 'commissionBps > 10000 = Nothing', 'commissionBps > 10001 = Nothing',
         'amounts-admission'),
        ('negative-deposit-rate-admitted', '| depositBps < 0 || depositBps > 10000 = Nothing',
         '| depositBps > 10000 = Nothing', 'amounts-admission'),
        ('commission-rounded-up', '(toInteger amount * toInteger commissionBps) `div` 10000',
         '(toInteger amount * toInteger commissionBps + 9999) `div` 10000', 'amounts-commission'),
        ('deposit-rounded-down', '(toInteger amount * toInteger depositBps + 5000) `div` 10000',
         '(toInteger amount * toInteger depositBps) `div` 10000', 'amounts-deposit'),
        ('balance-is-whole-amount', 'in Just (commission, deposit, amount - deposit)',
         'in Just (commission, deposit, amount)', 'amounts-bounds'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'NIA', problems))
