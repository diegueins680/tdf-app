#!/usr/bin/env python3
"""Source-derived contract of agreementProcessingFee in TDF.Directory.Policy.

The guards and the fee expression are read from the pinned source and lowered
with scripts/lib/haskell_expr.py; an unrecognized shape fails closed. All three
arguments range over the whole signed 64-bit domain. No other function of the
module is read: the split of a charge (agreementPaymentSplit), the commission
and the stored payment rows are outside this contract.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/agreement-processing-fee-function.json'
SCRIPT = 'scripts/verify-agreement-processing-fee.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
SIGNATURE = 'agreementProcessingFee :: Int -> Int64 -> Int64 -> Maybe Int64\n'
ACCEPTED = re.compile(r'let proportional = (?P<proportional>.+) in Just \((?P<fee>.+)\)')


def translate(source):
    import z3
    if SIGNATURE not in hs.strip_comments(source):
        raise hs.Unsupported('Unexpected agreementProcessingFee signature')
    body = hs.definition(source, 'agreementProcessingFee', ['feeBps', 'feeFixed', 'amount'])
    # The accepted branch binds one name with let, which the guard reader does not accept;
    # it is cut off here and matched as a whole below.
    if body.count(' | otherwise = ') != 1:
        raise hs.Unsupported('Expected exactly one otherwise alternative')
    rejecting, accepted_branch = body.split(' | otherwise = ')
    clauses = hs.guards(rejecting + ' | otherwise = Just')
    rate, fixed, amount = z3.Int('fee_bps'), z3.Int('fee_fixed'), z3.Int('amount')
    names = {'feeBps': hs.Value(rate, 'Int'), 'feeFixed': hs.Value(fixed, 'Int64'),
             'amount': hs.Value(amount, 'Int64')}
    rejected = []
    for guard, result in clauses[:-1]:
        if result != 'Nothing':
            raise hs.Unsupported('Only the last guard may return a fee')
        condition = hs.lower(guard, names)
        if condition.kind != 'Bool':
            raise hs.Unsupported('Non-Boolean guard')
        rejected.append(condition.term)
    if not rejected:
        raise hs.Unsupported('Expected rejecting guards')
    match = ACCEPTED.fullmatch(accepted_branch)
    if match is None or 'proportional' in match.group('proportional'):
        raise hs.Unsupported('Unexpected accepted branch')
    proportional = hs.lower(match.group('proportional'), names)
    if proportional.kind != 'Integer':
        raise hs.Unsupported('The proportional part must be an Integer')
    fee = hs.lower(match.group('fee'), {**names, 'proportional': proportional,
                                        'fromInteger': hs.from_integer('Int64')})
    if fee.kind != 'Int64':
        raise hs.Unsupported('The fee must be an Int64')
    domain = z3.And(*[z3.And(value >= LOW, value <= HIGH) for value in (rate, fixed, amount)])
    return {'rate': rate, 'fixed': fixed, 'amount': amount, 'fee': fee.term,
            'rejects': z3.Or(*rejected), 'domain': domain}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-AGREEMENT-PAYMENT-001, not the source."""
    import z3
    rate, fixed, amount, fee = t['rate'], t['fixed'], t['amount'], t['fee']
    valid = z3.And(amount > 0, rate >= 0, rate <= 10000, fixed >= 0)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))
    # Basis points rounded up: the least whole number p with 10000 * p >= amount * rate.
    part = z3.Int('proportional_part')
    rounded_up = z3.And(10000 * part >= amount * rate, 10000 * (part - 1) < amount * rate)
    capped = z3.If(part + fixed <= amount, part + fixed, amount)
    return {
        'fee-admission': z3.And(t['domain'], t['rejects'] != z3.Not(valid)),
        'fee-exact': z3.And(accepted, rounded_up, fee != capped),
        'fee-bounds': z3.And(accepted, z3.Not(z3.And(fee >= 0, fee <= amount))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    accepted = z3.And(t['domain'], z3.Not(t['rejects']))
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-rounds-up', z3.And(accepted, t['fixed'] == 0, t['fee'] < t['amount'],
                                      10000 * t['fee'] > t['amount'] * t['rate']), 'sat'
    yield 'witness-fixed-part-added', z3.And(accepted, t['fixed'] > 0, t['fee'] < t['amount'],
                                             10000 * (t['fee'] - t['fixed']) >= t['amount'] * t['rate']), 'sat'
    yield 'witness-capped-at-amount', z3.And(accepted, t['fee'] == t['amount'], t['fixed'] > t['amount']), 'sat'
    yield 'witness-zero-fee', z3.And(accepted, t['fee'] == 0), 'sat'
    yield 'witness-largest-inputs', z3.And(accepted, t['amount'] == HIGH, t['rate'] == 10000,
                                           t['fixed'] == HIGH, t['fee'] == HIGH), 'sat'
    mutations = (
        ('zero-amount-admitted', 'feeBps feeFixed amount\n  | amount <= 0 = Nothing',
         'feeBps feeFixed amount\n  | amount < 0 = Nothing', 'fee-admission'),
        ('rate-above-whole-admitted', 'feeBps > 10000 = Nothing', 'feeBps > 10001 = Nothing', 'fee-admission'),
        ('negative-fixed-admitted', '| feeFixed < 0 = Nothing', '| feeFixed + 1 < 0 = Nothing', 'fee-admission'),
        ('rounded-down', 'toInteger feeBps + 9999) `div` 10000', 'toInteger feeBps) `div` 10000', 'fee-exact'),
        ('fixed-part-dropped', '(proportional + toInteger feeFixed)', '(proportional)', 'fee-exact'),
        ('cap-removed', '(min (toInteger amount) (proportional + toInteger feeFixed))',
         '(proportional + toInteger feeFixed)', 'fee-bounds'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'NIA', problems))
