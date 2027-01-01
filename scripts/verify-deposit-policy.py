#!/usr/bin/env python3
"""Source-derived contract of TDF.Commerce.DepositPolicy.

validateDepositPolicy and applyDepositPolicy are read from the pinned source
and lowered with scripts/lib/haskell_expr.py; an unrecognized shape fails
closed. Int and Int64 values range over the whole signed 64-bit domain.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/deposit-policy-function.json'
SCRIPT = 'scripts/verify-deposit-policy.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/DepositPolicy.hs'
LOW, HIGH = -2**63, 2**63 - 1


def first_match(rows, decide):
    """Value of the first alternative whose guard holds; rows end in otherwise."""
    import z3
    result = decide(rows[-1][1])
    for guard, outcome in reversed(rows[:-1]):
        result = z3.If(guard, decide(outcome), result)
    return result


def translate(source):
    import z3
    record = re.findall(r'data DepositPolicy = DepositPolicy\s*\{ dpMinimumDepositMinor :: !Int64\s*'
                        r', dpFullPaymentAboveBps :: !Int\s*\} deriving \(Eq, Show\)', hs.strip_comments(source))
    outcome = re.findall(r'data DepositOutcome\s*= DepositOf !Int64\s*\| FullPaymentNow\s*deriving', hs.strip_comments(source))
    if len(record) != 1 or len(outcome) != 1:
        raise hs.Unsupported('Unsupported DepositPolicy or DepositOutcome declaration')
    minimum, share, total, computed = z3.Ints('minimum_deposit full_payment_above_bps total computed_deposit')
    policy = hs.Value(None, 'DepositPolicy')

    def selector(term, kind):
        def apply(value):
            if value is not policy:
                raise hs.Unsupported('Record selector applied to something other than the policy')
            return hs.Value(term, kind)
        return hs.Function(1, apply)
    scope = {'policy': policy, 'dpMinimumDepositMinor': selector(minimum, 'Int64'),
             'dpFullPaymentAboveBps': selector(share, 'Int'),
             'totalMinor': hs.Value(total, 'Int64'), 'computedDepositMinor': hs.Value(computed, 'Int64')}

    def condition(text, names):
        value = hs.lower(text, names)
        if value.kind != 'Bool':
            raise hs.Unsupported('Guard is not Boolean: ' + text)
        return value.term
    validator = hs.guards(hs.definition(source, 'validateDepositPolicy', ['policy']))

    def verdict(text):
        if text == 'Right policy':
            return z3.BoolVal(True)
        if re.fullmatch(r'Left "[^"]*"', text):
            return z3.BoolVal(False)
        raise hs.Unsupported('Unsupported validator result: ' + text)
    accepted = first_match([(condition(g, scope), r) for g, r in validator], verdict)

    body = hs.definition(source, 'applyDepositPolicy', ['policy', 'totalMinor', 'computedDepositMinor'])
    if body.count(' where raised = ') != 1:
        raise hs.Unsupported('Unsupported applyDepositPolicy bindings')
    chain, raised_text = body.split(' where raised = ')
    raised = hs.lower(raised_text, scope)
    if raised.kind != 'Int64':
        raise hs.Unsupported('raised must be an Int64 value')
    scope = {**scope, 'raised': raised}
    rows = [(condition(g, scope), r) for g, r in hs.guards(chain)]

    def is_full(text):
        if text == 'FullPaymentNow':
            return z3.BoolVal(True)
        if text.startswith('DepositOf '):
            return z3.BoolVal(False)
        raise hs.Unsupported('Unsupported outcome: ' + text)

    def amount(text):
        if text == 'FullPaymentNow':
            return z3.IntVal(0)  # unused: guarded by is_full in every claim
        value = hs.lower(text[len('DepositOf '):], scope)
        if value.kind != 'Int64':
            raise hs.Unsupported('DepositOf must carry an Int64 value')
        return value.term
    domain = z3.And(*[z3.And(v >= LOW, v <= HIGH) for v in (minimum, share, total, computed)])
    return {'minimum': minimum, 'share': share, 'total': total, 'computed': computed, 'domain': domain,
            'accepted': accepted, 'full': first_match(rows, is_full), 'deposit': first_match(rows, amount)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate PAY-DEPOSIT-POLICY-001, not the source."""
    import z3
    minimum, share, total, computed = (t[k] for k in ('minimum', 'share', 'total', 'computed'))
    valid = z3.And(minimum >= 0, share >= 0, share <= 10000)
    lifted = z3.If(minimum >= computed, minimum, computed)
    raised = z3.If(lifted >= 1, lifted, 1)
    charge_total = z3.Or(total <= 0, raised >= total, raised * 10000 > total * share)
    deposit = t['deposit']
    return {
        'policy-validation': z3.And(t['domain'], z3.Xor(t['accepted'], valid)),
        'deposit-admission': z3.And(t['domain'], z3.Or(z3.Xor(t['full'], charge_total),
                                                       z3.And(z3.Not(t['full']), deposit != raised))),
        'deposit-bounds': z3.And(t['domain'], z3.Not(t['full']), z3.Not(z3.And(
            deposit >= 1, deposit < total, deposit >= minimum, deposit >= computed,
            deposit * 10000 <= total * share))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    valid = z3.And(t['domain'], t['accepted'])
    yield 'witness-deposit-raised-to-minimum', z3.And(valid, z3.Not(t['full']), t['deposit'] == t['minimum'],
                                                     t['computed'] < t['minimum']), 'sat'
    yield 'witness-share-exceeded', z3.And(valid, t['full'], t['total'] > 0, t['computed'] < t['total'],
                                           t['minimum'] < t['total']), 'sat'
    mutations = (
        ('floor-zero', 'raised = max 1 (', 'raised = max 0 (', 'deposit-bounds'),
        ('deposit-may-equal-total', '| raised >= totalMinor =', '| raised > totalMinor =', 'deposit-bounds'),
        ('share-inclusive', 'toInteger raised * 10000 > toInteger', 'toInteger raised * 10000 >= toInteger', 'deposit-admission'),
        ('validator-rejects-zero-minimum', 'dpMinimumDepositMinor policy < 0 =', 'dpMinimumDepositMinor policy <= 0 =', 'policy-validation'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'NIA', problems))
