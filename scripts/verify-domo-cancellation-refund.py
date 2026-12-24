#!/usr/bin/env python3
"""Source-derived contract of the refund computation in TDF.Commerce.DomoCancellation.

validateDomoCancellationPolicy, depositRetainedBasisPoints and
domoCancellationRefund are read from the pinned source and lowered with
scripts/lib/haskell_expr.py; an unrecognized shape fails closed. Int and Int64
values range over the whole signed 64-bit domain and their arithmetic wraps as
in the compiled code. leadDaysBefore and assessDomoCancellation are not read.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/domo-cancellation-refund-function.json'
SCRIPT = 'scripts/verify-domo-cancellation-refund.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/DomoCancellation.hs'
LOW, HIGH = -2**63, 2**63 - 1
REFUND = re.compile(
    r'= case canceller of CancelledByTdf -> (.+?) CancelledByCustomer -> let retainedBps = (.+?) '
    r'retained = (.+?) refundedDeposit = (.+?) refundedBalance = (.+?) in (.+?) '
    r'where deposit = (.+?) balance = (.+)')


def first_match(rows, decide):
    import z3
    result = decide(rows[-1][1])
    for guard, outcome in reversed(rows[:-1]):
        result = z3.If(guard, decide(outcome), result)
    return result


def translate(source):
    import z3
    text = hs.strip_comments(source)
    record = re.findall(r'data DomoCancellationPolicy = DomoCancellationPolicy\s*\{ dcpFullRefundMinDays\s+:: !Int\s*'
                        r', dcpPartialRefundMinDays\s+:: !Int\s*, dcpPartialRetainedBps\s+:: !Int\s*'
                        r', dcpBalanceRefundedInFull\s+:: !Bool\s*\} deriving \(Eq, Show\)', text)
    canceller = re.findall(r'data Canceller = CancelledByCustomer \| CancelledByTdf\s*deriving', text)
    if len(record) != 1 or len(canceller) != 1:
        raise hs.Unsupported('Unsupported policy or Canceller declaration')
    full_days, partial_days, partial_bps, lead = z3.Ints('full_refund_min_days partial_refund_min_days partial_retained_bps lead_days')
    deposit_in, balance_in = z3.Ints('deposit_minor balance_minor')
    balance_full, by_tdf, in_progress = z3.Bools('balance_refunded_in_full cancelled_by_tdf in_progress')
    policy = hs.Value(None, 'DomoCancellationPolicy')

    def selector(term, kind):
        def apply(value):
            if value is not policy:
                raise hs.Unsupported('Record selector applied to something other than the policy')
            return hs.Value(term, kind)
        return hs.Function(1, apply)
    progress, lead_days = hs.Value(in_progress, 'Bool'), hs.Value(lead, 'Int')
    scope = {'policy': policy, 'inProgress': progress, 'leadDays': lead_days,
             'dcpFullRefundMinDays': selector(full_days, 'Int'),
             'dcpPartialRefundMinDays': selector(partial_days, 'Int'),
             'dcpPartialRetainedBps': selector(partial_bps, 'Int'),
             'dcpBalanceRefundedInFull': selector(balance_full, 'Bool')}

    def condition(expression, names):
        value = hs.lower(expression, names)
        if value.kind != 'Bool':
            raise hs.Unsupported('Guard is not Boolean: ' + expression)
        return value.term

    def verdict(result):
        if result == 'Right policy':
            return z3.BoolVal(True)
        if re.fullmatch(r'Left "[^"]*"', result):
            return z3.BoolVal(False)
        raise hs.Unsupported('Unsupported validator result: ' + result)
    validator = hs.guards(hs.definition(source, 'validateDomoCancellationPolicy', ['policy']))
    accepted = first_match([(condition(g, scope), r) for g, r in validator], verdict)

    def basis_points(result):
        value = hs.lower(result, scope)
        if value.kind not in ('Int', 'literal'):
            raise hs.Unsupported('Retention must be an Int: ' + result)
        return value.term
    ladder = hs.guards(hs.definition(source, 'depositRetainedBasisPoints', ['policy', 'inProgress', 'leadDays']))
    retained_bps = first_match([(condition(g, scope), r) for g, r in ladder], basis_points)

    def retention(first, second, third):
        if first is not policy or second is not progress or third is not lead_days:
            raise hs.Unsupported('depositRetainedBasisPoints called with other arguments')
        return hs.Value(retained_bps, 'Int')
    body = hs.definition(source, 'domoCancellationRefund',
                         ['policy', 'canceller', 'inProgress', 'leadDays', 'depositMinor', 'balanceMinor'])
    match = REFUND.fullmatch(body)
    if not match:
        raise hs.Unsupported('Unsupported domoCancellationRefund shape')
    by_tdf_text, bps_text, retained_text, deposit_text, balance_text, result_text, deposit_where, balance_where = match.groups()
    scope = {**scope, 'depositMinor': hs.Value(deposit_in, 'Int64'), 'balanceMinor': hs.Value(balance_in, 'Int64'),
             'depositRetainedBasisPoints': hs.Function(3, retention), 'fromInteger': hs.from_integer('Int64')}
    for name, expression, kind in (('deposit', deposit_where, 'Int64'), ('balance', balance_where, 'Int64')):
        value = hs.lower(expression, scope)
        if value.kind != kind:
            raise hs.Unsupported(name + ' must be ' + kind)
        scope[name] = value
    tdf = hs.lower(by_tdf_text, scope)
    for name, expression in (('retainedBps', bps_text), ('retained', retained_text),
                             ('refundedDeposit', deposit_text), ('refundedBalance', balance_text)):
        value = hs.lower(expression, scope)
        if value.kind == 'literal':
            value = hs.Value(value.term, 'Integer')
        if value.kind != 'Integer':
            raise hs.Unsupported(name + ' must be an Integer')
        scope[name] = value
    customer = hs.lower(result_text, scope)
    if tdf.kind != 'Int64' or customer.kind != 'Int64':
        raise hs.Unsupported('Both refunds must be Int64')
    variables = (full_days, partial_days, partial_bps, lead, deposit_in, balance_in)
    return {'full_days': full_days, 'partial_days': partial_days, 'partial_bps': partial_bps, 'lead': lead,
            'deposit': deposit_in, 'balance': balance_in, 'balance_full': balance_full, 'by_tdf': by_tdf,
            'in_progress': in_progress, 'accepted': accepted, 'retained_bps': retained_bps,
            'refund': z3.If(by_tdf, tdf.term, customer.term),
            'domain': z3.And(*[z3.And(v >= LOW, v <= HIGH) for v in variables])}


def obligations(t):
    """Negations of the claims. The right-hand sides restate PAY-DOMO-CANCEL-001, not the source."""
    import z3
    valid = z3.And(t['partial_days'] >= 0, t['full_days'] > t['partial_days'],
                   t['partial_bps'] >= 0, t['partial_bps'] <= 10000)
    deposit = z3.If(t['deposit'] > 0, t['deposit'], 0)
    balance = z3.If(t['balance'] > 0, t['balance'], 0)
    rate = z3.If(t['in_progress'], 10000,
                 z3.If(t['lead'] >= t['full_days'], 0,
                       z3.If(t['lead'] >= t['partial_days'], t['partial_bps'], 10000)))
    kept = (deposit * rate + 5000) / 10000  # half up, over the mathematical integers
    expected = z3.If(t['by_tdf'], deposit + balance,
                     deposit - kept + z3.If(t['balance_full'], balance, 0))
    representable = deposit + balance <= HIGH
    scope = z3.And(t['domain'], valid, representable)
    return {
        'policy-validation': z3.And(t['domain'], z3.Xor(t['accepted'], valid)),
        'retention-rate': z3.And(t['domain'], t['retained_bps'] != rate),
        'refund-exact': z3.And(scope, t['refund'] != expected),
        'refund-within-collected': z3.And(scope, z3.Not(z3.And(t['refund'] >= 0, t['refund'] <= deposit + balance))),
        'balance-refunded': z3.And(scope, z3.Not(t['by_tdf']), t['balance_full'], t['refund'] < balance),
    }, {'valid': valid, 'deposit': deposit, 'balance': balance, 'rate': rate, 'representable': representable}


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    claims, spec = obligations(t)
    for name, formula in claims.items():
        yield name, formula, 'unsat'
    scope = z3.And(t['domain'], spec['valid'])
    yield 'witness-partial-window', z3.And(scope, spec['representable'], z3.Not(t['by_tdf']), t['balance_full'],
                                           spec['rate'] == t['partial_bps'], t['refund'] > spec['balance'],
                                           t['refund'] < spec['deposit'] + spec['balance']), 'sat'
    yield 'witness-tdf-refunds-all', z3.And(scope, spec['representable'], t['by_tdf'], spec['deposit'] > 0,
                                            spec['balance'] > 0, t['refund'] == spec['deposit'] + spec['balance']), 'sat'
    # Boundary of the contract: a collected total above the Int64 maximum wraps.
    yield 'witness-unrepresentable-total-wraps', z3.And(scope, z3.Not(spec['representable']), t['by_tdf'],
                                                        t['refund'] < 0), 'sat'
    mutations = (
        ('round-down', '+ 5000) `div` 10000', '+ 4999) `div` 10000', 'refund-exact'),
        ('full-refund-threshold-exclusive', '| leadDays >= dcpFullRefundMinDays policy = 0',
         '| leadDays > dcpFullRefundMinDays policy = 0', 'retention-rate'),
        ('negative-deposit-kept', 'deposit = max 0 depositMinor', 'deposit = depositMinor', 'refund-within-collected'),
        ('balance-withheld', 'then toInteger balance else 0', 'then 0 else toInteger balance', 'balance-refunded'),
        ('validator-admits-10001', 'dcpPartialRetainedBps policy > 10000 =', 'dcpPartialRetainedBps policy > 10001 =', 'policy-validation'),
    )
    for name, old, new, claim in mutations:
        # assessDomoCancellation repeats the deposit clamp after the refund function;
        # every other mutated fragment must be unique.
        expected = 2 if name == 'negative-deposit-kept' else 1
        if source.count(old) != expected:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new, 1)))[0][claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'NIA', problems))
