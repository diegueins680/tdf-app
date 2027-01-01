#!/usr/bin/env python3
"""Source-derived contract of authorize and voidAuthorization in TDF.Commerce.StateMachine.

The guards of transitionPayment and the bodies of authorize and voidAuthorization
are read from the pinned source and lowered with scripts/lib/haskell_expr.py; an
unrecognized shape fails closed. Every amount ranges over the whole signed 64-bit
domain. capture and refund belong to scripts/verify-payment-arithmetic.py; the
event dispatch table (applyPaymentEvent) is not read.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/payment-authorization-function.json'
SCRIPT = 'scripts/verify-payment-authorization.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/StateMachine.hs'
LOW, HIGH = -2**63, 2**63 - 1
FIELDS = ('paymentAmountMinor', 'paymentAuthorizedMinor', 'paymentCapturedMinor', 'paymentRefundedMinor')
RECORD = (r'data PaymentLifecycle = PaymentLifecycle\s*\{ paymentState\s+:: PaymentState\s*'
          + ''.join(r', %s\s+:: Int64\s*' % field for field in FIELDS) + r'\} deriving \(Eq, Show\)')
NEGATIVE = re.compile(r'any \(< 0\) \[ ((?:payment\w+Minor lifecycle(?: , )?)+) \]')
AUTHORIZE = re.compile(r'Right lifecycle \{ paymentState = (\w+) , paymentAuthorizedMinor = (.+) \}')
VOID = re.compile(r'Right lifecycle \{ paymentState = if (.+?) then (\w+) else (\w+) , '
                  r'paymentAuthorizedMinor = (.+) \} where remainingAuthorization = (.+)')


def rejections(text):
    """Guards of `| guard = Left "..."` alternatives."""
    if not text.startswith('| '):
        raise hs.Unsupported('Expected guarded alternatives')
    guards = []
    for alternative in text[2:].split(' | '):
        match = re.fullmatch(r'(.+) = Left "[^"]*"', alternative)
        if not match or ' = ' in match.group(1):
            raise hs.Unsupported('Unsupported rejecting alternative: ' + alternative)
        guards.append(match.group(1))
    return guards


def split(body):
    if body.count(' | otherwise = ') != 1:
        raise hs.Unsupported('Expected exactly one otherwise alternative')
    head, tail = body.split(' | otherwise = ')
    return rejections(head), tail


def translate(source):
    import z3
    text = hs.strip_comments(source)
    states = re.findall(r'data PaymentState\n((?:  [=|] Payment\w+\n)+)  deriving', text)
    header = text.split(') where', 1)[0]
    if (len(re.findall(RECORD, text)) != 1 or len(states) != 1
            or any(name in header for name in ('authorize', 'voidAuthorization', 'applyPaymentEvent'))
            or len(re.findall(r'\bapplyPaymentEvent\b', text)) != 3
            or len(re.findall(r'\bauthorize lifecycle amount\b', text)) != 4
            or len(re.findall(r'\bvoidAuthorization lifecycle amount\b', text)) != 3):
        raise hs.Unsupported('Unsupported lifecycle declarations, exports or call sites')
    index = {name: z3.IntVal(position) for position, name in enumerate(re.findall(r'Payment\w+', states[0]))}
    total, authorized, captured, refunded, amount = z3.Ints(
        'payment_amount authorized captured refunded amount')
    lifecycle = hs.Value(None, 'PaymentLifecycle')

    def selector(term):
        def apply(value):
            if value is not lifecycle:
                raise hs.Unsupported('Record selector applied to something other than the lifecycle')
            return hs.Value(term, 'Int64')
        return hs.Function(1, apply)
    scope = {'lifecycle': lifecycle, 'amount': hs.Value(amount, 'Int64'),
             **{field: selector(term) for field, term in zip(FIELDS, (total, authorized, captured, refunded))}}

    def condition(expression, names):
        value = hs.lower(expression, names)
        if value.kind != 'Bool':
            raise hs.Unsupported('Guard is not Boolean: ' + expression)
        return value.term

    def state(name):
        if name not in index:
            raise hs.Unsupported('Unknown payment state: ' + name)
        return index[name]

    def amount_of(expression, names):
        value = hs.lower(expression, names)
        if value.kind != 'Int64':
            raise hs.Unsupported('Expected an Int64 amount: ' + expression)
        return value

    guards, tail = split(hs.definition(source, 'transitionPayment', ['lifecycle', 'event']))
    if tail != 'applyPaymentEvent lifecycle event':
        raise hs.Unsupported('transitionPayment must end in applyPaymentEvent')
    rejected = []
    for guard in guards:
        negative = NEGATIVE.fullmatch(guard)
        if negative:
            rejected += [condition(item + ' < 0', scope) for item in negative.group(1).split(' , ')]
        else:
            rejected.append(condition(guard, scope))
    valid = z3.Not(z3.Or(*rejected))

    guards, tail = split(hs.definition(source, 'authorize', ['lifecycle', 'amount']))
    match = AUTHORIZE.fullmatch(tail)
    if not match:
        raise hs.Unsupported('Unsupported authorize result')
    authorize = {'accepted': z3.Not(z3.Or(*[condition(guard, scope) for guard in guards])),
                 'state': state(match.group(1)), 'authorized': amount_of(match.group(2), scope).term}

    guards, tail = split(hs.definition(source, 'voidAuthorization', ['lifecycle', 'amount']))
    match = VOID.fullmatch(tail)
    if not match:
        raise hs.Unsupported('Unsupported voidAuthorization result')
    test, accepted_state, rejected_state, new_authorized, remaining = match.groups()
    names = {**scope, 'remainingAuthorization': amount_of(remaining, scope)}
    void = {'accepted': z3.Not(z3.Or(*[condition(guard, names) for guard in guards])),
            'state': z3.If(condition(test, names), state(accepted_state), state(rejected_state)),
            'authorized': amount_of(new_authorized, names).term}
    variables = (total, authorized, captured, refunded, amount)
    return {'total': total, 'authorized': authorized, 'captured': captured, 'refunded': refunded,
            'amount': amount, 'valid': valid, 'authorize': authorize, 'void': void, 'index': index,
            'domain': z3.And(*[z3.And(v >= LOW, v <= HIGH) for v in variables])}


def obligations(t):
    """Negations of the claims. The right-hand sides restate the contract, not the source."""
    import z3
    total, authorized, captured, refunded, amount = (t[k] for k in ('total', 'authorized', 'captured', 'refunded', 'amount'))
    authorize, void, index = t['authorize'], t['void'], t['index']
    consistent = z3.And(total > 0, authorized >= 0, captured >= 0, refunded >= 0,
                        authorized <= total, captured <= total, refunded <= captured)
    releasable = z3.And(amount > 0, amount == authorized - captured)  # exact
    scope = z3.And(t['domain'], t['valid'])
    return {
        'lifecycle-validation': z3.And(t['domain'], z3.Xor(t['valid'], consistent)),
        'authorize-contract': z3.And(t['domain'], z3.Or(
            z3.Xor(authorize['accepted'], z3.And(amount > 0, amount <= total)),
            z3.And(authorize['accepted'], z3.Or(authorize['authorized'] != amount,
                                                authorize['state'] != index['PaymentAuthorized'])))),
        'void-admission': z3.And(scope, z3.Xor(void['accepted'], releasable)),
        'void-release': z3.And(scope, void['accepted'], z3.Not(z3.And(
            void['authorized'] == captured, authorized - void['authorized'] == amount,
            void['state'] == z3.If(captured == 0, index['PaymentVoided'], index['PaymentCaptured'])))),
    }, releasable


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    claims, releasable = obligations(t)
    for name, formula in claims.items():
        yield name, formula, 'unsat'
    scope = z3.And(t['domain'], t['valid'])
    yield 'witness-full-void', z3.And(scope, t['void']['accepted'], t['void']['state'] == t['index']['PaymentVoided']), 'sat'
    yield 'witness-void-after-partial-capture', z3.And(scope, t['void']['accepted'], t['captured'] > 0,
                                                       t['void']['state'] == t['index']['PaymentCaptured']), 'sat'
    yield 'witness-partial-authorization', z3.And(scope, t['authorize']['accepted'], t['amount'] < t['total']), 'sat'
    # Boundary of the contract: without the transitionPayment guards the 64-bit subtraction can wrap.
    yield 'witness-unvalidated-void-wraps', z3.And(t['domain'], z3.Xor(t['void']['accepted'], releasable)), 'sat'
    mutations = (
        ('authorization-below-amount-only', '| amount > paymentAmountMinor lifecycle = Left "Authorization',
         '| amount >= paymentAmountMinor lifecycle = Left "Authorization', 'authorize-contract'),
        ('partial-void', '| amount /= remainingAuthorization =', '| amount > remainingAuthorization =', 'void-admission'),
        ('authorization-kept-after-void', '      , paymentAuthorizedMinor = paymentCapturedMinor lifecycle\n',
         '      , paymentAuthorizedMinor = paymentAuthorizedMinor lifecycle\n', 'void-release'),
        ('void-always-voided', '      { paymentState = if paymentCapturedMinor lifecycle == 0\n',
         '      { paymentState = if paymentCapturedMinor lifecycle >= 0\n', 'void-release'),
        ('authorized-above-amount-accepted', '| paymentAuthorizedMinor lifecycle > paymentAmountMinor lifecycle =',
         '| paymentAuthorizedMinor lifecycle > paymentAmountMinor lifecycle + 1 =', 'lifecycle-validation'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[0][claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
