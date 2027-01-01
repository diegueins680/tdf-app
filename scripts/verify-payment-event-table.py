#!/usr/bin/env python3
"""Source-derived contract of applyPaymentEvent in TDF.Commerce.StateMachine.

The state ranges over the 13 constructors of PaymentState and the event over
the 10 constructors of PaymentEvent, both read from the source. The case
expression of applyPaymentEvent is read alternative by alternative, the first
that matches deciding as in Haskell: an alternative names one state and one
event, or one event and a written list of states, and gives either the same
lifecycle with only its state replaced or one of the four amount functions
applied to the lifecycle and the amount of the event. Any other shape stops the
suite, as does a table that does not end in the refusing fallback or that
anything but transitionPayment calls. An unrecognized shape fails closed. The
amount functions themselves (proved by their own contracts), the guards of
transitionPayment, the stored payment intent, its history rows and the
verification of the provider event that leads to a call are outside this
contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/payment-event-table-function.json'
SCRIPT = 'scripts/verify-payment-event-table.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/StateMachine.hs'
MUTATIONS = (
    ('refund-of-a-voided-payment',
     '  (PaymentCaptured, PaymentRefundVerified amount) -> refund lifecycle amount',
     '  (PaymentVoided, PaymentRefundVerified amount) -> refund lifecycle amount', 'refund-only-of-captured-money'),
    ('refunded-payment-disputed',
     '| state `elem` [PaymentCaptured, PaymentPartiallyRefunded] ->',
     '| state `elem` [PaymentCaptured, PaymentPartiallyRefunded, PaymentRefunded] ->', 'final-states-take-no-event'),
    ('capture-after-failure',
     '  (PaymentAuthorized, PaymentCaptureVerified amount) ->',
     '  (PaymentFailed, PaymentCaptureVerified amount) ->', 'capture-only-before-completion'),
    ('chargeback-without-dispute',
     '  (PaymentDisputed, PaymentChargebackObserved) ->',
     '  (PaymentCaptured, PaymentChargebackObserved) ->', 'chargeback-only-after-a-dispute'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = m.text
    m.kind('PaymentState')
    states = m.types['PaymentState']
    # The events: constructors with no field or with one Int64, in declaration order.
    declared = re.findall(r'(?m)^data PaymentEvent\n((?:  [=|] [A-Z]\w*(?: Int64)?\n)+)  deriving \(Eq, Show\)$', text)
    if len(declared) != 1 or len(re.findall(r'(?m)^(?:data|newtype|type) PaymentEvent\b', text)) != 1:
        raise hs.Unsupported('Expected one declaration of PaymentEvent, each constructor with no field or one Int64')
    events = [(name, bool(amount)) for name, amount in re.findall(r'  [=|] (\w+)( Int64)?\n', declared[0])]
    if len({name for name, _ in events}) != len(events) or {name for name, _ in events} & set(states):
        raise hs.Unsupported('Repeated constructor of PaymentEvent')
    carries = dict(events)
    # The table is reached only through transitionPayment, and the fallback always refuses.
    header = text.split(') where', 1)[0]
    if 'applyPaymentEvent' in header or len(re.findall(r'\bapplyPaymentEvent\b', text)) != 3 \
            or len(re.findall(r'(?m)^  \| otherwise = applyPaymentEvent lifecycle event$', text)) != 1:
        raise hs.Unsupported('applyPaymentEvent must be private and called once, by transitionPayment')
    # The whole fallback, to the next declaration, is the refusal written here and nothing more.
    fallback = re.findall(r'(?m)^invalidPaymentTransition lifecycle event =\n((?:(?:[ \t][^\n]*)?\n)*)', text)
    REFUSAL = ('Left ( "Invalid payment transition from " <> T.pack (show (paymentState lifecycle)) '
               '<> " using " <> T.pack (show event) )')
    if len(fallback) != 1 or ' '.join(fallback[0].split()) != REFUSAL or len(re.findall(r'(?m)^invalidPaymentTransition\b', text)) != 2:
        raise hs.Unsupported('invalidPaymentTransition must be one definition that refuses')
    # The whole table, through blank lines to the next declaration: a line continuing the
    # last alternative after a blank line is read with it and refused there.
    found = re.findall(r'(?m)^applyPaymentEvent lifecycle event = case \(paymentState lifecycle, event\) of\n((?:(?:[ \t][^\n]*)?\n)*)', text)
    if len(found) != 1 or len(re.findall(r'(?m)^applyPaymentEvent\b', text)) != 2:
        raise hs.Unsupported('Expected one definition of applyPaymentEvent as a case on the state and the event')
    alternatives = [' '.join(part.split()) for part in re.split(r'(?m)^  (?=\S)', found[0]) if part.strip()]
    calls = ('authorize', 'capture', 'voidAuthorization', 'refund')
    for name in calls:
        if len(re.findall(r'(?m)^' + name + r' :: PaymentLifecycle -> Int64 -> Either Text PaymentLifecycle$', text)) != 1:
            raise hs.Unsupported('Expected one amount function ' + name)

    def result(written, with_amount):
        moved = re.fullmatch(r'Right lifecycle \{ paymentState = (\w+) \}', written)
        if moved and moved.group(1) in states:
            return 'to ' + moved.group(1)
        called = re.fullmatch(r'(\w+) lifecycle amount', written)
        if called and called.group(1) in calls and with_amount:
            return 'call ' + called.group(1)
        raise hs.Unsupported('Unsupported result of an alternative: ' + written)

    rows, closed = [], False
    for alternative in alternatives:
        if closed:
            raise hs.Unsupported('An alternative after the fallback')
        exact = re.fullmatch(r'\((\w+), (\w+)( amount)?\) -> (.+)', alternative)
        listed = re.fullmatch(r'\(state, (\w+)\) \| state `elem` \[(\w+(?:, \w+)*)\] -> (.+)', alternative)
        if alternative == '_ -> invalidPaymentTransition lifecycle event':
            closed = True
        elif exact and exact.group(1) in states and exact.group(2) in carries \
                and bool(exact.group(3)) == carries[exact.group(2)]:
            rows.append(({exact.group(1)}, exact.group(2), result(exact.group(4), bool(exact.group(3)))))
        elif listed and listed.group(1) in carries and not carries[listed.group(1)] \
                and set(listed.group(2).split(', ')) <= set(states):
            rows.append((set(listed.group(2).split(', ')), listed.group(1), result(listed.group(3), False)))
        else:
            raise hs.Unsupported('Unsupported alternative: ' + alternative)
    if not closed:
        raise hs.Unsupported('The table must end in the fallback that refuses')

    # What the table does with a state and an event: the first alternative that matches.
    outcomes = ['refuse'] + ['to ' + name for name in states] + ['call ' + name for name in calls]
    code = {name: z3.IntVal(position) for position, name in enumerate(outcomes)}
    state, event = m.variable('state', 'PaymentState').term, z3.Int('event')
    m.constraints += [event >= 0, event < len(events)]
    at = lambda name: state == m.constructor(name)
    on = lambda name: event == [each for each, _ in events].index(name)
    action = code['refuse']
    for among, name, outcome in reversed(rows):
        action = z3.If(z3.And(on(name), z3.Or(*[at(each) for each in sorted(among)])), code[outcome], action)
    does = lambda outcome: action == code[outcome]
    among = lambda *names: z3.Or(*[at(name) for name in names])
    early = ('PaymentRequiresMethod', 'PaymentRequiresCustomerAction', 'PaymentProcessing')
    expected = {'PaymentCustomerActionRequired': {'PaymentRequiresMethod': 'to PaymentRequiresCustomerAction'}, 'PaymentProcessingObserved': {'PaymentRequiresMethod': 'to PaymentProcessing', 'PaymentRequiresCustomerAction': 'to PaymentProcessing'}, 'PaymentAuthorizationVerified': {'PaymentRequiresMethod': 'call authorize', 'PaymentRequiresCustomerAction': 'call authorize', 'PaymentProcessing': 'call authorize'}, 'PaymentCaptureVerified': {'PaymentRequiresMethod': 'call capture', 'PaymentRequiresCustomerAction': 'call capture', 'PaymentProcessing': 'call capture', 'PaymentAuthorized': 'call capture', 'PaymentPartiallyCaptured': 'call capture'}, 'PaymentVoidVerified': {'PaymentAuthorized': 'call voidAuthorization', 'PaymentPartiallyCaptured': 'call voidAuthorization'}, 'PaymentFailureConfirmed': {'PaymentRequiresMethod': 'to PaymentFailed', 'PaymentRequiresCustomerAction': 'to PaymentFailed', 'PaymentProcessing': 'to PaymentFailed'}, 'PaymentCancellationRequested': {'PaymentRequiresMethod': 'to PaymentCancelled', 'PaymentRequiresCustomerAction': 'to PaymentCancelled', 'PaymentProcessing': 'to PaymentCancelled', 'PaymentFailed': 'to PaymentCancelled'}, 'PaymentRefundVerified': {'PaymentCaptured': 'call refund', 'PaymentPartiallyRefunded': 'call refund'}, 'PaymentDisputeObserved': {'PaymentCaptured': 'to PaymentDisputed', 'PaymentPartiallyRefunded': 'to PaymentDisputed'}, 'PaymentChargebackObserved': {'PaymentDisputed': 'to PaymentChargeback'}}
    wanted = code['refuse']
    for name, steps in expected.items():
        for origin, outcome in steps.items():
            wanted = z3.If(z3.And(on(name), at(origin)), code[outcome], wanted)
    claims = {
        'event-table': action != wanted,
        'final-states-take-no-event': z3.And(
            among('PaymentVoided', 'PaymentCancelled', 'PaymentRefunded', 'PaymentChargeback'), z3.Not(does('refuse'))),
        'refund-only-of-captured-money': z3.And(does('call refund'),
                                                z3.Not(among('PaymentCaptured', 'PaymentPartiallyRefunded'))),
        'capture-only-before-completion': z3.And(does('call capture'), z3.Not(
            among(*early, 'PaymentAuthorized', 'PaymentPartiallyCaptured'))),
        'void-only-of-an-authorization': z3.And(does('call voidAuthorization'),
                                                z3.Not(among('PaymentAuthorized', 'PaymentPartiallyCaptured'))),
        'authorization-only-before-money-moved': z3.And(does('call authorize'), z3.Not(among(*early))),
        'amounts-change-only-in-the-amount-functions': z3.Xor(
            z3.Or(*[does('call ' + name) for name in calls]),
            z3.And(z3.Not(does('refuse')), z3.Or(*[on(name) for name, amount in events if amount]))),
        'chargeback-only-after-a-dispute': z3.And(does('to PaymentChargeback'), z3.Not(at('PaymentDisputed'))),
    }
    witnesses = {
        'capture-of-an-authorization': z3.And(at('PaymentAuthorized'), on('PaymentCaptureVerified'), does('call capture')),
        'refund-of-a-captured-payment': z3.And(at('PaymentCaptured'), on('PaymentRefundVerified'), does('call refund')),
        'refund-of-a-voided-payment-refused': z3.And(at('PaymentVoided'), on('PaymentRefundVerified'), does('refuse')),
        'failed-payment-cancelled': z3.And(at('PaymentFailed'), on('PaymentCancellationRequested'),
                                           does('to PaymentCancelled')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
