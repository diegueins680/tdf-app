#!/usr/bin/env python3
"""Source-derived contract of agreementTransitionAllowedFor and allowedAgreementTransition in TDF.Directory.Policy.

The party ranges over the three constructors of AgreementParty and both states
over the eight of AgreementStatus, read from the source; the case expression is
read with its wildcard alternatives in order, and allowedAgreementTransition is
read from its own definition. An unrecognized shape fails closed. The moves the
system makes by itself, the handlers and the payments tied to a move are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/agreement-party-transition-function.json'
SCRIPT = 'scripts/verify-agreement-party-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('buyer-starts-work',
     '(PartyProvider, AgreementConfirmed, AgreementInProgress) -> True',
     '(PartyBuyer, AgreementConfirmed, AgreementInProgress) -> True', 'provider-starts-buyer-completes'),
    ('administrator-acts-anywhere',
     '(PartyAdmin, _, _) -> False',
     '(PartyAdmin, _, _) -> True', 'administrator-only-resolves-disputes'),
    ('balance-dispute-refused',
     '(_, AgreementBalanceDue, AgreementDisputed) -> True',
     '(_, AgreementBalanceDue, AgreementDisputed) -> False', 'party-moves'),
    ('agreement-moves-not-checked',
     '  fromStatus /= toStatus && allowedAgreementTransition fromStatus toStatus && case (party, fromStatus, toStatus) of',
     '  fromStatus /= toStatus && case (party, fromStatus, toStatus) of', 'within-agreement-moves'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('allowedAgreementTransition')
    party, source, target = m.variable('party', 'AgreementParty'), m.variable('fromStatus', 'AgreementStatus'), m.variable('toStatus', 'AgreementStatus')
    allowed = m.call('agreementTransitionAllowedFor', party, source, target).term
    within = m.call('allowedAgreementTransition', source, target).term
    p, a, b = party.term, source.term, target.term
    who, state = (lambda name: m.constructor('Party' + name)), (lambda name: m.constructor('Agreement' + name))
    common = (('PendingDeposit', 'Cancelled'), ('Confirmed', 'Cancelled'), ('Confirmed', 'Disputed'),
              ('InProgress', 'Cancelled'), ('InProgress', 'Disputed'), ('BalanceDue', 'Disputed'))
    moves = {'Buyer': common + (('Confirmed', 'Completed'), ('InProgress', 'Completed')),
             'Provider': common + (('Confirmed', 'InProgress'),),
             'Admin': (('Disputed', 'Completed'), ('Disputed', 'Cancelled'))}
    listed = z3.Or(*[z3.And(p == who(name), a == state(one), b == state(other))
                     for name, pairs in moves.items() for one, other in pairs])
    claims = {
        'party-moves': allowed != listed,
        'within-agreement-moves': z3.And(allowed, z3.Not(z3.And(a != b, within))),
        'administrator-only-resolves-disputes': z3.And(allowed, (p == who('Admin')) != (a == state('Disputed'))),
        'provider-starts-buyer-completes': z3.And(allowed, z3.Or(
            z3.And(b == state('InProgress'), p != who('Provider')),
            z3.And(b == state('Completed'), a != state('Disputed'), p != who('Buyer')))),
    }
    witnesses = {
        'provider-starts-work': z3.And(p == who('Provider'), a == state('Confirmed'), b == state('InProgress'), allowed),
        'buyer-completes': z3.And(p == who('Buyer'), a == state('InProgress'), b == state('Completed'), allowed),
        'administrator-resolves-dispute': z3.And(p == who('Admin'), a == state('Disputed'), b == state('Completed'), allowed),
        'buyer-cannot-start-work': z3.And(p == who('Buyer'), a == state('Confirmed'), b == state('InProgress'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
