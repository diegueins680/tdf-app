#!/usr/bin/env python3
"""Source-derived contract of allowedAgreementTransition in TDF.Directory.Policy.

Both states range over the 8 constructors of AgreementStatus, read from the
source together with the written-out set of moves. An unrecognized shape fails
closed. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/agreement-transition-function.json'
SCRIPT = 'scripts/verify-agreement-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('move-reversed',
     '(AgreementPendingDeposit, AgreementConfirmed)',
     '(AgreementConfirmed, AgreementPendingDeposit)', 'listed-moves'),
    ('final-state-left',
     '(AgreementPendingDeposit, AgreementCancelled)',
     '(AgreementCompleted, AgreementCancelled)', 'final-states-stay'),
    ('same-state-refused',
     'allowedAgreementTransition fromStatus toStatus =\n  fromStatus == toStatus || ',
     'allowedAgreementTransition fromStatus toStatus =\n  ', 'same-state-allowed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'AgreementStatus'), m.variable('toStatus', 'AgreementStatus')
    allowed = m.call('allowedAgreementTransition', source, target).term
    a, b, state = source.term, target.term, m.constructor
    moves = (('AgreementPendingDeposit', 'AgreementConfirmed'),
             ('AgreementPendingDeposit', 'AgreementCancelled'),
             ('AgreementPendingDeposit', 'AgreementExpired'),
             ('AgreementConfirmed', 'AgreementInProgress'),
             ('AgreementConfirmed', 'AgreementBalanceDue'),
             ('AgreementConfirmed', 'AgreementCompleted'),
             ('AgreementConfirmed', 'AgreementCancelled'),
             ('AgreementConfirmed', 'AgreementDisputed'),
             ('AgreementInProgress', 'AgreementBalanceDue'),
             ('AgreementInProgress', 'AgreementCompleted'),
             ('AgreementInProgress', 'AgreementCancelled'),
             ('AgreementInProgress', 'AgreementDisputed'),
             ('AgreementBalanceDue', 'AgreementCompleted'),
             ('AgreementBalanceDue', 'AgreementDisputed'),
             ('AgreementDisputed', 'AgreementCompleted'),
             ('AgreementDisputed', 'AgreementCancelled'),)
    listed = z3.Or(a == b, *[z3.And(a == state(one), b == state(other)) for one, other in moves])
    final = z3.Or(*[a == state(name) for name in ('AgreementCompleted', 'AgreementCancelled', 'AgreementExpired')])
    claims = {
        'listed-moves': allowed != listed,
        'final-states-stay': z3.And(final, a != b, allowed),
        'same-state-allowed': z3.And(a == b, z3.Not(allowed)),
    }
    witnesses = {
        'listed-move-allowed': z3.And(a == state('AgreementPendingDeposit'), b == state('AgreementConfirmed'), allowed),
        'reverse-move-refused': z3.And(a == state('AgreementConfirmed'), b == state('AgreementPendingDeposit'), z3.Not(allowed)),
        'final-state-kept': z3.And(a == state('AgreementCompleted'), b == state('AgreementPendingDeposit'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
