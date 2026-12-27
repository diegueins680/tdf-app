#!/usr/bin/env python3
"""Source-derived contract of allowedInvitationTransition in TDF.Directory.Policy.

Both states range over the 8 constructors of InvitationStatus, read from the
source together with the written-out set of moves. An unrecognized shape fails
closed. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/invitation-transition-function.json'
SCRIPT = 'scripts/verify-invitation-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('move-reversed',
     '(InvitationPending, InvitationAccepted)',
     '(InvitationAccepted, InvitationPending)', 'listed-moves'),
    ('final-state-left',
     '(InvitationPending, InvitationDeclined)',
     '(InvitationWithdrawn, InvitationDeclined)', 'final-states-stay'),
    ('same-state-refused',
     'allowedInvitationTransition fromStatus toStatus =\n  fromStatus == toStatus || ',
     'allowedInvitationTransition fromStatus toStatus =\n  ', 'same-state-allowed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'InvitationStatus'), m.variable('toStatus', 'InvitationStatus')
    allowed = m.call('allowedInvitationTransition', source, target).term
    a, b, state = source.term, target.term, m.constructor
    moves = (('InvitationPending', 'InvitationAccepted'),
             ('InvitationPending', 'InvitationDeclined'),
             ('InvitationPending', 'InvitationWithdrawn'),
             ('InvitationPending', 'InvitationBlocked'),
             ('InvitationPending', 'InvitationExpired'),
             ('InvitationAccepted', 'InvitationWithdrawn'),
             ('InvitationAccepted', 'InvitationBlocked'),
             ('InvitationAccepted', 'InvitationConversationOpen'),
             ('InvitationAccepted', 'InvitationConverted'),
             ('InvitationConversationOpen', 'InvitationWithdrawn'),
             ('InvitationConversationOpen', 'InvitationBlocked'),
             ('InvitationConversationOpen', 'InvitationConverted'),)
    listed = z3.Or(a == b, *[z3.And(a == state(one), b == state(other)) for one, other in moves])
    final = z3.Or(*[a == state(name) for name in ('InvitationDeclined', 'InvitationWithdrawn', 'InvitationBlocked', 'InvitationConverted', 'InvitationExpired')])
    claims = {
        'listed-moves': allowed != listed,
        'final-states-stay': z3.And(final, a != b, allowed),
        'same-state-allowed': z3.And(a == b, z3.Not(allowed)),
    }
    witnesses = {
        'listed-move-allowed': z3.And(a == state('InvitationPending'), b == state('InvitationAccepted'), allowed),
        'reverse-move-refused': z3.And(a == state('InvitationAccepted'), b == state('InvitationPending'), z3.Not(allowed)),
        'final-state-kept': z3.And(a == state('InvitationDeclined'), b == state('InvitationPending'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
