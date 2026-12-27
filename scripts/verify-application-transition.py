#!/usr/bin/env python3
"""Source-derived contract of allowedApplicationTransition in TDF.Directory.Policy.

Both states range over the 11 constructors of ApplicationStatus, read from the
source together with the written-out set of moves. An unrecognized shape fails
closed. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/application-transition-function.json'
SCRIPT = 'scripts/verify-application-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('move-reversed',
     '(ApplicationSubmitted, ApplicationViewed)',
     '(ApplicationViewed, ApplicationSubmitted)', 'listed-moves'),
    ('final-state-left',
     '(ApplicationSubmitted, ApplicationShortlisted)',
     '(ApplicationRejected, ApplicationShortlisted)', 'final-states-stay'),
    ('same-state-refused',
     'allowedApplicationTransition fromStatus toStatus =\n  fromStatus == toStatus || ',
     'allowedApplicationTransition fromStatus toStatus =\n  ', 'same-state-allowed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'ApplicationStatus'), m.variable('toStatus', 'ApplicationStatus')
    allowed = m.call('allowedApplicationTransition', source, target).term
    a, b, state = source.term, target.term, m.constructor
    moves = (('ApplicationSubmitted', 'ApplicationViewed'),
             ('ApplicationSubmitted', 'ApplicationShortlisted'),
             ('ApplicationSubmitted', 'ApplicationCounteredByAuthor'),
             ('ApplicationSubmitted', 'ApplicationAccepted'),
             ('ApplicationSubmitted', 'ApplicationRejected'),
             ('ApplicationSubmitted', 'ApplicationWithdrawn'),
             ('ApplicationSubmitted', 'ApplicationExpired'),
             ('ApplicationViewed', 'ApplicationShortlisted'),
             ('ApplicationViewed', 'ApplicationCounteredByAuthor'),
             ('ApplicationViewed', 'ApplicationAccepted'),
             ('ApplicationViewed', 'ApplicationRejected'),
             ('ApplicationViewed', 'ApplicationWithdrawn'),
             ('ApplicationViewed', 'ApplicationExpired'),
             ('ApplicationShortlisted', 'ApplicationCounteredByAuthor'),
             ('ApplicationShortlisted', 'ApplicationAccepted'),
             ('ApplicationShortlisted', 'ApplicationRejected'),
             ('ApplicationShortlisted', 'ApplicationWithdrawn'),
             ('ApplicationShortlisted', 'ApplicationExpired'),
             ('ApplicationCounteredByAuthor', 'ApplicationCounteredByApplicant'),
             ('ApplicationCounteredByAuthor', 'ApplicationAccepted'),
             ('ApplicationCounteredByAuthor', 'ApplicationRejected'),
             ('ApplicationCounteredByAuthor', 'ApplicationWithdrawn'),
             ('ApplicationCounteredByAuthor', 'ApplicationExpired'),
             ('ApplicationCounteredByApplicant', 'ApplicationCounteredByAuthor'),
             ('ApplicationCounteredByApplicant', 'ApplicationAccepted'),
             ('ApplicationCounteredByApplicant', 'ApplicationRejected'),
             ('ApplicationCounteredByApplicant', 'ApplicationWithdrawn'),
             ('ApplicationCounteredByApplicant', 'ApplicationExpired'),
             ('ApplicationAccepted', 'ApplicationWithdrawn'),
             ('ApplicationAccepted', 'ApplicationConversationOpen'),
             ('ApplicationAccepted', 'ApplicationConverted'),
             ('ApplicationConversationOpen', 'ApplicationWithdrawn'),
             ('ApplicationConversationOpen', 'ApplicationConverted'),)
    listed = z3.Or(a == b, *[z3.And(a == state(one), b == state(other)) for one, other in moves])
    final = z3.Or(*[a == state(name) for name in ('ApplicationRejected', 'ApplicationWithdrawn', 'ApplicationExpired', 'ApplicationConverted')])
    claims = {
        'listed-moves': allowed != listed,
        'final-states-stay': z3.And(final, a != b, allowed),
        'same-state-allowed': z3.And(a == b, z3.Not(allowed)),
    }
    witnesses = {
        'listed-move-allowed': z3.And(a == state('ApplicationSubmitted'), b == state('ApplicationViewed'), allowed),
        'reverse-move-refused': z3.And(a == state('ApplicationViewed'), b == state('ApplicationSubmitted'), z3.Not(allowed)),
        'final-state-kept': z3.And(a == state('ApplicationRejected'), b == state('ApplicationSubmitted'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
