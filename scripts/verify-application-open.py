#!/usr/bin/env python3
"""Source-derived contract of applicationIsOpen and openApplicationStatuses in TDF.Directory.Policy.

The status ranges over the eleven constructors of ApplicationStatus, read from
the source with the written-out set openApplicationStatuses. An unrecognized
shape fails closed. What the callers do with an open application are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/application-open-function.json'
SCRIPT = 'scripts/verify-application-open.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('counter-by-applicant-closed',
     ', ApplicationCounteredByAuthor, ApplicationCounteredByApplicant ]',
     ', ApplicationCounteredByAuthor ]', 'open-states'),
    ('accepted-open',
     '[ ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted\n',
     '[ ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ApplicationAccepted\n', 'decided-states-not-open'),
    ('twelfth-state',
     '  | ApplicationExpired | ApplicationConversationOpen | ApplicationConverted\n',
     '  | ApplicationExpired | ApplicationConversationOpen | ApplicationConverted | ApplicationArchived\n', 'every-state-decided'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('openApplicationStatuses')
    status = m.variable('status', 'ApplicationStatus')
    is_open, s = m.call('applicationIsOpen', status).term, status.term
    among = lambda names: z3.Or(*[s == m.constructor('Application' + name) for name in names])
    open_states = among(('Submitted', 'Viewed', 'Shortlisted', 'CounteredByAuthor', 'CounteredByApplicant'))
    closed_states = among(('Accepted', 'Rejected', 'Withdrawn', 'Expired', 'ConversationOpen', 'Converted'))
    claims = {
        'open-states': is_open != open_states,
        'decided-states-not-open': z3.And(closed_states, is_open),
        'every-state-decided': z3.Not(z3.Or(open_states, closed_states)),
    }
    witnesses = {
        'submitted-open': z3.And(s == m.constructor('ApplicationSubmitted'), is_open),
        'countered-open': z3.And(s == m.constructor('ApplicationCounteredByApplicant'), is_open),
        'accepted-not-open': z3.And(s == m.constructor('ApplicationAccepted'), z3.Not(is_open)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
