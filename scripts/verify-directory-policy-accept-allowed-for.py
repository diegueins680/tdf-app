#!/usr/bin/env python3
"""Source-derived contract of acceptAllowedFor in TDF.Directory.Policy.

The inputs are, in order: a constructor of ApplicationStatus; a constructor of
NegotiationActor. The constructors are read from the declarations in the same
module. An unrecognized shape fails closed. What callers do with the outcome
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/directory-policy-accept-allowed-for-function.json'
SCRIPT = 'scripts/verify-directory-policy-accept-allowed-for.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('application-viewed-for-application-submitted',
     'acceptAllowedFor status ActorAuthor =\n  status `elem` [ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ApplicationCounteredByApplicant]\nacceptAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor',
     'acceptAllowedFor status ActorAuthor =\n  status `elem` [ApplicationViewed, ApplicationViewed, ApplicationShortlisted, ApplicationCounteredByApplicant]\nacceptAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor', 'outcome-2'),
    ('application-submitted-for-application-countered-by-author',
     'acceptAllowedFor status ActorAuthor =\n  status `elem` [ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ApplicationCounteredByApplicant]\nacceptAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor',
     'acceptAllowedFor status ActorAuthor =\n  status `elem` [ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ApplicationCounteredByApplicant]\nacceptAllowedFor status ActorApplicant = status == ApplicationSubmitted', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'ApplicationStatus')
    p2 = m.variable('p2', 'NegotiationActor')
    found = m.call('acceptAllowedFor', p1, p2)
    accepted, payload = z3.BoolVal(True), found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    claims = {
        'outcome-1': z3.And(z3.Or(z3.And(z3.Or(p1.term == m.constructor('ApplicationCounteredByAuthor'), p1.term == m.constructor('ApplicationAccepted'), p1.term == m.constructor('ApplicationRejected'), p1.term == m.constructor('ApplicationWithdrawn'), p1.term == m.constructor('ApplicationExpired'), p1.term == m.constructor('ApplicationConversationOpen'), p1.term == m.constructor('ApplicationConverted')), p2.term == m.constructor('ActorAuthor')), z3.And(z3.Or(p1.term == m.constructor('ApplicationSubmitted'), p1.term == m.constructor('ApplicationViewed'), p1.term == m.constructor('ApplicationShortlisted'), p1.term == m.constructor('ApplicationCounteredByApplicant'), p1.term == m.constructor('ApplicationAccepted'), p1.term == m.constructor('ApplicationRejected'), p1.term == m.constructor('ApplicationWithdrawn'), p1.term == m.constructor('ApplicationExpired'), p1.term == m.constructor('ApplicationConversationOpen'), p1.term == m.constructor('ApplicationConverted')), p2.term == m.constructor('ActorApplicant'))), z3.Not(z3.And(accepted, z3.Not(payload)))),
        'outcome-2': z3.And(z3.Or(z3.And(p1.term == m.constructor('ApplicationCounteredByAuthor'), p2.term == m.constructor('ActorApplicant')), z3.And(z3.Or(p1.term == m.constructor('ApplicationSubmitted'), p1.term == m.constructor('ApplicationViewed'), p1.term == m.constructor('ApplicationShortlisted'), p1.term == m.constructor('ApplicationCounteredByApplicant')), p2.term == m.constructor('ActorAuthor'))), z3.Not(z3.And(accepted, payload))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term == m.constructor('ApplicationSubmitted'), p2.term == m.constructor('ActorApplicant')), z3.And(accepted, z3.Not(payload))),
        'outcome-2': z3.And(z3.And(p1.term == m.constructor('ApplicationSubmitted'), p2.term == m.constructor('ActorAuthor')), z3.And(accepted, payload)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
