#!/usr/bin/env python3
"""Source-derived contract of closureRejectionReason and classifiedClosesOffers in TDF.Directory.Policy.

The input is a constructor of ClassifiedStatus. The constructors are read from
the declarations in the same module. classifiedClosesOffers is read from the
same module. An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/directory-policy-closure-rejection-reason-function.json'
SCRIPT = 'scripts/verify-directory-policy-closure-rejection-reason.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('draft-for-filled',
     'closureRejectionReason Filled = Just "slots_filled"\nclosureRejectionReason status\n  | classifiedClosesOffers status = Just "classified_closed"\n  | otherwise = Nothing',
     'closureRejectionReason Draft = Just "slots_filled"\nclosureRejectionReason status\n  | classifiedClosesOffers status = Just "classified_closed"\n  | otherwise = Nothing', 'outcome-1'),
    ('changed-message-c08d',
     'closureRejectionReason Filled = Just "slots_filled"\nclosureRejectionReason status\n  | classifiedClosesOffers status = Just "classified_closed"\n  | otherwise = Nothing',
     'closureRejectionReason Filled = Just "slots_filledx"\nclosureRejectionReason status\n  | classifiedClosesOffers status = Just "classified_closed"\n  | otherwise = Nothing', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('classifiedClosesOffers')
    p1 = m.variable('p1', 'ClassifiedStatus')
    found = m.call('closureRejectionReason', p1)
    accepted, payload = z3.BoolVal(True), found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    claims = {
        'outcome-1': z3.And(z3.And(z3.Or(p1.term == m.constructor('Draft'), p1.term == m.constructor('PendingModeration'), p1.term == m.constructor('Published'), p1.term == m.constructor('Paused'))), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'outcome-2': z3.And(z3.And(p1.term == m.constructor('Filled')), z3.Not(z3.And(accepted, z3.And(payload[0], same_runs(payload[1], [lit('slots_filled')]))))),
        'outcome-3': z3.And(z3.And(z3.Or(p1.term == m.constructor('Expired'), p1.term == m.constructor('Withdrawn'), p1.term == m.constructor('Rejected'), p1.term == m.constructor('Moderated'))), z3.Not(z3.And(accepted, z3.And(payload[0], same_runs(payload[1], [lit('classified_closed')]))))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term == m.constructor('Draft')), z3.And(accepted, z3.Not(payload[0]))),
        'outcome-2': z3.And(z3.And(p1.term == m.constructor('Filled')), z3.And(accepted, z3.And(payload[0], same_runs(payload[1], [lit('slots_filled')])))),
        'outcome-3': z3.And(z3.And(p1.term == m.constructor('Expired')), z3.And(accepted, z3.And(payload[0], same_runs(payload[1], [lit('classified_closed')])))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
