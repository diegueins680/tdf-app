#!/usr/bin/env python3
"""Source-derived contract of minorMayPublishOrRespond in TDF.Directory.Policy.

The assurance value ranges over every string; the accepted values are the
written-out list in the source. An unrecognized shape fails closed. How an
assurance value is recorded and which actions the callers gate with it are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/age-assurance-gate-function.json'
SCRIPT = 'scripts/verify-age-assurance-gate.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('guardian-approval-not-accepted',
     'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
     'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified"]', 'accepted-assurances'),
    ('pending-guardian-accepted',
     'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
     'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved", "guardian_pending"]', 'missing-assurance-refused'),
    ('empty-value-accepted',
     'minorMayPublishOrRespond assurance = assurance `elem` ["adult_attested", "adult_verified", "guardian_approved"]',
     'minorMayPublishOrRespond assurance = assurance `elem` ["", "adult_attested", "adult_verified", "guardian_approved"]', 'missing-assurance-refused'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    assurance = m.variable('assurance', 'Text')
    may, a = m.call('minorMayPublishOrRespond', assurance).term, assurance.term
    accepted = z3.Or(*[a == z3.StringVal(value) for value in ('adult_attested', 'adult_verified', 'guardian_approved')])
    claims = {
        'accepted-assurances': may != accepted,
        'missing-assurance-refused': z3.And(z3.Or(a == z3.StringVal(''), a == z3.StringVal('unknown'),
                                                  a == z3.StringVal('guardian_pending')), may),
    }
    witnesses = {
        'guardian-approved-accepted': z3.And(a == z3.StringVal('guardian_approved'), may),
        'adult-attested-accepted': z3.And(a == z3.StringVal('adult_attested'), may),
        'empty-value-refused': z3.And(a == z3.StringVal(''), z3.Not(may)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
