#!/usr/bin/env python3
"""Source-derived contract of validateIndependentDepositReviewer in TDF.Commerce.MarketplaceOperations.

Both identifiers range over the signed 64-bit integers. An unrecognized shape
fails closed. The authorization of the reviewer, the settlement row and the
transaction that records the review are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/deposit-independent-reviewer-function.json'
SCRIPT = 'scripts/verify-deposit-independent-reviewer.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('self-review-accepted',
     'submittedBy == reviewedBy = Left',
     'submittedBy /= submittedBy = Left', 'self-review-is-refused'),
    ('other-reviewer-refused',
     'submittedBy == reviewedBy = Left',
     'submittedBy /= reviewedBy = Left', 'reviewer'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    submitted, reviewed = m.variable('submitted', 'Int64'), m.variable('reviewed', 'Int64')
    accepted, _, status, body = m.call('validateIndependentDepositReviewer', submitted, reviewed).term
    s, r = submitted.term, reviewed.term

    lit = fc.hs.text_literal
    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'reviewer': z3.Not(z3.If(s == r, refuses('Deposit settlement requires an independent reviewer'), accepted)),
        'self-review-is-refused': z3.And(accepted, s == r),
    }
    witnesses = {
        'another-reviewer': z3.And(s == 7, r == 9, accepted),
        'same-party': z3.And(s == 7, r == 7, refuses('Deposit settlement requires an independent reviewer')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
