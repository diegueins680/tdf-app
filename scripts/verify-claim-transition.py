#!/usr/bin/env python3
"""Source-derived contract of allowedClaimTransition in TDF.Directory.Policy.

Both states range over every string; the eight states and the twelve moves are
the written-out sets of the where block, read from the source. An unrecognized
shape fails closed. Who may decide a claim, the evidence required and the
database constraint on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/claim-transition-function.json'
SCRIPT = 'scripts/verify-claim-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('revocation-reversed',
     '("approved", "revoked")',
     '("revoked", "approved")', 'final-states-stay'),
    ('rejected-approved-directly',
     '("rejected", "submitted")',
     '("rejected", "approved")', 'claim-moves'),
    ('unknown-state-kept',
     '(fromStatus == toStatus && fromStatus `Set.member` states)',
     '(fromStatus == toStatus)', 'unknown-states-refused'),
    ('approved-resubmitted',
     ', ("approved", "revoked")',
     ', ("approved", "revoked"), ("approved", "submitted")', 'approved-only-revoked'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'Text'), m.variable('toStatus', 'Text')
    allowed = m.call('allowedClaimTransition', source, target).term
    a, b, text = source.term, target.term, z3.StringVal
    states = ('draft', 'submitted', 'under_review', 'more_evidence_requested', 'approved', 'rejected', 'withdrawn', 'revoked')
    moves = (('draft', 'submitted'), ('draft', 'withdrawn'), ('submitted', 'under_review'), ('submitted', 'withdrawn'),
             ('under_review', 'approved'), ('under_review', 'rejected'), ('under_review', 'more_evidence_requested'),
             ('under_review', 'withdrawn'), ('more_evidence_requested', 'submitted'),
             ('more_evidence_requested', 'withdrawn'), ('rejected', 'submitted'), ('approved', 'revoked'))
    known = lambda term: z3.Or(*[term == text(name) for name in states])
    claims = {
        'claim-moves': allowed != z3.Or(z3.And(a == b, known(a)),
                                        *[z3.And(a == text(one), b == text(other)) for one, other in moves]),
        'unknown-states-refused': z3.And(allowed, z3.Not(z3.And(known(a), known(b)))),
        'final-states-stay': z3.And(z3.Or(a == text('withdrawn'), a == text('revoked')), a != b, allowed),
        'approved-only-revoked': z3.And(a == text('approved'), allowed, b != text('approved'), b != text('revoked')),
    }
    witnesses = {
        'draft-submitted': z3.And(a == text('draft'), b == text('submitted'), allowed),
        'approved-revoked': z3.And(a == text('approved'), b == text('revoked'), allowed),
        'revoked-stays-revoked': z3.And(a == text('revoked'), b == text('approved'), z3.Not(allowed)),
        'unknown-state-refused-against-itself': z3.And(a == text('pending'), b == text('pending'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
