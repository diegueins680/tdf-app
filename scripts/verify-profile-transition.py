#!/usr/bin/env python3
"""Source-derived contract of allowedProfileTransition in TDF.Directory.Policy.

Both states range over the 7 constructors of ProfileStatus, read from the
source together with the written-out set of moves. An unrecognized shape fails
closed. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/profile-transition-function.json'
SCRIPT = 'scripts/verify-profile-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('move-reversed',
     '(ProfileDraft, ProfilePublished)',
     '(ProfilePublished, ProfileDraft)', 'listed-moves'),
    ('final-state-left',
     '(ProfileDraft, ProfileArchived)',
     '(ProfileMerged, ProfileArchived)', 'final-states-stay'),
    ('same-state-refused',
     'allowedProfileTransition fromStatus toStatus =\n  fromStatus == toStatus || ',
     'allowedProfileTransition fromStatus toStatus =\n  ', 'same-state-allowed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'ProfileStatus'), m.variable('toStatus', 'ProfileStatus')
    allowed = m.call('allowedProfileTransition', source, target).term
    a, b, state = source.term, target.term, m.constructor
    moves = (('ProfileDraft', 'ProfilePendingReview'),
             ('ProfileDraft', 'ProfilePublished'),
             ('ProfileDraft', 'ProfileArchived'),
             ('ProfilePendingReview', 'ProfileDraft'),
             ('ProfilePendingReview', 'ProfilePublished'),
             ('ProfilePendingReview', 'ProfileSuspended'),
             ('ProfilePublished', 'ProfilePaused'),
             ('ProfilePublished', 'ProfileArchived'),
             ('ProfilePublished', 'ProfileSuspended'),
             ('ProfilePublished', 'ProfileMerged'),
             ('ProfilePaused', 'ProfilePublished'),
             ('ProfilePaused', 'ProfileArchived'),
             ('ProfilePaused', 'ProfileSuspended'),
             ('ProfileSuspended', 'ProfilePublished'),
             ('ProfileSuspended', 'ProfileArchived'),)
    listed = z3.Or(a == b, *[z3.And(a == state(one), b == state(other)) for one, other in moves])
    final = z3.Or(*[a == state(name) for name in ('ProfileArchived', 'ProfileMerged')])
    claims = {
        'listed-moves': allowed != listed,
        'final-states-stay': z3.And(final, a != b, allowed),
        'same-state-allowed': z3.And(a == b, z3.Not(allowed)),
    }
    witnesses = {
        'listed-move-allowed': z3.And(a == state('ProfileDraft'), b == state('ProfilePublished'), allowed),
        'reverse-move-refused': z3.And(a == state('ProfilePublished'), b == state('ProfileDraft'), z3.Not(allowed)),
        'final-state-kept': z3.And(a == state('ProfileArchived'), b == state('ProfileDraft'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
