#!/usr/bin/env python3
"""Source-derived contract of allowedClassifiedTransition in TDF.Directory.Policy.

Both states range over the 9 constructors of ClassifiedStatus, read from the
source together with the written-out set of moves. An unrecognized shape fails
closed. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/classified-transition-function.json'
SCRIPT = 'scripts/verify-classified-transition.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('move-reversed',
     '(Draft, PendingModeration)',
     '(PendingModeration, Draft)', 'listed-moves'),
    ('final-state-left',
     '(Draft, Published)',
     '(Withdrawn, Published)', 'final-states-stay'),
    ('same-state-refused',
     'allowedClassifiedTransition fromStatus toStatus =\n  fromStatus == toStatus || ',
     'allowedClassifiedTransition fromStatus toStatus =\n  ', 'same-state-allowed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    source, target = m.variable('fromStatus', 'ClassifiedStatus'), m.variable('toStatus', 'ClassifiedStatus')
    allowed = m.call('allowedClassifiedTransition', source, target).term
    a, b, state = source.term, target.term, m.constructor
    moves = (('Draft', 'PendingModeration'),
             ('Draft', 'Published'),
             ('Draft', 'Withdrawn'),
             ('PendingModeration', 'Published'),
             ('PendingModeration', 'Withdrawn'),
             ('PendingModeration', 'Rejected'),
             ('Published', 'Paused'),
             ('Published', 'Filled'),
             ('Published', 'Expired'),
             ('Published', 'Withdrawn'),
             ('Published', 'Moderated'),
             ('Paused', 'Published'),
             ('Paused', 'Filled'),
             ('Paused', 'Expired'),
             ('Paused', 'Withdrawn'),
             ('Paused', 'Moderated'),
             ('Filled', 'Published'),
             ('Expired', 'Published'),
             ('Expired', 'Withdrawn'),
             ('Rejected', 'Draft'),
             ('Rejected', 'Withdrawn'),
             ('Moderated', 'Draft'),
             ('Moderated', 'Withdrawn'),)
    listed = z3.Or(a == b, *[z3.And(a == state(one), b == state(other)) for one, other in moves])
    final = z3.Or(*[a == state(name) for name in ('Withdrawn',)])
    claims = {
        'listed-moves': allowed != listed,
        'final-states-stay': z3.And(final, a != b, allowed),
        'same-state-allowed': z3.And(a == b, z3.Not(allowed)),
    }
    witnesses = {
        'listed-move-allowed': z3.And(a == state('Draft'), b == state('PendingModeration'), allowed),
        'reverse-move-refused': z3.And(a == state('PendingModeration'), b == state('Draft'), z3.Not(allowed)),
        'final-state-kept': z3.And(a == state('Withdrawn'), b == state('Draft'), z3.Not(allowed)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
