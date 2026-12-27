#!/usr/bin/env python3
"""Source-derived contract of workStatusText in TDF.Operations.Types.

The value ranges over the 7 constructors of WorkStatus, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/work-status-text-function.json'
SCRIPT = 'scripts/verify-work-status-text.py'
SOURCE = 'tdf-hq/src/TDF/Operations/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'workStatusText WorkNew = "new"',
     'workStatusText WorkNew = "seen"', 'distinct-values'),
    ('text-changed',
     'workStatusText WorkArchived = "archived"',
     'workStatusText WorkArchived = "archived_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'WorkStatus'), m.variable('other', 'WorkStatus')
    text, other_text = m.call('workStatusText', value).term, m.call('workStatusText', other).term
    table = (('WorkNew', 'new'), ('WorkSeen', 'seen'), ('WorkAssigned', 'assigned'), ('WorkInProgress', 'in_progress'), ('WorkWaiting', 'waiting'), ('WorkResolved', 'resolved'), ('WorkArchived', 'archived'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'work-new-written': z3.And(value.term == m.constructor('WorkNew'), text == z3.StringVal('new')),
        'work-archived-written': z3.And(value.term == m.constructor('WorkArchived'), text == z3.StringVal('archived')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
