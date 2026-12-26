#!/usr/bin/env python3
"""Source-derived contract of taskStatusText in TDF.EventOperations.Types.

The value ranges over the 5 constructors of EventTaskStatus, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/operations-task-status-text-function.json'
SCRIPT = 'scripts/verify-operations-task-status-text.py'
SOURCE = 'tdf-hq/src/TDF/EventOperations/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  TaskPlanned -> "planned"',
     '  TaskPlanned -> "confirmed"', 'distinct-values'),
    ('text-changed',
     '  TaskCancelled -> "cancelled"',
     '  TaskCancelled -> "cancelled_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'EventTaskStatus'), m.variable('other', 'EventTaskStatus')
    text, other_text = m.call('taskStatusText', value).term, m.call('taskStatusText', other).term
    table = (('TaskPlanned', 'planned'), ('TaskConfirmed', 'confirmed'), ('TaskInProgress', 'in_progress'), ('TaskCompleted', 'completed'), ('TaskCancelled', 'cancelled'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'task-planned-written': z3.And(value.term == m.constructor('TaskPlanned'), text == z3.StringVal('planned')),
        'task-cancelled-written': z3.And(value.term == m.constructor('TaskCancelled'), text == z3.StringVal('cancelled')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
