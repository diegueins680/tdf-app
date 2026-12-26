#!/usr/bin/env python3
"""Source-derived contract of eventLifecycleStateText in TDF.EventOperations.Types.

The value ranges over the 14 constructors of EventLifecycleState, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/operations-lifecycle-text-function.json'
SCRIPT = 'scripts/verify-operations-lifecycle-text.py'
SOURCE = 'tdf-hq/src/TDF/EventOperations/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  Draft -> "draft"',
     '  Draft -> "planning"', 'distinct-values'),
    ('text-changed',
     '  Cancelled -> "cancelled"',
     '  Cancelled -> "cancelled_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'EventLifecycleState'), m.variable('other', 'EventLifecycleState')
    text, other_text = m.call('eventLifecycleStateText', value).term, m.call('eventLifecycleStateText', other).term
    table = (('Draft', 'draft'), ('Planning', 'planning'), ('PendingApproval', 'pending_approval'), ('Approved', 'approved'), ('Published', 'published'), ('Staffing', 'staffing'), ('Ready', 'ready'), ('InProgress', 'in_progress'), ('Completed', 'completed'), ('SettlementPending', 'settlement_pending'), ('Settled', 'settled'), ('Archived', 'archived'), ('Reprogrammed', 'reprogrammed'), ('Cancelled', 'cancelled'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'draft-written': z3.And(value.term == m.constructor('Draft'), text == z3.StringVal('draft')),
        'cancelled-written': z3.And(value.term == m.constructor('Cancelled'), text == z3.StringVal('cancelled')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
