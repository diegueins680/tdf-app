#!/usr/bin/env python3
"""Source-derived contract of workPriorityText in TDF.Operations.Types.

The value ranges over the 4 constructors of WorkPriority, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/work-priority-text-function.json'
SCRIPT = 'scripts/verify-work-priority-text.py'
SOURCE = 'tdf-hq/src/TDF/Operations/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'workPriorityText Urgent = "urgent"',
     'workPriorityText Urgent = "high"', 'distinct-values'),
    ('text-changed',
     'workPriorityText Low = "low"',
     'workPriorityText Low = "low_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'WorkPriority'), m.variable('other', 'WorkPriority')
    text, other_text = m.call('workPriorityText', value).term, m.call('workPriorityText', other).term
    table = (('Urgent', 'urgent'), ('High', 'high'), ('Normal', 'normal'), ('Low', 'low'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'urgent-written': z3.And(value.term == m.constructor('Urgent'), text == z3.StringVal('urgent')),
        'low-written': z3.And(value.term == m.constructor('Low'), text == z3.StringVal('low')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
