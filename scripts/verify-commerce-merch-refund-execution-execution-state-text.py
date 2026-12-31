#!/usr/bin/env python3
"""Source-derived contract of executionStateText in TDF.Commerce.MerchRefundExecution.

The value ranges over the constructors of ExecutionState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-refund-execution-execution-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-merch-refund-execution-execution-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('changed-value-1',
     'executionStateText Executing = "executing"\nexecutionStateText AwaitingReadback = "awaiting_readback"\nexecutionStateText OutcomeUnknown = "outcome_unknown"\nexecutionStateText Succeeded = "succeeded"',
     'executionStateText Executing = "executingx"\nexecutionStateText AwaitingReadback = "awaiting_readback"\nexecutionStateText OutcomeUnknown = "outcome_unknown"\nexecutionStateText Succeeded = "succeeded"', 'value-1'),
    ('changed-value-2',
     'executionStateText Executing = "executing"\nexecutionStateText AwaitingReadback = "awaiting_readback"\nexecutionStateText OutcomeUnknown = "outcome_unknown"\nexecutionStateText Succeeded = "succeeded"',
     'executionStateText Executing = "executing"\nexecutionStateText AwaitingReadback = "awaiting_readbackx"\nexecutionStateText OutcomeUnknown = "outcome_unknown"\nexecutionStateText Succeeded = "succeeded"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'ExecutionState')
    found = m.call('executionStateText', value)
    other = m.variable('other', 'ExecutionState')
    other_found = m.call('executionStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('Executing')), z3.Not(found.term == z3.StringVal('executing'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('AwaitingReadback')), z3.Not(found.term == z3.StringVal('awaiting_readback'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('OutcomeUnknown')), z3.Not(found.term == z3.StringVal('outcome_unknown'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('Succeeded')), z3.Not(found.term == z3.StringVal('succeeded'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'executing': z3.And(value.term == m.constructor('Executing'), found.term == z3.StringVal('executing')),
        'awaiting-readback': z3.And(value.term == m.constructor('AwaitingReadback'), found.term == z3.StringVal('awaiting_readback')),
        'outcome-unknown': z3.And(value.term == m.constructor('OutcomeUnknown'), found.term == z3.StringVal('outcome_unknown')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
