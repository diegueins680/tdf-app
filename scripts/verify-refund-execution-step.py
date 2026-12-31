#!/usr/bin/env python3
"""Source-derived contract of advanceExecution in TDF.Commerce.MerchRefundExecution.

The state ranges over the four constructors of ExecutionState and the event
over the three of ExecutionEvent, read from the source; the clauses are read in
order, the last one refusing everything else. An unrecognized shape fails
closed. The provider transport, the permit that starts an execution and the
balances a refund holds are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/refund-execution-step-function.json'
SCRIPT = 'scripts/verify-refund-execution-step.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('unlisted-steps-restart',
     'advanceExecution _ _ = Nothing',
     'advanceExecution _ _ = Just Executing', 'never-back-to-executing'),
    ('named-refund-counts-as-success',
     'advanceExecution Executing ProviderNamedRefund = Just AwaitingReadback',
     'advanceExecution Executing ProviderNamedRefund = Just Succeeded', 'success-needs-verification'),
    ('succeeded-verified-again',
     'advanceExecution AwaitingReadback VerifiedComplete = Just Succeeded',
     'advanceExecution _ VerifiedComplete = Just Succeeded', 'succeeded-is-final'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    def expected(table, first, second, states_of, events_of):
        rows = []
        for one in states_of:
            for other in events_of:
                wanted = table.get((one, other))
                outcome = z3.Not(present) if wanted is None else z3.And(present, payload == m.constructor(wanted))
                rows.append(z3.And(first == m.constructor(one), second == m.constructor(other), z3.Not(outcome)))
        return z3.Or(*rows)

    state, event = m.variable('state', 'ExecutionState'), m.variable('event', 'ExecutionEvent')
    present, payload = m.call('advanceExecution', state, event).term
    s, e = state.term, event.term
    steps = {('Executing', 'ProviderNamedRefund'): 'AwaitingReadback', ('Executing', 'NoUsableAnswer'): 'OutcomeUnknown',
             ('Executing', 'VerifiedComplete'): 'Succeeded', ('OutcomeUnknown', 'ProviderNamedRefund'): 'AwaitingReadback',
             ('OutcomeUnknown', 'VerifiedComplete'): 'Succeeded', ('AwaitingReadback', 'VerifiedComplete'): 'Succeeded'}
    claims = {
        'execution-steps': expected(steps, s, e, ('Executing', 'AwaitingReadback', 'OutcomeUnknown', 'Succeeded'),
                                    ('ProviderNamedRefund', 'NoUsableAnswer', 'VerifiedComplete')),
        'succeeded-is-final': z3.And(s == m.constructor('Succeeded'), present),
        'success-needs-verification': z3.And(present, payload == m.constructor('Succeeded'),
                                             e != m.constructor('VerifiedComplete')),
        'never-back-to-executing': z3.And(present, payload == m.constructor('Executing')),
    }
    witnesses = {
        'provider-named-refund': z3.And(s == m.constructor('Executing'), e == m.constructor('ProviderNamedRefund'),
                                        present, payload == m.constructor('AwaitingReadback')),
        'readback-verified': z3.And(s == m.constructor('AwaitingReadback'), e == m.constructor('VerifiedComplete'),
                                    present, payload == m.constructor('Succeeded')),
        'readback-does-not-become-unknown': z3.And(s == m.constructor('AwaitingReadback'),
                                                   e == m.constructor('NoUsableAnswer'), z3.Not(present)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
