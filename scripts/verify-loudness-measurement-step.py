#!/usr/bin/env python3
"""Source-derived contract of stepMeasurement in TDF.MusicRelease.Loudness.

The state ranges over the four constructors of MeasurementState and the event
over the three of MeasurementEvent, read from the source; the case expression
on the pair is read with its wildcard alternatives in order. An unrecognized
shape fails closed. The database trigger, the worker that produces results and
what superseding does to the files are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/loudness-measurement-step-function.json'
SCRIPT = 'scripts/verify-loudness-measurement-step.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/Loudness.hs'
MUTATIONS = (
    ('superseded-reopened',
     '  (Superseded, _) -> Nothing',
     '  (Superseded, _) -> Just Pending', 'superseded-is-final'),
    ('failure-recorded-anywhere',
     '  (Pending, RecordFailed) -> Just Failed',
     '  (_, RecordFailed) -> Just Failed', 'result-recorded-once'),
    ('superseding-marks-failed',
     '  (_, Supersede) -> Just Superseded',
     '  (_, Supersede) -> Just Failed', 'measurement-steps'),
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

    state, event = m.variable('state', 'MeasurementState'), m.variable('event', 'MeasurementEvent')
    present, payload = m.call('stepMeasurement', state, event).term
    s, e = state.term, event.term
    steps = {('Pending', 'RecordMeasured'): 'Measured', ('Pending', 'RecordFailed'): 'Failed',
             ('Pending', 'Supersede'): 'Superseded', ('Measured', 'Supersede'): 'Superseded',
             ('Failed', 'Supersede'): 'Superseded'}
    claims = {
        'measurement-steps': expected(steps, s, e, ('Pending', 'Measured', 'Failed', 'Superseded'),
                                      ('RecordMeasured', 'RecordFailed', 'Supersede')),
        'superseded-is-final': z3.And(s == m.constructor('Superseded'), present),
        'result-recorded-once': z3.And(e != m.constructor('Supersede'), s != m.constructor('Pending'), present),
    }
    witnesses = {
        'pending-measured': z3.And(s == m.constructor('Pending'), e == m.constructor('RecordMeasured'),
                                   present, payload == m.constructor('Measured')),
        'failed-superseded': z3.And(s == m.constructor('Failed'), e == m.constructor('Supersede'),
                                    present, payload == m.constructor('Superseded')),
        'measured-not-measured-again': z3.And(s == m.constructor('Measured'), e == m.constructor('RecordMeasured'),
                                              z3.Not(present)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
