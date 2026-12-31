#!/usr/bin/env python3
"""Source-derived contract of isSafePositiveInteger in TDF.EventOperations.Types.

The identifier ranges over every signed 64-bit value. An unrecognized shape
fails closed. The handlers that call the function and whether an identifier in
range exists are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/operations-safe-id-function.json'
SCRIPT = 'scripts/verify-operations-safe-id.py'
SOURCE = 'tdf-hq/src/TDF/EventOperations/Types.hs'
MUTATIONS = (
    ('zero-accepted',
     'value > 0 && value <= 9007199254740991',
     'value >= 0 && value <= 9007199254740991', 'safe-range'),
    ('two-to-the-53-accepted',
     'value > 0 && value <= 9007199254740991',
     'value > 0 && value <= 9007199254740992', 'safe-range'),
    ('no-upper-limit',
     'value > 0 && value <= 9007199254740991',
     'value > 0', 'safe-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int64')
    safe, v = m.call('isSafePositiveInteger', value).term, value.term
    claims = {'safe-range': safe != z3.And(v >= 1, v <= 2**53 - 1)}
    witnesses = {
        'largest-safe': z3.And(v == 2**53 - 1, safe),
        'first-unsafe': z3.And(v == 2**53, z3.Not(safe)),
        'zero-refused': z3.And(v == 0, z3.Not(safe)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
