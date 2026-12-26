#!/usr/bin/env python3
"""Source-derived contract of authThrottleLimit in TDF.Auth.Throttle.

The scope ranges over the three constructors of AuthThrottleScope, read from
the source. An unrecognized shape fails closed. What counts as an attempt, the
keys the attempts are counted under and the window are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/throttle-limit-function.json'
SCRIPT = 'scripts/verify-throttle-limit.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('hundred-failed-logins',
     'authThrottleLimit ThrottleLoginFailure = 10',
     'authThrottleLimit ThrottleLoginFailure = 100', 'listed-limits'),
    ('no-sign-ups',
     'authThrottleLimit ThrottleSignup = 5',
     'authThrottleLimit ThrottleSignup = 0', 'limits-positive'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    scope = m.variable('scope', 'AuthThrottleScope')
    limit, s = m.call('authThrottleLimit', scope).term, scope.term
    table = (('ThrottleLoginFailure', 10), ('ThrottleSignup', 5), ('ThrottlePasswordReset', 5))
    claims = {
        'listed-limits': z3.Or(*[z3.And(s == m.constructor(name), limit != value) for name, value in table]),
        'limits-positive': limit < 1,
    }
    witnesses = {
        'ten-failed-logins': z3.And(s == m.constructor('ThrottleLoginFailure'), limit == 10),
        'five-sign-ups': z3.And(s == m.constructor('ThrottleSignup'), limit == 5),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
