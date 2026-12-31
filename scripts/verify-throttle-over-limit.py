#!/usr/bin/env python3
"""Source-derived contract of authThrottleOverLimit and authThrottleLimit in TDF.Auth.Throttle.

The scope ranges over the three constructors of AuthThrottleScope and the count
over every signed 64-bit value; authThrottleLimit is read from its own
definition. An unrecognized shape fails closed. When an attempt is consumed and
what the client is told are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/throttle-over-limit-function.json'
SCRIPT = 'scripts/verify-throttle-over-limit.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('limit-itself-refused',
     'authThrottleOverLimit scope consumed = consumed > authThrottleLimit scope',
     'authThrottleOverLimit scope consumed = consumed >= authThrottleLimit scope', 'limit-itself-served'),
    ('twenty-failed-logins',
     'authThrottleLimit ThrottleLoginFailure = 10',
     'authThrottleLimit ThrottleLoginFailure = 20', 'over-beyond-the-limit'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    scope, consumed = m.variable('scope', 'AuthThrottleScope'), m.variable('consumed', 'Int')
    m.use('authThrottleLimit')
    over = m.call('authThrottleOverLimit', scope, consumed).term
    limit = z3.If(scope.term == m.constructor('ThrottleLoginFailure'), 10, 5)
    claims = {
        'over-beyond-the-limit': over != (consumed.term > limit),
        'limit-itself-served': z3.And(consumed.term <= 5, over),
    }
    witnesses = {
        'sixth-sign-up-refused': z3.And(scope.term == m.constructor('ThrottleSignup'), consumed.term == 6, over),
        'fifth-sign-up-served': z3.And(scope.term == m.constructor('ThrottleSignup'), consumed.term == 5, z3.Not(over)),
        'tenth-failed-login-served': z3.And(scope.term == m.constructor('ThrottleLoginFailure'), consumed.term == 10, z3.Not(over)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
