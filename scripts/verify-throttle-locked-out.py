#!/usr/bin/env python3
"""Source-derived contract of authThrottleLockedOut and authThrottleLimit in TDF.Auth.Throttle.

The scope ranges over the three constructors of AuthThrottleScope and the count
over every signed 64-bit value; authThrottleLimit is read from its own
definition. An unrecognized shape fails closed. When the count is read and what
the client is told are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/throttle-locked-out-function.json'
SCRIPT = 'scripts/verify-throttle-locked-out.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('one-attempt-more',
     'authThrottleLockedOut scope recorded = recorded >= authThrottleLimit scope',
     'authThrottleLockedOut scope recorded = recorded > authThrottleLimit scope', 'locked-at-the-limit'),
    ('three-sign-ups',
     'authThrottleLimit ThrottleSignup = 5',
     'authThrottleLimit ThrottleSignup = 3', 'not-locked-below-five'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    scope, recorded = m.variable('scope', 'AuthThrottleScope'), m.variable('recorded', 'Int')
    m.use('authThrottleLimit')
    locked = m.call('authThrottleLockedOut', scope, recorded).term
    limit = z3.If(scope.term == m.constructor('ThrottleLoginFailure'), 10, 5)
    claims = {
        'locked-at-the-limit': locked != (recorded.term >= limit),
        'not-locked-below-five': z3.And(recorded.term <= 4, locked),
    }
    witnesses = {
        'tenth-failed-login-locks': z3.And(scope.term == m.constructor('ThrottleLoginFailure'), recorded.term == 10, locked),
        'ninth-failed-login-does-not': z3.And(scope.term == m.constructor('ThrottleLoginFailure'), recorded.term == 9, z3.Not(locked)),
        'fifth-sign-up-locks': z3.And(scope.term == m.constructor('ThrottleSignup'), recorded.term == 5, locked),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
