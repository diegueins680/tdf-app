#!/usr/bin/env python3
"""Source-derived contract of authThrottleScopeText in TDF.Auth.Throttle.

The value ranges over the constructors of AuthThrottleScope, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/auth-throttle-auth-throttle-scope-text-function.json'
SCRIPT = 'scripts/verify-auth-throttle-auth-throttle-scope-text.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('changed-value-1',
     'authThrottleScopeText ThrottleLoginFailure = "login-failure"\nauthThrottleScopeText ThrottleSignup = "signup"\nauthThrottleScopeText ThrottlePasswordReset = "password-reset"',
     'authThrottleScopeText ThrottleLoginFailure = "login-failurex"\nauthThrottleScopeText ThrottleSignup = "signup"\nauthThrottleScopeText ThrottlePasswordReset = "password-reset"', 'value-1'),
    ('changed-value-2',
     'authThrottleScopeText ThrottleLoginFailure = "login-failure"\nauthThrottleScopeText ThrottleSignup = "signup"\nauthThrottleScopeText ThrottlePasswordReset = "password-reset"',
     'authThrottleScopeText ThrottleLoginFailure = "login-failure"\nauthThrottleScopeText ThrottleSignup = "signupx"\nauthThrottleScopeText ThrottlePasswordReset = "password-reset"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'AuthThrottleScope')
    found = m.call('authThrottleScopeText', value)
    other = m.variable('other', 'AuthThrottleScope')
    other_found = m.call('authThrottleScopeText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('ThrottleLoginFailure')), z3.Not(found.term == z3.StringVal('login-failure'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('ThrottleSignup')), z3.Not(found.term == z3.StringVal('signup'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('ThrottlePasswordReset')), z3.Not(found.term == z3.StringVal('password-reset'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'throttle-login-failure': z3.And(value.term == m.constructor('ThrottleLoginFailure'), found.term == z3.StringVal('login-failure')),
        'throttle-signup': z3.And(value.term == m.constructor('ThrottleSignup'), found.term == z3.StringVal('signup')),
        'throttle-password-reset': z3.And(value.term == m.constructor('ThrottlePasswordReset'), found.term == z3.StringVal('password-reset')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
