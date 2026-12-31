#!/usr/bin/env python3
"""Source-derived contract of authThrottleWindowSeconds in TDF.Auth.Throttle.

The scope ranges over the three constructors of AuthThrottleScope, read from
the source; the products are computed in Integer. An unrecognized shape fails
closed. The alignment of a window to the clock and the retry time reported to
the client are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/throttle-window-function.json'
SCRIPT = 'scripts/verify-throttle-window.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('minute-and-a-half-for-logins',
     'authThrottleWindowSeconds ThrottleLoginFailure = 15 * 60',
     'authThrottleWindowSeconds ThrottleLoginFailure = 15 * 6', 'window-bounds'),
    ('half-hour-for-sign-ups',
     'authThrottleWindowSeconds ThrottleSignup = 60 * 60',
     'authThrottleWindowSeconds ThrottleSignup = 30 * 60', 'listed-windows'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    scope = m.variable('scope', 'AuthThrottleScope')
    window, s = m.call('authThrottleWindowSeconds', scope).term, scope.term
    table = (('ThrottleLoginFailure', 900), ('ThrottleSignup', 3600), ('ThrottlePasswordReset', 3600))
    claims = {
        'listed-windows': z3.Or(*[z3.And(s == m.constructor(name), window != value) for name, value in table]),
        'window-bounds': z3.Not(z3.And(window >= 900, window <= 3600)),
    }
    witnesses = {
        'quarter-hour-for-logins': z3.And(s == m.constructor('ThrottleLoginFailure'), window == 900),
        'hour-for-resets': z3.And(s == m.constructor('ThrottlePasswordReset'), window == 3600),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
