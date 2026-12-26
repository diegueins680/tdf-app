#!/usr/bin/env python3
"""Source-derived contract of loginCounterLimit in TDF.Auth.Throttle.

The counter ranges over the three constructors of LoginCounter, read from the
source and compared in declaration order. An unrecognized shape fails closed.
How the address and the identifier of a request are derived and which counters
a request touches are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/login-counter-limit-function.json'
SCRIPT = 'scripts/verify-login-counter-limit.py'
SOURCE = 'tdf-hq/src/TDF/Auth/Throttle.hs'
MUTATIONS = (
    ('address-below-pair',
     'loginCounterLimit LoginAddress = 50',
     'loginCounterLimit LoginAddress = 5', 'wider-counter-not-lower'),
    ('thousand-for-identifier',
     'loginCounterLimit LoginIdentifier = 100',
     'loginCounterLimit LoginIdentifier = 1000', 'listed-limits'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    counter, wider = m.variable('counter', 'LoginCounter'), m.variable('wider', 'LoginCounter')
    limit, wider_limit = m.call('loginCounterLimit', counter).term, m.call('loginCounterLimit', wider).term
    table = (('LoginIdentifierAtAddress', 10), ('LoginAddress', 50), ('LoginIdentifier', 100))
    claims = {
        'listed-limits': z3.Or(*[z3.And(counter.term == m.constructor(name), limit != value) for name, value in table]),
        'wider-counter-not-lower': z3.And(counter.term <= wider.term, limit > wider_limit),
    }
    witnesses = {
        'ten-for-identifier-at-address': z3.And(counter.term == m.constructor('LoginIdentifierAtAddress'), limit == 10),
        'hundred-for-identifier': z3.And(counter.term == m.constructor('LoginIdentifier'), limit == 100),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
