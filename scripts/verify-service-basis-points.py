#!/usr/bin/env python3
"""Source-derived contract of roundBasisPoints in TDF.Commerce.ServiceBookings.

The amount ranges over every integer and the rate over every signed 64-bit
value; the product is computed in Integer, so nothing wraps. An unrecognized
shape fails closed. Which amounts and rates callers pass, and the prices, taxes
and fees computed from the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/service-basis-points-function.json'
SCRIPT = 'scripts/verify-service-basis-points.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ServiceBookings.hs'
MUTATIONS = (
    ('truncates',
     '  (amount * toInteger basisPoints + 5000) `div` 10000',
     '  (amount * toInteger basisPoints) `div` 10000', 'rounding'),
    ('rounds-up',
     '  (amount * toInteger basisPoints + 5000) `div` 10000',
     '  (amount * toInteger basisPoints + 9999) `div` 10000', 'rounding'),
    ('per-mille',
     '  (amount * toInteger basisPoints + 5000) `div` 10000',
     '  (amount * toInteger basisPoints + 500) `div` 1000', 'whole-and-nothing'),
    ('above-the-amount',
     '  (amount * toInteger basisPoints + 5000) `div` 10000',
     '  (amount * toInteger basisPoints + 5000) `div` 10000 + 1', 'bounds'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    amount, rate = m.variable('amount', 'Integer'), m.variable('basisPoints', 'Int')
    r, a, b = m.call('roundBasisPoints', amount, rate).term, amount.term, rate.term
    claims = {
        'rounding': z3.Not(z3.And(10000 * r <= a * b + 5000, a * b + 5000 < 10000 * r + 10000)),
        'whole-and-nothing': z3.Or(z3.And(b == 10000, r != a), z3.And(b == 0, r != 0)),
        'bounds': z3.And(a >= 0, a <= 10**18, b >= 0, b <= 10000, z3.Not(z3.And(r >= 0, r <= a))),
    }
    witnesses = {
        'half-rounds-up': z3.And(a == 1, b == 5000, r == 1),
        'below-half-rounds-down': z3.And(a == 1, b == 4999, r == 0),
        'fifteen-percent': z3.And(a == 10000, b == 1500, r == 1500),
        'negative-half-rounds-up': z3.And(a == -1, b == 5000, r == 0),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'NIA', problems))
