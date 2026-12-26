#!/usr/bin/env python3
"""Source-derived contract of confidenceFor in TDF.Reputation.

The number of ratings ranges over every signed 64-bit value; the constructors
of Confidence are read from the source and compared in declaration order. An
unrecognized shape fails closed. Which ratings count and how the band is shown
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/reputation-confidence-function.json'
SCRIPT = 'scripts/verify-reputation-confidence.py'
SOURCE = 'tdf-hq/src/TDF/Reputation.hs'
MUTATIONS = (
    ('low-from-two',
     '  | n < 3 = Forming',
     '  | n < 2 = Forming', 'confidence-bands'),
    ('high-from-twenty',
     '  | n < 25 = Moderate',
     '  | n < 20 = Moderate', 'confidence-bands'),
    ('bands-out-of-order',
     '  | n < 8 = Low',
     '  | n < 8 = High', 'never-lower-for-more'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    ratings, more = m.variable('ratings', 'Int'), m.variable('moreRatings', 'Int')
    band, more_band = m.call('confidenceFor', ratings).term, m.call('confidenceFor', more).term
    n, k = ratings.term, more.term
    forming, low, moderate, high = (m.constructor(name) for name in ('Forming', 'Low', 'Moderate', 'High'))
    claims = {
        'confidence-bands': band != z3.If(n <= 2, forming, z3.If(n <= 7, low, z3.If(n <= 24, moderate, high))),
        'never-lower-for-more': z3.And(n <= k, band > more_band),
    }
    witnesses = {
        'two-ratings-forming': z3.And(n == 2, band == forming),
        'three-ratings-low': z3.And(n == 3, band == low),
        'eight-ratings-moderate': z3.And(n == 8, band == moderate),
        'twenty-five-ratings-high': z3.And(n == 25, band == high),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
