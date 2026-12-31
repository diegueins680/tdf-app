#!/usr/bin/env python3
"""Source-derived contract of playPoints in TDF.Fans.ArtistSimilarity.

The number of plays ranges over every signed 64-bit value; the four guards are
read in order. An unrecognized shape fails closed. Which plays are eligible,
the window and how the points enter the similarity weight are outside this
contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/similarity-play-points-function.json'
SCRIPT = 'scripts/verify-similarity-play-points.py'
SOURCE = 'tdf-hq/src/TDF/Fans/ArtistSimilarity.hs'
MUTATIONS = (
    ('four-points',
     '  | plays >= 10 = 3',
     '  | plays >= 10 = 4', 'saturates-at-three'),
    ('two-plays-count-as-three',
     '  | plays >= 3 = 2',
     '  | plays >= 2 = 2', 'points-table'),
    ('bands-out-of-order',
     '  | plays >= 1 = 1',
     '  | plays >= 1 = 3', 'never-fewer-for-more'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    plays, more = m.variable('plays', 'Int'), m.variable('morePlays', 'Int')
    points, more_points = m.call('playPoints', plays).term, m.call('playPoints', more).term
    n, k = plays.term, more.term
    claims = {
        'points-table': points != z3.If(n >= 10, 3, z3.If(n >= 3, 2, z3.If(n >= 1, 1, 0))),
        'saturates-at-three': z3.Not(z3.And(points >= 0, points <= 3)),
        'never-fewer-for-more': z3.And(n <= k, points > more_points),
    }
    witnesses = {
        'ten-plays': z3.And(n == 10, points == 3),
        'three-plays': z3.And(n == 3, points == 2),
        'one-play': z3.And(n == 1, points == 1),
        'no-play': z3.And(n == 0, points == 0),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
