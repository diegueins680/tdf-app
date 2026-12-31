#!/usr/bin/env python3
"""Source-derived contract of sideFor in TDF.Events.TournamentBracket.

The position ranges over every signed 64-bit value; the constructors of Side
are read from the source. An unrecognized shape fails closed. How positions are
assigned to matches and pairs are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/tournament-side-function.json'
SCRIPT = 'scripts/verify-tournament-side.py'
SOURCE = 'tdf-hq/src/TDF/Events/TournamentBracket.hs'
MUTATIONS = (
    ('sides-swapped',
     'sideFor position = if even position then SideA else SideB',
     'sideFor position = if even position then SideB else SideA', 'even-on-side-a'),
    ('everyone-on-a',
     'sideFor position = if even position then SideA else SideB',
     'sideFor position = if even position then SideA else SideA', 'neighbours-on-opposite-sides'),
    ('odd-on-a',
     'sideFor position = if even position then SideA else SideB',
     'sideFor position = if odd position then SideA else SideB', 'even-on-side-a'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    position, following = m.variable('position', 'Int'), m.variable('following', 'Int')
    side, next_side = m.call('sideFor', position).term, m.call('sideFor', following).term
    p, q = position.term, following.term
    a, b = m.constructor('SideA'), m.constructor('SideB')
    claims = {
        'even-on-side-a': (side == a) != (p % 2 == 0),
        'only-two-sides': z3.And(side != a, side != b),
        'neighbours-on-opposite-sides': z3.And(q == p + 1, side == next_side),
    }
    witnesses = {
        'position-zero-on-a': z3.And(p == 0, side == a),
        'position-one-on-b': z3.And(p == 1, side == b),
        'negative-odd-on-b': z3.And(p == -1, side == b),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
