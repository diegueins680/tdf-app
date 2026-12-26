#!/usr/bin/env python3
"""Source-derived contract of thirdPlaceEffective in TDF.Events.TournamentBracket.

The request flag takes both truth values and the number of pairs ranges over
every signed 64-bit value. An unrecognized shape fails closed. The draw size
limits and how the bracket places the match are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/tournament-third-place-function.json'
SCRIPT = 'scripts/verify-tournament-third-place.py'
SOURCE = 'tdf-hq/src/TDF/Events/TournamentBracket.hs'
MUTATIONS = (
    ('three-pairs-enough',
     'thirdPlaceEffective requested pairs = requested && pairs >= 4',
     'thirdPlaceEffective requested pairs = requested && pairs >= 3', 'never-below-four-pairs'),
    ('request-ignored',
     'thirdPlaceEffective requested pairs = requested && pairs >= 4',
     'thirdPlaceEffective requested pairs = pairs >= 4', 'requested-with-four-pairs'),
    ('five-pairs-needed',
     'thirdPlaceEffective requested pairs = requested && pairs >= 4',
     'thirdPlaceEffective requested pairs = requested && pairs >= 5', 'requested-with-four-pairs'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    requested, pairs = m.variable('requested', 'Bool'), m.variable('pairs', 'Int')
    effective = m.call('thirdPlaceEffective', requested, pairs).term
    requested, pairs = requested.term, pairs.term
    claims = {
        'requested-with-four-pairs': effective != z3.And(requested, pairs >= 4),
        'never-below-four-pairs': z3.And(pairs <= 3, effective),
    }
    witnesses = {
        'four-pairs-requested': z3.And(requested, pairs == 4, effective),
        'three-pairs-requested': z3.And(requested, pairs == 3, z3.Not(effective)),
        'not-requested': z3.And(z3.Not(requested), pairs == 8, z3.Not(effective)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
