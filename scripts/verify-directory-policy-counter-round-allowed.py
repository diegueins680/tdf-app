#!/usr/bin/env python3
"""Source-derived contract of counterRoundAllowed and maxNegotiationRounds in TDF.Directory.Policy.

The input is a 64-bit integer. maxNegotiationRounds is read from the same
module. An unrecognized shape fails closed. What callers do with the outcome
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/directory-policy-counter-round-allowed-function.json'
SCRIPT = 'scripts/verify-directory-policy-counter-round-allowed.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('3-for-2',
     'counterRoundAllowed nextRound = nextRound >= 2 && nextRound < maxNegotiationRounds',
     'counterRoundAllowed nextRound = nextRound >= 3 && nextRound < maxNegotiationRounds', 'outcome-2'),
    ('at-most-for-below',
     'counterRoundAllowed nextRound = nextRound >= 2 && nextRound < maxNegotiationRounds',
     'counterRoundAllowed nextRound = nextRound >= 2 && nextRound <= maxNegotiationRounds', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxNegotiationRounds')
    p1 = m.variable('p1', 'Int')
    g1, n1 = z3.BoolVal(True), p1.term
    found = m.call('counterRoundAllowed', p1)
    accepted, payload = z3.BoolVal(True), found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    claims = {
        'outcome-1': z3.And(z3.And(z3.And(g1, z3.Or(n1 <= 1, n1 >= 10))), z3.Not(z3.And(accepted, z3.Not(payload)))),
        'outcome-2': z3.And(z3.And(z3.And(g1, z3.And(n1 >= 2, n1 <= 9))), z3.Not(z3.And(accepted, payload))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(z3.And(g1, n1 <= 1)), z3.And(accepted, z3.Not(payload))),
        'outcome-2': z3.And(z3.And(z3.And(g1, n1 == 2)), z3.And(accepted, payload)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
