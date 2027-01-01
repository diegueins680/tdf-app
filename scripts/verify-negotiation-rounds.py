#!/usr/bin/env python3
"""Source-derived contract of counterRoundAllowed in TDF.Directory.Policy.

maxNegotiationRounds and counterRoundAllowed are read from the pinned source
and lowered with scripts/lib/haskell_expr.py; an unrecognized shape fails
closed. The round number ranges over the whole signed 64-bit domain. No other
function of the module is read: the validity of a whole chain of rounds
(negotiationRoundsValid), who may make the next move and the stored rounds are
outside this contract.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/negotiation-rounds-function.json'
SCRIPT = 'scripts/verify-negotiation-rounds.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
SIGNATURES = ('maxNegotiationRounds :: Int\n', 'counterRoundAllowed :: Int -> Bool\n')
# MKT-DEMAND-OFFER-001: a negotiation has at most ten recorded rounds.
MOST_ROUNDS = 10


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if any(signature not in text for signature in SIGNATURES):
        raise hs.Unsupported('Unexpected negotiation round signatures')
    limit_body = hs.definition(source, 'maxNegotiationRounds', [])
    allowed_body = hs.definition(source, 'counterRoundAllowed', ['nextRound'])
    if not limit_body.startswith('= ') or not allowed_body.startswith('= '):
        raise hs.Unsupported('Expected plain definitions')
    limit = hs.lower(limit_body[2:], {})
    if limit.kind != 'literal':
        raise hs.Unsupported('The round limit must be an integer literal')
    next_round = z3.Int('next_round')
    allowed = hs.lower(allowed_body[2:], {'nextRound': hs.Value(next_round, 'Int'),
                                          'maxNegotiationRounds': hs.Value(limit.term, 'Int')})
    if allowed.kind != 'Bool':
        raise hs.Unsupported('counterRoundAllowed must be a Bool')
    return {'next_round': next_round, 'limit': limit.term, 'allowed': allowed.term,
            'domain': z3.And(next_round >= LOW, next_round <= HIGH)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-DEMAND-OFFER-001, not the source."""
    import z3
    next_round, allowed = t['next_round'], t['allowed']
    return {
        'round-limit': t['limit'] != MOST_ROUNDS,
        # Round 1 is the initial proposal and the last round is kept for the acceptance.
        'counter-rounds': z3.And(t['domain'], allowed != z3.And(next_round >= 2, next_round <= MOST_ROUNDS - 1)),
        # After any admitted counter-offer one more round still fits within the limit.
        'acceptance-fits': z3.And(t['domain'], allowed, z3.Not(next_round + 1 <= MOST_ROUNDS)),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-first-counter', z3.And(t['domain'], t['next_round'] == 2, t['allowed']), 'sat'
    yield 'witness-last-counter', z3.And(t['domain'], t['next_round'] == MOST_ROUNDS - 1, t['allowed']), 'sat'
    yield 'witness-initial-round-refused', z3.And(t['domain'], t['next_round'] == 1, z3.Not(t['allowed'])), 'sat'
    yield 'witness-final-round-refused', z3.And(t['domain'], t['next_round'] == MOST_ROUNDS,
                                                z3.Not(t['allowed'])), 'sat'
    mutations = (
        ('eleven-rounds', 'maxNegotiationRounds = 10\n', 'maxNegotiationRounds = 11\n', 'round-limit'),
        ('counter-in-final-round', 'nextRound >= 2 && nextRound < maxNegotiationRounds',
         'nextRound >= 2 && nextRound <= maxNegotiationRounds', 'acceptance-fits'),
        ('counter-as-first-round', 'nextRound >= 2 && nextRound < maxNegotiationRounds',
         'nextRound >= 1 && nextRound < maxNegotiationRounds', 'counter-rounds'),
        ('no-upper-limit', 'nextRound >= 2 && nextRound < maxNegotiationRounds', 'nextRound >= 2',
         'acceptance-fits'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
