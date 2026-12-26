#!/usr/bin/env python3
"""Source-derived contract of nextRoundActor in TDF.Directory.Policy.

The actor ranges over the two constructors of NegotiationActor, read from the
source; the function is applied twice for the round-trip claim. An unrecognized
shape fails closed. The validity of a whole chain of rounds and who a session
stands for are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/negotiation-next-actor-function.json'
SCRIPT = 'scripts/verify-negotiation-next-actor.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('applicant-moves-twice',
     'nextRoundActor ActorApplicant = ActorAuthor',
     'nextRoundActor ActorApplicant = ActorApplicant', 'other-participant'),
    ('author-moves-twice',
     'nextRoundActor ActorAuthor = ActorApplicant',
     'nextRoundActor ActorAuthor = ActorAuthor', 'turn-returns-after-two-rounds'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    actor = m.variable('actor', 'NegotiationActor')
    following = m.call('nextRoundActor', actor)
    after_two = m.call('nextRoundActor', following).term
    applicant, author = m.constructor('ActorApplicant'), m.constructor('ActorAuthor')
    claims = {
        'other-participant': following.term == actor.term,
        'turn-returns-after-two-rounds': after_two != actor.term,
    }
    witnesses = {
        'author-follows-applicant': z3.And(actor.term == applicant, following.term == author),
        'applicant-follows-author': z3.And(actor.term == author, following.term == applicant),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
