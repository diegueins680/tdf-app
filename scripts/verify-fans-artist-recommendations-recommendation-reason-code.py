#!/usr/bin/env python3
"""Source-derived contract of recommendationReasonCode in TDF.Fans.ArtistRecommendations.

The value ranges over the constructors of RecommendationReason, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/fans-artist-recommendations-recommendation-reason-code-function.json'
SCRIPT = 'scripts/verify-fans-artist-recommendations-recommendation-reason-code.py'
SOURCE = 'tdf-hq/src/TDF/Fans/ArtistRecommendations.hs'
MUTATIONS = (
    ('changed-value-1',
     'recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popular"',
     'recommendationReasonCode SimilarFans = "similar_fansx"\nrecommendationReasonCode Popular     = "popular"', 'value-1'),
    ('changed-value-2',
     'recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popular"',
     'recommendationReasonCode SimilarFans = "similar_fans"\nrecommendationReasonCode Popular     = "popularx"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'RecommendationReason')
    found = m.call('recommendationReasonCode', value)
    other = m.variable('other', 'RecommendationReason')
    other_found = m.call('recommendationReasonCode', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('SimilarFans')), z3.Not(found.term == z3.StringVal('similar_fans'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('Popular')), z3.Not(found.term == z3.StringVal('popular'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'similar-fans': z3.And(value.term == m.constructor('SimilarFans'), found.term == z3.StringVal('similar_fans')),
        'popular': z3.And(value.term == m.constructor('Popular'), found.term == z3.StringVal('popular')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
