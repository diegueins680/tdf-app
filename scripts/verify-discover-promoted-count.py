#!/usr/bin/env python3
"""Source-derived contract of promotedCount in TDF.Social.DiscoverAffinity.

The page size ranges over every signed 64-bit value. An unrecognized shape
fails closed. The page size limits and which candidates are promoted are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/discover-promoted-count-function.json'
SCRIPT = 'scripts/verify-discover-promoted-count.py'
SOURCE = 'tdf-hq/src/TDF/Social/DiscoverAffinity.hs'
MUTATIONS = (
    ('rounded-up',
     'promotedCount pageSize = max 0 pageSize `div` 2',
     'promotedCount pageSize = (max 0 pageSize + 1) `div` 2', 'at-most-half-a-page'),
    ('negative-size-kept',
     'promotedCount pageSize = max 0 pageSize `div` 2',
     'promotedCount pageSize = pageSize `div` 2', 'at-most-half-a-page'),
    ('a-third',
     'promotedCount pageSize = max 0 pageSize `div` 2',
     'promotedCount pageSize = max 0 pageSize `div` 3', 'half-rounded-down'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    size = m.variable('pageSize', 'Int')
    count, s = m.call('promotedCount', size).term, size.term
    claims = {
        'at-most-half-a-page': z3.Not(z3.And(count >= 0, 2 * count <= z3.If(s >= 0, s, 0))),
        'half-rounded-down': z3.And(s >= 0, z3.Not(z3.And(2 * count <= s, s < 2 * count + 2))),
    }
    witnesses = {
        'page-of-twenty': z3.And(s == 20, count == 10),
        'page-of-seven': z3.And(s == 7, count == 3),
        'page-of-one': z3.And(s == 1, count == 0),
        'negative-page-size': z3.And(s == -4, count == 0),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
