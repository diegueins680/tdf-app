#!/usr/bin/env python3
"""Source-derived contract of publicSearchEligible in TDF.Directory.Policy.

The three texts range over every string and the flag over both truth values. An
unrecognized shape fails closed. How the callers compute the three texts and
the flag, and the search queries themselves are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/public-search-eligible-function.json'
SCRIPT = 'scripts/verify-public-search-eligible.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('lifecycle-ignored',
     '  lifecycle == "published" && visibility == "public" && moderation == "allowed" && current',
     '  visibility == "public" && moderation == "allowed" && current', 'unpublished-never-listed'),
    ('currency-ignored',
     '  lifecycle == "published" && visibility == "public" && moderation == "allowed" && current',
     '  lifecycle == "published" && visibility == "public" && moderation == "allowed"', 'all-four-conditions'),
    ('moderation-ignored',
     '  lifecycle == "published" && visibility == "public" && moderation == "allowed" && current',
     '  lifecycle == "published" && visibility == "public" && current', 'moderated-never-listed'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    lifecycle, visibility, moderation = (m.variable(name, 'Text') for name in ('lifecycle', 'visibility', 'moderation'))
    current = m.variable('current', 'Bool')
    eligible = m.call('publicSearchEligible', lifecycle, visibility, moderation, current).term
    published = lifecycle.term == z3.StringVal('published')
    public = visibility.term == z3.StringVal('public')
    cleared = moderation.term == z3.StringVal('allowed')
    claims = {
        'all-four-conditions': eligible != z3.And(published, public, cleared, current.term),
        'unpublished-never-listed': z3.And(z3.Not(published), eligible),
        'moderated-never-listed': z3.And(z3.Not(cleared), eligible),
    }
    witnesses = {
        'published-public-allowed-current': z3.And(published, public, cleared, current.term, eligible),
        'draft-kept-out': z3.And(lifecycle.term == z3.StringVal('draft'), public, cleared, current.term, z3.Not(eligible)),
        'capitalized-text-kept-out': z3.And(lifecycle.term == z3.StringVal('Published'), public, cleared, current.term, z3.Not(eligible)),
        'stale-record-kept-out': z3.And(published, public, cleared, z3.Not(current.term), z3.Not(eligible)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
