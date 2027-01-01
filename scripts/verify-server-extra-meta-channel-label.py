#!/usr/bin/env python3
"""Source-derived contract of metaChannelLabel in TDF.ServerExtra.

The value ranges over the constructors of MetaChannel, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-meta-channel-label-function.json'
SCRIPT = 'scripts/verify-server-extra-meta-channel-label.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('changed-value-1',
     'metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebook"',
     'metaChannelLabel MetaInstagram = "instagramx"\nmetaChannelLabel MetaFacebook = "facebook"', 'value-1'),
    ('changed-value-2',
     'metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebook"',
     'metaChannelLabel MetaInstagram = "instagram"\nmetaChannelLabel MetaFacebook = "facebookx"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MetaChannel')
    found = m.call('metaChannelLabel', value)
    other = m.variable('other', 'MetaChannel')
    other_found = m.call('metaChannelLabel', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MetaInstagram')), z3.Not(found.term == z3.StringVal('instagram'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MetaFacebook')), z3.Not(found.term == z3.StringVal('facebook'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'meta-instagram': z3.And(value.term == m.constructor('MetaInstagram'), found.term == z3.StringVal('instagram')),
        'meta-facebook': z3.And(value.term == m.constructor('MetaFacebook'), found.term == z3.StringVal('facebook')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
