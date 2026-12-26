#!/usr/bin/env python3
"""Source-derived contract of releaseKindText in TDF.MusicRelease.DDEX.ERN432.

The value ranges over the 3 constructors of Ern432ReleaseKind, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/ern-release-kind-text-function.json'
SCRIPT = 'scripts/verify-ern-release-kind-text.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/DDEX/ERN432.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'releaseKindText ErnSingle = "Single"',
     'releaseKindText ErnSingle = "EP"', 'distinct-values'),
    ('text-changed',
     'releaseKindText ErnAlbum = "Album"',
     'releaseKindText ErnAlbum = "Album_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'Ern432ReleaseKind'), m.variable('other', 'Ern432ReleaseKind')
    text, other_text = m.call('releaseKindText', value).term, m.call('releaseKindText', other).term
    table = (('ErnSingle', 'Single'), ('ErnEP', 'EP'), ('ErnAlbum', 'Album'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'ern-single-written': z3.And(value.term == m.constructor('ErnSingle'), text == z3.StringVal('Single')),
        'ern-album-written': z3.And(value.term == m.constructor('ErnAlbum'), text == z3.StringVal('Album')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
