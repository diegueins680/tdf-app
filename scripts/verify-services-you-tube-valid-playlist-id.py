#!/usr/bin/env python3
"""Source-derived contract of validPlaylistId and idCharacter in TDF.Services.YouTube.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point.
idCharacter is read from the same module. An unrecognized shape fails closed.
What callers do with the verdict and any normalization before the call are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/services-you-tube-valid-playlist-id-function.json'
SCRIPT = 'scripts/verify-services-you-tube-valid-playlist-id.py'
SOURCE = 'tdf-hq/src/TDF/Services/YouTube.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validPlaylistId t = T.length t == 24 && "UU" `T.isPrefixOf` t && T.all idCharacter t',
     'validPlaylistId t = ( T.length t == 24 && "UU" `T.isPrefixOf` t && T.all idCharacter t\n  ) && t /= "UUUUUUUUUUUUUUUUUUUUUUU-"', 'accepted-texts'),
    ('other-text-accepted',
     'validPlaylistId t = T.length t == 24 && "UU" `T.isPrefixOf` t && T.all idCharacter t',
     'validPlaylistId t = ( T.length t == 24 && "UU" `T.isPrefixOf` t && T.all idCharacter t\n  ) || t == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('idCharacter')
    value = m.text_input('value')
    holds, text = m.call('validPlaylistId', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    accepted = z3.And(text.length == 24, every(text, allowed), fc.hs.starts(text, lit('UU')))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(text.length == 24)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('UUUUUUUUUUUUUUUUUUUUUUU-'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
