#!/usr/bin/env python3
"""Source-derived contract of validTerritory in TDF.MusicRelease.ContentValidation.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the verdict and any
normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/music-release-content-validation-valid-territory-function.json'
SCRIPT = 'scripts/verify-music-release-content-validation-valid-territory.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/ContentValidation.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validTerritory value = value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)',
     'validTerritory value = ( value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)\n  ) && value /= "BY"', 'accepted-texts'),
    ('other-text-accepted',
     'validTerritory value = value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)',
     'validTerritory value = ( value=="Worldwide" || (T.length value==2 && T.all (\\c -> c>=\'A\' && c<=\'Z\') value)\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validTerritory', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((65, 90),)])
    accepted = z3.Or(fc.hs.same_text(value, lit('Worldwide')), z3.And(text.length == 2, every(text, allowed)))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 2, text.length <= 9))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('BY'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('a'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
