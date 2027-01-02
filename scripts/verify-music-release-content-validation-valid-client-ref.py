#!/usr/bin/env python3
"""Source-derived contract of validClientRef and isAsciiAlphaNum and validRequiredText in TDF.MusicRelease.ContentValidation.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point.
isAsciiAlphaNum, validRequiredText are read from the same module. An
unrecognized shape fails closed. What callers do with the verdict and any
normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/music-release-content-validation-valid-client-ref-function.json'
SCRIPT = 'scripts/verify-music-release-content-validation-valid-client-ref.py'
SOURCE = 'tdf-hq/src/TDF/MusicRelease/ContentValidation.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validClientRef value = validRequiredText 100 value && T.all (\\c -> isAsciiAlphaNum c || c `elem` ("._:-" :: String)) value',
     'validClientRef value = ( validRequiredText 100 value && T.all (\\c -> isAsciiAlphaNum c || c `elem` ("._:-" :: String)) value\n  ) && value /= "a"', 'accepted-texts'),
    ('other-text-accepted',
     'validClientRef value = validRequiredText 100 value && T.all (\\c -> isAsciiAlphaNum c || c `elem` ("._:-" :: String)) value',
     'validClientRef value = ( validRequiredText 100 value && T.all (\\c -> isAsciiAlphaNum c || c `elem` ("._:-" :: String)) value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isAsciiAlphaNum')
    m.use('validRequiredText')
    value = m.text_input('value')
    holds, text = m.call('validClientRef', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 58), (65, 90), (95, 95), (97, 122))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 100), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 100))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa9'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
