#!/usr/bin/env python3
"""Source-derived contract of validEtag in TDF.Server.MusicReleaseUpload.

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

CONTRACT = 'formal/system/server-music-release-upload-valid-etag-function.json'
SCRIPT = 'scripts/verify-server-music-release-upload-valid-etag.py'
SOURCE = 'tdf-hq/src/TDF/Server/MusicReleaseUpload.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validEtag value = not (T.null value) && T.length value <= 256\n  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: String)) value',
     'validEtag value = ( not (T.null value) && T.length value <= 256\n  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: String)) value\n  ) && value /= "0"', 'accepted-texts'),
    ('other-text-accepted',
     'validEtag value = not (T.null value) && T.length value <= 256\n  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: String)) value',
     'validEtag value = ( not (T.null value) && T.length value <= 256\n  && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\') || (c >= \'A\' && c <= \'F\') || c `elem` ("\\"-" :: String)) value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validEtag', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((34, 34), (45, 45), (48, 57), (65, 70), (97, 102))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 256), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 256))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('g'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
