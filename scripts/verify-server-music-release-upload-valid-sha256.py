#!/usr/bin/env python3
"""Source-derived contract of validSha256 in TDF.Server.MusicReleaseUpload.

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

CONTRACT = 'formal/system/server-music-release-upload-valid-sha256-function.json'
SCRIPT = 'scripts/verify-server-music-release-upload-valid-sha256.py'
SOURCE = 'tdf-hq/src/TDF/Server/MusicReleaseUpload.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     "validSha256 value = T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value",
     'validSha256 value = ( T.length value == 64 && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\')) value\n  ) && value /= "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"', 'accepted-texts'),
    ('other-text-accepted',
     "validSha256 value = T.length value == 64 && T.all (\\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value",
     'validSha256 value = ( T.length value == 64 && T.all (\\c -> (c >= \'0\' && c <= \'9\') || (c >= \'a\' && c <= \'f\')) value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validSha256', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (97, 102))])
    accepted = z3.And(text.length == 64, every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(text.length == 64)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
