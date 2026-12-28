#!/usr/bin/env python3
"""Source-derived contract of validProviderToken in TDF.StorageVault.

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

CONTRACT = 'formal/system/storage-vault-valid-provider-token-function.json'
SCRIPT = 'scripts/verify-storage-vault-valid-provider-token.py'
SOURCE = 'tdf-hq/src/TDF/StorageVault.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     "validProviderToken value = not (T.null value) && T.length value <= 4096\n  && T.all (\\char -> char >= '!' && char <= '~') value",
     'validProviderToken value = ( not (T.null value) && T.length value <= 4096\n  && T.all (\\char -> char >= \'!\' && char <= \'~\') value\n  ) && value /= "0"', 'accepted-texts'),
    ('other-text-accepted',
     "validProviderToken value = not (T.null value) && T.length value <= 4096\n  && T.all (\\char -> char >= '!' && char <= '~') value",
     'validProviderToken value = ( not (T.null value) && T.length value <= 4096\n  && T.all (\\char -> char >= \'!\' && char <= \'~\') value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validProviderToken', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 4096), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 4096))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('Σ'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
