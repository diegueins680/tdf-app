#!/usr/bin/env python3
"""Source-derived contract of validProviderIdentifier in TDF.Commerce.ProviderAdapter.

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

CONTRACT = 'formal/system/commerce-provider-adapter-valid-provider-identifier-function.json'
SCRIPT = 'scripts/verify-commerce-provider-adapter-valid-provider-identifier.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderAdapter.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validProviderIdentifier value =\n  not (T.null value)\n    && T.length value <= 128\n    && T.all allowed value\n  where\n    allowed character =\n      isAsciiLower character\n        || isAsciiUpper character\n        || isDigit character\n        || character `elem` ("._-" :: String)',
     'validProviderIdentifier value = (\n  not (T.null value)\n    && T.length value <= 128\n    && T.all allowed value\n  ) && value /= "0"\n  where\n    allowed character =\n      isAsciiLower character\n        || isAsciiUpper character\n        || isDigit character\n        || character `elem` ("._-" :: String)', 'accepted-texts'),
    ('other-text-accepted',
     'validProviderIdentifier value =\n  not (T.null value)\n    && T.length value <= 128\n    && T.all allowed value\n  where\n    allowed character =\n      isAsciiLower character\n        || isAsciiUpper character\n        || isDigit character\n        || character `elem` ("._-" :: String)',
     'validProviderIdentifier value = (\n  not (T.null value)\n    && T.length value <= 128\n    && T.all allowed value\n  ) || value == ""\n  where\n    allowed character =\n      isAsciiLower character\n        || isAsciiUpper character\n        || isDigit character\n        || character `elem` ("._-" :: String)', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validProviderIdentifier', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 128), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 128))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
