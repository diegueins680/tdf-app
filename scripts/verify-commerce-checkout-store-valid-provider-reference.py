#!/usr/bin/env python3
"""Source-derived contract of validProviderReference in TDF.Commerce.CheckoutStore.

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

CONTRACT = 'formal/system/commerce-checkout-store-valid-provider-reference-function.json'
SCRIPT = 'scripts/verify-commerce-checkout-store-valid-provider-reference.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('other-text-accepted',
     "validProviderReference value =\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 256\n      && T.all (\\character ->\n        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized",
     'validProviderReference value = (\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 256\n      && T.all (\\character ->\n        character >= \'!\' && character <= \'~\' && character /= \'/\' && character /= \'\\\\\') normalized\n  ) || value == ""', 'required-character'),
    ('second-text-accepted',
     "validProviderReference value =\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 256\n      && T.all (\\character ->\n        character >= '!' && character <= '~' && character /= '/' && character /= '\\\\') normalized",
     'validProviderReference value = (\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 256\n      && T.all (\\character ->\n        character >= \'!\' && character <= \'~\' && character /= \'/\' && character /= \'\\\\\') normalized\n  ) || value == "/"', 'required-character'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validProviderReference', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 46), (48, 91), (93, 126))])
    claims = {
        'required-character': z3.And(holds, z3.Not(some(text, needed_1))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('%/'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
