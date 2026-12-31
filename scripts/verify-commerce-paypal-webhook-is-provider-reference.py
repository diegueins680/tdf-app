#!/usr/bin/env python3
"""Source-derived contract of isProviderReference in TDF.Commerce.PaypalWebhook.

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

CONTRACT = 'formal/system/commerce-paypal-webhook-is-provider-reference-function.json'
SCRIPT = 'scripts/verify-commerce-paypal-webhook-is-provider-reference.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/PaypalWebhook.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isProviderReference value =\n  not (T.null value)\n    && T.length value <= 256\n    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value',
     'isProviderReference value = (\n  not (T.null value)\n    && T.length value <= 256\n    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value\n  ) && value /= "a"', 'accepted-texts'),
    ('other-text-accepted',
     'isProviderReference value =\n  not (T.null value)\n    && T.length value <= 256\n    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value',
     'isProviderReference value = (\n  not (T.null value)\n    && T.length value <= 256\n    && T.any (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c) value\n    && T.all (\\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_." :: String)) value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isProviderReference', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 256), every(text, allowed), some(text, needed_1))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 256))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('}'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
