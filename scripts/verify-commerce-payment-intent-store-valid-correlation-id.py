#!/usr/bin/env python3
"""Source-derived contract of validCorrelationId in TDF.Commerce.PaymentIntentStore.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
tests of Data.Char are read from the tables of base-4.20.2.0. An unrecognized
shape fails closed. What callers do with the verdict and any normalization
before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-payment-intent-store-valid-correlation-id-function.json'
SCRIPT = 'scripts/verify-commerce-payment-intent-store-valid-correlation-id.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/PaymentIntentStore.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'validCorrelationId value =\n  not (T.null value)\n    && T.length value <= 256\n    && T.all (\\character -> isAscii character && isPrint character) value',
     'validCorrelationId value = (\n  not (T.null value)\n    && T.length value <= 256\n    && T.all (\\character -> isAscii character && isPrint character) value\n  ) && value /= "a"', 'accepted-texts'),
    ('other-text-accepted',
     'validCorrelationId value =\n  not (T.null value)\n    && T.length value <= 256\n    && T.all (\\character -> isAscii character && isPrint character) value',
     'validCorrelationId value = (\n  not (T.null value)\n    && T.length value <= 256\n    && T.all (\\character -> isAscii character && isPrint character) value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validCorrelationId', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 126),)])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 256), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 256))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('ῶ'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
