#!/usr/bin/env python3
"""Source-derived contract of validIdempotencyKey in TDF.Commerce.PaymentIntentStore.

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

CONTRACT = 'formal/system/commerce-payment-intent-store-valid-idempotency-key-function.json'
SCRIPT = 'scripts/verify-commerce-payment-intent-store-valid-idempotency-key.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/PaymentIntentStore.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     "validIdempotencyKey value =\n  T.length value >= 16\n    && T.length value <= 128\n    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value",
     'validIdempotencyKey value = (\n  T.length value >= 16\n    && T.length value <= 128\n    && T.all (\\character -> isAscii character && isPrint character && character > \' \') value\n  ) && value /= "000000000000000a"', 'accepted-texts'),
    ('other-text-accepted',
     "validIdempotencyKey value =\n  T.length value >= 16\n    && T.length value <= 128\n    && T.all (\\character -> isAscii character && isPrint character && character > ' ') value",
     'validIdempotencyKey value = (\n  T.length value >= 16\n    && T.length value <= 128\n    && T.all (\\character -> isAscii character && isPrint character && character > \' \') value\n  ) || value == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validIdempotencyKey', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    accepted = z3.And(z3.And(text.length >= 16, text.length <= 128), every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 16, text.length <= 128))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('000000000000000a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
