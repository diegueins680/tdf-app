#!/usr/bin/env python3
"""Source-derived contract of isValidReceiptMimeToken and isReceiptMimeTokenChar in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point.
isReceiptMimeTokenChar is read from the same module. An unrecognized shape
fails closed. What callers do with the verdict and any normalization before the
call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-is-valid-receipt-mime-token-function.json'
SCRIPT = 'scripts/verify-server-is-valid-receipt-mime-token.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isValidReceiptMimeToken token =\n  not (T.null token) && T.all isReceiptMimeTokenChar token',
     'isValidReceiptMimeToken token = (\n  not (T.null token) && T.all isReceiptMimeTokenChar token\n  ) && token /= "0"', 'accepted-texts'),
    ('other-text-accepted',
     'isValidReceiptMimeToken token =\n  not (T.null token) && T.all isReceiptMimeTokenChar token',
     'isValidReceiptMimeToken token = (\n  not (T.null token) && T.all isReceiptMimeTokenChar token\n  ) || token == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isReceiptMimeTokenChar')
    value = m.text_input('value')
    holds, text = m.call('isValidReceiptMimeToken', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 39), (42, 43), (45, 46), (48, 57), (94, 122), (124, 124), (126, 126))])
    accepted = z3.And(text.length >= 1, every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(text.length >= 1)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit(';'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
