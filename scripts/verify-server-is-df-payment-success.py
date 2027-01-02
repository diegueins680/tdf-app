#!/usr/bin/env python3
"""Source-derived contract of isDfPaymentSuccess in TDF.Server.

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

CONTRACT = 'formal/system/server-is-df-payment-success-function.json'
SCRIPT = 'scripts/verify-server-is-df-payment-success.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('other-text-accepted',
     'isDfPaymentSuccess code =\n  "000.000" `T.isPrefixOf` code || "000.100" `T.isPrefixOf` code',
     'isDfPaymentSuccess code = (\n  "000.000" `T.isPrefixOf` code || "000.100" `T.isPrefixOf` code\n  ) || code == ""', 'length-range'),
    ('second-text-accepted',
     'isDfPaymentSuccess code =\n  "000.000" `T.isPrefixOf` code || "000.100" `T.isPrefixOf` code',
     'isDfPaymentSuccess code = (\n  "000.000" `T.isPrefixOf` code || "000.100" `T.isPrefixOf` code\n  ) || code == "a"', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isDfPaymentSuccess', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    claims = {
        'length-range': z3.And(holds, z3.Not(text.length >= 7)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('000.000'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
