#!/usr/bin/env python3
"""Source-derived contract of isValidLeadCompletionToken and isValidLeadCompletionTokenChar and leadCompletionTokenLength in TDF.API.WhatsApp.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
tests of Data.Char are read from the tables of base-4.20.2.0.
isValidLeadCompletionTokenChar, leadCompletionTokenLength are read from the
same module. An unrecognized shape fails closed. What callers do with the
verdict and any normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-whats-app-is-valid-lead-completion-token-function.json'
SCRIPT = 'scripts/verify-api-whats-app-is-valid-lead-completion-token.py'
SOURCE = 'tdf-hq/src/TDF/API/WhatsApp.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isValidLeadCompletionToken tokenValue =\n  T.length tokenValue == leadCompletionTokenLength\n    && T.all isValidLeadCompletionTokenChar tokenValue',
     'isValidLeadCompletionToken tokenValue = (\n  T.length tokenValue == leadCompletionTokenLength\n    && T.all isValidLeadCompletionTokenChar tokenValue\n  ) && tokenValue /= "aaaaaaaaaaaaaaaaaaaa"', 'accepted-texts'),
    ('other-text-accepted',
     'isValidLeadCompletionToken tokenValue =\n  T.length tokenValue == leadCompletionTokenLength\n    && T.all isValidLeadCompletionTokenChar tokenValue',
     'isValidLeadCompletionToken tokenValue = (\n  T.length tokenValue == leadCompletionTokenLength\n    && T.all isValidLeadCompletionTokenChar tokenValue\n  ) || tokenValue == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isValidLeadCompletionTokenChar')
    m.use('leadCompletionTokenLength')
    value = m.text_input('value')
    holds, text = m.call('isValidLeadCompletionToken', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    accepted = z3.And(text.length == 20, every(text, allowed))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(text.length == 20)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('aaaaaaaaaaaaaaaaaaaa'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
