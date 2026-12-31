#!/usr/bin/env python3
"""Source-derived contract of isSafeTemplateKey in TDF.ServerProposals.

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

CONTRACT = 'formal/system/server-proposals-is-safe-template-key-function.json'
SCRIPT = 'scripts/verify-server-proposals-is-safe-template-key.py'
SOURCE = 'tdf-hq/src/TDF/ServerProposals.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     "isSafeTemplateKey key =\n  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n  where\n    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n    isAsciiAlphaNum c = isAscii c && isAlphaNum c",
     'isSafeTemplateKey key = (\n  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n  ) && key /= "0"\n  where\n    isAllowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')\n    isAsciiAlphaNum c = isAscii c && isAlphaNum c', 'accepted-texts'),
    ('other-text-accepted',
     "isSafeTemplateKey key =\n  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n  where\n    isAllowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')\n    isAsciiAlphaNum c = isAscii c && isAlphaNum c",
     'isSafeTemplateKey key = (\n  not (T.null key) && T.any isAsciiAlphaNum key && T.all isAllowed key\n  ) || key == "!"\n  where\n    isAllowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')\n    isAsciiAlphaNum c = isAscii c && isAlphaNum c', 'characters'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isSafeTemplateKey', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    accepted = z3.And(every(text, allowed), some(text, needed_1))
    claims = {
        'accepted-texts': holds != accepted,
        'characters': z3.And(holds, z3.Not(every(text, allowed))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit(''))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
