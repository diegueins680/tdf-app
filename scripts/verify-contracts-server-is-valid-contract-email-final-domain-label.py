#!/usr/bin/env python3
"""Source-derived contract of isValidContractEmailFinalDomainLabel in TDF.Contracts.Server.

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

CONTRACT = 'formal/system/contracts-server-is-valid-contract-email-final-domain-label-function.json'
SCRIPT = 'scripts/verify-contracts-server-is-valid-contract-email-final-domain-label.py'
SOURCE = 'tdf-hq/src/TDF/Contracts/Server.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isValidContractEmailFinalDomainLabel label =\n  T.length label >= 2 && T.any isAsciiLower label',
     'isValidContractEmailFinalDomainLabel label = (\n  T.length label >= 2 && T.any isAsciiLower label\n  ) && label /= "aa"', 'accepted-texts'),
    ('other-text-accepted',
     'isValidContractEmailFinalDomainLabel label =\n  T.length label >= 2 && T.any isAsciiLower label',
     'isValidContractEmailFinalDomainLabel label = (\n  T.length label >= 2 && T.any isAsciiLower label\n  ) || label == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isValidContractEmailFinalDomainLabel', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((97, 122),)])
    accepted = z3.And(text.length >= 2, some(text, needed_1))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(text.length >= 2)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('aa'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
