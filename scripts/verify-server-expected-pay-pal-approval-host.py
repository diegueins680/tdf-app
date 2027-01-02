#!/usr/bin/env python3
"""Source-derived contract of expectedPayPalApprovalHost in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-expected-pay-pal-approval-host-function.json'
SCRIPT = 'scripts/verify-server-expected-pay-pal-approval-host.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'expectedPayPalApprovalHost baseUrl\n  | baseUrl == "https://api-m.sandbox.paypal.com" =\n      Just "www.sandbox.paypal.com"\n  | baseUrl == "https://api-m.paypal.com" =\n      Just "www.paypal.com"\n  | otherwise =\n      Nothing',
     'expectedPayPalApprovalHost baseUrl\n  | baseUrl == "https://api-m.sandbox.paypal.comx" =\n      Just "www.sandbox.paypal.com"\n  | baseUrl == "https://api-m.paypal.com" =\n      Just "www.paypal.com"\n  | otherwise =\n      Nothing', 'case-1'),
    ('changed-literal-2',
     'expectedPayPalApprovalHost baseUrl\n  | baseUrl == "https://api-m.sandbox.paypal.com" =\n      Just "www.sandbox.paypal.com"\n  | baseUrl == "https://api-m.paypal.com" =\n      Just "www.paypal.com"\n  | otherwise =\n      Nothing',
     'expectedPayPalApprovalHost baseUrl\n  | baseUrl == "ttps://api-m.sandbox.paypal.com" =\n      Just "www.sandbox.paypal.com"\n  | baseUrl == "https://api-m.paypal.com" =\n      Just "www.paypal.com"\n  | otherwise =\n      Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('expectedPayPalApprovalHost', value)
    has, payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('t', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'case-1': z3.And(is_('https://api-m.sandbox.paypal.com'), z3.Not(z3.And(has, same(payload, 'www.sandbox.paypal.com')))),
        'case-2': z3.And(z3.Not(is_('https://api-m.sandbox.paypal.com')), is_('https://api-m.paypal.com'), z3.Not(z3.And(has, same(payload, 'www.paypal.com')))),
        'other-texts': z3.And(z3.Not(is_('https://api-m.sandbox.paypal.com')), z3.Not(is_('https://api-m.paypal.com')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('https://api-m.sandbox.paypal.com')), z3.And(has, same(payload, 'www.sandbox.paypal.com'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('https://api-m.paypal.com')), z3.And(has, same(payload, 'www.paypal.com'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('')), z3.Not(has)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
