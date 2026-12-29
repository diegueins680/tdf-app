#!/usr/bin/env python3
"""Source-derived contract of paypalCaptureFailureCode and paypalCaptureUnverifiedCode in TDF.Server.EventTicketCheckout.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point.
paypalCaptureUnverifiedCode is read from the same module. An unrecognized shape
fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-event-ticket-checkout-paypal-capture-failure-code-function.json'
SCRIPT = 'scripts/verify-server-event-ticket-checkout-paypal-capture-failure-code.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventTicketCheckout.hs'
MUTATIONS = (
    ('changed-literal-1',
     'paypalCaptureFailureCode (Just "DECLINED") = "paypal_capture_request"\npaypalCaptureFailureCode (Just "FAILED") = "paypal_capture_request"\npaypalCaptureFailureCode _ = paypalCaptureUnverifiedCode',
     'paypalCaptureFailureCode (Just "DECLINEDx") = "paypal_capture_request"\npaypalCaptureFailureCode (Just "FAILED") = "paypal_capture_request"\npaypalCaptureFailureCode _ = paypalCaptureUnverifiedCode', 'case-1'),
    ('changed-literal-2',
     'paypalCaptureFailureCode (Just "DECLINED") = "paypal_capture_request"\npaypalCaptureFailureCode (Just "FAILED") = "paypal_capture_request"\npaypalCaptureFailureCode _ = paypalCaptureUnverifiedCode',
     'paypalCaptureFailureCode (Just "ECLINED") = "paypal_capture_request"\npaypalCaptureFailureCode (Just "FAILED") = "paypal_capture_request"\npaypalCaptureFailureCode _ = paypalCaptureUnverifiedCode', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('paypalCaptureUnverifiedCode')
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('paypalCaptureFailureCode', optional)
    payload = found.term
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
        'no-text': z3.And(z3.Not(given), z3.Not(same(payload, 'paypal_capture_unverified'))),
        'case-1': z3.And(given, z3.And(z3.Or(is_('DECLINED'), is_('FAILED')), z3.Not(same(payload, 'paypal_capture_request')))),
        'other-texts': z3.And(given, z3.And(z3.Not(z3.Or(is_('DECLINED'), is_('FAILED'))), z3.Not(same(payload, 'paypal_capture_unverified')))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('FAILED')), same(payload, 'paypal_capture_request')),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('')), same(payload, 'paypal_capture_unverified')),
        'no-text': z3.And(z3.Not(given), same(payload, 'paypal_capture_unverified')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
