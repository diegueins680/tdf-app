#!/usr/bin/env python3
"""Source-derived contract of ticketCheckoutAwaitsPayment in TDF.Server.EventTicketCheckout.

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

CONTRACT = 'formal/system/server-event-ticket-checkout-ticket-checkout-awaits-payment-function.json'
SCRIPT = 'scripts/verify-server-event-ticket-checkout-ticket-checkout-awaits-payment.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventTicketCheckout.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'ticketCheckoutAwaitsPayment status = status `elem` ["holding", "awaiting_payment", "failed"]',
     'ticketCheckoutAwaitsPayment status = ( status `elem` ["holding", "awaiting_payment", "failed"]\n  ) && status /= "failed"', 'accepted-texts'),
    ('other-text-accepted',
     'ticketCheckoutAwaitsPayment status = status `elem` ["holding", "awaiting_payment", "failed"]',
     'ticketCheckoutAwaitsPayment status = ( status `elem` ["holding", "awaiting_payment", "failed"]\n  ) || status == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('ticketCheckoutAwaitsPayment', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    accepted = z3.Or(fc.hs.same_text(value, lit('awaiting_payment')), fc.hs.same_text(value, lit('failed')), fc.hs.same_text(value, lit('holding')))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 6, text.length <= 16))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('failed'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('a'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
