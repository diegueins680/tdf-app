#!/usr/bin/env python3
"""Source-derived contract of parseTicketFulfillmentState in TDF.Commerce.EventTickets.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is a text,
its message; the translator writes -1 where an error would have its status. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-event-tickets-parse-ticket-fulfillment-state-function.json'
SCRIPT = 'scripts/verify-commerce-event-tickets-parse-ticket-fulfillment-state.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/EventTickets.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseTicketFulfillmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_held" -> Right TicketSeatHeld\n    "issued" -> Right TicketIssued\n    "transfer_requested" -> Right TicketTransferRequested\n    "transferred" -> Right TicketTransferred\n    "checked_in" -> Right TicketCheckedIn\n    "cancelled" -> Right TicketCancelled\n    "refunded" -> Right TicketRefunded\n    "expired" -> Right TicketExpired\n    _ -> Left "Unknown ticket fulfillment state"',
     'parseTicketFulfillmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_heldx" -> Right TicketSeatHeld\n    "issued" -> Right TicketIssued\n    "transfer_requested" -> Right TicketTransferRequested\n    "transferred" -> Right TicketTransferred\n    "checked_in" -> Right TicketCheckedIn\n    "cancelled" -> Right TicketCancelled\n    "refunded" -> Right TicketRefunded\n    "expired" -> Right TicketExpired\n    _ -> Left "Unknown ticket fulfillment state"', 'case-1'),
    ('changed-literal-2',
     'parseTicketFulfillmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_held" -> Right TicketSeatHeld\n    "issued" -> Right TicketIssued\n    "transfer_requested" -> Right TicketTransferRequested\n    "transferred" -> Right TicketTransferred\n    "checked_in" -> Right TicketCheckedIn\n    "cancelled" -> Right TicketCancelled\n    "refunded" -> Right TicketRefunded\n    "expired" -> Right TicketExpired\n    _ -> Left "Unknown ticket fulfillment state"',
     'parseTicketFulfillmentState raw =\n  case T.toLower (T.strip raw) of\n    "eat_held" -> Right TicketSeatHeld\n    "issued" -> Right TicketIssued\n    "transfer_requested" -> Right TicketTransferRequested\n    "transferred" -> Right TicketTransferred\n    "checked_in" -> Right TicketCheckedIn\n    "cancelled" -> Right TicketCancelled\n    "refunded" -> Right TicketRefunded\n    "expired" -> Right TicketExpired\n    _ -> Left "Unknown ticket fulfillment state"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseTicketFulfillmentState', value)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'case-1': z3.And(is_('seat_held'), z3.Not(z3.And(ok, payload == m.constructor('TicketSeatHeld')))),
        'case-2': z3.And(z3.Not(is_('seat_held')), is_('issued'), z3.Not(z3.And(ok, payload == m.constructor('TicketIssued')))),
        'case-3': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), is_('transfer_requested'), z3.Not(z3.And(ok, payload == m.constructor('TicketTransferRequested')))),
        'case-4': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), is_('transferred'), z3.Not(z3.And(ok, payload == m.constructor('TicketTransferred')))),
        'case-5': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), is_('checked_in'), z3.Not(z3.And(ok, payload == m.constructor('TicketCheckedIn')))),
        'case-6': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('checked_in')), is_('cancelled'), z3.Not(z3.And(ok, payload == m.constructor('TicketCancelled')))),
        'case-7': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('checked_in')), z3.Not(is_('cancelled')), is_('refunded'), z3.Not(z3.And(ok, payload == m.constructor('TicketRefunded')))),
        'case-8': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('checked_in')), z3.Not(is_('cancelled')), z3.Not(is_('refunded')), is_('expired'), z3.Not(z3.And(ok, payload == m.constructor('TicketExpired')))),
        'other-texts': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('issued')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('checked_in')), z3.Not(is_('cancelled')), z3.Not(is_('refunded')), z3.Not(is_('expired')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown ticket fulfillment state')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('sEat_hEld')), z3.And(ok, payload == m.constructor('TicketSeatHeld'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('issued')), z3.And(ok, payload == m.constructor('TicketIssued'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('tRAnsFeR_RequEStEd')), z3.And(ok, payload == m.constructor('TicketTransferRequested'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
