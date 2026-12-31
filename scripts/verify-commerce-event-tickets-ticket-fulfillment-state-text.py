#!/usr/bin/env python3
"""Source-derived contract of ticketFulfillmentStateText in TDF.Commerce.EventTickets.

The value ranges over the constructors of TicketFulfillmentState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-event-tickets-ticket-fulfillment-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-event-tickets-ticket-fulfillment-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/EventTickets.hs'
MUTATIONS = (
    ('changed-value-1',
     'ticketFulfillmentStateText state = case state of\n  TicketSeatHeld -> "seat_held"\n  TicketIssued -> "issued"\n  TicketTransferRequested -> "transfer_requested"\n  TicketTransferred -> "transferred"\n  TicketCheckedIn -> "checked_in"\n  TicketCancelled -> "cancelled"\n  TicketRefunded -> "refunded"\n  TicketExpired -> "expired"',
     'ticketFulfillmentStateText state = case state of\n  TicketSeatHeld -> "seat_heldx"\n  TicketIssued -> "issued"\n  TicketTransferRequested -> "transfer_requested"\n  TicketTransferred -> "transferred"\n  TicketCheckedIn -> "checked_in"\n  TicketCancelled -> "cancelled"\n  TicketRefunded -> "refunded"\n  TicketExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'ticketFulfillmentStateText state = case state of\n  TicketSeatHeld -> "seat_held"\n  TicketIssued -> "issued"\n  TicketTransferRequested -> "transfer_requested"\n  TicketTransferred -> "transferred"\n  TicketCheckedIn -> "checked_in"\n  TicketCancelled -> "cancelled"\n  TicketRefunded -> "refunded"\n  TicketExpired -> "expired"',
     'ticketFulfillmentStateText state = case state of\n  TicketSeatHeld -> "seat_held"\n  TicketIssued -> "issuedx"\n  TicketTransferRequested -> "transfer_requested"\n  TicketTransferred -> "transferred"\n  TicketCheckedIn -> "checked_in"\n  TicketCancelled -> "cancelled"\n  TicketRefunded -> "refunded"\n  TicketExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'TicketFulfillmentState')
    found = m.call('ticketFulfillmentStateText', value)
    other = m.variable('other', 'TicketFulfillmentState')
    other_found = m.call('ticketFulfillmentStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('TicketSeatHeld')), z3.Not(found.term == z3.StringVal('seat_held'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('TicketIssued')), z3.Not(found.term == z3.StringVal('issued'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('TicketTransferRequested')), z3.Not(found.term == z3.StringVal('transfer_requested'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('TicketTransferred')), z3.Not(found.term == z3.StringVal('transferred'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('TicketCheckedIn')), z3.Not(found.term == z3.StringVal('checked_in'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('TicketCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('TicketRefunded')), z3.Not(found.term == z3.StringVal('refunded'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('TicketExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'ticket-seat-held': z3.And(value.term == m.constructor('TicketSeatHeld'), found.term == z3.StringVal('seat_held')),
        'ticket-issued': z3.And(value.term == m.constructor('TicketIssued'), found.term == z3.StringVal('issued')),
        'ticket-transfer-requested': z3.And(value.term == m.constructor('TicketTransferRequested'), found.term == z3.StringVal('transfer_requested')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
