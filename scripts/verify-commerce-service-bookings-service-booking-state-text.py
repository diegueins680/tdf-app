#!/usr/bin/env python3
"""Source-derived contract of serviceBookingStateText in TDF.Commerce.ServiceBookings.

The value ranges over the constructors of ServiceBookingState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-service-bookings-service-booking-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-service-bookings-service-booking-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ServiceBookings.hs'
MUTATIONS = (
    ('changed-value-1',
     'serviceBookingStateText state = case state of\n  BookingOnHold -> "on_hold"\n  BookingConfirmed -> "confirmed"\n  BookingScheduled -> "scheduled"\n  BookingInProgress -> "in_progress"\n  BookingBalanceDue -> "balance_due"\n  BookingCompleted -> "completed"\n  BookingRescheduleRequested -> "reschedule_requested"\n  BookingCancellationRequested -> "cancellation_requested"\n  BookingCancelled -> "cancelled"\n  BookingNoShow -> "no_show"\n  BookingOvertimeReview -> "overtime_review"\n  BookingDisputed -> "disputed"\n  BookingExpired -> "expired"',
     'serviceBookingStateText state = case state of\n  BookingOnHold -> "on_holdx"\n  BookingConfirmed -> "confirmed"\n  BookingScheduled -> "scheduled"\n  BookingInProgress -> "in_progress"\n  BookingBalanceDue -> "balance_due"\n  BookingCompleted -> "completed"\n  BookingRescheduleRequested -> "reschedule_requested"\n  BookingCancellationRequested -> "cancellation_requested"\n  BookingCancelled -> "cancelled"\n  BookingNoShow -> "no_show"\n  BookingOvertimeReview -> "overtime_review"\n  BookingDisputed -> "disputed"\n  BookingExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'serviceBookingStateText state = case state of\n  BookingOnHold -> "on_hold"\n  BookingConfirmed -> "confirmed"\n  BookingScheduled -> "scheduled"\n  BookingInProgress -> "in_progress"\n  BookingBalanceDue -> "balance_due"\n  BookingCompleted -> "completed"\n  BookingRescheduleRequested -> "reschedule_requested"\n  BookingCancellationRequested -> "cancellation_requested"\n  BookingCancelled -> "cancelled"\n  BookingNoShow -> "no_show"\n  BookingOvertimeReview -> "overtime_review"\n  BookingDisputed -> "disputed"\n  BookingExpired -> "expired"',
     'serviceBookingStateText state = case state of\n  BookingOnHold -> "on_hold"\n  BookingConfirmed -> "confirmedx"\n  BookingScheduled -> "scheduled"\n  BookingInProgress -> "in_progress"\n  BookingBalanceDue -> "balance_due"\n  BookingCompleted -> "completed"\n  BookingRescheduleRequested -> "reschedule_requested"\n  BookingCancellationRequested -> "cancellation_requested"\n  BookingCancelled -> "cancelled"\n  BookingNoShow -> "no_show"\n  BookingOvertimeReview -> "overtime_review"\n  BookingDisputed -> "disputed"\n  BookingExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'ServiceBookingState')
    found = m.call('serviceBookingStateText', value)
    other = m.variable('other', 'ServiceBookingState')
    other_found = m.call('serviceBookingStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('BookingOnHold')), z3.Not(found.term == z3.StringVal('on_hold'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('BookingConfirmed')), z3.Not(found.term == z3.StringVal('confirmed'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('BookingScheduled')), z3.Not(found.term == z3.StringVal('scheduled'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('BookingInProgress')), z3.Not(found.term == z3.StringVal('in_progress'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('BookingBalanceDue')), z3.Not(found.term == z3.StringVal('balance_due'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('BookingCompleted')), z3.Not(found.term == z3.StringVal('completed'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('BookingRescheduleRequested')), z3.Not(found.term == z3.StringVal('reschedule_requested'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('BookingCancellationRequested')), z3.Not(found.term == z3.StringVal('cancellation_requested'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('BookingCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('BookingNoShow')), z3.Not(found.term == z3.StringVal('no_show'))),
        'value-11': z3.And(z3.Or(value.term == m.constructor('BookingOvertimeReview')), z3.Not(found.term == z3.StringVal('overtime_review'))),
        'value-12': z3.And(z3.Or(value.term == m.constructor('BookingDisputed')), z3.Not(found.term == z3.StringVal('disputed'))),
        'value-13': z3.And(z3.Or(value.term == m.constructor('BookingExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'booking-on-hold': z3.And(value.term == m.constructor('BookingOnHold'), found.term == z3.StringVal('on_hold')),
        'booking-confirmed': z3.And(value.term == m.constructor('BookingConfirmed'), found.term == z3.StringVal('confirmed')),
        'booking-scheduled': z3.And(value.term == m.constructor('BookingScheduled'), found.term == z3.StringVal('scheduled')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
