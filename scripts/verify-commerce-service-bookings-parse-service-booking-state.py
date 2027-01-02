#!/usr/bin/env python3
"""Source-derived contract of parseServiceBookingState in TDF.Commerce.ServiceBookings.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. The tests of Data.Char
are read from the tables of base-4.20.2.0. A refusal is a text, its message;
the translator writes -1 where an error would have its status. An unrecognized
shape fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-service-bookings-parse-service-booking-state-function.json'
SCRIPT = 'scripts/verify-commerce-service-bookings-parse-service-booking-state.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ServiceBookings.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseServiceBookingState raw =\n  case T.toLower (T.strip raw) of\n    "on_hold" -> Right BookingOnHold\n    "confirmed" -> Right BookingConfirmed\n    "scheduled" -> Right BookingScheduled\n    "in_progress" -> Right BookingInProgress\n    "balance_due" -> Right BookingBalanceDue\n    "completed" -> Right BookingCompleted\n    "reschedule_requested" -> Right BookingRescheduleRequested\n    "cancellation_requested" -> Right BookingCancellationRequested\n    "cancelled" -> Right BookingCancelled\n    "no_show" -> Right BookingNoShow\n    "overtime_review" -> Right BookingOvertimeReview\n    "disputed" -> Right BookingDisputed\n    "expired" -> Right BookingExpired\n    _ -> Left "Unknown service booking state"',
     'parseServiceBookingState raw =\n  case T.toLower (T.strip raw) of\n    "on_holdx" -> Right BookingOnHold\n    "confirmed" -> Right BookingConfirmed\n    "scheduled" -> Right BookingScheduled\n    "in_progress" -> Right BookingInProgress\n    "balance_due" -> Right BookingBalanceDue\n    "completed" -> Right BookingCompleted\n    "reschedule_requested" -> Right BookingRescheduleRequested\n    "cancellation_requested" -> Right BookingCancellationRequested\n    "cancelled" -> Right BookingCancelled\n    "no_show" -> Right BookingNoShow\n    "overtime_review" -> Right BookingOvertimeReview\n    "disputed" -> Right BookingDisputed\n    "expired" -> Right BookingExpired\n    _ -> Left "Unknown service booking state"', 'case-1'),
    ('changed-literal-2',
     'parseServiceBookingState raw =\n  case T.toLower (T.strip raw) of\n    "on_hold" -> Right BookingOnHold\n    "confirmed" -> Right BookingConfirmed\n    "scheduled" -> Right BookingScheduled\n    "in_progress" -> Right BookingInProgress\n    "balance_due" -> Right BookingBalanceDue\n    "completed" -> Right BookingCompleted\n    "reschedule_requested" -> Right BookingRescheduleRequested\n    "cancellation_requested" -> Right BookingCancellationRequested\n    "cancelled" -> Right BookingCancelled\n    "no_show" -> Right BookingNoShow\n    "overtime_review" -> Right BookingOvertimeReview\n    "disputed" -> Right BookingDisputed\n    "expired" -> Right BookingExpired\n    _ -> Left "Unknown service booking state"',
     'parseServiceBookingState raw =\n  case T.toLower (T.strip raw) of\n    "n_hold" -> Right BookingOnHold\n    "confirmed" -> Right BookingConfirmed\n    "scheduled" -> Right BookingScheduled\n    "in_progress" -> Right BookingInProgress\n    "balance_due" -> Right BookingBalanceDue\n    "completed" -> Right BookingCompleted\n    "reschedule_requested" -> Right BookingRescheduleRequested\n    "cancellation_requested" -> Right BookingCancellationRequested\n    "cancelled" -> Right BookingCancelled\n    "no_show" -> Right BookingNoShow\n    "overtime_review" -> Right BookingOvertimeReview\n    "disputed" -> Right BookingDisputed\n    "expired" -> Right BookingExpired\n    _ -> Left "Unknown service booking state"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseServiceBookingState', value)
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
        'case-1': z3.And(is_('on_hold'), z3.Not(z3.And(ok, payload == m.constructor('BookingOnHold')))),
        'case-2': z3.And(z3.Not(is_('on_hold')), is_('confirmed'), z3.Not(z3.And(ok, payload == m.constructor('BookingConfirmed')))),
        'case-3': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), is_('scheduled'), z3.Not(z3.And(ok, payload == m.constructor('BookingScheduled')))),
        'case-4': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), is_('in_progress'), z3.Not(z3.And(ok, payload == m.constructor('BookingInProgress')))),
        'case-5': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), is_('balance_due'), z3.Not(z3.And(ok, payload == m.constructor('BookingBalanceDue')))),
        'case-6': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), is_('completed'), z3.Not(z3.And(ok, payload == m.constructor('BookingCompleted')))),
        'case-7': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), is_('reschedule_requested'), z3.Not(z3.And(ok, payload == m.constructor('BookingRescheduleRequested')))),
        'case-8': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), is_('cancellation_requested'), z3.Not(z3.And(ok, payload == m.constructor('BookingCancellationRequested')))),
        'case-9': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), is_('cancelled'), z3.Not(z3.And(ok, payload == m.constructor('BookingCancelled')))),
        'case-10': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), z3.Not(is_('cancelled')), is_('no_show'), z3.Not(z3.And(ok, payload == m.constructor('BookingNoShow')))),
        'case-11': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), z3.Not(is_('cancelled')), z3.Not(is_('no_show')), is_('overtime_review'), z3.Not(z3.And(ok, payload == m.constructor('BookingOvertimeReview')))),
        'case-12': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), z3.Not(is_('cancelled')), z3.Not(is_('no_show')), z3.Not(is_('overtime_review')), is_('disputed'), z3.Not(z3.And(ok, payload == m.constructor('BookingDisputed')))),
        'case-13': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), z3.Not(is_('cancelled')), z3.Not(is_('no_show')), z3.Not(is_('overtime_review')), z3.Not(is_('disputed')), is_('expired'), z3.Not(z3.And(ok, payload == m.constructor('BookingExpired')))),
        'other-texts': z3.And(z3.Not(is_('on_hold')), z3.Not(is_('confirmed')), z3.Not(is_('scheduled')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('reschedule_requested')), z3.Not(is_('cancellation_requested')), z3.Not(is_('cancelled')), z3.Not(is_('no_show')), z3.Not(is_('overtime_review')), z3.Not(is_('disputed')), z3.Not(is_('expired')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown service booking state')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('On_hOLd')), z3.And(ok, payload == m.constructor('BookingOnHold'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('confirmed')), z3.And(ok, payload == m.constructor('BookingConfirmed'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('scheduled   ')), z3.And(ok, payload == m.constructor('BookingScheduled'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
