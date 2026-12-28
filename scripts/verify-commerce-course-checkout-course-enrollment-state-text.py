#!/usr/bin/env python3
"""Source-derived contract of courseEnrollmentStateText in TDF.Commerce.CourseCheckout.

The value ranges over the constructors of CourseEnrollmentState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-course-checkout-course-enrollment-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-course-checkout-course-enrollment-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CourseCheckout.hs'
MUTATIONS = (
    ('changed-value-1',
     'courseEnrollmentStateText state = case state of\n  EnrollmentSeatHeld -> "seat_held"\n  EnrollmentEnrolled -> "enrolled"\n  EnrollmentWaitlisted -> "waitlisted"\n  EnrollmentTransferRequested -> "transfer_requested"\n  EnrollmentTransferred -> "transferred"\n  EnrollmentCancelled -> "cancelled"\n  EnrollmentCompleted -> "completed"\n  EnrollmentExpired -> "expired"',
     'courseEnrollmentStateText state = case state of\n  EnrollmentSeatHeld -> "seat_heldx"\n  EnrollmentEnrolled -> "enrolled"\n  EnrollmentWaitlisted -> "waitlisted"\n  EnrollmentTransferRequested -> "transfer_requested"\n  EnrollmentTransferred -> "transferred"\n  EnrollmentCancelled -> "cancelled"\n  EnrollmentCompleted -> "completed"\n  EnrollmentExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'courseEnrollmentStateText state = case state of\n  EnrollmentSeatHeld -> "seat_held"\n  EnrollmentEnrolled -> "enrolled"\n  EnrollmentWaitlisted -> "waitlisted"\n  EnrollmentTransferRequested -> "transfer_requested"\n  EnrollmentTransferred -> "transferred"\n  EnrollmentCancelled -> "cancelled"\n  EnrollmentCompleted -> "completed"\n  EnrollmentExpired -> "expired"',
     'courseEnrollmentStateText state = case state of\n  EnrollmentSeatHeld -> "seat_held"\n  EnrollmentEnrolled -> "enrolledx"\n  EnrollmentWaitlisted -> "waitlisted"\n  EnrollmentTransferRequested -> "transfer_requested"\n  EnrollmentTransferred -> "transferred"\n  EnrollmentCancelled -> "cancelled"\n  EnrollmentCompleted -> "completed"\n  EnrollmentExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'CourseEnrollmentState')
    found = m.call('courseEnrollmentStateText', value)
    other = m.variable('other', 'CourseEnrollmentState')
    other_found = m.call('courseEnrollmentStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('EnrollmentSeatHeld')), z3.Not(found.term == z3.StringVal('seat_held'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('EnrollmentEnrolled')), z3.Not(found.term == z3.StringVal('enrolled'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('EnrollmentWaitlisted')), z3.Not(found.term == z3.StringVal('waitlisted'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('EnrollmentTransferRequested')), z3.Not(found.term == z3.StringVal('transfer_requested'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('EnrollmentTransferred')), z3.Not(found.term == z3.StringVal('transferred'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('EnrollmentCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('EnrollmentCompleted')), z3.Not(found.term == z3.StringVal('completed'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('EnrollmentExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'enrollment-seat-held': z3.And(value.term == m.constructor('EnrollmentSeatHeld'), found.term == z3.StringVal('seat_held')),
        'enrollment-enrolled': z3.And(value.term == m.constructor('EnrollmentEnrolled'), found.term == z3.StringVal('enrolled')),
        'enrollment-waitlisted': z3.And(value.term == m.constructor('EnrollmentWaitlisted'), found.term == z3.StringVal('waitlisted')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
