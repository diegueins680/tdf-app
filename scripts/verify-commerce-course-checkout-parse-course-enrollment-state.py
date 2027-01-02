#!/usr/bin/env python3
"""Source-derived contract of parseCourseEnrollmentState in TDF.Commerce.CourseCheckout.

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

CONTRACT = 'formal/system/commerce-course-checkout-parse-course-enrollment-state-function.json'
SCRIPT = 'scripts/verify-commerce-course-checkout-parse-course-enrollment-state.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CourseCheckout.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseCourseEnrollmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_held" -> Right EnrollmentSeatHeld\n    "enrolled" -> Right EnrollmentEnrolled\n    "waitlisted" -> Right EnrollmentWaitlisted\n    "transfer_requested" -> Right EnrollmentTransferRequested\n    "transferred" -> Right EnrollmentTransferred\n    "cancelled" -> Right EnrollmentCancelled\n    "completed" -> Right EnrollmentCompleted\n    "expired" -> Right EnrollmentExpired\n    _ -> Left "Unknown course enrollment state"',
     'parseCourseEnrollmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_heldx" -> Right EnrollmentSeatHeld\n    "enrolled" -> Right EnrollmentEnrolled\n    "waitlisted" -> Right EnrollmentWaitlisted\n    "transfer_requested" -> Right EnrollmentTransferRequested\n    "transferred" -> Right EnrollmentTransferred\n    "cancelled" -> Right EnrollmentCancelled\n    "completed" -> Right EnrollmentCompleted\n    "expired" -> Right EnrollmentExpired\n    _ -> Left "Unknown course enrollment state"', 'case-1'),
    ('changed-literal-2',
     'parseCourseEnrollmentState raw =\n  case T.toLower (T.strip raw) of\n    "seat_held" -> Right EnrollmentSeatHeld\n    "enrolled" -> Right EnrollmentEnrolled\n    "waitlisted" -> Right EnrollmentWaitlisted\n    "transfer_requested" -> Right EnrollmentTransferRequested\n    "transferred" -> Right EnrollmentTransferred\n    "cancelled" -> Right EnrollmentCancelled\n    "completed" -> Right EnrollmentCompleted\n    "expired" -> Right EnrollmentExpired\n    _ -> Left "Unknown course enrollment state"',
     'parseCourseEnrollmentState raw =\n  case T.toLower (T.strip raw) of\n    "eat_held" -> Right EnrollmentSeatHeld\n    "enrolled" -> Right EnrollmentEnrolled\n    "waitlisted" -> Right EnrollmentWaitlisted\n    "transfer_requested" -> Right EnrollmentTransferRequested\n    "transferred" -> Right EnrollmentTransferred\n    "cancelled" -> Right EnrollmentCancelled\n    "completed" -> Right EnrollmentCompleted\n    "expired" -> Right EnrollmentExpired\n    _ -> Left "Unknown course enrollment state"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseCourseEnrollmentState', value)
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
        'case-1': z3.And(is_('seat_held'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentSeatHeld')))),
        'case-2': z3.And(z3.Not(is_('seat_held')), is_('enrolled'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentEnrolled')))),
        'case-3': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), is_('waitlisted'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentWaitlisted')))),
        'case-4': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), is_('transfer_requested'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentTransferRequested')))),
        'case-5': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), z3.Not(is_('transfer_requested')), is_('transferred'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentTransferred')))),
        'case-6': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), is_('cancelled'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentCancelled')))),
        'case-7': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('cancelled')), is_('completed'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentCompleted')))),
        'case-8': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('cancelled')), z3.Not(is_('completed')), is_('expired'), z3.Not(z3.And(ok, payload == m.constructor('EnrollmentExpired')))),
        'other-texts': z3.And(z3.Not(is_('seat_held')), z3.Not(is_('enrolled')), z3.Not(is_('waitlisted')), z3.Not(is_('transfer_requested')), z3.Not(is_('transferred')), z3.Not(is_('cancelled')), z3.Not(is_('completed')), z3.Not(is_('expired')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown course enrollment state')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('SEAt_heLd')), z3.And(ok, payload == m.constructor('EnrollmentSeatHeld'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('enrolled')), z3.And(ok, payload == m.constructor('EnrollmentEnrolled'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('  waitlisted')), z3.And(ok, payload == m.constructor('EnrollmentWaitlisted'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
