#!/usr/bin/env python3
"""Source-derived contract of validateCourseRegistrationListLimit in TDF.Server.

The inputs are, in order: a 64-bit integer; an optional number (when given, a
64-bit integer). A refusal is an error of Servant: its status is the number in
the name of the error, and its message is the body, read as text (a literal
body is ASCII, so its bytes are its characters). An unrecognized shape fails
closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-course-registration-list-limit-function.json'
SCRIPT = 'scripts/verify-server-validate-course-registration-list-limit.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('2-for-1',
     'validateCourseRegistrationListLimit defaultLimit Nothing = Right defaultLimit\nvalidateCourseRegistrationListLimit _ (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 500 =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit',
     'validateCourseRegistrationListLimit defaultLimit Nothing = Right defaultLimit\nvalidateCourseRegistrationListLimit _ (Just rawLimit)\n  | rawLimit < 2 || rawLimit > 500 =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit', 'outcome-3'),
    ('501-for-500',
     'validateCourseRegistrationListLimit defaultLimit Nothing = Right defaultLimit\nvalidateCourseRegistrationListLimit _ (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 500 =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit',
     'validateCourseRegistrationListLimit defaultLimit Nothing = Right defaultLimit\nvalidateCourseRegistrationListLimit _ (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 501 =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'Int')
    g1, n1 = z3.BoolVal(True), p1.term
    p2 = m.variable('p2', 'Maybe Int')
    g2, n2 = p2.term
    found = m.call('validateCourseRegistrationListLimit', p1, p2)
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(z3.And(g1, z3.Or(n1 <= 0, z3.And(n1 >= 2, n1 <= 499), n1 >= 501)), z3.Not(g2)), z3.Not(z3.And(accepted, payload == n1))),
        'outcome-2': z3.And(z3.And(z3.And(g2, z3.Or(n2 <= 0, n2 >= 501))), z3.Not(refusal(400, [lit('limit must be between 1 and 500')]))),
        'outcome-3': z3.And(z3.Or(z3.And(z3.And(g1, n1 == 1), z3.Not(g2)), z3.And(z3.And(g2, n2 == 1))), z3.Not(z3.And(accepted, payload == 1))),
        'outcome-4': z3.And(z3.And(z3.And(g2, z3.And(n2 >= 2, n2 <= 499))), z3.Not(z3.And(accepted, payload == n2))),
        'outcome-5': z3.And(z3.Or(z3.And(z3.And(g1, n1 == 500), z3.Not(g2)), z3.And(z3.And(g2, n2 == 500))), z3.Not(z3.And(accepted, payload == 500))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(z3.And(g1, n1 <= 0), z3.Not(g2)), z3.And(accepted, payload == n1)),
        'outcome-2': z3.And(z3.And(z3.And(g1, n1 <= 0), z3.And(g2, n2 <= 0)), refusal(400, [lit('limit must be between 1 and 500')])),
        'outcome-3': z3.And(z3.And(z3.And(g1, n1 <= 0), z3.And(g2, n2 == 1)), z3.And(accepted, payload == 1)),
        'outcome-4': z3.And(z3.And(z3.And(g1, n1 <= 0), z3.And(g2, z3.And(n2 >= 2, n2 <= 499))), z3.And(accepted, payload == n2)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
