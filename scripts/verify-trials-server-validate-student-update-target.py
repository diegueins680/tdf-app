#!/usr/bin/env python3
"""Source-derived contract of validateStudentUpdateTarget in TDF.Trials.Server.

The inputs are, in order: a Boolean; a Boolean; a Boolean. A refusal is an
error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/trials-server-validate-student-update-target-function.json'
SCRIPT = 'scripts/verify-trials-server-validate-student-update-target.py'
SOURCE = 'tdf-hq/src/TDF/Trials/Server.hs'
MUTATIONS = (
    ('or-for-and',
     'validateStudentUpdateTarget isStaff targetIsStudent actorOwnsStudent\n  | isStaff && targetIsStudent = Right ()\n  | isStaff = Left err404 { errBody = "Student not found" }\n  | actorOwnsStudent = Right ()\n  | otherwise = Left err403',
     'validateStudentUpdateTarget isStaff targetIsStudent actorOwnsStudent\n  | isStaff || targetIsStudent = Right ()\n  | isStaff = Left err404 { errBody = "Student not found" }\n  | actorOwnsStudent = Right ()\n  | otherwise = Left err403', 'outcome-2'),
    ('err422-for-err403',
     'validateStudentUpdateTarget isStaff targetIsStudent actorOwnsStudent\n  | isStaff && targetIsStudent = Right ()\n  | isStaff = Left err404 { errBody = "Student not found" }\n  | actorOwnsStudent = Right ()\n  | otherwise = Left err403',
     'validateStudentUpdateTarget isStaff targetIsStudent actorOwnsStudent\n  | isStaff && targetIsStudent = Right ()\n  | isStaff = Left err404 { errBody = "Student not found" }\n  | actorOwnsStudent = Right ()\n  | otherwise = Left err422', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'Bool')
    p2 = m.variable('p2', 'Bool')
    p3 = m.variable('p3', 'Bool')
    found = m.call('validateStudentUpdateTarget', p1, p2, p3)
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.Or(z3.And(p1.term, p2.term), z3.And(z3.Not(p1.term), p3.term)), z3.Not(accepted)),
        'outcome-2': z3.And(z3.And(p1.term, z3.Not(p2.term)), z3.Not(refusal(404, [lit('Student not found')]))),
        'outcome-3': z3.And(z3.And(z3.Not(p1.term), z3.Not(p3.term)), z3.Not(refusal(403, [lit('')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term, p2.term, p3.term), accepted),
        'outcome-2': z3.And(z3.And(p1.term, z3.Not(p2.term), p3.term), refusal(404, [lit('Student not found')])),
        'outcome-3': z3.And(z3.And(z3.Not(p1.term), p2.term, z3.Not(p3.term)), refusal(403, [lit('')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
