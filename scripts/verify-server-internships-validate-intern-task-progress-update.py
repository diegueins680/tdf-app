#!/usr/bin/env python3
"""Source-derived contract of validateInternTaskProgressUpdate in TDF.ServerInternships.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-internships-validate-intern-task-progress-update-function.json'
SCRIPT = 'scripts/verify-server-internships-validate-intern-task-progress-update.py'
SOURCE = 'tdf-hq/src/TDF/ServerInternships.hs'
MUTATIONS = (
    ('1-for-0',
     'validateInternTaskProgressUpdate Nothing = Right Nothing\nvalidateInternTaskProgressUpdate (Just rawProgress)\n  | rawProgress < 0 || rawProgress > 100 =\n      Left err400 { errBody = "taskProgress must be between 0 and 100" }\n  | otherwise =\n      Right (Just rawProgress)',
     'validateInternTaskProgressUpdate Nothing = Right Nothing\nvalidateInternTaskProgressUpdate (Just rawProgress)\n  | rawProgress < 1 || rawProgress > 100 =\n      Left err400 { errBody = "taskProgress must be between 0 and 100" }\n  | otherwise =\n      Right (Just rawProgress)', 'outcome-3'),
    ('101-for-100',
     'validateInternTaskProgressUpdate Nothing = Right Nothing\nvalidateInternTaskProgressUpdate (Just rawProgress)\n  | rawProgress < 0 || rawProgress > 100 =\n      Left err400 { errBody = "taskProgress must be between 0 and 100" }\n  | otherwise =\n      Right (Just rawProgress)',
     'validateInternTaskProgressUpdate Nothing = Right Nothing\nvalidateInternTaskProgressUpdate (Just rawProgress)\n  | rawProgress < 0 || rawProgress > 101 =\n      Left err400 { errBody = "taskProgress must be between 0 and 100" }\n  | otherwise =\n      Right (Just rawProgress)', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateInternTaskProgressUpdate', value)
    given, number = value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'outcome-2': z3.And(z3.And(given, z3.Or(number <= -1, number >= 101)), z3.Not(refusal(400, [lit('taskProgress must be between 0 and 100')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 0, number <= 100)), z3.Not(z3.And(accepted, payload[0], payload[1] == number))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, z3.Not(payload[0]))),
        'outcome-2': z3.And(given, number == 101, refusal(400, [lit('taskProgress must be between 0 and 100')])),
        'outcome-3': z3.And(given, number == 100, z3.And(accepted, payload[0], payload[1] == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
