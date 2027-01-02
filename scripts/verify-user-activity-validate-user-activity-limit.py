#!/usr/bin/env python3
"""Source-derived contract of validateUserActivityLimit and maxActivityLimit and defaultActivityLimit in TDF.UserActivity.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). maxActivityLimit, defaultActivityLimit are read from the same
module. An unrecognized shape fails closed. What callers do with the outcome
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/user-activity-validate-user-activity-limit-function.json'
SCRIPT = 'scripts/verify-user-activity-validate-user-activity-limit.py'
SOURCE = 'tdf-hq/src/TDF/UserActivity.hs'
MUTATIONS = (
    ('2-for-1',
     'validateUserActivityLimit rawLimit =\n  case rawLimit of\n    Nothing -> Right defaultActivityLimit\n    Just limit\n      | limit < 1 ->\n          Left err400 { errBody = "activity limit must be at least 1" }\n      | limit > maxActivityLimit ->\n          Left err400 { errBody = "activity limit must be 1000 or fewer" }\n      | otherwise ->\n          Right limit',
     'validateUserActivityLimit rawLimit =\n  case rawLimit of\n    Nothing -> Right defaultActivityLimit\n    Just limit\n      | limit < 2 ->\n          Left err400 { errBody = "activity limit must be at least 1" }\n      | limit > maxActivityLimit ->\n          Left err400 { errBody = "activity limit must be 1000 or fewer" }\n      | otherwise ->\n          Right limit', 'outcome-3'),
    ('changed-message-bfc7',
     'validateUserActivityLimit rawLimit =\n  case rawLimit of\n    Nothing -> Right defaultActivityLimit\n    Just limit\n      | limit < 1 ->\n          Left err400 { errBody = "activity limit must be at least 1" }\n      | limit > maxActivityLimit ->\n          Left err400 { errBody = "activity limit must be 1000 or fewer" }\n      | otherwise ->\n          Right limit',
     'validateUserActivityLimit rawLimit =\n  case rawLimit of\n    Nothing -> Right defaultActivityLimit\n    Just limit\n      | limit < 1 ->\n          Left err400 { errBody = "activity limit must be at least 1x" }\n      | limit > maxActivityLimit ->\n          Left err400 { errBody = "activity limit must be 1000 or fewer" }\n      | otherwise ->\n          Right limit', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxActivityLimit')
    m.use('defaultActivityLimit')
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateUserActivityLimit', value)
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
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, payload == 200))),
        'outcome-2': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('activity limit must be at least 1')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 1000)), z3.Not(z3.And(accepted, payload == number))),
        'outcome-4': z3.And(z3.And(given, number >= 1001), z3.Not(refusal(400, [lit('activity limit must be 1000 or fewer')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, payload == 200)),
        'outcome-2': z3.And(given, number == 0, refusal(400, [lit('activity limit must be at least 1')])),
        'outcome-3': z3.And(given, number == 1000, z3.And(accepted, payload == number)),
        'outcome-4': z3.And(given, number == 1001, refusal(400, [lit('activity limit must be 1000 or fewer')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
