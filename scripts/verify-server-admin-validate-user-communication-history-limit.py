#!/usr/bin/env python3
"""Source-derived contract of validateUserCommunicationHistoryLimit in TDF.ServerAdmin.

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

CONTRACT = 'formal/system/server-admin-validate-user-communication-history-limit-function.json'
SCRIPT = 'scripts/verify-server-admin-validate-user-communication-history-limit.py'
SOURCE = 'tdf-hq/src/TDF/ServerAdmin.hs'
MUTATIONS = (
    ('151-for-150',
     'validateUserCommunicationHistoryLimit Nothing = Right 150\nvalidateUserCommunicationHistoryLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 300 =\n      Left err400 { errBody = "limit must be between 1 and 300" }\n  | otherwise = Right rawLimit',
     'validateUserCommunicationHistoryLimit Nothing = Right 151\nvalidateUserCommunicationHistoryLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 300 =\n      Left err400 { errBody = "limit must be between 1 and 300" }\n  | otherwise = Right rawLimit', 'outcome-1'),
    ('2-for-1',
     'validateUserCommunicationHistoryLimit Nothing = Right 150\nvalidateUserCommunicationHistoryLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > 300 =\n      Left err400 { errBody = "limit must be between 1 and 300" }\n  | otherwise = Right rawLimit',
     'validateUserCommunicationHistoryLimit Nothing = Right 150\nvalidateUserCommunicationHistoryLimit (Just rawLimit)\n  | rawLimit < 2 || rawLimit > 300 =\n      Left err400 { errBody = "limit must be between 1 and 300" }\n  | otherwise = Right rawLimit', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateUserCommunicationHistoryLimit', value)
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
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, payload == 150))),
        'outcome-2': z3.And(z3.And(given, z3.Or(number <= 0, number >= 301)), z3.Not(refusal(400, [lit('limit must be between 1 and 300')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 300)), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, payload == 150)),
        'outcome-2': z3.And(given, number == 301, refusal(400, [lit('limit must be between 1 and 300')])),
        'outcome-3': z3.And(given, number == 300, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
