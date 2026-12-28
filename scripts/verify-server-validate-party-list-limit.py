#!/usr/bin/env python3
"""Source-derived contract of validatePartyListLimit and maxPartyListLimit in TDF.Server.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). maxPartyListLimit is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-party-list-limit-function.json'
SCRIPT = 'scripts/verify-server-validate-party-list-limit.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('201-for-200',
     'validatePartyListLimit Nothing = Right 200\nvalidatePartyListLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > maxPartyListLimit =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit',
     'validatePartyListLimit Nothing = Right 201\nvalidatePartyListLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > maxPartyListLimit =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit', 'outcome-1'),
    ('2-for-1',
     'validatePartyListLimit Nothing = Right 200\nvalidatePartyListLimit (Just rawLimit)\n  | rawLimit < 1 || rawLimit > maxPartyListLimit =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit',
     'validatePartyListLimit Nothing = Right 200\nvalidatePartyListLimit (Just rawLimit)\n  | rawLimit < 2 || rawLimit > maxPartyListLimit =\n      Left err400 { errBody = "limit must be between 1 and 500" }\n  | otherwise =\n      Right rawLimit', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxPartyListLimit')
    value = m.variable('value', 'Maybe Int')
    found = m.call('validatePartyListLimit', value)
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
        'outcome-2': z3.And(z3.And(given, z3.Or(number <= 0, number >= 501)), z3.Not(refusal(400, [lit('limit must be between 1 and 500')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 500)), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, payload == 200)),
        'outcome-2': z3.And(given, number == 501, refusal(400, [lit('limit must be between 1 and 500')])),
        'outcome-3': z3.And(given, number == 500, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
