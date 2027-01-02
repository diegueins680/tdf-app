#!/usr/bin/env python3
"""Source-derived contract of validatePartySelectorCursor in TDF.Server.

The input is a 64-bit integer. The second parameter is the name of the field:
any text. The claims hold for every such name. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-party-selector-cursor-function.json'
SCRIPT = 'scripts/verify-server-validate-party-selector-cursor.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('1-for-0',
     'validatePartySelectorCursor value\n  | value > 0 && value <= 800 = Right value\n  | otherwise = Left err400 { errBody = "cursor is invalid" }',
     'validatePartySelectorCursor value\n  | value > 1 && value <= 800 = Right value\n  | otherwise = Left err400 { errBody = "cursor is invalid" }', 'outcome-2'),
    ('801-for-800',
     'validatePartySelectorCursor value\n  | value > 0 && value <= 800 = Right value\n  | otherwise = Left err400 { errBody = "cursor is invalid" }',
     'validatePartySelectorCursor value\n  | value > 0 && value <= 801 = Right value\n  | otherwise = Left err400 { errBody = "cursor is invalid" }', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int64')
    found = m.call('validatePartySelectorCursor', value)
    given, number = z3.BoolVal(True), value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(given, z3.Or(number <= 0, number >= 801)), z3.Not(refusal(400, [lit('cursor is invalid')]))),
        'outcome-2': z3.And(z3.And(given, z3.And(number >= 1, number <= 800)), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 801, refusal(400, [lit('cursor is invalid')])),
        'outcome-2': z3.And(given, number == 800, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
