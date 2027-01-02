#!/usr/bin/env python3
"""Source-derived contract of validatePartySelectorLimit in TDF.Server.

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

CONTRACT = 'formal/system/server-validate-party-selector-limit-function.json'
SCRIPT = 'scripts/verify-server-validate-party-selector-limit.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('16-for-15',
     'validatePartySelectorLimit raw =\n  let value = fromMaybe 15 raw\n  in if value >= 1 && value <= 20\n       then Right value\n       else Left err400 { errBody = "limit must be between 1 and 20" }',
     'validatePartySelectorLimit raw =\n  let value = fromMaybe 16 raw\n  in if value >= 1 && value <= 20\n       then Right value\n       else Left err400 { errBody = "limit must be between 1 and 20" }', 'outcome-1'),
    ('2-for-1',
     'validatePartySelectorLimit raw =\n  let value = fromMaybe 15 raw\n  in if value >= 1 && value <= 20\n       then Right value\n       else Left err400 { errBody = "limit must be between 1 and 20" }',
     'validatePartySelectorLimit raw =\n  let value = fromMaybe 15 raw\n  in if value >= 2 && value <= 20\n       then Right value\n       else Left err400 { errBody = "limit must be between 1 and 20" }', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Maybe Int')
    found = m.call('validatePartySelectorLimit', value)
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
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, payload == 15))),
        'outcome-2': z3.And(z3.And(given, z3.Or(number <= 0, number >= 21)), z3.Not(refusal(400, [lit('limit must be between 1 and 20')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 20)), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, payload == 15)),
        'outcome-2': z3.And(given, number == 21, refusal(400, [lit('limit must be between 1 and 20')])),
        'outcome-3': z3.And(given, number == 20, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
