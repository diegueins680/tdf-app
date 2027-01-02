#!/usr/bin/env python3
"""Source-derived contract of validateProposalVersionNumber in TDF.ServerProposals.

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

CONTRACT = 'formal/system/server-proposals-validate-proposal-version-number-function.json'
SCRIPT = 'scripts/verify-server-proposals-validate-proposal-version-number.py'
SOURCE = 'tdf-hq/src/TDF/ServerProposals.hs'
MUTATIONS = (
    ('2-for-1',
     'validateProposalVersionNumber rawVersion\n  | rawVersion < 1 =\n      Left err400 { errBody = "version must be a positive integer" }\n  | otherwise = Right rawVersion',
     'validateProposalVersionNumber rawVersion\n  | rawVersion < 2 =\n      Left err400 { errBody = "version must be a positive integer" }\n  | otherwise = Right rawVersion', 'outcome-2'),
    ('err422-for-err400',
     'validateProposalVersionNumber rawVersion\n  | rawVersion < 1 =\n      Left err400 { errBody = "version must be a positive integer" }\n  | otherwise = Right rawVersion',
     'validateProposalVersionNumber rawVersion\n  | rawVersion < 1 =\n      Left err422 { errBody = "version must be a positive integer" }\n  | otherwise = Right rawVersion', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int')
    found = m.call('validateProposalVersionNumber', value)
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
        'outcome-1': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('version must be a positive integer')]))),
        'outcome-2': z3.And(z3.And(given, number >= 1), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 0, refusal(400, [lit('version must be a positive integer')])),
        'outcome-2': z3.And(given, number == 2, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
