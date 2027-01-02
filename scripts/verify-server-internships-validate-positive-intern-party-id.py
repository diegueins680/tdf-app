#!/usr/bin/env python3
"""Source-derived contract of validatePositiveInternPartyId in TDF.ServerInternships.

The input is a 64-bit integer. The first parameter is the name of the field:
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

CONTRACT = 'formal/system/server-internships-validate-positive-intern-party-id-function.json'
SCRIPT = 'scripts/verify-server-internships-validate-positive-intern-party-id.py'
SOURCE = 'tdf-hq/src/TDF/ServerInternships.hs'
MUTATIONS = (
    ('1-for-0',
     'validatePositiveInternPartyId fieldName rawPartyId\n  | rawPartyId > 0 = Right rawPartyId\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " must be a positive integer"))\n        }',
     'validatePositiveInternPartyId fieldName rawPartyId\n  | rawPartyId > 1 = Right rawPartyId\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " must be a positive integer"))\n        }', 'outcome-2'),
    ('at-least-for-above',
     'validatePositiveInternPartyId fieldName rawPartyId\n  | rawPartyId > 0 = Right rawPartyId\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " must be a positive integer"))\n        }',
     'validatePositiveInternPartyId fieldName rawPartyId\n  | rawPartyId >= 0 = Right rawPartyId\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " must be a positive integer"))\n        }', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    label = m.text_input('label')
    value = m.variable('value', 'Int64')
    found = m.call('validatePositiveInternPartyId', label, value)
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
        'outcome-1': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [label, lit(' must be a positive integer')]))),
        'outcome-2': z3.And(z3.And(given, number >= 1), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 0, refusal(400, [label, lit(' must be a positive integer')])),
        'outcome-2': z3.And(given, number == 1, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
