#!/usr/bin/env python3
"""Source-derived contract of validateSocialEventsListOffset and maxSocialEventsListOffset in TDF.Server.SocialEventsHandlers.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). maxSocialEventsListOffset is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-social-events-list-offset-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-social-events-list-offset.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('1-for-0',
     'validateSocialEventsListOffset Nothing = Right 0\nvalidateSocialEventsListOffset (Just rawOffset)\n    | rawOffset < 0 =\n        Left err400{errBody = "offset must be greater than or equal to 0"}\n    | rawOffset > maxSocialEventsListOffset =\n        Left err400{errBody = "offset must be 10000 or fewer"}\n    | otherwise =\n        Right rawOffset',
     'validateSocialEventsListOffset Nothing = Right 1\nvalidateSocialEventsListOffset (Just rawOffset)\n    | rawOffset < 0 =\n        Left err400{errBody = "offset must be greater than or equal to 0"}\n    | rawOffset > maxSocialEventsListOffset =\n        Left err400{errBody = "offset must be 10000 or fewer"}\n    | otherwise =\n        Right rawOffset', 'outcome-1'),
    ('at-most-for-below',
     'validateSocialEventsListOffset Nothing = Right 0\nvalidateSocialEventsListOffset (Just rawOffset)\n    | rawOffset < 0 =\n        Left err400{errBody = "offset must be greater than or equal to 0"}\n    | rawOffset > maxSocialEventsListOffset =\n        Left err400{errBody = "offset must be 10000 or fewer"}\n    | otherwise =\n        Right rawOffset',
     'validateSocialEventsListOffset Nothing = Right 0\nvalidateSocialEventsListOffset (Just rawOffset)\n    | rawOffset <= 0 =\n        Left err400{errBody = "offset must be greater than or equal to 0"}\n    | rawOffset > maxSocialEventsListOffset =\n        Left err400{errBody = "offset must be 10000 or fewer"}\n    | otherwise =\n        Right rawOffset', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxSocialEventsListOffset')
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateSocialEventsListOffset', value)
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
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, payload == 0))),
        'outcome-2': z3.And(z3.And(given, number <= -1), z3.Not(refusal(400, [lit('offset must be greater than or equal to 0')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 0, number <= 10000)), z3.Not(z3.And(accepted, payload == number))),
        'outcome-4': z3.And(z3.And(given, number >= 10001), z3.Not(refusal(400, [lit('offset must be 10000 or fewer')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, payload == 0)),
        'outcome-2': z3.And(given, number == -1, refusal(400, [lit('offset must be greater than or equal to 0')])),
        'outcome-3': z3.And(given, number == 10000, z3.And(accepted, payload == number)),
        'outcome-4': z3.And(given, number == 10001, refusal(400, [lit('offset must be 10000 or fewer')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
