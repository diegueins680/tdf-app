#!/usr/bin/env python3
"""Source-derived contract of validateEventImageUploadSize and maxEventImageUploadBytes in TDF.Server.SocialEventsHandlers.

The input is an integer of any size. The second parameter is the name of the
field: any text. The claims hold for every such name. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). maxEventImageUploadBytes is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-event-image-upload-size-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-event-image-upload-size.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('1-for-0',
     'validateEventImageUploadSize size\n    | size < 0 =\n        Left err400{errBody = "event image upload size is invalid"}\n    | size == 0 =\n        Left err400{errBody = "event image upload must not be empty"}\n    | size > maxEventImageUploadBytes =\n        Left err400{errBody = "event image upload must be 10 MB or smaller"}\n    | otherwise =\n        Right ()',
     'validateEventImageUploadSize size\n    | size < 1 =\n        Left err400{errBody = "event image upload size is invalid"}\n    | size == 0 =\n        Left err400{errBody = "event image upload must not be empty"}\n    | size > maxEventImageUploadBytes =\n        Left err400{errBody = "event image upload must be 10 MB or smaller"}\n    | otherwise =\n        Right ()', 'outcome-2'),
    ('at-least-for-above',
     'validateEventImageUploadSize size\n    | size < 0 =\n        Left err400{errBody = "event image upload size is invalid"}\n    | size == 0 =\n        Left err400{errBody = "event image upload must not be empty"}\n    | size > maxEventImageUploadBytes =\n        Left err400{errBody = "event image upload must be 10 MB or smaller"}\n    | otherwise =\n        Right ()',
     'validateEventImageUploadSize size\n    | size < 0 =\n        Left err400{errBody = "event image upload size is invalid"}\n    | size == 0 =\n        Left err400{errBody = "event image upload must not be empty"}\n    | size >= maxEventImageUploadBytes =\n        Left err400{errBody = "event image upload must be 10 MB or smaller"}\n    | otherwise =\n        Right ()', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxEventImageUploadBytes')
    value = m.variable('value', 'Integer')
    found = m.call('validateEventImageUploadSize', value)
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
        'outcome-1': z3.And(z3.And(given, number <= -1), z3.Not(refusal(400, [lit('event image upload size is invalid')]))),
        'outcome-2': z3.And(z3.And(given, number == 0), z3.Not(refusal(400, [lit('event image upload must not be empty')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 10485760)), z3.Not(accepted)),
        'outcome-4': z3.And(z3.And(given, number >= 10485761), z3.Not(refusal(400, [lit('event image upload must be 10 MB or smaller')]))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == -1, refusal(400, [lit('event image upload size is invalid')])),
        'outcome-2': z3.And(given, number == 0, refusal(400, [lit('event image upload must not be empty')])),
        'outcome-3': z3.And(given, number == 10485760, accepted),
        'outcome-4': z3.And(given, number == 10485761, refusal(400, [lit('event image upload must be 10 MB or smaller')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
