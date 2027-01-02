#!/usr/bin/env python3
"""Source-derived contract of eventImageUploadFormServerError in TDF.Server.SocialEventsHandlers.

The input is any text. The claims hold for every text. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. When callers raise the error
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-event-image-upload-form-server-error-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-event-image-upload-form-server-error.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('err422-for-err400',
     'eventImageUploadFormServerError message =\n    err400{errBody = BL.fromStrict (TE.encodeUtf8 message)}',
     'eventImageUploadFormServerError message =\n    err422{errBody = BL.fromStrict (TE.encodeUtf8 message)}', 'outcome-1'),
    ('err404-for-err400',
     'eventImageUploadFormServerError message =\n    err400{errBody = BL.fromStrict (TE.encodeUtf8 message)}',
     'eventImageUploadFormServerError message =\n    err404{errBody = BL.fromStrict (TE.encodeUtf8 message)}', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    label = m.text_input('label')
    found = m.call('eventImageUploadFormServerError', label)
    status, body = found.term
    accepted = z3.BoolVal(False)
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.BoolVal(True), z3.Not(refusal(400, [label]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.BoolVal(True), refusal(400, [label])),
        'a-given-text': z3.And(fc.hs.identical(label, lit('not found')), refusal(400, [label])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
