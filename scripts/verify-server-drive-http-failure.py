#!/usr/bin/env python3
"""Source-derived contract of driveHttpFailure in TDF.Server.

The input is a 64-bit integer. The second parameter is the name of the field:
any text. The claims hold for every such name. A refusal is an error of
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

CONTRACT = 'formal/system/server-drive-http-failure-function.json'
SCRIPT = 'scripts/verify-server-drive-http-failure.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('402-for-401',
     'driveHttpFailure code | code == 401 = err401\n                      | code == 403 = err403\n                      | code == 404 = err404\n                      | code == 409 = err409\n                      | code == 429 = err429\n                      | otherwise = err502',
     'driveHttpFailure code | code == 402 = err401\n                      | code == 403 = err403\n                      | code == 404 = err404\n                      | code == 409 = err409\n                      | code == 429 = err429\n                      | otherwise = err502', 'outcome-1'),
    ('404-for-403',
     'driveHttpFailure code | code == 401 = err401\n                      | code == 403 = err403\n                      | code == 404 = err404\n                      | code == 409 = err409\n                      | code == 429 = err429\n                      | otherwise = err502',
     'driveHttpFailure code | code == 401 = err401\n                      | code == 404 = err403\n                      | code == 404 = err404\n                      | code == 409 = err409\n                      | code == 429 = err429\n                      | otherwise = err502', 'outcome-3'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int')
    found = m.call('driveHttpFailure', value)
    given, number = z3.BoolVal(True), value.term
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
        'outcome-1': z3.And(z3.And(given, z3.Or(number <= 400, number == 402, z3.And(number >= 405, number <= 408), z3.And(number >= 410, number <= 428), number >= 430)), z3.Not(refusal(502, [lit('')]))),
        'outcome-2': z3.And(z3.And(given, number == 401), z3.Not(refusal(401, [lit('')]))),
        'outcome-3': z3.And(z3.And(given, number == 403), z3.Not(refusal(403, [lit('')]))),
        'outcome-4': z3.And(z3.And(given, number == 404), z3.Not(refusal(404, [lit('')]))),
        'outcome-5': z3.And(z3.And(given, number == 409), z3.Not(refusal(409, [lit('')]))),
        'outcome-6': z3.And(z3.And(given, number == 429), z3.Not(refusal(429, [lit('')]))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 430, refusal(502, [lit('')])),
        'outcome-2': z3.And(given, number == 401, refusal(401, [lit('')])),
        'outcome-3': z3.And(given, number == 403, refusal(403, [lit('')])),
        'outcome-4': z3.And(given, number == 404, refusal(404, [lit('')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
