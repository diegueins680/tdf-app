#!/usr/bin/env python3
"""Source-derived contract of validatePasswordChangeAuthToken and invalidPasswordChangeAuthTokenChar and passwordChangeAuthTokenMaxLength in TDF.ServerAuth.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). invalidPasswordChangeAuthTokenChar,
passwordChangeAuthTokenMaxLength are read from the same module. An unrecognized
shape fails closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-auth-validate-password-change-auth-token-function.json'
SCRIPT = 'scripts/verify-server-auth-validate-password-change-auth-token.py'
SOURCE = 'tdf-hq/src/TDF/ServerAuth.hs'
MUTATIONS = (
    ('any-x-for-null',
     'validatePasswordChangeAuthToken token\n  | T.null token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | T.length token > passwordChangeAuthTokenMaxLength =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 "Authorization token must be 512 characters or fewer")\n        }\n  | T.any invalidPasswordChangeAuthTokenChar token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | otherwise = Right token',
     'validatePasswordChangeAuthToken token\n  | T.any (== \'x\') token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | T.length token > passwordChangeAuthTokenMaxLength =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 "Authorization token must be 512 characters or fewer")\n        }\n  | T.any invalidPasswordChangeAuthTokenChar token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | otherwise = Right token', 'present-when'),
    ('1-length-for-length',
     'validatePasswordChangeAuthToken token\n  | T.null token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | T.length token > passwordChangeAuthTokenMaxLength =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 "Authorization token must be 512 characters or fewer")\n        }\n  | T.any invalidPasswordChangeAuthTokenChar token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | otherwise = Right token',
     'validatePasswordChangeAuthToken token\n  | T.null token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | 1 + T.length token > passwordChangeAuthTokenMaxLength =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 "Authorization token must be 512 characters or fewer")\n        }\n  | T.any invalidPasswordChangeAuthTokenChar token =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "Authorization header must be Bearer <token>")\n        }\n  | otherwise = Right token', 'result-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('invalidPasswordChangeAuthTokenChar')
    m.use('passwordChangeAuthTokenMaxLength')
    value = m.text_input('value')
    text = value.term
    found = m.call('validatePasswordChangeAuthToken', value)
    accepted, payload, status, body = found.term
    present, result = accepted, payload
    whole = result
    before = result.offset - text.offset
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    same = lambda run, characters: fc.hs.same_text(fc.hs.Value(run, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(status == code, same_runs(body, pieces))
    given_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 43), (45, 58), (60, 91), (93, 126))])
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 43), (45, 58), (60, 91), (93, 126))])
    claims = {
        'present-when': present != z3.And(z3.And(text.length >= 1, text.length <= 512), every(text, given_allowed)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(before == 0, text.length - before - result.length == 0))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 512), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('Authorization header must be Bearer <token>')]), refusal(400, [lit('Authorization token must be 512 characters or fewer')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, ' ')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('Authorization header must be Bearer <token>')]), same(text, ' ')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('Authorization token must be 512 characters or fewer')]), same(text, '                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                a')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
