#!/usr/bin/env python3
"""Source-derived contract of validateSocialReplyIdentifier and isHiddenSocialReplyIdentifierChar in TDF.ServerExtra.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is an error of Servant: its status is the number in the
name of the error, and its message is the body, read as text (a literal body is
ASCII, so its bytes are its characters). isHiddenSocialReplyIdentifierChar is
read from the same module. An unrecognized shape fails closed. What callers do
with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-validate-social-reply-identifier-function.json'
SCRIPT = 'scripts/verify-server-extra-validate-social-reply-identifier.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('changed-test-f7d8',
     'validateSocialReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain whitespace")) }\n  | T.any isControl value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain control characters")) }\n  | T.any isHiddenSocialReplyIdentifierChar value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must not contain hidden formatting characters"))\n        }\n  | T.any (not . isAscii) value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must contain only ASCII characters"))\n        }\n  | T.length value > 256 =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be 256 characters or fewer"))\n        }\n  | otherwise =\n      Right value',
     'validateSocialReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain whitespace")) }\n  | T.any isControl value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain control characters")) }\n  | T.any isHiddenSocialReplyIdentifierChar value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must not contain hidden formatting characters"))\n        }\n  | T.any (isAscii) value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must contain only ASCII characters"))\n        }\n  | T.length value > 256 =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be 256 characters or fewer"))\n        }\n  | otherwise =\n      Right value', 'present-when'),
    ('1-length-for-length',
     'validateSocialReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain whitespace")) }\n  | T.any isControl value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain control characters")) }\n  | T.any isHiddenSocialReplyIdentifierChar value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must not contain hidden formatting characters"))\n        }\n  | T.any (not . isAscii) value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must contain only ASCII characters"))\n        }\n  | T.length value > 256 =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be 256 characters or fewer"))\n        }\n  | otherwise =\n      Right value',
     'validateSocialReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain whitespace")) }\n  | T.any isControl value =\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " must not contain control characters")) }\n  | T.any isHiddenSocialReplyIdentifierChar value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must not contain hidden formatting characters"))\n        }\n  | T.any (not . isAscii) value =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must contain only ASCII characters"))\n        }\n  | 1 + T.length value > 256 =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be 256 characters or fewer"))\n        }\n  | otherwise =\n      Right value', 'result-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isHiddenSocialReplyIdentifierChar')
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('validateSocialReplyIdentifier', label, value)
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
    given_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    claims = {
        'present-when': present != z3.And(z3.And(text.length >= 0, text.length <= 256), every(text, given_allowed)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(before == 0, text.length - before - result.length == 0))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 0, result.length <= 256), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [label, lit(' must be 256 characters or fewer')]), refusal(400, [label, lit(' must contain only ASCII characters')]), refusal(400, [label, lit(' must not contain control characters')]), refusal(400, [label, lit(' must not contain hidden formatting characters')]), refusal(400, [label, lit(' must not contain whitespace')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, ' ')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must be 256 characters or fewer')]), same(text, '00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must contain only ASCII characters')]), same(text, 'ᳮ')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
