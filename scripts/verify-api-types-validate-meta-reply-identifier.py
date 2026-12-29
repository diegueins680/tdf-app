#!/usr/bin/env python3
"""Source-derived contract of validateMetaReplyIdentifier and maxMetaReplyIdentifierChars and isAsciiMetaReplyIdentifierChar and isHiddenMetaReplyTextChar in TDF.API.Types.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is a text, its message; the translator writes -1 where an
error would have its status. maxMetaReplyIdentifierChars,
isAsciiMetaReplyIdentifierChar, isHiddenMetaReplyTextChar are read from the
same module. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-types-validate-meta-reply-identifier-function.json'
SCRIPT = 'scripts/verify-api-types-validate-meta-reply-identifier.py'
SOURCE = 'tdf-hq/src/TDF/API/Types.hs'
MUTATIONS = (
    ('changed-test-f7d8',
     'validateMetaReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl value =\n      Left (fieldName <> " must not contain control characters")\n  | T.any isHiddenMetaReplyTextChar value =\n      Left (fieldName <> " must not contain hidden formatting characters")\n  | T.any (not . isAsciiMetaReplyIdentifierChar) value =\n      Left (fieldName <> " must contain only ASCII characters")\n  | T.length value > maxMetaReplyIdentifierChars =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | otherwise =\n      Right value',
     'validateMetaReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl value =\n      Left (fieldName <> " must not contain control characters")\n  | T.any isHiddenMetaReplyTextChar value =\n      Left (fieldName <> " must not contain hidden formatting characters")\n  | T.any (isAsciiMetaReplyIdentifierChar) value =\n      Left (fieldName <> " must contain only ASCII characters")\n  | T.length value > maxMetaReplyIdentifierChars =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | otherwise =\n      Right value', 'present-when'),
    ('1-length-for-length',
     'validateMetaReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl value =\n      Left (fieldName <> " must not contain control characters")\n  | T.any isHiddenMetaReplyTextChar value =\n      Left (fieldName <> " must not contain hidden formatting characters")\n  | T.any (not . isAsciiMetaReplyIdentifierChar) value =\n      Left (fieldName <> " must contain only ASCII characters")\n  | T.length value > maxMetaReplyIdentifierChars =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | otherwise =\n      Right value',
     'validateMetaReplyIdentifier fieldName value\n  | T.any isSpace value =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl value =\n      Left (fieldName <> " must not contain control characters")\n  | T.any isHiddenMetaReplyTextChar value =\n      Left (fieldName <> " must not contain hidden formatting characters")\n  | T.any (not . isAsciiMetaReplyIdentifierChar) value =\n      Left (fieldName <> " must contain only ASCII characters")\n  | 1 + T.length value > maxMetaReplyIdentifierChars =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | otherwise =\n      Right value', 'result-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxMetaReplyIdentifierChars')
    m.use('isAsciiMetaReplyIdentifierChar')
    m.use('isHiddenMetaReplyTextChar')
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('validateMetaReplyIdentifier', label, value)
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
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [label, lit(' must be 256 characters or fewer')]), refusal(-1, [label, lit(' must contain only ASCII characters')]), refusal(-1, [label, lit(' must not contain control characters')]), refusal(-1, [label, lit(' must not contain hidden formatting characters')]), refusal(-1, [label, lit(' must not contain whitespace')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, ' ')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' must be 256 characters or fewer')]), same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' must contain only ASCII characters')]), same(text, 'ᳮ')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
