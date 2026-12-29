#!/usr/bin/env python3
"""Source-derived contract of normalizeChatKitWorkflowId in TDF.API.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is a text, its message; the translator writes -1 where an
error would have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-normalize-chat-kit-workflow-id-function.json'
SCRIPT = 'scripts/verify-api-normalize-chat-kit-workflow-id.py'
SOURCE = 'tdf-hq/src/TDF/API.hs'
MUTATIONS = (
    ('take-1-for-strip',
     'normalizeChatKitWorkflowId fieldName rawWorkflowId\n  | T.null trimmedWorkflowId =\n      Left (fieldName <> " cannot be blank")\n  | T.length trimmedWorkflowId > 256 =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | T.any isSpace trimmedWorkflowId =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl trimmedWorkflowId =\n      Left (fieldName <> " must not contain control characters")\n  | T.any (not . isChatKitWorkflowIdChar) trimmedWorkflowId =\n      Left\n        ( fieldName\n            <> " must use only ASCII letters, digits, \'.\', \'_\' or \'-\'"\n        )\n  | otherwise =\n      Right trimmedWorkflowId\n  where\n    trimmedWorkflowId = T.strip rawWorkflowId\n    isChatKitWorkflowIdChar ch =\n      (ch >= \'a\' && ch <= \'z\')\n        || (ch >= \'A\' && ch <= \'Z\')\n        || (ch >= \'0\' && ch <= \'9\')\n        || ch `elem` ("._-" :: String)',
     'normalizeChatKitWorkflowId fieldName rawWorkflowId\n  | T.null trimmedWorkflowId =\n      Left (fieldName <> " cannot be blank")\n  | T.length trimmedWorkflowId > 256 =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | T.any isSpace trimmedWorkflowId =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl trimmedWorkflowId =\n      Left (fieldName <> " must not contain control characters")\n  | T.any (not . isChatKitWorkflowIdChar) trimmedWorkflowId =\n      Left\n        ( fieldName\n            <> " must use only ASCII letters, digits, \'.\', \'_\' or \'-\'"\n        )\n  | otherwise =\n      Right trimmedWorkflowId\n  where\n    trimmedWorkflowId = T.take 1 rawWorkflowId\n    isChatKitWorkflowIdChar ch =\n      (ch >= \'a\' && ch <= \'z\')\n        || (ch >= \'A\' && ch <= \'Z\')\n        || (ch >= \'0\' && ch <= \'9\')\n        || ch `elem` ("._-" :: String)', 'dropped-characters'),
    ('any-x-for-null',
     'normalizeChatKitWorkflowId fieldName rawWorkflowId\n  | T.null trimmedWorkflowId =\n      Left (fieldName <> " cannot be blank")\n  | T.length trimmedWorkflowId > 256 =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | T.any isSpace trimmedWorkflowId =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl trimmedWorkflowId =\n      Left (fieldName <> " must not contain control characters")\n  | T.any (not . isChatKitWorkflowIdChar) trimmedWorkflowId =\n      Left\n        ( fieldName\n            <> " must use only ASCII letters, digits, \'.\', \'_\' or \'-\'"\n        )\n  | otherwise =\n      Right trimmedWorkflowId\n  where\n    trimmedWorkflowId = T.strip rawWorkflowId\n    isChatKitWorkflowIdChar ch =\n      (ch >= \'a\' && ch <= \'z\')\n        || (ch >= \'A\' && ch <= \'Z\')\n        || (ch >= \'0\' && ch <= \'9\')\n        || ch `elem` ("._-" :: String)',
     'normalizeChatKitWorkflowId fieldName rawWorkflowId\n  | T.any (== \'x\') trimmedWorkflowId =\n      Left (fieldName <> " cannot be blank")\n  | T.length trimmedWorkflowId > 256 =\n      Left (fieldName <> " must be 256 characters or fewer")\n  | T.any isSpace trimmedWorkflowId =\n      Left (fieldName <> " must not contain whitespace")\n  | T.any isControl trimmedWorkflowId =\n      Left (fieldName <> " must not contain control characters")\n  | T.any (not . isChatKitWorkflowIdChar) trimmedWorkflowId =\n      Left\n        ( fieldName\n            <> " must use only ASCII letters, digits, \'.\', \'_\' or \'-\'"\n        )\n  | otherwise =\n      Right trimmedWorkflowId\n  where\n    trimmedWorkflowId = T.strip rawWorkflowId\n    isChatKitWorkflowIdChar ch =\n      (ch >= \'a\' && ch <= \'z\')\n        || (ch >= \'A\' && ch <= \'Z\')\n        || (ch >= \'0\' && ch <= \'9\')\n        || ch `elem` ("._-" :: String)', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('normalizeChatKitWorkflowId', label, value)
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
    tables = fc.hs.unicode_tables()
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [label, lit(' cannot be blank')]), refusal(-1, [label, lit(' must be 256 characters or fewer')]), refusal(-1, [label, lit(' must not contain control characters')]), refusal(-1, [label, lit(' must not contain whitespace')]), refusal(-1, [label, lit(" must use only ASCII letters, digits, '.', '_' or '-'")])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' cannot be blank')]), same(text, '')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' must be 256 characters or fewer')]), same(text, '00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [label, lit(' must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
