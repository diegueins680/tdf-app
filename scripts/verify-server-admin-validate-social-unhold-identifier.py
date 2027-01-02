#!/usr/bin/env python3
"""Source-derived contract of validateSocialUnholdIdentifier and isUnsupportedAdminAuditChar in TDF.ServerAdmin.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is an error of Servant: its status is the number in the
name of the error, and its message is the body, read as text (a literal body is
ASCII, so its bytes are its characters). The tests of Data.Char are read from
the tables of base-4.20.2.0. isUnsupportedAdminAuditChar is read from the same
module. An unrecognized shape fails closed. What callers do with the result are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-admin-validate-social-unhold-identifier-function.json'
SCRIPT = 'scripts/verify-server-admin-validate-social-unhold-identifier.py'
SOURCE = 'tdf-hq/src/TDF/ServerAdmin.hs'
MUTATIONS = (
    ('1-length-for-length',
     'validateSocialUnholdIdentifier fieldName value\n  | T.length value > 256 =\n      invalid (" must be 256 characters or fewer")\n  | not (T.any isAlphaNum value) =\n      invalid (" must include letters or numbers")\n  | T.any isControl value =\n      invalid (" must not contain control characters")\n  | T.any isSpace value =\n      invalid (" must not contain whitespace")\n  | T.any isUnsupportedAdminAuditChar value =\n      invalid (" must not contain hidden format characters")\n  | otherwise = Right value\n  where\n    invalid reason =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> reason)) }',
     'validateSocialUnholdIdentifier fieldName value\n  | 1 + T.length value > 256 =\n      invalid (" must be 256 characters or fewer")\n  | not (T.any isAlphaNum value) =\n      invalid (" must include letters or numbers")\n  | T.any isControl value =\n      invalid (" must not contain control characters")\n  | T.any isSpace value =\n      invalid (" must not contain whitespace")\n  | T.any isUnsupportedAdminAuditChar value =\n      invalid (" must not contain hidden format characters")\n  | otherwise = Right value\n  where\n    invalid reason =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> reason)) }', 'present-when'),
    ('err422-for-err400',
     'validateSocialUnholdIdentifier fieldName value\n  | T.length value > 256 =\n      invalid (" must be 256 characters or fewer")\n  | not (T.any isAlphaNum value) =\n      invalid (" must include letters or numbers")\n  | T.any isControl value =\n      invalid (" must not contain control characters")\n  | T.any isSpace value =\n      invalid (" must not contain whitespace")\n  | T.any isUnsupportedAdminAuditChar value =\n      invalid (" must not contain hidden format characters")\n  | otherwise = Right value\n  where\n    invalid reason =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> reason)) }',
     'validateSocialUnholdIdentifier fieldName value\n  | T.length value > 256 =\n      invalid (" must be 256 characters or fewer")\n  | not (T.any isAlphaNum value) =\n      invalid (" must include letters or numbers")\n  | T.any isControl value =\n      invalid (" must not contain control characters")\n  | T.any isSpace value =\n      invalid (" must not contain whitespace")\n  | T.any isUnsupportedAdminAuditChar value =\n      invalid (" must not contain hidden format characters")\n  | otherwise = Right value\n  where\n    invalid reason =\n      Left err422 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> reason)) }', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isUnsupportedAdminAuditChar')
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('validateSocialUnholdIdentifier', label, value)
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
    given_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    given_needed_1 = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isAlphaNum']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_needed_1 = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isAlphaNum']))
    claims = {
        'present-when': present != z3.And(z3.And(text.length >= 1, text.length <= 256), every(text, given_allowed), some(text, given_needed_1)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(before == 0, text.length - before - result.length == 0))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed), some(result, result_needed_1)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [label, lit(' must be 256 characters or fewer')]), refusal(400, [label, lit(' must include letters or numbers')]), refusal(400, [label, lit(' must not contain control characters')]), refusal(400, [label, lit(' must not contain hidden format characters')]), refusal(400, [label, lit(' must not contain whitespace')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, '9'), same(whole, '9')),
        'no-result': z3.And(z3.Not(present), same(text, ' ')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must be 256 characters or fewer')]), same(text, '                                                                                                                                                                                                                                                                 ')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must include letters or numbers')]), same(text, '')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
