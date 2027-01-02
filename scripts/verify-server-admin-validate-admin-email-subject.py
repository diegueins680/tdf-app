#!/usr/bin/env python3
"""Source-derived contract of validateAdminEmailSubject and adminEmailSubjectMaxLength and isHiddenAdminTextChar in TDF.ServerAdmin.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). The tests of Data.Char are read from the tables
of base-4.20.2.0. adminEmailSubjectMaxLength, isHiddenAdminTextChar are read
from the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-admin-validate-admin-email-subject-function.json'
SCRIPT = 'scripts/verify-server-admin-validate-admin-email-subject.py'
SOURCE = 'tdf-hq/src/TDF/ServerAdmin.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateAdminEmailSubject rawSubject\n  | T.any isEmailHeaderLineBreak rawSubject =\n      Left err400 { errBody = "Subject must be a single line" }\n  | T.any isControl rawSubject =\n      Left err400 { errBody = "Subject must not contain control characters" }\n  | T.any isHiddenAdminTextChar rawSubject =\n      Left err400 { errBody = "Subject must not contain hidden format characters" }\n  | T.null subject =\n      Left err400 { errBody = "Subject must not be empty" }\n  | T.length subject > adminEmailSubjectMaxLength =\n      Left err400 { errBody = "Subject must be 160 characters or fewer" }\n  | otherwise = Right subject\n  where\n    subject = T.strip rawSubject\n    isEmailHeaderLineBreak c = c == \'\\r\' || c == \'\\n\'',
     'validateAdminEmailSubject rawSubject\n  | T.any isEmailHeaderLineBreak rawSubject =\n      Left err400 { errBody = "Subject must be a single line" }\n  | T.any isControl rawSubject =\n      Left err400 { errBody = "Subject must not contain control characters" }\n  | T.any isHiddenAdminTextChar rawSubject =\n      Left err400 { errBody = "Subject must not contain hidden format characters" }\n  | T.null subject =\n      Left err400 { errBody = "Subject must not be empty" }\n  | T.length subject > adminEmailSubjectMaxLength =\n      Left err400 { errBody = "Subject must be 160 characters or fewer" }\n  | otherwise = Right subject\n  where\n    subject = T.stripStart rawSubject\n    isEmailHeaderLineBreak c = c == \'\\r\' || c == \'\\n\'', 'result-text'),
    ('take-1-for-strip',
     'validateAdminEmailSubject rawSubject\n  | T.any isEmailHeaderLineBreak rawSubject =\n      Left err400 { errBody = "Subject must be a single line" }\n  | T.any isControl rawSubject =\n      Left err400 { errBody = "Subject must not contain control characters" }\n  | T.any isHiddenAdminTextChar rawSubject =\n      Left err400 { errBody = "Subject must not contain hidden format characters" }\n  | T.null subject =\n      Left err400 { errBody = "Subject must not be empty" }\n  | T.length subject > adminEmailSubjectMaxLength =\n      Left err400 { errBody = "Subject must be 160 characters or fewer" }\n  | otherwise = Right subject\n  where\n    subject = T.strip rawSubject\n    isEmailHeaderLineBreak c = c == \'\\r\' || c == \'\\n\'',
     'validateAdminEmailSubject rawSubject\n  | T.any isEmailHeaderLineBreak rawSubject =\n      Left err400 { errBody = "Subject must be a single line" }\n  | T.any isControl rawSubject =\n      Left err400 { errBody = "Subject must not contain control characters" }\n  | T.any isHiddenAdminTextChar rawSubject =\n      Left err400 { errBody = "Subject must not contain hidden format characters" }\n  | T.null subject =\n      Left err400 { errBody = "Subject must not be empty" }\n  | T.length subject > adminEmailSubjectMaxLength =\n      Left err400 { errBody = "Subject must be 160 characters or fewer" }\n  | otherwise = Right subject\n  where\n    subject = T.take 1 rawSubject\n    isEmailHeaderLineBreak c = c == \'\\r\' || c == \'\\n\'', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('adminEmailSubjectMaxLength')
    m.use('isHiddenAdminTextChar')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateAdminEmailSubject', value)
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
    given_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['classes']['Space']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['classes']['Space']))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(every(text, given_allowed), some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 160), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('Subject must be 160 characters or fewer')]), refusal(400, [lit('Subject must be a single line')]), refusal(400, [lit('Subject must not be empty')]), refusal(400, [lit('Subject must not contain control characters')]), refusal(400, [lit('Subject must not contain hidden format characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('Subject must be 160 characters or fewer')]), same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('Subject must be a single line')]), z3.BoolVal(True)),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [lit('Subject must not be empty')]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
