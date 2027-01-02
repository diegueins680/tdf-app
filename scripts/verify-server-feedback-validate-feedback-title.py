#!/usr/bin/env python3
"""Source-derived contract of validateFeedbackTitle and isHiddenFormattingChar and isUnsafeFeedbackSingleLineChar and maxFeedbackTitleChars in TDF.ServerFeedback.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). The tests of Data.Char are read from the tables
of base-4.20.2.0. isHiddenFormattingChar, isUnsafeFeedbackSingleLineChar,
maxFeedbackTitleChars are read from the same module. An unrecognized shape
fails closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-feedback-validate-feedback-title-function.json'
SCRIPT = 'scripts/verify-server-feedback-validate-feedback-title.py'
SOURCE = 'tdf-hq/src/TDF/ServerFeedback.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateFeedbackTitle rawTitle\n  | T.null title =\n      Left err400 { errBody = "title is required" }\n  | T.length title > maxFeedbackTitleChars =\n      Left err400 { errBody = "title must be 160 characters or fewer" }\n  | T.any isUnsafeFeedbackSingleLineChar title =\n      Left err400\n        { errBody =\n            "title must not contain control characters or hidden formatting characters"\n        }\n  | not (T.any isAlphaNum title) =\n      Left err400 { errBody = "title must include letters or numbers" }\n  | otherwise =\n      Right title\n  where\n    title = T.strip rawTitle',
     'validateFeedbackTitle rawTitle\n  | T.null title =\n      Left err400 { errBody = "title is required" }\n  | T.length title > maxFeedbackTitleChars =\n      Left err400 { errBody = "title must be 160 characters or fewer" }\n  | T.any isUnsafeFeedbackSingleLineChar title =\n      Left err400\n        { errBody =\n            "title must not contain control characters or hidden formatting characters"\n        }\n  | not (T.any isAlphaNum title) =\n      Left err400 { errBody = "title must include letters or numbers" }\n  | otherwise =\n      Right title\n  where\n    title = T.stripStart rawTitle', 'result-text'),
    ('take-1-for-strip',
     'validateFeedbackTitle rawTitle\n  | T.null title =\n      Left err400 { errBody = "title is required" }\n  | T.length title > maxFeedbackTitleChars =\n      Left err400 { errBody = "title must be 160 characters or fewer" }\n  | T.any isUnsafeFeedbackSingleLineChar title =\n      Left err400\n        { errBody =\n            "title must not contain control characters or hidden formatting characters"\n        }\n  | not (T.any isAlphaNum title) =\n      Left err400 { errBody = "title must include letters or numbers" }\n  | otherwise =\n      Right title\n  where\n    title = T.strip rawTitle',
     'validateFeedbackTitle rawTitle\n  | T.null title =\n      Left err400 { errBody = "title is required" }\n  | T.length title > maxFeedbackTitleChars =\n      Left err400 { errBody = "title must be 160 characters or fewer" }\n  | T.any isUnsafeFeedbackSingleLineChar title =\n      Left err400\n        { errBody =\n            "title must not contain control characters or hidden formatting characters"\n        }\n  | not (T.any isAlphaNum title) =\n      Left err400 { errBody = "title must include letters or numbers" }\n  | otherwise =\n      Right title\n  where\n    title = T.take 1 rawTitle', 'dropped-characters'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isHiddenFormattingChar')
    m.use('isUnsafeFeedbackSingleLineChar')
    m.use('maxFeedbackTitleChars')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateFeedbackTitle', value)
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
    given_needed_1 = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isAlphaNum']))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    result_needed_1 = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isAlphaNum']))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 160), every(result, result_allowed), some(result, result_needed_1), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('title is required')]), refusal(400, [lit('title must be 160 characters or fewer')]), refusal(400, [lit('title must include letters or numbers')]), refusal(400, [lit('title must not contain control characters or hidden formatting characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('title is required')]), same(text, '')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('title must be 160 characters or fewer')]), same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [lit('title must include letters or numbers')]), same(text, '~')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
