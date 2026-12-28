#!/usr/bin/env python3
"""Source-derived contract of validateBookingNotes and publicBookingNotesMaxLength and normalizeOptionalInput in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length, and may be absent. The functions of Data.Text the body uses are read as
the text package defines them on such a sequence, and characters are compared
by code point. The result is read as a part of the input: where it starts and
how long it is. A refusal is an error of Servant: its status is the number in
the name of the error, and its message is the body, read as text (a literal
body is ASCII, so its bytes are its characters). The tests of Data.Char are
read from the tables of base-4.20.2.0. publicBookingNotesMaxLength,
normalizeOptionalInput are read from the same module. An unrecognized shape
fails closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-booking-notes-function.json'
SCRIPT = 'scripts/verify-server-validate-booking-notes.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('1-length-for-length',
     'validateBookingNotes Nothing = Right Nothing\nvalidateBookingNotes (Just rawNotes) =\n  case normalizeOptionalInput (Just rawNotes) of\n    Nothing -> Right Nothing\n    Just notesVal\n      | T.length notesVal > publicBookingNotesMaxLength ->\n          Left err400 { errBody = "notes must be 1000 characters or fewer" }\n      | T.any isUnsafeNoteChar notesVal ->\n          Left err400\n            { errBody =\n                "notes must not contain control characters "\n                  <> "other than tabs or line breaks, or hidden formatting characters"\n            }\n      | otherwise ->\n          Right (Just notesVal)\n  where\n    isUnsafeNoteChar ch =\n      (isControl ch && ch /= \'\\n\' && ch /= \'\\r\' && ch /= \'\\t\')\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
     'validateBookingNotes Nothing = Right Nothing\nvalidateBookingNotes (Just rawNotes) =\n  case normalizeOptionalInput (Just rawNotes) of\n    Nothing -> Right Nothing\n    Just notesVal\n      | 1 + T.length notesVal > publicBookingNotesMaxLength ->\n          Left err400 { errBody = "notes must be 1000 characters or fewer" }\n      | T.any isUnsafeNoteChar notesVal ->\n          Left err400\n            { errBody =\n                "notes must not contain control characters "\n                  <> "other than tabs or line breaks, or hidden formatting characters"\n            }\n      | otherwise ->\n          Right (Just notesVal)\n  where\n    isUnsafeNoteChar ch =\n      (isControl ch && ch /= \'\\n\' && ch /= \'\\r\' && ch /= \'\\t\')\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]', 'result-text'),
    ('err422-for-err400',
     'validateBookingNotes Nothing = Right Nothing\nvalidateBookingNotes (Just rawNotes) =\n  case normalizeOptionalInput (Just rawNotes) of\n    Nothing -> Right Nothing\n    Just notesVal\n      | T.length notesVal > publicBookingNotesMaxLength ->\n          Left err400 { errBody = "notes must be 1000 characters or fewer" }\n      | T.any isUnsafeNoteChar notesVal ->\n          Left err400\n            { errBody =\n                "notes must not contain control characters "\n                  <> "other than tabs or line breaks, or hidden formatting characters"\n            }\n      | otherwise ->\n          Right (Just notesVal)\n  where\n    isUnsafeNoteChar ch =\n      (isControl ch && ch /= \'\\n\' && ch /= \'\\r\' && ch /= \'\\t\')\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]',
     'validateBookingNotes Nothing = Right Nothing\nvalidateBookingNotes (Just rawNotes) =\n  case normalizeOptionalInput (Just rawNotes) of\n    Nothing -> Right Nothing\n    Just notesVal\n      | T.length notesVal > publicBookingNotesMaxLength ->\n          Left err422 { errBody = "notes must be 1000 characters or fewer" }\n      | T.any isUnsafeNoteChar notesVal ->\n          Left err400\n            { errBody =\n                "notes must not contain control characters "\n                  <> "other than tabs or line breaks, or hidden formatting characters"\n            }\n      | otherwise ->\n          Right (Just notesVal)\n  where\n    isUnsafeNoteChar ch =\n      (isControl ch && ch /= \'\\n\' && ch /= \'\\r\' && ch /= \'\\t\')\n        || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('publicBookingNotesMaxLength')
    m.use('normalizeOptionalInput')
    value = m.optional_text_input('value')
    given, text = value.term
    found = m.call('validateBookingNotes', value)
    accepted, payload, status, body = found.term
    present, result = z3.And(accepted, payload[0]), payload[1]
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
    given_needed_1 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), z3.And(fc.hs.within(c, tables['classes']['Control']), c != 9, c != 10, c != 13)))
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), z3.And(fc.hs.within(c, tables['classes']['Control']), c != 9, c != 10, c != 13)))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    empty_allowed = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(given, z3.And(some(text, given_needed_1), some(text, given_needed_2))))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 1000), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'without-a-text': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'no-result-when': z3.And(given, accepted, z3.Not(payload[0])) != z3.And(given, z3.And(every(text, empty_allowed))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('notes must be 1000 characters or fewer')]), refusal(400, [lit('notes must not contain control characters other than tabs or line breaks, or hidden formatting characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(given, z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('notes must be 1000 characters or fewer')]), given, same(text, '0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('notes must not contain control characters other than tabs or line breaks, or hidden formatting characters')]), given),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
