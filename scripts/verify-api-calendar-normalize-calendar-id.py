#!/usr/bin/env python3
"""Source-derived contract of normalizeCalendarId and maxCalendarIdChars and isCalendarIdUrlDelimiter and isHiddenCalendarIdChar in TDF.API.Calendar.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. maxCalendarIdChars, isCalendarIdUrlDelimiter,
isHiddenCalendarIdChar are read from the same module. An unrecognized shape
fails closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-calendar-normalize-calendar-id-function.json'
SCRIPT = 'scripts/verify-api-calendar-normalize-calendar-id.py'
SOURCE = 'tdf-hq/src/TDF/API/Calendar.hs'
MUTATIONS = (
    ('take-1-for-strip',
     'normalizeCalendarId raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed\n       then Left "calendarId must not be blank"\n       else if T.any isControl trimmed\n         then Left "calendarId must not contain control characters"\n       else if T.any isHiddenCalendarIdChar trimmed\n         then Left "calendarId must not contain hidden formatting characters"\n       else if T.any isCalendarIdUrlDelimiter trimmed\n         then Left "calendarId must not contain URL path or query delimiters"\n       else if T.any isSpace trimmed\n         then Left "calendarId must not contain whitespace"\n       else if T.length trimmed > maxCalendarIdChars\n         then Left "calendarId must be 1024 characters or fewer"\n       else Right trimmed',
     'normalizeCalendarId raw =\n  let trimmed = T.take 1 raw\n  in if T.null trimmed\n       then Left "calendarId must not be blank"\n       else if T.any isControl trimmed\n         then Left "calendarId must not contain control characters"\n       else if T.any isHiddenCalendarIdChar trimmed\n         then Left "calendarId must not contain hidden formatting characters"\n       else if T.any isCalendarIdUrlDelimiter trimmed\n         then Left "calendarId must not contain URL path or query delimiters"\n       else if T.any isSpace trimmed\n         then Left "calendarId must not contain whitespace"\n       else if T.length trimmed > maxCalendarIdChars\n         then Left "calendarId must be 1024 characters or fewer"\n       else Right trimmed', 'present-only-when'),
    ('drop-1-for-strip',
     'normalizeCalendarId raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed\n       then Left "calendarId must not be blank"\n       else if T.any isControl trimmed\n         then Left "calendarId must not contain control characters"\n       else if T.any isHiddenCalendarIdChar trimmed\n         then Left "calendarId must not contain hidden formatting characters"\n       else if T.any isCalendarIdUrlDelimiter trimmed\n         then Left "calendarId must not contain URL path or query delimiters"\n       else if T.any isSpace trimmed\n         then Left "calendarId must not contain whitespace"\n       else if T.length trimmed > maxCalendarIdChars\n         then Left "calendarId must be 1024 characters or fewer"\n       else Right trimmed',
     'normalizeCalendarId raw =\n  let trimmed = T.drop 1 raw\n  in if T.null trimmed\n       then Left "calendarId must not be blank"\n       else if T.any isControl trimmed\n         then Left "calendarId must not contain control characters"\n       else if T.any isHiddenCalendarIdChar trimmed\n         then Left "calendarId must not contain hidden formatting characters"\n       else if T.any isCalendarIdUrlDelimiter trimmed\n         then Left "calendarId must not contain URL path or query delimiters"\n       else if T.any isSpace trimmed\n         then Left "calendarId must not contain whitespace"\n       else if T.length trimmed > maxCalendarIdChars\n         then Left "calendarId must be 1024 characters or fewer"\n       else Right trimmed', 'dropped-characters'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxCalendarIdChars')
    m.use('isCalendarIdUrlDelimiter')
    m.use('isHiddenCalendarIdChar')
    value = m.text_input('value')
    text = value.term
    found = m.call('normalizeCalendarId', value)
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
    given_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47), (63, 63), (8232, 8233))], fc.hs.within(c, tables['classes']['Format'])))
    given_needed_1 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47), (63, 63), (8232, 8233))], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    given_needed_2 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47), (63, 63))], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47), (63, 63))], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(every(text, given_allowed), some(text, given_needed_1), some(text, given_needed_2)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 1024), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('calendarId must be 1024 characters or fewer')]), refusal(-1, [lit('calendarId must not be blank')]), refusal(-1, [lit('calendarId must not contain URL path or query delimiters')]), refusal(-1, [lit('calendarId must not contain control characters')]), refusal(-1, [lit('calendarId must not contain hidden formatting characters')]), refusal(-1, [lit('calendarId must not contain whitespace')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('calendarId must be 1024 characters or fewer')]), same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit('calendarId must not be blank')]), same(text, '')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [lit('calendarId must not contain URL path or query delimiters')]), same(text, '/')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
