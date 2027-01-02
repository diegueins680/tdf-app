#!/usr/bin/env python3
"""Source-derived contract of validateAcademyPlatform and maxAcademyPlatformChars and isUnsafeAcademyPlatformChar in TDF.Routes.Academy.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. maxAcademyPlatformChars, isUnsafeAcademyPlatformChar are read
from the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/routes-academy-validate-academy-platform-function.json'
SCRIPT = 'scripts/verify-routes-academy-validate-academy-platform.py'
SOURCE = 'tdf-hq/src/TDF/Routes/Academy.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateAcademyPlatform raw =\n  let platformValue = T.strip raw\n  in if T.any isUnsafeAcademyPlatformChar raw\n       then Left "platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces"\n       else if T.null platformValue\n         then Left "platform must not be blank"\n       else if T.length platformValue > maxAcademyPlatformChars\n         then Left "platform must be 80 characters or fewer"\n       else Right platformValue',
     'validateAcademyPlatform raw =\n  let platformValue = T.stripStart raw\n  in if T.any isUnsafeAcademyPlatformChar raw\n       then Left "platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces"\n       else if T.null platformValue\n         then Left "platform must not be blank"\n       else if T.length platformValue > maxAcademyPlatformChars\n         then Left "platform must be 80 characters or fewer"\n       else Right platformValue', 'result-text'),
    ('take-1-for-strip',
     'validateAcademyPlatform raw =\n  let platformValue = T.strip raw\n  in if T.any isUnsafeAcademyPlatformChar raw\n       then Left "platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces"\n       else if T.null platformValue\n         then Left "platform must not be blank"\n       else if T.length platformValue > maxAcademyPlatformChars\n         then Left "platform must be 80 characters or fewer"\n       else Right platformValue',
     'validateAcademyPlatform raw =\n  let platformValue = T.take 1 raw\n  in if T.any isUnsafeAcademyPlatformChar raw\n       then Left "platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces"\n       else if T.null platformValue\n         then Left "platform must not be blank"\n       else if T.length platformValue > maxAcademyPlatformChars\n         then Left "platform must be 80 characters or fewer"\n       else Right platformValue', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxAcademyPlatformChars')
    m.use('isUnsafeAcademyPlatformChar')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateAcademyPlatform', value)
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
    given_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    dropped_before = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    dropped_after = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(every(text, given_allowed), some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 80), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('platform must be 80 characters or fewer')]), refusal(-1, [lit('platform must not be blank')]), refusal(-1, [lit('platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('platform must be 80 characters or fewer')]), same(text, '000000000000000000000000000000000000000000000000000000000000000000000000000000000')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit('platform must not be blank')]), same(text, '')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [lit('platform must not contain control characters, hidden Unicode formatting marks, or non-ASCII spaces')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
