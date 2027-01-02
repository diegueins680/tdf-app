#!/usr/bin/env python3
"""Source-derived contract of validateRequiredCmsField and normalizeOptionalInput and normalizeOptionalCmsFilter in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is an error of Servant: its status is the number in the
name of the error, and its message is the body, read as text (a literal body is
ASCII, so its bytes are its characters). The tests of Data.Char are read from
the tables of base-4.20.2.0. normalizeOptionalInput, normalizeOptionalCmsFilter
are read from the same module. An unrecognized shape fails closed. What callers
do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-required-cms-field-function.json'
SCRIPT = 'scripts/verify-server-validate-required-cms-field.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('err422-for-err400',
     'validateRequiredCmsField fieldName rawValue =\n  case normalizeOptionalCmsFilter (Just rawValue) of\n    Just value -> Right value\n    Nothing ->\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido"))\n        }',
     'validateRequiredCmsField fieldName rawValue =\n  case normalizeOptionalCmsFilter (Just rawValue) of\n    Just value -> Right value\n    Nothing ->\n      Left err422\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido"))\n        }', 'refusals'),
    ('changed-message-40a6',
     'validateRequiredCmsField fieldName rawValue =\n  case normalizeOptionalCmsFilter (Just rawValue) of\n    Just value -> Right value\n    Nothing ->\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido"))\n        }',
     'validateRequiredCmsField fieldName rawValue =\n  case normalizeOptionalCmsFilter (Just rawValue) of\n    Just value -> Right value\n    Nothing ->\n      Left err400\n        { errBody =\n            BL.fromStrict (TE.encodeUtf8 (fieldName <> " requeridox"))\n        }', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalizeOptionalInput')
    m.use('normalizeOptionalCmsFilter')
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('validateRequiredCmsField', label, value)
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
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'present-when': present != z3.And(some(text, given_needed_1)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(result.length >= 1, z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [label, lit(' requerido')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' 0'), same(whole, '0')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [label, lit(' requerido')]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
