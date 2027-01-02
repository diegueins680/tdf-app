#!/usr/bin/env python3
"""Source-derived contract of validateOperatorQuestionRequiredIdentifier and isUnsupportedWhatsAppInboxFilterChar and operatorQuestionIdentifierMaxChars and validateOperatorQuestionIdentifier in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. The
first parameter is the name of the field: any text. The claims hold for every
such name. A refusal is an error of Servant: its status is the number in the
name of the error, and its message is the body, read as text (a literal body is
ASCII, so its bytes are its characters). The tests of Data.Char are read from
the tables of base-4.20.2.0. isUnsupportedWhatsAppInboxFilterChar,
operatorQuestionIdentifierMaxChars, validateOperatorQuestionIdentifier are read
from the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-operator-question-required-identifier-function.json'
SCRIPT = 'scripts/verify-server-validate-operator-question-required-identifier.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('drop-1-raw-identifier-for-raw-identifier',
     'validateOperatorQuestionRequiredIdentifier fieldName rawIdentifier =\n  case validateOperatorQuestionIdentifier fieldName (Just rawIdentifier) of\n    Right (Just identifier) -> Right identifier\n    Right Nothing ->\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido")) }\n    Left serverErr -> Left serverErr',
     'validateOperatorQuestionRequiredIdentifier fieldName rawIdentifier =\n  case validateOperatorQuestionIdentifier fieldName (Just (T.drop 1 rawIdentifier)) of\n    Right (Just identifier) -> Right identifier\n    Right Nothing ->\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido")) }\n    Left serverErr -> Left serverErr', 'dropped-characters'),
    ('take-1-raw-identifier-for-raw-identifier',
     'validateOperatorQuestionRequiredIdentifier fieldName rawIdentifier =\n  case validateOperatorQuestionIdentifier fieldName (Just rawIdentifier) of\n    Right (Just identifier) -> Right identifier\n    Right Nothing ->\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido")) }\n    Left serverErr -> Left serverErr',
     'validateOperatorQuestionRequiredIdentifier fieldName rawIdentifier =\n  case validateOperatorQuestionIdentifier fieldName (Just (T.take 1 rawIdentifier)) of\n    Right (Just identifier) -> Right identifier\n    Right Nothing ->\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 (fieldName <> " requerido")) }\n    Left serverErr -> Left serverErr', 'dropped-characters'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isUnsupportedWhatsAppInboxFilterChar')
    m.use('operatorQuestionIdentifierMaxChars')
    m.use('validateOperatorQuestionIdentifier')
    value = m.text_input('value')
    text = value.term
    label = m.text_input('label')
    found = m.call('validateOperatorQuestionRequiredIdentifier', label, value)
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
    given_needed_2 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1), some(text, given_needed_2)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [label, lit(' contiene caracteres no soportados')]), refusal(400, [label, lit(' demasiado largo')]), refusal(400, [label, lit(' no debe contener espacios')]), refusal(400, [label, lit(' requerido')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [label, lit(' contiene caracteres no soportados')]), z3.BoolVal(True)),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [label, lit(' demasiado largo')]), same(text, '0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [label, lit(' no debe contener espacios')]), same(text, '9 z')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
