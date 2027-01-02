#!/usr/bin/env python3
"""Source-derived contract of validateReceiptBuyerName and isUnsafeMarketplaceBuyerNameChar and cleanOptional in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length, and may be absent. The functions of Data.Text the body uses are read as
the text package defines them on such a sequence, and characters are compared
by code point. The result is read as a part of the input: where it starts and
how long it is. A refusal is an error of Servant: its status is the number in
the name of the error, and its message is the body, read as text (a literal
body is ASCII, so its bytes are its characters). The tests of Data.Char are
read from the tables of base-4.20.2.0. isUnsafeMarketplaceBuyerNameChar,
cleanOptional are read from the same module. An unrecognized shape fails
closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-receipt-buyer-name-function.json'
SCRIPT = 'scripts/verify-server-validate-receipt-buyer-name.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('1-length-for-length',
     'validateReceiptBuyerName Nothing = Right Nothing\nvalidateReceiptBuyerName (Just rawName) =\n  case cleanOptional (Just rawName) of\n    Nothing -> Left err400 { errBody = "buyerName must not be blank" }\n    Just nameVal\n      | T.length nameVal > 160 ->\n          Left err400 { errBody = "buyerName must be 160 characters or fewer" }\n      | T.any isUnsafeMarketplaceBuyerNameChar nameVal ->\n          Left err400\n            { errBody =\n                "buyerName must not contain control characters or "\n                  <> "Unicode formatting/separator characters"\n            }\n      | otherwise ->\n          Right (Just nameVal)',
     'validateReceiptBuyerName Nothing = Right Nothing\nvalidateReceiptBuyerName (Just rawName) =\n  case cleanOptional (Just rawName) of\n    Nothing -> Left err400 { errBody = "buyerName must not be blank" }\n    Just nameVal\n      | 1 + T.length nameVal > 160 ->\n          Left err400 { errBody = "buyerName must be 160 characters or fewer" }\n      | T.any isUnsafeMarketplaceBuyerNameChar nameVal ->\n          Left err400\n            { errBody =\n                "buyerName must not contain control characters or "\n                  <> "Unicode formatting/separator characters"\n            }\n      | otherwise ->\n          Right (Just nameVal)', 'result-text'),
    ('err422-for-err400',
     'validateReceiptBuyerName Nothing = Right Nothing\nvalidateReceiptBuyerName (Just rawName) =\n  case cleanOptional (Just rawName) of\n    Nothing -> Left err400 { errBody = "buyerName must not be blank" }\n    Just nameVal\n      | T.length nameVal > 160 ->\n          Left err400 { errBody = "buyerName must be 160 characters or fewer" }\n      | T.any isUnsafeMarketplaceBuyerNameChar nameVal ->\n          Left err400\n            { errBody =\n                "buyerName must not contain control characters or "\n                  <> "Unicode formatting/separator characters"\n            }\n      | otherwise ->\n          Right (Just nameVal)',
     'validateReceiptBuyerName Nothing = Right Nothing\nvalidateReceiptBuyerName (Just rawName) =\n  case cleanOptional (Just rawName) of\n    Nothing -> Left err422 { errBody = "buyerName must not be blank" }\n    Just nameVal\n      | T.length nameVal > 160 ->\n          Left err400 { errBody = "buyerName must be 160 characters or fewer" }\n      | T.any isUnsafeMarketplaceBuyerNameChar nameVal ->\n          Left err400\n            { errBody =\n                "buyerName must not contain control characters or "\n                  <> "Unicode formatting/separator characters"\n            }\n      | otherwise ->\n          Right (Just nameVal)', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isUnsafeMarketplaceBuyerNameChar')
    m.use('cleanOptional')
    value = m.optional_text_input('value')
    given, text = value.term
    found = m.call('validateReceiptBuyerName', value)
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
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(given, z3.And(some(text, given_needed_1), some(text, given_needed_2))))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 160), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'without-a-text': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'never-empty-handed': z3.And(given, accepted, z3.Not(payload[0])),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('buyerName must be 160 characters or fewer')]), refusal(400, [lit('buyerName must not be blank')]), refusal(400, [lit('buyerName must not contain control characters or Unicode formatting/separator characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, '9 '), same(whole, '9')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(given, z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('buyerName must be 160 characters or fewer')]), given, same(text, '0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('buyerName must not be blank')]), given, same(text, '')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [lit('buyerName must not contain control characters or Unicode formatting/separator characters')]), given),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
