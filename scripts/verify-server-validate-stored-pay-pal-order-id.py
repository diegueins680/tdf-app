#!/usr/bin/env python3
"""Source-derived contract of validateStoredPayPalOrderId and isPayPalOrderIdChar and isAsciiDecimalDigit and isPayPalOrderIdAtom and isValidPayPalOrderId in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). The tests of Data.Char are read from the tables
of base-4.20.2.0. isPayPalOrderIdChar, isAsciiDecimalDigit,
isPayPalOrderIdAtom, isValidPayPalOrderId are read from the same module. An
unrecognized shape fails closed. What callers do with the result are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-stored-pay-pal-order-id-function.json'
SCRIPT = 'scripts/verify-server-validate-stored-pay-pal-order-id.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('take-1-for-strip',
     'validateStoredPayPalOrderId rawStoredOrderId\n  | T.null storedOrderId =\n      Left err409 { errBody = "Order does not have a PayPal order to capture" }\n  | isValidPayPalOrderId storedOrderId =\n      Right storedOrderId\n  | otherwise =\n      Left err500 { errBody = "Stored PayPal order id is invalid" }\n  where\n    storedOrderId = T.strip rawStoredOrderId',
     'validateStoredPayPalOrderId rawStoredOrderId\n  | T.null storedOrderId =\n      Left err409 { errBody = "Order does not have a PayPal order to capture" }\n  | isValidPayPalOrderId storedOrderId =\n      Right storedOrderId\n  | otherwise =\n      Left err500 { errBody = "Stored PayPal order id is invalid" }\n  where\n    storedOrderId = T.take 1 rawStoredOrderId', 'dropped-characters'),
    ('err422-for-err409',
     'validateStoredPayPalOrderId rawStoredOrderId\n  | T.null storedOrderId =\n      Left err409 { errBody = "Order does not have a PayPal order to capture" }\n  | isValidPayPalOrderId storedOrderId =\n      Right storedOrderId\n  | otherwise =\n      Left err500 { errBody = "Stored PayPal order id is invalid" }\n  where\n    storedOrderId = T.strip rawStoredOrderId',
     'validateStoredPayPalOrderId rawStoredOrderId\n  | T.null storedOrderId =\n      Left err422 { errBody = "Order does not have a PayPal order to capture" }\n  | isValidPayPalOrderId storedOrderId =\n      Right storedOrderId\n  | otherwise =\n      Left err500 { errBody = "Stored PayPal order id is invalid" }\n  where\n    storedOrderId = T.strip rawStoredOrderId', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isPayPalOrderIdChar')
    m.use('isAsciiDecimalDigit')
    m.use('isPayPalOrderIdAtom')
    m.use('isValidPayPalOrderId')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateStoredPayPalOrderId', value)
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
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    result_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 128), every(result, result_allowed), some(result, result_needed_1)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(409, [lit('Order does not have a PayPal order to capture')]), refusal(500, [lit('Stored PayPal order id is invalid')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(409, [lit('Order does not have a PayPal order to capture')]), same(text, '')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(500, [lit('Stored PayPal order id is invalid')]), same(text, '0 0')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
