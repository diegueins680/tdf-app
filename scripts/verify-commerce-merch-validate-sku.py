#!/usr/bin/env python3
"""Source-derived contract of validateSku in TDF.Commerce.Merch.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-validate-sku-function.json'
SCRIPT = 'scripts/verify-commerce-merch-validate-sku.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Merch.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateSku raw\n  | T.null sku || T.length sku > 120 = Left "SKU must contain 1 to 120 characters"\n  | T.any isControl sku = Left "SKU must not contain control characters"\n  | T.any (not . isSkuCharacter) sku = Left "SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes"\n  | otherwise = Right sku\n  where\n    sku = T.strip raw\n    isSkuCharacter ch =\n      (ch >= \'a\' && ch <= \'z\') || (ch >= \'A\' && ch <= \'Z\') || isDigit ch\n        || ch `elem` (" ._-/" :: String)',
     'validateSku raw\n  | T.null sku || T.length sku > 120 = Left "SKU must contain 1 to 120 characters"\n  | T.any isControl sku = Left "SKU must not contain control characters"\n  | T.any (not . isSkuCharacter) sku = Left "SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes"\n  | otherwise = Right sku\n  where\n    sku = T.stripStart raw\n    isSkuCharacter ch =\n      (ch >= \'a\' && ch <= \'z\') || (ch >= \'A\' && ch <= \'Z\') || isDigit ch\n        || ch `elem` (" ._-/" :: String)', 'result-text'),
    ('take-1-for-strip',
     'validateSku raw\n  | T.null sku || T.length sku > 120 = Left "SKU must contain 1 to 120 characters"\n  | T.any isControl sku = Left "SKU must not contain control characters"\n  | T.any (not . isSkuCharacter) sku = Left "SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes"\n  | otherwise = Right sku\n  where\n    sku = T.strip raw\n    isSkuCharacter ch =\n      (ch >= \'a\' && ch <= \'z\') || (ch >= \'A\' && ch <= \'Z\') || isDigit ch\n        || ch `elem` (" ._-/" :: String)',
     'validateSku raw\n  | T.null sku || T.length sku > 120 = Left "SKU must contain 1 to 120 characters"\n  | T.any isControl sku = Left "SKU must not contain control characters"\n  | T.any (not . isSkuCharacter) sku = Left "SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes"\n  | otherwise = Right sku\n  where\n    sku = T.take 1 raw\n    isSkuCharacter ch =\n      (ch >= \'a\' && ch <= \'z\') || (ch >= \'A\' && ch <= \'Z\') || isDigit ch\n        || ch `elem` (" ._-/" :: String)', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('validateSku', value)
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
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32), (45, 57), (65, 90), (95, 95), (97, 122))])
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32), (45, 57), (65, 90), (95, 95), (97, 122))])
    result_first_character = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 57), (65, 90), (95, 95), (97, 122))])
    result_last_character = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 57), (65, 90), (95, 95), (97, 122))])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1), some(text, given_needed_2)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 120), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes')]), refusal(-1, [lit('SKU must contain 1 to 120 characters')]), refusal(-1, [lit('SKU must not contain control characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('SKU may contain letters, numbers, spaces, dots, underscores, hyphens, and slashes')]), same(text, '#')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit('SKU must contain 1 to 120 characters')]), same(text, '')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [lit('SKU must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
