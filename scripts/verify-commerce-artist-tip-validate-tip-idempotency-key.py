#!/usr/bin/env python3
"""Source-derived contract of validateTipIdempotencyKey in TDF.Commerce.ArtistTip.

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

CONTRACT = 'formal/system/commerce-artist-tip-validate-tip-idempotency-key-function.json'
SCRIPT = 'scripts/verify-commerce-artist-tip-validate-tip-idempotency-key.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ArtistTip.hs'
MUTATIONS = (
    ('any-x-for-null',
     'validateTipIdempotencyKey raw\n  | T.null raw || T.length raw > 128 =\n      Left "Idempotency-Key must contain 1 to 128 characters"\n  | not (T.all allowed raw) =\n      Left "Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores"\n  | otherwise = Right raw\n  where\n    allowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')',
     'validateTipIdempotencyKey raw\n  | T.any (== \'x\') raw || T.length raw > 128 =\n      Left "Idempotency-Key must contain 1 to 128 characters"\n  | not (T.all allowed raw) =\n      Left "Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores"\n  | otherwise = Right raw\n  where\n    allowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')', 'present-when'),
    ('1-length-for-length',
     'validateTipIdempotencyKey raw\n  | T.null raw || T.length raw > 128 =\n      Left "Idempotency-Key must contain 1 to 128 characters"\n  | not (T.all allowed raw) =\n      Left "Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores"\n  | otherwise = Right raw\n  where\n    allowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')',
     'validateTipIdempotencyKey raw\n  | T.null raw || 1 + T.length raw > 128 =\n      Left "Idempotency-Key must contain 1 to 128 characters"\n  | not (T.all allowed raw) =\n      Left "Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores"\n  | otherwise = Right raw\n  where\n    allowed c = isAscii c && (isAlphaNum c || c == \'-\' || c == \'_\')', 'result-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('validateTipIdempotencyKey', value)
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
    given_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (65, 90), (95, 95), (97, 122))])
    claims = {
        'present-when': present != z3.And(z3.And(text.length >= 1, text.length <= 128), every(text, given_allowed)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(before == 0, text.length - before - result.length == 0))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 128), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('Idempotency-Key must contain 1 to 128 characters')]), refusal(-1, [lit('Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('Idempotency-Key must contain 1 to 128 characters')]), same(text, '')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit('Idempotency-Key must contain only ASCII letters, digits, hyphens or underscores')]), same(text, ' ')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
