#!/usr/bin/env python3
"""Source-derived contract of validateAppleNonceInput and maxAppleNonceChars and stripOuterAsciiSpaces in TDF.ServerAuth.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). maxAppleNonceChars, stripOuterAsciiSpaces are
read from the same module. An unrecognized shape fails closed. What callers do
with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-auth-validate-apple-nonce-input-function.json'
SCRIPT = 'scripts/verify-server-auth-validate-apple-nonce-input.py'
SOURCE = 'tdf-hq/src/TDF/ServerAuth.hs'
MUTATIONS = (
    ('any-x-for-null',
     'validateAppleNonceInput rawNonce\n  | T.null nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must not be blank") }\n  | T.length nonceClean > maxAppleNonceChars =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be 256 characters or fewer") }\n  | T.any isSpace nonceClean || T.any isControl nonceClean || T.any (not . isAscii) nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be printable ASCII without whitespace") }\n  | otherwise = Right nonceClean\n  where\n    nonceClean = stripOuterAsciiSpaces rawNonce',
     'validateAppleNonceInput rawNonce\n  | T.any (== \'x\') nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must not be blank") }\n  | T.length nonceClean > maxAppleNonceChars =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be 256 characters or fewer") }\n  | T.any isSpace nonceClean || T.any isControl nonceClean || T.any (not . isAscii) nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be printable ASCII without whitespace") }\n  | otherwise = Right nonceClean\n  where\n    nonceClean = stripOuterAsciiSpaces rawNonce', 'present-only-when'),
    ('changed-test-f7d8',
     'validateAppleNonceInput rawNonce\n  | T.null nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must not be blank") }\n  | T.length nonceClean > maxAppleNonceChars =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be 256 characters or fewer") }\n  | T.any isSpace nonceClean || T.any isControl nonceClean || T.any (not . isAscii) nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be printable ASCII without whitespace") }\n  | otherwise = Right nonceClean\n  where\n    nonceClean = stripOuterAsciiSpaces rawNonce',
     'validateAppleNonceInput rawNonce\n  | T.null nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must not be blank") }\n  | T.length nonceClean > maxAppleNonceChars =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be 256 characters or fewer") }\n  | T.any isSpace nonceClean || T.any isControl nonceClean || T.any (isAscii) nonceClean =\n      Left err400 { errBody = BL.fromStrict (TE.encodeUtf8 "Apple nonce must be printable ASCII without whitespace") }\n  | otherwise = Right nonceClean\n  where\n    nonceClean = stripOuterAsciiSpaces rawNonce', 'result-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('maxAppleNonceChars')
    m.use('stripOuterAsciiSpaces')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateAppleNonceInput', value)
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
    given_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 126),)])
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    dropped_before = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    dropped_after = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(every(text, given_allowed), some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('Apple nonce must be 256 characters or fewer')]), refusal(400, [lit('Apple nonce must be printable ASCII without whitespace')]), refusal(400, [lit('Apple nonce must not be blank')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' 9'), same(whole, '9')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('Apple nonce must be 256 characters or fewer')]), same(text, '9999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999a')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('Apple nonce must be printable ASCII without whitespace')]), same(text, 'a 9')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [lit('Apple nonce must not be blank')]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
