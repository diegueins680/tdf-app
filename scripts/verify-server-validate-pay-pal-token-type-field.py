#!/usr/bin/env python3
"""Source-derived contract of validatePayPalTokenTypeField and normalizeOptionalInput in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). normalizeOptionalInput is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-pay-pal-token-type-field-function.json'
SCRIPT = 'scripts/verify-server-validate-pay-pal-token-type-field.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validatePayPalTokenTypeField mRawTokenType =\n  case normalizeOptionalInput mRawTokenType of\n    Just tokenType | T.toLower tokenType == "bearer" ->\n      Right ()\n    _ ->\n      Left err502\n        { errBody = "PayPal token response token_type must be Bearer"\n        }',
     'validatePayPalTokenTypeField mRawTokenType =\n  case normalizeOptionalInput mRawTokenType of\n    Just tokenType | T.toLower tokenType == "bearerx" ->\n      Right ()\n    _ ->\n      Left err502\n        { errBody = "PayPal token response token_type must be Bearer"\n        }', 'case-1'),
    ('changed-literal-2',
     'validatePayPalTokenTypeField mRawTokenType =\n  case normalizeOptionalInput mRawTokenType of\n    Just tokenType | T.toLower tokenType == "bearer" ->\n      Right ()\n    _ ->\n      Left err502\n        { errBody = "PayPal token response token_type must be Bearer"\n        }',
     'validatePayPalTokenTypeField mRawTokenType =\n  case normalizeOptionalInput mRawTokenType of\n    Just tokenType | T.toLower tokenType == "earer" ->\n      Right ()\n    _ ->\n      Left err502\n        { errBody = "PayPal token response token_type must be Bearer"\n        }', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalizeOptionalInput')
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validatePayPalTokenTypeField', optional)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(z3.Not(ok), status == 502, same(body, 'PayPal token response token_type must be Bearer')))),
        'case-1': z3.And(given, z3.And(is_('bearer'), z3.Not(z3.And(ok, z3.BoolVal(True))))),
        'other-texts': z3.And(given, z3.And(z3.Not(is_('bearer')), z3.Not(z3.And(z3.Not(ok), status == 502, same(body, 'PayPal token response token_type must be Bearer'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('bearer')), z3.And(ok, z3.BoolVal(True))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('')), z3.And(z3.Not(ok), status == 502, same(body, 'PayPal token response token_type must be Bearer'))),
        'no-text': z3.And(z3.Not(given), z3.And(z3.Not(ok), status == 502, same(body, 'PayPal token response token_type must be Bearer'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
