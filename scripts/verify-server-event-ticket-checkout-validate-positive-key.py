#!/usr/bin/env python3
"""Source-derived contract of validatePositiveKey and textBody and badRequest in TDF.Server.EventTicketCheckout.

The input is a 64-bit integer. The first parameter is the name of the field:
any text. The claims hold for every such name. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). textBody, badRequest are read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-event-ticket-checkout-validate-positive-key-function.json'
SCRIPT = 'scripts/verify-server-event-ticket-checkout-validate-positive-key.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventTicketCheckout.hs'
MUTATIONS = (
    ('1-for-0',
     'validatePositiveKey fieldName value\n  | value <= 0 = Left (badRequest (fieldName <> " must be positive"))\n  | otherwise = Right value',
     'validatePositiveKey fieldName value\n  | value <= 1 = Left (badRequest (fieldName <> " must be positive"))\n  | otherwise = Right value', 'outcome-2'),
    ('below-for-at-most',
     'validatePositiveKey fieldName value\n  | value <= 0 = Left (badRequest (fieldName <> " must be positive"))\n  | otherwise = Right value',
     'validatePositiveKey fieldName value\n  | value < 0 = Left (badRequest (fieldName <> " must be positive"))\n  | otherwise = Right value', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('textBody')
    m.use('badRequest')
    label = m.text_input('label')
    value = m.variable('value', 'Int64')
    found = m.call('validatePositiveKey', label, value)
    given, number = z3.BoolVal(True), value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [label, lit(' must be positive')]))),
        'outcome-2': z3.And(z3.And(given, number >= 1), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 0, refusal(400, [label, lit(' must be positive')])),
        'outcome-2': z3.And(given, number == 1, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
