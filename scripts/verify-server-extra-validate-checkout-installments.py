#!/usr/bin/env python3
"""Source-derived contract of validateCheckoutInstallments in TDF.ServerExtra.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-validate-checkout-installments-function.json'
SCRIPT = 'scripts/verify-server-extra-validate-checkout-installments.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('2-for-1',
     'validateCheckoutInstallments Nothing = Right Nothing\nvalidateCheckoutInstallments (Just installments)\n  | installments < 1 =\n      Left err400 { errBody = "paymentInstallments must be at least 1" }\n  | installments > 60 =\n      Left err400 { errBody = "paymentInstallments must be 60 or fewer" }\n  | otherwise =\n      Right (Just installments)',
     'validateCheckoutInstallments Nothing = Right Nothing\nvalidateCheckoutInstallments (Just installments)\n  | installments < 2 =\n      Left err400 { errBody = "paymentInstallments must be at least 1" }\n  | installments > 60 =\n      Left err400 { errBody = "paymentInstallments must be 60 or fewer" }\n  | otherwise =\n      Right (Just installments)', 'outcome-3'),
    ('61-for-60',
     'validateCheckoutInstallments Nothing = Right Nothing\nvalidateCheckoutInstallments (Just installments)\n  | installments < 1 =\n      Left err400 { errBody = "paymentInstallments must be at least 1" }\n  | installments > 60 =\n      Left err400 { errBody = "paymentInstallments must be 60 or fewer" }\n  | otherwise =\n      Right (Just installments)',
     'validateCheckoutInstallments Nothing = Right Nothing\nvalidateCheckoutInstallments (Just installments)\n  | installments < 1 =\n      Left err400 { errBody = "paymentInstallments must be at least 1" }\n  | installments > 61 =\n      Left err400 { errBody = "paymentInstallments must be 60 or fewer" }\n  | otherwise =\n      Right (Just installments)', 'outcome-4'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateCheckoutInstallments', value)
    given, number = value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'outcome-2': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('paymentInstallments must be at least 1')]))),
        'outcome-3': z3.And(z3.And(given, z3.And(number >= 1, number <= 60)), z3.Not(z3.And(accepted, payload[0], payload[1] == number))),
        'outcome-4': z3.And(z3.And(given, number >= 61), z3.Not(refusal(400, [lit('paymentInstallments must be 60 or fewer')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, z3.Not(payload[0]))),
        'outcome-2': z3.And(given, number == 0, refusal(400, [lit('paymentInstallments must be at least 1')])),
        'outcome-3': z3.And(given, number == 60, z3.And(accepted, payload[0], payload[1] == number)),
        'outcome-4': z3.And(given, number == 61, refusal(400, [lit('paymentInstallments must be 60 or fewer')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
