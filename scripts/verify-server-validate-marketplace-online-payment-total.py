#!/usr/bin/env python3
"""Source-derived contract of validateMarketplaceOnlinePaymentTotal in TDF.Server.

The input is a 64-bit integer. The second parameter is the name of the field:
any text. The claims hold for every such name. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-marketplace-online-payment-total-function.json'
SCRIPT = 'scripts/verify-server-validate-marketplace-online-payment-total.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('1-for-0',
     'validateMarketplaceOnlinePaymentTotal totalCents\n  | totalCents > 0 = Right totalCents\n  | otherwise =\n      Left err400 { errBody = "El carrito debe tener un total mayor a 0 para pagar en linea." }',
     'validateMarketplaceOnlinePaymentTotal totalCents\n  | totalCents > 1 = Right totalCents\n  | otherwise =\n      Left err400 { errBody = "El carrito debe tener un total mayor a 0 para pagar en linea." }', 'outcome-2'),
    ('at-least-for-above',
     'validateMarketplaceOnlinePaymentTotal totalCents\n  | totalCents > 0 = Right totalCents\n  | otherwise =\n      Left err400 { errBody = "El carrito debe tener un total mayor a 0 para pagar en linea." }',
     'validateMarketplaceOnlinePaymentTotal totalCents\n  | totalCents >= 0 = Right totalCents\n  | otherwise =\n      Left err400 { errBody = "El carrito debe tener un total mayor a 0 para pagar en linea." }', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int')
    found = m.call('validateMarketplaceOnlinePaymentTotal', value)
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
        'outcome-1': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('El carrito debe tener un total mayor a 0 para pagar en linea.')]))),
        'outcome-2': z3.And(z3.And(given, number >= 1), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 0, refusal(400, [lit('El carrito debe tener un total mayor a 0 para pagar en linea.')])),
        'outcome-2': z3.And(given, number == 1, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
