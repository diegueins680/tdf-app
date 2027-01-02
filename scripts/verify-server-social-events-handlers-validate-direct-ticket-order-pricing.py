#!/usr/bin/env python3
"""Source-derived contract of validateDirectTicketOrderPricing in TDF.Server.SocialEventsHandlers.

The inputs are, in order: a Boolean; a 64-bit integer. A refusal is an error of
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

CONTRACT = 'formal/system/server-social-events-handlers-validate-direct-ticket-order-pricing-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-direct-ticket-order-pricing.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('1-for-0',
     'validateDirectTicketOrderPricing _ authoritativeTierPriceCents\n    | authoritativeTierPriceCents < 0 =\n        Left err500{errBody = "Stored ticket tier price is invalid"}\n    | authoritativeTierPriceCents > 0 =\n        Left\n            err409\n                { errBody =\n                    "Priced ticket orders require a server-verified checkout"\n                }\n    | otherwise = Right ()',
     'validateDirectTicketOrderPricing _ authoritativeTierPriceCents\n    | authoritativeTierPriceCents < 1 =\n        Left err500{errBody = "Stored ticket tier price is invalid"}\n    | authoritativeTierPriceCents > 0 =\n        Left\n            err409\n                { errBody =\n                    "Priced ticket orders require a server-verified checkout"\n                }\n    | otherwise = Right ()', 'outcome-2'),
    ('err422-for-err500',
     'validateDirectTicketOrderPricing _ authoritativeTierPriceCents\n    | authoritativeTierPriceCents < 0 =\n        Left err500{errBody = "Stored ticket tier price is invalid"}\n    | authoritativeTierPriceCents > 0 =\n        Left\n            err409\n                { errBody =\n                    "Priced ticket orders require a server-verified checkout"\n                }\n    | otherwise = Right ()',
     'validateDirectTicketOrderPricing _ authoritativeTierPriceCents\n    | authoritativeTierPriceCents < 0 =\n        Left err422{errBody = "Stored ticket tier price is invalid"}\n    | authoritativeTierPriceCents > 0 =\n        Left\n            err409\n                { errBody =\n                    "Priced ticket orders require a server-verified checkout"\n                }\n    | otherwise = Right ()', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'Bool')
    p2 = m.variable('p2', 'Int')
    g2, n2 = z3.BoolVal(True), p2.term
    found = m.call('validateDirectTicketOrderPricing', p1, p2)
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(z3.And(g2, n2 <= -1)), z3.Not(refusal(500, [lit('Stored ticket tier price is invalid')]))),
        'outcome-2': z3.And(z3.And(z3.And(g2, n2 == 0)), z3.Not(accepted)),
        'outcome-3': z3.And(z3.And(z3.And(g2, n2 >= 1)), z3.Not(refusal(409, [lit('Priced ticket orders require a server-verified checkout')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term, z3.And(g2, n2 <= -1)), refusal(500, [lit('Stored ticket tier price is invalid')])),
        'outcome-2': z3.And(z3.And(p1.term, z3.And(g2, n2 == 0)), accepted),
        'outcome-3': z3.And(z3.And(p1.term, z3.And(g2, n2 >= 1)), refusal(409, [lit('Priced ticket orders require a server-verified checkout')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
