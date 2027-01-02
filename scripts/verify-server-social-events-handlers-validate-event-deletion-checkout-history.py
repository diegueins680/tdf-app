#!/usr/bin/env python3
"""Source-derived contract of validateEventDeletionCheckoutHistory in TDF.Server.SocialEventsHandlers.

The input is a Boolean. The second parameter is the name of the field: any
text. The claims hold for every such name. A refusal is an error of Servant:
its status is the number in the name of the error, and its message is the body,
read as text (a literal body is ASCII, so its bytes are its characters). An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-event-deletion-checkout-history-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-event-deletion-checkout-history.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('err422-for-err409',
     'validateEventDeletionCheckoutHistory hasTicketOrders\n    | hasTicketOrders =\n        Left\n            err409\n                { errBody =\n                    "Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout history"\n                }\n    | otherwise = Right ()',
     'validateEventDeletionCheckoutHistory hasTicketOrders\n    | hasTicketOrders =\n        Left\n            err422\n                { errBody =\n                    "Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout history"\n                }\n    | otherwise = Right ()', 'outcome-1'),
    ('changed-message-c7fb',
     'validateEventDeletionCheckoutHistory hasTicketOrders\n    | hasTicketOrders =\n        Left\n            err409\n                { errBody =\n                    "Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout history"\n                }\n    | otherwise = Right ()',
     'validateEventDeletionCheckoutHistory hasTicketOrders\n    | hasTicketOrders =\n        Left\n            err409\n                { errBody =\n                    "Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout historyx"\n                }\n    | otherwise = Right ()', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Bool')
    found = m.call('validateEventDeletionCheckoutHistory', value)
    flag = value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(flag, z3.Not(refusal(409, [lit('Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout history')]))),
        'outcome-2': z3.And(z3.Not(flag), z3.Not(accepted)),
    }
    witnesses = {
        'outcome-1': z3.And(flag, refusal(409, [lit('Events with ticket orders cannot be deleted; unpublish the event instead to preserve checkout history')])),
        'outcome-2': z3.And(z3.Not(flag), accepted),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
