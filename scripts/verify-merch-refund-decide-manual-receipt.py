#!/usr/bin/env python3
"""Source-derived contract of decideManualReceipt and independent in TDF.Commerce.MerchRefundExecution.

The actor ranges over the signed 64-bit integers and the facts over every value
of RefundFacts: any status text, any requester, an absent or present approver,
both rails, an absent execution or any of its four states, and an absent or
present provider refund identifier. The field names are read as the selectors
of the record declaration. An unrecognized shape fails closed. The stored
refund the facts are read from, the administrator check on the actor, the
transaction that takes the refund permit, the provider transport and the
receipt evidence are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-refund-decide-manual-receipt-function.json'
SCRIPT = 'scripts/verify-merch-refund-decide-manual-receipt.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('receipt-for-paypal',
     '  | rfRail facts /= RailManual =\n      Left "A PayPal refund is confirmed by PayPal\'s own record, not by a receipt"\n',
     '', 'no-receipt-for-a-paypal-refund'),
    ('receipt-by-requester',
     '  | not (independent actor facts) =\n      Left "The receipt is recorded after a different person approved the refund, by someone other than its requester"\n',
     '', 'never-by-the-requester'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    actor, facts = m.variable('actor', 'Int64'), m.variable('facts', 'RefundFacts')
    fields, lit, a = facts.term, fc.hs.text_literal, actor.term
    state = lambda name: fc.hs.identical(fields['rfStatus'], lit(name))
    requester = fields['rfRequestedBy'].term
    approved, approver = fields['rfApprovedBy'].term
    started, execution = fields['rfExecution'].term
    named = fields['rfProviderRefundId'].term[0]
    paypal = fields['rfRail'].term == m.constructor('RailPayPal')
    independent = z3.And(a > 0, a != requester, approved, approver > 0, approver != requester)
    open_outcome = z3.And(started, z3.Or(execution == m.constructor('Executing'),
                                         execution == m.constructor('OutcomeUnknown')))

    m.use('independent')
    accepted, _, status, body = m.call('decideManualReceipt', actor, facts).term

    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'decision': z3.Not(z3.If(paypal, refuses("A PayPal refund is confirmed by PayPal's own record, not by a receipt"), z3.If(state('succeeded'), refuses('This refund is already complete'),
            z3.If(z3.Not(independent), refuses('The receipt is recorded after a different person approved the refund, by someone other than its requester'),
            z3.If(z3.And(state('approved'), z3.Not(started)), accepted,
            z3.If(z3.And(state('processing'), open_outcome), accepted, refuses('This refund is not waiting for a receipt'))))))),
        'no-receipt-for-a-paypal-refund': z3.And(accepted, paypal),
        'never-by-the-requester': z3.And(accepted, a == requester),
        'never-before-independent-approval': z3.And(accepted, z3.Or(z3.Not(approved), approver == requester)),
        'not-after-completion': z3.And(accepted, state('succeeded')),
    }
    ready = z3.And(a == 3, requester == 1, approved, approver == 2)
    witnesses = {
        'approved-manual-refund-takes-a-receipt': z3.And(ready, z3.Not(paypal), state('approved'), z3.Not(started),
                                                         accepted),
        'paypal-refund-refused': z3.And(ready, paypal, state('approved'), refuses("A PayPal refund is confirmed by PayPal's own record, not by a receipt")),
        'requester-refused': z3.And(a == 1, requester == 1, approved, approver == 2, z3.Not(paypal),
                                    state('approved'), refuses('The receipt is recorded after a different person approved the refund, by someone other than its requester')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
