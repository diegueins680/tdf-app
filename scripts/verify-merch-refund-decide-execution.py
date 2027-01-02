#!/usr/bin/env python3
"""Source-derived contract of decideExecution and independent in TDF.Commerce.MerchRefundExecution.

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

CONTRACT = 'formal/system/merch-refund-decide-execution-function.json'
SCRIPT = 'scripts/verify-merch-refund-decide-execution.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('requester-may-execute',
     ' || not (independent actor facts) =\n      Left "A refund is executed',
     ' =\n      Left "A refund is executed', 'never-by-the-requester'),
    ('provider-asked-again',
     'rfStatus facts == "approved" && rfExecution facts == Nothing = Right AskProvider',
     'rfStatus facts == "approved" = Right AskProvider', 'provider-asked-once'),
    ('manual-rail-executed',
     '  | rfRail facts == RailManual =\n      Left "This payment method is refunded outside TDF. Record the receipt of the refund instead"\n',
     '', 'only-paypal-is-executed'),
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
    accepted, step, status, body = m.call('decideExecution', actor, facts).term

    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    gives = lambda name: z3.And(accepted, step == m.constructor(name))
    acts = z3.And(accepted, step != m.constructor('NothingLeft'))
    claims = {
        'decision': z3.Not(z3.If(state('succeeded'), gives('NothingLeft'),
            z3.If(z3.Or(state('requested'), state('cancelled'), state('failed'), z3.Not(independent)), refuses('A refund is executed after a different person approved it, by someone other than its requester'),
            z3.If(z3.Not(paypal), refuses('This payment method is refunded outside TDF. Record the receipt of the refund instead'),
            z3.If(z3.And(state('approved'), z3.Not(started)), gives('AskProvider'),
            z3.If(z3.And(state('processing'), named), gives('ReadProviderRecord'),
            z3.If(state('processing'), gives('WaitForStaff'), refuses('This refund cannot be executed in its current state')))))))),
        'never-by-the-requester': z3.And(acts, a == requester),
        'never-before-independent-approval': z3.And(acts, z3.Or(z3.Not(approved), approver == requester)),
        'provider-asked-once': z3.And(gives('AskProvider'), z3.Or(started, z3.Not(state('approved')))),
        'only-paypal-is-executed': z3.And(acts, z3.Not(paypal)),
    }
    ready = z3.And(a == 3, requester == 1, approved, approver == 2, paypal)
    witnesses = {
        'approved-refund-asks-provider': z3.And(ready, state('approved'), z3.Not(started), gives('AskProvider')),
        'named-refund-is-read-back': z3.And(ready, state('processing'), named, gives('ReadProviderRecord')),
        'requester-refused': z3.And(a == 1, requester == 1, approved, approver == 2, paypal, state('approved'),
                                    refuses('A refund is executed after a different person approved it, by someone other than its requester')),
        'manual-rail-refused': z3.And(a == 3, requester == 1, approved, approver == 2, z3.Not(paypal),
                                      state('approved'), refuses('This payment method is refunded outside TDF. Record the receipt of the refund instead')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
