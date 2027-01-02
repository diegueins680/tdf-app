#!/usr/bin/env python3
"""Source-derived contract of decideProviderReference and independent in TDF.Commerce.MerchRefundExecution.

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

CONTRACT = 'formal/system/merch-refund-decide-provider-reference-function.json'
SCRIPT = 'scripts/verify-merch-refund-decide-provider-reference.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('identifier-replaced',
     '  | isJust (rfProviderRefundId facts) = Left "This refund already names its provider refund"\n',
     '', 'recorded-identifier-is-not-replaced'),
    ('reference-by-requester',
     '  | not (independent actor facts) =\n      Left "The provider reference is recorded by someone other than the refund\'s requester, after approval"\n',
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
    accepted, _, status, body = m.call('decideProviderReference', actor, facts).term

    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'decision': z3.Not(z3.If(z3.Not(paypal), refuses('Only a PayPal refund has a provider record to read back'), z3.If(z3.Not(independent), refuses("The provider reference is recorded by someone other than the refund's requester, after approval"),
            z3.If(z3.Not(z3.And(state('processing'), open_outcome)), refuses('Only a refund whose outcome is unknown takes a provider reference'),
            z3.If(named, refuses('This refund already names its provider refund'), accepted))))),
        'recorded-identifier-is-not-replaced': z3.And(accepted, named),
        'never-by-the-requester': z3.And(accepted, a == requester),
        'never-before-independent-approval': z3.And(accepted, z3.Or(z3.Not(approved), approver == requester)),
        'only-for-paypal': z3.And(accepted, z3.Not(paypal)),
        'only-while-the-outcome-is-open': z3.And(accepted, z3.Not(z3.And(state('processing'), open_outcome))),
    }
    ready = z3.And(a == 3, requester == 1, approved, approver == 2, paypal, state('processing'))
    witnesses = {
        'unknown-outcome-takes-a-reference': z3.And(ready, started, execution == m.constructor('OutcomeUnknown'),
                                                    z3.Not(named), accepted),
        'named-refund-refused': z3.And(ready, started, execution == m.constructor('OutcomeUnknown'), named,
                                       refuses('This refund already names its provider refund')),
        'awaiting-readback-refused': z3.And(ready, started, execution == m.constructor('AwaitingReadback'),
                                            refuses('Only a refund whose outcome is unknown takes a provider reference')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
