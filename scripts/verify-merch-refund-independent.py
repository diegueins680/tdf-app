#!/usr/bin/env python3
"""Source-derived contract of independent in TDF.Commerce.MerchRefundExecution.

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

CONTRACT = 'formal/system/merch-refund-independent-function.json'
SCRIPT = 'scripts/verify-merch-refund-independent.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchRefundExecution.hs'
MUTATIONS = (
    ('requester-counts',
     'actor > 0 && actor /= rfRequestedBy facts\n',
     'actor > 0\n', 'requester-is-never-independent'),
    ('self-approval-counts',
     'approver > 0 && approver /= rfRequestedBy facts',
     'approver > 0', 'needs-approval-by-another-person'),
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

    holds = m.call('independent', actor, facts).term
    claims = {
        'independence': z3.Xor(holds, independent),
        'requester-is-never-independent': z3.And(holds, a == requester),
        'needs-approval-by-another-person': z3.And(holds, z3.Or(z3.Not(approved), approver == requester)),
    }
    witnesses = {
        'third-person-after-approval': z3.And(a == 3, requester == 1, approved, approver == 2, holds),
        'approver-acts': z3.And(a == 2, requester == 1, approved, approver == 2, holds),
        'requester-refused': z3.And(a == 1, requester == 1, approved, approver == 2, z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
