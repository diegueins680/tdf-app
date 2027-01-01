#!/usr/bin/env python3
"""Source-derived contract of domoQuoteStateText in TDF.Commerce.DomoQuotes.

The value ranges over the constructors of DomoQuoteState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-domo-quotes-domo-quote-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-domo-quotes-domo-quote-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/DomoQuotes.hs'
MUTATIONS = (
    ('changed-value-1',
     'domoQuoteStateText state = case state of\n  DomoDraft -> "draft"\n  DomoSent -> "sent"\n  DomoViewed -> "viewed"\n  DomoAccepted -> "accepted"\n  DomoDepositDue -> "deposit_due"\n  DomoDepositPaid -> "deposit_paid"\n  DomoInProgress -> "in_progress"\n  DomoBalanceDue -> "balance_due"\n  DomoCompleted -> "completed"\n  DomoCancelled -> "cancelled"\n  DomoExpired -> "expired"',
     'domoQuoteStateText state = case state of\n  DomoDraft -> "draftx"\n  DomoSent -> "sent"\n  DomoViewed -> "viewed"\n  DomoAccepted -> "accepted"\n  DomoDepositDue -> "deposit_due"\n  DomoDepositPaid -> "deposit_paid"\n  DomoInProgress -> "in_progress"\n  DomoBalanceDue -> "balance_due"\n  DomoCompleted -> "completed"\n  DomoCancelled -> "cancelled"\n  DomoExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'domoQuoteStateText state = case state of\n  DomoDraft -> "draft"\n  DomoSent -> "sent"\n  DomoViewed -> "viewed"\n  DomoAccepted -> "accepted"\n  DomoDepositDue -> "deposit_due"\n  DomoDepositPaid -> "deposit_paid"\n  DomoInProgress -> "in_progress"\n  DomoBalanceDue -> "balance_due"\n  DomoCompleted -> "completed"\n  DomoCancelled -> "cancelled"\n  DomoExpired -> "expired"',
     'domoQuoteStateText state = case state of\n  DomoDraft -> "draft"\n  DomoSent -> "sentx"\n  DomoViewed -> "viewed"\n  DomoAccepted -> "accepted"\n  DomoDepositDue -> "deposit_due"\n  DomoDepositPaid -> "deposit_paid"\n  DomoInProgress -> "in_progress"\n  DomoBalanceDue -> "balance_due"\n  DomoCompleted -> "completed"\n  DomoCancelled -> "cancelled"\n  DomoExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'DomoQuoteState')
    found = m.call('domoQuoteStateText', value)
    other = m.variable('other', 'DomoQuoteState')
    other_found = m.call('domoQuoteStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('DomoDraft')), z3.Not(found.term == z3.StringVal('draft'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('DomoSent')), z3.Not(found.term == z3.StringVal('sent'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('DomoViewed')), z3.Not(found.term == z3.StringVal('viewed'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('DomoAccepted')), z3.Not(found.term == z3.StringVal('accepted'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('DomoDepositDue')), z3.Not(found.term == z3.StringVal('deposit_due'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('DomoDepositPaid')), z3.Not(found.term == z3.StringVal('deposit_paid'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('DomoInProgress')), z3.Not(found.term == z3.StringVal('in_progress'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('DomoBalanceDue')), z3.Not(found.term == z3.StringVal('balance_due'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('DomoCompleted')), z3.Not(found.term == z3.StringVal('completed'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('DomoCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-11': z3.And(z3.Or(value.term == m.constructor('DomoExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'domo-draft': z3.And(value.term == m.constructor('DomoDraft'), found.term == z3.StringVal('draft')),
        'domo-sent': z3.And(value.term == m.constructor('DomoSent'), found.term == z3.StringVal('sent')),
        'domo-viewed': z3.And(value.term == m.constructor('DomoViewed'), found.term == z3.StringVal('viewed')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
