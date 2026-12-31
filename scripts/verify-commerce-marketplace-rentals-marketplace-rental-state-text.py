#!/usr/bin/env python3
"""Source-derived contract of marketplaceRentalStateText in TDF.Commerce.MarketplaceRentals.

The value ranges over the constructors of MarketplaceRentalState, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-rentals-marketplace-rental-state-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-rentals-marketplace-rental-state-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceRentals.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceRentalStateText state = case state of\n  RentalOnHold -> "on_hold"\n  RentalConfirmed -> "confirmed"\n  RentalReadyForHandoff -> "ready_for_handoff"\n  RentalCheckedOut -> "checked_out"\n  RentalReturnDue -> "return_due"\n  RentalReturnedPendingInspection -> "returned_pending_inspection"\n  RentalDamageReview -> "damage_review"\n  RentalDepositRefundDue -> "deposit_refund_due"\n  RentalClosed -> "closed"\n  RentalCancellationRequested -> "cancellation_requested"\n  RentalCancelled -> "cancelled"\n  RentalNoShow -> "no_show"\n  RentalLost -> "lost"\n  RentalDisputed -> "disputed"\n  RentalExpired -> "expired"',
     'marketplaceRentalStateText state = case state of\n  RentalOnHold -> "on_holdx"\n  RentalConfirmed -> "confirmed"\n  RentalReadyForHandoff -> "ready_for_handoff"\n  RentalCheckedOut -> "checked_out"\n  RentalReturnDue -> "return_due"\n  RentalReturnedPendingInspection -> "returned_pending_inspection"\n  RentalDamageReview -> "damage_review"\n  RentalDepositRefundDue -> "deposit_refund_due"\n  RentalClosed -> "closed"\n  RentalCancellationRequested -> "cancellation_requested"\n  RentalCancelled -> "cancelled"\n  RentalNoShow -> "no_show"\n  RentalLost -> "lost"\n  RentalDisputed -> "disputed"\n  RentalExpired -> "expired"', 'value-1'),
    ('changed-value-2',
     'marketplaceRentalStateText state = case state of\n  RentalOnHold -> "on_hold"\n  RentalConfirmed -> "confirmed"\n  RentalReadyForHandoff -> "ready_for_handoff"\n  RentalCheckedOut -> "checked_out"\n  RentalReturnDue -> "return_due"\n  RentalReturnedPendingInspection -> "returned_pending_inspection"\n  RentalDamageReview -> "damage_review"\n  RentalDepositRefundDue -> "deposit_refund_due"\n  RentalClosed -> "closed"\n  RentalCancellationRequested -> "cancellation_requested"\n  RentalCancelled -> "cancelled"\n  RentalNoShow -> "no_show"\n  RentalLost -> "lost"\n  RentalDisputed -> "disputed"\n  RentalExpired -> "expired"',
     'marketplaceRentalStateText state = case state of\n  RentalOnHold -> "on_hold"\n  RentalConfirmed -> "confirmedx"\n  RentalReadyForHandoff -> "ready_for_handoff"\n  RentalCheckedOut -> "checked_out"\n  RentalReturnDue -> "return_due"\n  RentalReturnedPendingInspection -> "returned_pending_inspection"\n  RentalDamageReview -> "damage_review"\n  RentalDepositRefundDue -> "deposit_refund_due"\n  RentalClosed -> "closed"\n  RentalCancellationRequested -> "cancellation_requested"\n  RentalCancelled -> "cancelled"\n  RentalNoShow -> "no_show"\n  RentalLost -> "lost"\n  RentalDisputed -> "disputed"\n  RentalExpired -> "expired"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceRentalState')
    found = m.call('marketplaceRentalStateText', value)
    other = m.variable('other', 'MarketplaceRentalState')
    other_found = m.call('marketplaceRentalStateText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('RentalOnHold')), z3.Not(found.term == z3.StringVal('on_hold'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('RentalConfirmed')), z3.Not(found.term == z3.StringVal('confirmed'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('RentalReadyForHandoff')), z3.Not(found.term == z3.StringVal('ready_for_handoff'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('RentalCheckedOut')), z3.Not(found.term == z3.StringVal('checked_out'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('RentalReturnDue')), z3.Not(found.term == z3.StringVal('return_due'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('RentalReturnedPendingInspection')), z3.Not(found.term == z3.StringVal('returned_pending_inspection'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('RentalDamageReview')), z3.Not(found.term == z3.StringVal('damage_review'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('RentalDepositRefundDue')), z3.Not(found.term == z3.StringVal('deposit_refund_due'))),
        'value-9': z3.And(z3.Or(value.term == m.constructor('RentalClosed')), z3.Not(found.term == z3.StringVal('closed'))),
        'value-10': z3.And(z3.Or(value.term == m.constructor('RentalCancellationRequested')), z3.Not(found.term == z3.StringVal('cancellation_requested'))),
        'value-11': z3.And(z3.Or(value.term == m.constructor('RentalCancelled')), z3.Not(found.term == z3.StringVal('cancelled'))),
        'value-12': z3.And(z3.Or(value.term == m.constructor('RentalNoShow')), z3.Not(found.term == z3.StringVal('no_show'))),
        'value-13': z3.And(z3.Or(value.term == m.constructor('RentalLost')), z3.Not(found.term == z3.StringVal('lost'))),
        'value-14': z3.And(z3.Or(value.term == m.constructor('RentalDisputed')), z3.Not(found.term == z3.StringVal('disputed'))),
        'value-15': z3.And(z3.Or(value.term == m.constructor('RentalExpired')), z3.Not(found.term == z3.StringVal('expired'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'rental-on-hold': z3.And(value.term == m.constructor('RentalOnHold'), found.term == z3.StringVal('on_hold')),
        'rental-confirmed': z3.And(value.term == m.constructor('RentalConfirmed'), found.term == z3.StringVal('confirmed')),
        'rental-ready-for-handoff': z3.And(value.term == m.constructor('RentalReadyForHandoff'), found.term == z3.StringVal('ready_for_handoff')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
