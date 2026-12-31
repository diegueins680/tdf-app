#!/usr/bin/env python3
"""Source-derived contract of staffFeeRefusalMessage in TDF.Commerce.MerchProcessorFee.

The value ranges over the constructors of StaffFeeRefusal, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-processor-fee-staff-fee-refusal-message-function.json'
SCRIPT = 'scripts/verify-commerce-merch-processor-fee-staff-fee-refusal-message.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchProcessorFee.hs'
MUTATIONS = (
    ('changed-value-1',
     'staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"\nstaffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\nstaffFeeRefusalMessage StaffFeeProviderReported =\n  "The processor cost of this order was reported by its payment method and is not edited by hand"\nstaffFeeRefusalMessage StaffFeeInSettlement =\n  "This order is already in a settlement; its processor cost can no longer change"\nstaffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"',
     'staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not foundx"\nstaffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\nstaffFeeRefusalMessage StaffFeeProviderReported =\n  "The processor cost of this order was reported by its payment method and is not edited by hand"\nstaffFeeRefusalMessage StaffFeeInSettlement =\n  "This order is already in a settlement; its processor cost can no longer change"\nstaffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"', 'value-1'),
    ('changed-value-2',
     'staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"\nstaffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid order"\nstaffFeeRefusalMessage StaffFeeProviderReported =\n  "The processor cost of this order was reported by its payment method and is not edited by hand"\nstaffFeeRefusalMessage StaffFeeInSettlement =\n  "This order is already in a settlement; its processor cost can no longer change"\nstaffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"',
     'staffFeeRefusalMessage StaffFeeOrderMissing = "Store order not found"\nstaffFeeRefusalMessage StaffFeeNotPaid = "A processor cost is recorded only for a paid orderx"\nstaffFeeRefusalMessage StaffFeeProviderReported =\n  "The processor cost of this order was reported by its payment method and is not edited by hand"\nstaffFeeRefusalMessage StaffFeeInSettlement =\n  "This order is already in a settlement; its processor cost can no longer change"\nstaffFeeRefusalMessage StaffFeeAboveNet = "The processor cost exceeds what the seller is owed for this order"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'StaffFeeRefusal')
    found = m.call('staffFeeRefusalMessage', value)
    other = m.variable('other', 'StaffFeeRefusal')
    other_found = m.call('staffFeeRefusalMessage', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('StaffFeeOrderMissing')), z3.Not(found.term == z3.StringVal('Store order not found'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('StaffFeeNotPaid')), z3.Not(found.term == z3.StringVal('A processor cost is recorded only for a paid order'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('StaffFeeProviderReported')), z3.Not(found.term == z3.StringVal('The processor cost of this order was reported by its payment method and is not edited by hand'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('StaffFeeInSettlement')), z3.Not(found.term == z3.StringVal('This order is already in a settlement; its processor cost can no longer change'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('StaffFeeAboveNet')), z3.Not(found.term == z3.StringVal('The processor cost exceeds what the seller is owed for this order'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'staff-fee-order-missing': z3.And(value.term == m.constructor('StaffFeeOrderMissing'), found.term == z3.StringVal('Store order not found')),
        'staff-fee-not-paid': z3.And(value.term == m.constructor('StaffFeeNotPaid'), found.term == z3.StringVal('A processor cost is recorded only for a paid order')),
        'staff-fee-provider-reported': z3.And(value.term == m.constructor('StaffFeeProviderReported'), found.term == z3.StringVal('The processor cost of this order was reported by its payment method and is not edited by hand')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
