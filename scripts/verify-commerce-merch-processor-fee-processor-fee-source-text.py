#!/usr/bin/env python3
"""Source-derived contract of processorFeeSourceText in TDF.Commerce.MerchProcessorFee.

The value ranges over the constructors of ProcessorFeeSource, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-merch-processor-fee-processor-fee-source-text-function.json'
SCRIPT = 'scripts/verify-commerce-merch-processor-fee-processor-fee-source-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchProcessorFee.hs'
MUTATIONS = (
    ('changed-value-1',
     'processorFeeSourceText FeeProviderReported = "provider_reported"\nprocessorFeeSourceText FeeStaffRecorded = "staff_recorded"\nprocessorFeeSourceText FeeNone = "no_fee"',
     'processorFeeSourceText FeeProviderReported = "provider_reportedx"\nprocessorFeeSourceText FeeStaffRecorded = "staff_recorded"\nprocessorFeeSourceText FeeNone = "no_fee"', 'value-1'),
    ('changed-value-2',
     'processorFeeSourceText FeeProviderReported = "provider_reported"\nprocessorFeeSourceText FeeStaffRecorded = "staff_recorded"\nprocessorFeeSourceText FeeNone = "no_fee"',
     'processorFeeSourceText FeeProviderReported = "provider_reported"\nprocessorFeeSourceText FeeStaffRecorded = "staff_recordedx"\nprocessorFeeSourceText FeeNone = "no_fee"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'ProcessorFeeSource')
    found = m.call('processorFeeSourceText', value)
    other = m.variable('other', 'ProcessorFeeSource')
    other_found = m.call('processorFeeSourceText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('FeeProviderReported')), z3.Not(found.term == z3.StringVal('provider_reported'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('FeeStaffRecorded')), z3.Not(found.term == z3.StringVal('staff_recorded'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('FeeNone')), z3.Not(found.term == z3.StringVal('no_fee'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'fee-provider-reported': z3.And(value.term == m.constructor('FeeProviderReported'), found.term == z3.StringVal('provider_reported')),
        'fee-staff-recorded': z3.And(value.term == m.constructor('FeeStaffRecorded'), found.term == z3.StringVal('staff_recorded')),
        'fee-none': z3.And(value.term == m.constructor('FeeNone'), found.term == z3.StringVal('no_fee')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
