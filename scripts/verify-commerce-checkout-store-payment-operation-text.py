#!/usr/bin/env python3
"""Source-derived contract of paymentOperationText in TDF.Commerce.CheckoutStore.

The value ranges over the constructors of PaymentOperation, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-checkout-store-payment-operation-text-function.json'
SCRIPT = 'scripts/verify-commerce-checkout-store-payment-operation-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'paymentOperationText operation = case operation of\n  OperationCreate -> "create"\n  OperationAuthorize -> "authorize"\n  OperationCapture -> "capture"\n  OperationManualVerify -> "manual_verify"',
     'paymentOperationText operation = case operation of\n  OperationCreate -> "createx"\n  OperationAuthorize -> "authorize"\n  OperationCapture -> "capture"\n  OperationManualVerify -> "manual_verify"', 'value-1'),
    ('changed-value-2',
     'paymentOperationText operation = case operation of\n  OperationCreate -> "create"\n  OperationAuthorize -> "authorize"\n  OperationCapture -> "capture"\n  OperationManualVerify -> "manual_verify"',
     'paymentOperationText operation = case operation of\n  OperationCreate -> "create"\n  OperationAuthorize -> "authorizex"\n  OperationCapture -> "capture"\n  OperationManualVerify -> "manual_verify"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'PaymentOperation')
    found = m.call('paymentOperationText', value)
    other = m.variable('other', 'PaymentOperation')
    other_found = m.call('paymentOperationText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('OperationCreate')), z3.Not(found.term == z3.StringVal('create'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('OperationAuthorize')), z3.Not(found.term == z3.StringVal('authorize'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('OperationCapture')), z3.Not(found.term == z3.StringVal('capture'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('OperationManualVerify')), z3.Not(found.term == z3.StringVal('manual_verify'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'operation-create': z3.And(value.term == m.constructor('OperationCreate'), found.term == z3.StringVal('create')),
        'operation-authorize': z3.And(value.term == m.constructor('OperationAuthorize'), found.term == z3.StringVal('authorize')),
        'operation-capture': z3.And(value.term == m.constructor('OperationCapture'), found.term == z3.StringVal('capture')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
