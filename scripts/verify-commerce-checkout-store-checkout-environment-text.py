#!/usr/bin/env python3
"""Source-derived contract of checkoutEnvironmentText in TDF.Commerce.CheckoutStore.

The value ranges over the constructors of CheckoutEnvironment, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-checkout-store-checkout-environment-text-function.json'
SCRIPT = 'scripts/verify-commerce-checkout-store-checkout-environment-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CheckoutStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
     'checkoutEnvironmentText CheckoutSandbox = "sandboxx"\ncheckoutEnvironmentText CheckoutProduction = "production"', 'value-1'),
    ('changed-value-2',
     'checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "production"',
     'checkoutEnvironmentText CheckoutSandbox = "sandbox"\ncheckoutEnvironmentText CheckoutProduction = "productionx"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'CheckoutEnvironment')
    found = m.call('checkoutEnvironmentText', value)
    other = m.variable('other', 'CheckoutEnvironment')
    other_found = m.call('checkoutEnvironmentText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('CheckoutSandbox')), z3.Not(found.term == z3.StringVal('sandbox'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('CheckoutProduction')), z3.Not(found.term == z3.StringVal('production'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'checkout-sandbox': z3.And(value.term == m.constructor('CheckoutSandbox'), found.term == z3.StringVal('sandbox')),
        'checkout-production': z3.And(value.term == m.constructor('CheckoutProduction'), found.term == z3.StringVal('production')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
