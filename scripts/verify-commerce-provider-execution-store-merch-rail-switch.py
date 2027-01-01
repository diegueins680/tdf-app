#!/usr/bin/env python3
"""Source-derived contract of merchRailSwitch in TDF.Commerce.ProviderExecutionStore.

The value ranges over the constructors of MerchRail, read from its declaration
in the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-execution-store-merch-rail-switch-function.json'
SCRIPT = 'scripts/verify-commerce-provider-execution-store-merch-rail-switch.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderExecutionStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'merchRailSwitch rail = case rail of\n  MerchRailHosted -> "merch.checkout.hosted"\n  MerchRailBankTransfer -> "merch.checkout.manual"\n  MerchRailPayPal -> "merch.checkout.paypal"\n  MerchRailPayPalCapture -> "merch.checkout.paypal"\n  MerchRailDatafast -> "merch.checkout.datafast"',
     'merchRailSwitch rail = case rail of\n  MerchRailHosted -> "merch.checkout.hostedx"\n  MerchRailBankTransfer -> "merch.checkout.manual"\n  MerchRailPayPal -> "merch.checkout.paypal"\n  MerchRailPayPalCapture -> "merch.checkout.paypal"\n  MerchRailDatafast -> "merch.checkout.datafast"', 'value-1'),
    ('changed-value-2',
     'merchRailSwitch rail = case rail of\n  MerchRailHosted -> "merch.checkout.hosted"\n  MerchRailBankTransfer -> "merch.checkout.manual"\n  MerchRailPayPal -> "merch.checkout.paypal"\n  MerchRailPayPalCapture -> "merch.checkout.paypal"\n  MerchRailDatafast -> "merch.checkout.datafast"',
     'merchRailSwitch rail = case rail of\n  MerchRailHosted -> "merch.checkout.hosted"\n  MerchRailBankTransfer -> "merch.checkout.manualx"\n  MerchRailPayPal -> "merch.checkout.paypal"\n  MerchRailPayPalCapture -> "merch.checkout.paypal"\n  MerchRailDatafast -> "merch.checkout.datafast"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MerchRail')
    found = m.call('merchRailSwitch', value)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MerchRailHosted')), z3.Not(found.term == z3.StringVal('merch.checkout.hosted'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MerchRailBankTransfer')), z3.Not(found.term == z3.StringVal('merch.checkout.manual'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('MerchRailPayPal'), value.term == m.constructor('MerchRailPayPalCapture')), z3.Not(found.term == z3.StringVal('merch.checkout.paypal'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('MerchRailDatafast')), z3.Not(found.term == z3.StringVal('merch.checkout.datafast'))),
    }
    witnesses = {
        'merch-rail-hosted': z3.And(value.term == m.constructor('MerchRailHosted'), found.term == z3.StringVal('merch.checkout.hosted')),
        'merch-rail-bank-transfer': z3.And(value.term == m.constructor('MerchRailBankTransfer'), found.term == z3.StringVal('merch.checkout.manual')),
        'merch-rail-pay-pal': z3.And(value.term == m.constructor('MerchRailPayPal'), found.term == z3.StringVal('merch.checkout.paypal')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
