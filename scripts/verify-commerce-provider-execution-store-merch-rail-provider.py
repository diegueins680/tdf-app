#!/usr/bin/env python3
"""Source-derived contract of merchRailProvider in TDF.Commerce.ProviderExecutionStore.

The value ranges over the constructors of MerchRail, read from its declaration
in the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-execution-store-merch-rail-provider-function.json'
SCRIPT = 'scripts/verify-commerce-provider-execution-store-merch-rail-provider.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderExecutionStore.hs'
MUTATIONS = (
    ('changed-value-1',
     'merchRailProvider rail = case rail of\n  MerchRailHosted -> ""\n  MerchRailBankTransfer -> "bank_transfer"\n  MerchRailPayPal -> "paypal"\n  MerchRailPayPalCapture -> "paypal"\n  MerchRailDatafast -> "datafast"',
     'merchRailProvider rail = case rail of\n  MerchRailHosted -> "x"\n  MerchRailBankTransfer -> "bank_transfer"\n  MerchRailPayPal -> "paypal"\n  MerchRailPayPalCapture -> "paypal"\n  MerchRailDatafast -> "datafast"', 'value-1'),
    ('changed-value-2',
     'merchRailProvider rail = case rail of\n  MerchRailHosted -> ""\n  MerchRailBankTransfer -> "bank_transfer"\n  MerchRailPayPal -> "paypal"\n  MerchRailPayPalCapture -> "paypal"\n  MerchRailDatafast -> "datafast"',
     'merchRailProvider rail = case rail of\n  MerchRailHosted -> ""\n  MerchRailBankTransfer -> "bank_transferx"\n  MerchRailPayPal -> "paypal"\n  MerchRailPayPalCapture -> "paypal"\n  MerchRailDatafast -> "datafast"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MerchRail')
    found = m.call('merchRailProvider', value)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('MerchRailHosted')), z3.Not(found.term == z3.StringVal(''))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('MerchRailBankTransfer')), z3.Not(found.term == z3.StringVal('bank_transfer'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('MerchRailPayPal'), value.term == m.constructor('MerchRailPayPalCapture')), z3.Not(found.term == z3.StringVal('paypal'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('MerchRailDatafast')), z3.Not(found.term == z3.StringVal('datafast'))),
    }
    witnesses = {
        'merch-rail-hosted': z3.And(value.term == m.constructor('MerchRailHosted'), found.term == z3.StringVal('')),
        'merch-rail-bank-transfer': z3.And(value.term == m.constructor('MerchRailBankTransfer'), found.term == z3.StringVal('bank_transfer')),
        'merch-rail-pay-pal': z3.And(value.term == m.constructor('MerchRailPayPal'), found.term == z3.StringVal('paypal')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
