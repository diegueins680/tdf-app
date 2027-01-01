#!/usr/bin/env python3
"""Source-derived contract of marketplaceDepositSettlementMethodText in TDF.Commerce.MarketplaceOperations.

The value ranges over the constructors of MarketplaceDepositSettlementMethod,
read from its declaration in the same module. An unrecognized shape fails
closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-operations-marketplace-deposit-settlement-method-text-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-marketplace-deposit-settlement-method-text.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-value-1',
     'marketplaceDepositSettlementMethodText method = case method of\n  DepositBankTransfer -> "bank_transfer"\n  DepositCash -> "cash"\n  DepositPos -> "pos"\n  DepositForfeiture -> "forfeiture"',
     'marketplaceDepositSettlementMethodText method = case method of\n  DepositBankTransfer -> "bank_transferx"\n  DepositCash -> "cash"\n  DepositPos -> "pos"\n  DepositForfeiture -> "forfeiture"', 'value-1'),
    ('changed-value-2',
     'marketplaceDepositSettlementMethodText method = case method of\n  DepositBankTransfer -> "bank_transfer"\n  DepositCash -> "cash"\n  DepositPos -> "pos"\n  DepositForfeiture -> "forfeiture"',
     'marketplaceDepositSettlementMethodText method = case method of\n  DepositBankTransfer -> "bank_transfer"\n  DepositCash -> "cashx"\n  DepositPos -> "pos"\n  DepositForfeiture -> "forfeiture"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'MarketplaceDepositSettlementMethod')
    found = m.call('marketplaceDepositSettlementMethodText', value)
    other = m.variable('other', 'MarketplaceDepositSettlementMethod')
    other_found = m.call('marketplaceDepositSettlementMethodText', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('DepositBankTransfer')), z3.Not(found.term == z3.StringVal('bank_transfer'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('DepositCash')), z3.Not(found.term == z3.StringVal('cash'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('DepositPos')), z3.Not(found.term == z3.StringVal('pos'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('DepositForfeiture')), z3.Not(found.term == z3.StringVal('forfeiture'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'deposit-bank-transfer': z3.And(value.term == m.constructor('DepositBankTransfer'), found.term == z3.StringVal('bank_transfer')),
        'deposit-cash': z3.And(value.term == m.constructor('DepositCash'), found.term == z3.StringVal('cash')),
        'deposit-pos': z3.And(value.term == m.constructor('DepositPos'), found.term == z3.StringVal('pos')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
