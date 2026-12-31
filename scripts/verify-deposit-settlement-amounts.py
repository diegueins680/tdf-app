#!/usr/bin/env python3
"""Source-derived contract of validateMarketplaceDepositSettlement in TDF.Commerce.MarketplaceOperations.

The method ranges over its four constructors and the amounts over the signed
64-bit integers; the expected sum is computed over the unbounded integers. An
unrecognized shape fails closed. The collected deposit, the evidence of the
settlement, its independent review and the money movement are outside this
contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/deposit-settlement-amounts-function.json'
SCRIPT = 'scripts/verify-deposit-settlement-amounts.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('refund-not-matched',
     '  | refundAmount /= depositAmount - deductionAmount =\n      Left "Rental deposit refund does not match deposit minus deduction"\n',
     '', 'refund-and-deduction-are-the-deposit'),
    ('negative-deduction',
     'deductionAmount < 0 || deductionAmount > depositAmount',
     'deductionAmount > depositAmount', 'never-outside-the-deposit'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    method = m.variable('method', 'MarketplaceDepositSettlementMethod')
    deposit, deduction, refund = (m.variable(name, 'Int64') for name in ('deposit', 'deduction', 'refund'))
    accepted, _, status, body = m.call('validateMarketplaceDepositSettlement', method, deposit, deduction, refund).term
    p, d, r = deposit.term, deduction.term, refund.term
    forfeiture = method.term == m.constructor('DepositForfeiture')

    lit = fc.hs.text_literal
    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'settlement': z3.Not(z3.If(p <= 0, refuses('Rental deposit must be positive before settlement'), z3.If(z3.Or(d < 0, d > p), refuses('Rental deposit deduction is outside the collected deposit'),
            z3.If(r != p - d, refuses('Rental deposit refund does not match deposit minus deduction'), z3.If(z3.And(forfeiture, r != 0), refuses('Deposit forfeiture requires a zero refund amount'),
            z3.If(z3.And(z3.Not(forfeiture), r <= 0), refuses('Manual deposit refund requires a positive refund amount'), accepted)))))),
        'refund-and-deduction-are-the-deposit': z3.And(accepted, r + d != p),
        'never-outside-the-deposit': z3.And(accepted, z3.Or(r < 0, r > p, d < 0, d > p)),
        'forfeiture-returns-nothing': z3.And(accepted, forfeiture, z3.Or(r != 0, d != p)),
        'refund-method-returns-money': z3.And(accepted, z3.Not(forfeiture), r <= 0),
    }
    witnesses = {
        'partial-deduction': z3.And(method.term == m.constructor('DepositBankTransfer'), p == 10000, d == 2500,
                                    r == 7500, accepted),
        'forfeiture': z3.And(forfeiture, p == 10000, d == 10000, r == 0, accepted),
        'refund-above-remainder': z3.And(method.term == m.constructor('DepositCash'), p == 10000, d == 2500,
                                         r == 8000, refuses('Rental deposit refund does not match deposit minus deduction')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
