#!/usr/bin/env python3
"""Source-derived contract of sellerNetAfterFee in TDF.Commerce.MerchProcessorFee.

Both amounts range over the signed 64-bit integers; the expected difference is
computed over the unbounded integers. An unrecognized shape fails closed. The
order total, the commission, the ledger of processor costs and the settlement
that uses the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-seller-net-after-fee-function.json'
SCRIPT = 'scripts/verify-merch-seller-net-after-fee.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchProcessorFee.hs'
MUTATIONS = (
    ('cost-above-owed-accepted',
     '  | fee > netBeforeFee = Left "The processor cost exceeds what the seller is owed for this order"\n',
     '', 'cost-never-above-what-is-owed'),
    ('negative-cost-accepted',
     '  | fee < 0 = Left "A processor cost cannot be negative"\n',
     '', 'net'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    net, fee = m.variable('net', 'Int64'), m.variable('fee', 'Int64')
    accepted, payload, status, body = m.call('sellerNetAfterFee', net, fee).term
    n, f = net.term, fee.term

    lit = fc.hs.text_literal
    refuses = lambda text: z3.And(z3.Not(accepted), status == -1,
                                  fc.hs.identical(fc.hs.Value(body, 'Text'), lit(text)))

    claims = {
        'net': z3.Not(z3.If(f < 0, refuses('A processor cost cannot be negative'), z3.If(n < 0, refuses("The order's amount before its processor cost is invalid"), z3.If(f > n, refuses('The processor cost exceeds what the seller is owed for this order'),
                                                                                 z3.And(accepted, payload == n - f))))),
        'cost-never-above-what-is-owed': z3.And(accepted, f > n),
        'net-is-never-negative': z3.And(accepted, payload < 0),
    }
    witnesses = {
        'cost-deducted': z3.And(n == 1000, f == 54, accepted, payload == 946),
        'whole-amount-as-cost': z3.And(n == 1000, f == 1000, accepted, payload == 0),
        'cost-above-owed-refused': z3.And(n == 1000, f == 1001, refuses('The processor cost exceeds what the seller is owed for this order')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
