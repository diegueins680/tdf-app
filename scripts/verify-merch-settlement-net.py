#!/usr/bin/env python3
"""Source-derived contract of settlementOrderNet in TDF.Commerce.MerchProcessorFee.

The three amounts range over every signed 64-bit value and the result is an
exact Integer, so it cannot wrap. An unrecognized shape fails closed. How the
three amounts are read from the settlement rows and what a negative line does
to a settlement are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-settlement-net-function.json'
SCRIPT = 'scripts/verify-merch-settlement-net.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MerchProcessorFee.hs'
MUTATIONS = (
    ('refund-added',
     '  toInteger sellerNet - toInteger refunded + toInteger adjusted',
     '  toInteger sellerNet + toInteger refunded + toInteger adjusted', 'net-exact'),
    ('adjustment-dropped',
     '  toInteger sellerNet - toInteger refunded + toInteger adjusted',
     '  toInteger sellerNet - toInteger refunded', 'net-exact'),
    ('computed-in-64-bits',
     '  toInteger sellerNet - toInteger refunded + toInteger adjusted',
     '  toInteger (sellerNet - refunded + adjusted)', 'net-exact'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    s, f, a = (m.variable(name, 'Int64') for name in ('sellerNet', 'refunded', 'adjusted'))
    net = m.call('settlementOrderNet', s, f, a).term
    s, f, a = s.term, f.term, a.term
    claims = {
        'net-exact': net != s - f + a,
        'net-sign': (net < 0) != (s + a < f),
    }
    witnesses = {
        'refund-beyond-the-net': z3.And(s == 1000, f == 1500, a == 100, net == -400),
        'no-refund': z3.And(f == 0, a == 0, net == s),
        'beyond-64-bits': z3.And(s == fc.HIGH, a == fc.HIGH, f == 0, net > fc.HIGH),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
