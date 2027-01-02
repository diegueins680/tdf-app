#!/usr/bin/env python3
"""Source-derived contract of isUnpaidOrderCancellable in TDF.Commerce.Merch.

The four states range over all texts and are compared as strings with the
written literals. An unrecognized shape fails closed. The order token that
authorizes the holder, the transaction that cancels and the release of the
stock hold are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-unpaid-order-cancellable-function.json'
SCRIPT = 'scripts/verify-merch-unpaid-order-cancellable.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Merch.hs'
MUTATIONS = (
    ('paid-order-cancellable',
     '    && payment == "pending"\n',
     '', 'paid-order-is-not-cancellable'),
    ('processing-checkout-cancellable',
     '["holding", "awaiting_payment"]',
     '["holding", "awaiting_payment", "processing"]', 'cancellable'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    c, p, f, k = (m.variable(name, 'Text').term for name in ('commercial', 'payment', 'fulfillment', 'checkout'))
    holds = m.call('isUnpaidOrderCancellable', *[fc.hs.Value(term, 'Text') for term in (c, p, f, k)]).term
    text = z3.StringVal
    claims = {
        'cancellable': z3.Xor(holds, z3.And(c == text('created'), p == text('pending'), f == text('pending'),
                                             z3.Or(k == text('holding'), k == text('awaiting_payment')))),
        'paid-order-is-not-cancellable': z3.And(holds, p != text('pending')),
        'only-before-fulfillment': z3.And(holds, f != text('pending')),
    }
    unpaid = z3.And(c == text('created'), p == text('pending'), f == text('pending'))
    witnesses = {
        'holding-order': z3.And(unpaid, k == text('holding'), holds),
        'awaiting-payment-order': z3.And(unpaid, k == text('awaiting_payment'), holds),
        'processing-checkout': z3.And(unpaid, k == text('processing'), z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
