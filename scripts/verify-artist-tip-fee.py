#!/usr/bin/env python3
"""Source-derived contract of the artist tip platform fee in TDF.Commerce.ArtistTip.

artistTipPlatformFeeBps and artistTipPlatformFeeCents are read from the pinned
source and lowered with scripts/lib/haskell_expr.py; an unrecognized shape fails
closed. The amount ranges over the whole signed 64-bit domain and the product
wraps as in the compiled code. The PayPhone split and every other function of
the module are not read.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/artist-tip-fee-function.json'
SCRIPT = 'scripts/verify-artist-tip-fee.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ArtistTip.hs'
LOW, HIGH = -2**63, 2**63 - 1
# Largest amount whose product with the 10% rate stays inside Int. Every admitted
# tip (at most 99,999,999 minor units) is far below it.
SAFE = HIGH // 1000


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if 'artistTipPlatformFeeBps :: Int\n' not in text or 'artistTipPlatformFeeCents :: Int -> Int\n' not in text:
        raise hs.Unsupported('Unexpected fee signatures')
    rate_body = hs.definition(source, 'artistTipPlatformFeeBps', [])
    fee_body = hs.definition(source, 'artistTipPlatformFeeCents', ['amountCents'])
    if not rate_body.startswith('= ') or not fee_body.startswith('= '):
        raise hs.Unsupported('Expected plain definitions')
    rate = hs.lower(rate_body[2:], {})
    if rate.kind != 'literal':
        raise hs.Unsupported('The rate must be an integer literal')
    amount = z3.Int('amount_cents')
    fee = hs.lower(fee_body[2:], {'amountCents': hs.Value(amount, 'Int'),
                                  'artistTipPlatformFeeBps': hs.Value(rate.term, 'Int')})
    if fee.kind != 'Int':
        raise hs.Unsupported('The fee must be an Int')
    return {'amount': amount, 'fee': fee.term, 'rate': rate.term,
            'domain': z3.And(amount >= LOW, amount <= HIGH)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate PAY-TIP-001, not the source."""
    import z3
    amount, fee = t['amount'], t['fee']
    scope = z3.And(amount >= 0, amount <= SAFE)
    return {
        'fee-exact': z3.And(scope, fee != amount / 10),  # a tenth, rounded down
        'fee-bounds': z3.And(scope, z3.Not(z3.And(
            fee >= 0, fee <= amount, z3.Implies(amount >= 1, fee < amount),
            10 * (amount - fee) >= 9 * amount))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-rounds-down', z3.And(t['amount'] >= 1, t['amount'] <= 99999999,
                                        10 * t['fee'] < t['amount']), 'sat'
    yield 'witness-exact-tenth', z3.And(t['amount'] >= 1, t['amount'] <= 99999999,
                                        10 * t['fee'] == t['amount']), 'sat'
    # Boundary of the contract: above SAFE the Int product wraps.
    yield 'witness-unsafe-amount-wraps', z3.And(t['domain'], t['amount'] > SAFE, t['fee'] < 0), 'sat'
    mutations = (
        ('higher-rate', 'artistTipPlatformFeeBps = 1000\n', 'artistTipPlatformFeeBps = 1001\n', 'fee-exact'),
        ('whole-amount-as-fee', '(amountCents * artistTipPlatformFeeBps) `div` 10000',
         '(amountCents * artistTipPlatformFeeBps) `div` 1000', 'fee-bounds'),
        ('rounded-up', '(amountCents * artistTipPlatformFeeBps) `div` 10000',
         '(amountCents * artistTipPlatformFeeBps + 9999) `div` 10000', 'fee-bounds'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
