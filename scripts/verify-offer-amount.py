#!/usr/bin/env python3
"""Source-derived contract of offerAmountAcceptable in TDF.Directory.Policy.

The clauses of the function and the constructors of PriceMode are read from the
pinned source and lowered with scripts/lib/haskell_expr.py; an unrecognized
shape, or clauses that leave a case uncovered, fail closed. The price mode
ranges over its three constructors; the reference and the offered amount are
each absent or any signed 64-bit number. No other function of the module is
read: the currency comparison beside the call, the stored reference price and
its database constraints are outside this contract.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/offer-amount-function.json'
SCRIPT = 'scripts/verify-offer-amount.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
MODES = ['PriceOpen', 'PriceSuggested', 'PriceFixed']
SIGNATURE = 'offerAmountAcceptable :: PriceMode -> Maybe Int64 -> Maybe Int64 -> Bool\n'


def translate(source):
    import z3
    if SIGNATURE not in hs.strip_comments(source):
        raise hs.Unsupported('Unexpected offerAmountAcceptable signature')
    if hs.constructors(source, 'PriceMode') != MODES:
        raise hs.Unsupported('Unexpected PriceMode constructors')
    modes = hs.enumeration('PriceMode', MODES)
    mode, reference, offered = z3.Int('mode'), z3.Int('reference'), z3.Int('offered')
    has_reference, has_offered = z3.Bool('hasReference'), z3.Bool('hasOffered')
    domain = z3.And(mode >= 0, mode < len(MODES), reference >= LOW, reference <= HIGH,
                    offered >= LOW, offered <= HIGH)
    amount = hs.optional('Int64')
    accepted = hs.function(source, 'offerAmountAcceptable',
                           [hs.Value(mode, hs.data('PriceMode')), hs.Value((has_reference, reference), amount),
                            hs.Value((has_offered, offered), amount)], modes, 'Bool', domain)
    return {'mode': mode, 'fixed': mode == modes['PriceFixed'].term, 'reference': reference, 'offered': offered,
            'has_reference': has_reference, 'has_offered': has_offered, 'domain': domain,
            'accepted': accepted.term}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-DEMAND-OFFER-001, not the source."""
    import z3
    reference, offered = t['reference'], t['offered']
    has_reference, has_offered = t['has_reference'], t['has_offered']
    return {
        'fixed-exact': z3.And(t['domain'], t['fixed'], t['accepted'] != z3.And(
            has_reference, has_offered, offered == reference)),
        'negotiable-non-negative': z3.And(t['domain'], z3.Not(t['fixed']), t['accepted'] != z3.Or(
            z3.Not(has_offered), offered >= 0)),
        'accepted-amount-bounds': z3.And(t['domain'], z3.Or(z3.Not(has_reference), reference >= 0),
                                         t['accepted'], has_offered, offered < 0),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    reference, offered = t['reference'], t['offered']
    has_reference, has_offered = t['has_reference'], t['has_offered']
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-fixed-exact-amount', z3.And(t['domain'], t['fixed'], has_reference, has_offered,
                                               reference == 40000, offered == 40000, t['accepted']), 'sat'
    yield 'witness-fixed-other-amount', z3.And(t['domain'], t['fixed'], has_reference, has_offered,
                                               reference == 40000, offered == 39999, z3.Not(t['accepted'])), 'sat'
    yield 'witness-fixed-without-reference', z3.And(t['domain'], t['fixed'], z3.Not(has_reference),
                                                    z3.Not(t['accepted'])), 'sat'
    yield 'witness-negotiable-below-reference', z3.And(t['domain'], z3.Not(t['fixed']), has_reference, has_offered,
                                                       reference == 40000, offered == 1, t['accepted']), 'sat'
    yield 'witness-negotiable-without-amount', z3.And(t['domain'], z3.Not(t['fixed']), z3.Not(has_offered),
                                                      t['accepted']), 'sat'
    # Boundary of the contract: a negative fixed reference admits the same negative offer.
    yield 'witness-negative-fixed-reference', z3.And(t['domain'], t['fixed'], has_reference, has_offered,
                                                     reference < 0, offered < 0, t['accepted']), 'sat'
    head = 'offerAmountAcceptable PriceFixed reference offered = '
    mutations = (
        ('fixed-without-reference', head + 'reference /= Nothing && offered == reference',
         head + 'offered == reference', 'fixed-exact'),
        ('fixed-any-amount', head + 'reference /= Nothing && offered == reference',
         head + 'reference /= Nothing', 'fixed-exact'),
        ('suggested-treated-as-fixed', 'offerAmountAcceptable PriceFixed reference offered',
         'offerAmountAcceptable PriceSuggested reference offered', 'fixed-exact'),
        ('negotiable-refuses-zero', 'offerAmountAcceptable _ _ (Just offered) = offered >= 0',
         'offerAmountAcceptable _ _ (Just offered) = offered > 0', 'negotiable-non-negative'),
        ('negotiable-requires-amount', 'offerAmountAcceptable _ _ Nothing = True',
         'offerAmountAcceptable _ _ Nothing = False', 'negotiable-non-negative'),
        ('negotiable-negative-amount', 'offerAmountAcceptable _ _ (Just offered) = offered >= 0',
         'offerAmountAcceptable _ _ (Just offered) = offered + 1 >= 0', 'accepted-amount-bounds'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
