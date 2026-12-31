#!/usr/bin/env python3
"""Source-derived contract of slotsAfterAccept and slotsAfterRelease in TDF.Directory.Policy.

Both definitions are read from the pinned source and lowered with
scripts/lib/haskell_expr.py; an unrecognized shape fails closed. The remaining
count given to slotsAfterAccept ranges over the whole signed 64-bit domain. The
release claims assume the counts a classified can hold: a total of 1 to 100
slots and a remaining count from 0 to the total. No other function of the
module is read: which offers may be accepted or withdrawn, the stored slot
columns and their locking are outside this contract.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/classified-slots-function.json'
SCRIPT = 'scripts/verify-classified-slots.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
LOW, HIGH = -2**63, 2**63 - 1
MOST_SLOTS = 100
SIGNATURES = ('slotsAfterAccept :: Int -> Maybe Int\n', 'slotsAfterRelease :: Int -> Int -> Int\n')


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if any(signature not in text for signature in SIGNATURES):
        raise hs.Unsupported('Unexpected slot function signatures')
    remaining, total = z3.Int('remaining'), z3.Int('total')
    clauses = hs.guards(hs.definition(source, 'slotsAfterAccept', ['remaining']))
    if len(clauses) != 2 or clauses[0][1] != 'Nothing':
        raise hs.Unsupported('Expected one rejecting guard in slotsAfterAccept')
    accepted = clauses[1][1]
    if not accepted.startswith('Just (') or not accepted.endswith(')'):
        raise hs.Unsupported('Expected the accepted branch to return Just of one expression')
    release_body = hs.definition(source, 'slotsAfterRelease', ['total', 'remaining'])
    if not release_body.startswith('= '):
        raise hs.Unsupported('Expected a plain slotsAfterRelease definition')

    def lower(expression, names, kind):
        value = hs.lower(expression, names)
        if value.kind != kind or value.inferred:
            raise hs.Unsupported('Unexpected type of ' + expression)
        return value.term

    def release(total_term, remaining_term):
        return lower(release_body[2:], {'total': hs.Value(total_term, 'Int'),
                                        'remaining': hs.Value(remaining_term, 'Int')}, 'Int')

    names = {'remaining': hs.Value(remaining, 'Int')}
    after_accept = lower(accepted[len('Just ('):-1], names, 'Int')
    return {'remaining': remaining, 'total': total,
            'domain': z3.And(remaining >= LOW, remaining <= HIGH, total >= LOW, total <= HIGH),
            'accept_rejects': lower(clauses[0][0], names, 'Bool'), 'after_accept': after_accept,
            'after_release': release(total, remaining),
            # One slot accepted and then released again.
            'after_accept_and_release': release(total, after_accept)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-DEMAND-OFFER-001, not the source."""
    import z3
    remaining, total = t['remaining'], t['total']
    accepted = z3.And(t['domain'], z3.Not(t['accept_rejects']))
    held = z3.And(total >= 1, total <= MOST_SLOTS, remaining >= 0, remaining <= total)
    return {
        'accept-admission': z3.And(t['domain'], t['accept_rejects'] != (remaining < 1)),
        'accept-consumes-one': z3.And(accepted, z3.Not(z3.And(
            t['after_accept'] + 1 == remaining, t['after_accept'] >= 0))),
        'release-returns-one': z3.And(held, z3.Not(z3.And(
            z3.Implies(remaining < total, t['after_release'] == remaining + 1),
            z3.Implies(remaining == total, t['after_release'] == total),
            t['after_release'] >= 0, t['after_release'] <= total))),
        'accept-then-release': z3.And(held, remaining >= 1, t['after_accept_and_release'] != remaining),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    remaining, total = t['remaining'], t['total']
    held = z3.And(total >= 1, total <= MOST_SLOTS, remaining >= 0, remaining <= total)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-last-slot-accepted', z3.And(t['domain'], z3.Not(t['accept_rejects']),
                                               t['after_accept'] == 0), 'sat'
    yield 'witness-no-slot-left', z3.And(t['domain'], remaining == 0, t['accept_rejects']), 'sat'
    yield 'witness-release-below-total', z3.And(held, t['after_release'] == remaining + 1), 'sat'
    yield 'witness-release-capped-at-total', z3.And(held, remaining == total, t['after_release'] == total), 'sat'
    # Boundary of the contract: at the largest Int the increment wraps.
    yield 'witness-largest-count-wraps', z3.And(t['domain'], remaining == HIGH, total == HIGH,
                                                t['after_release'] < 0), 'sat'
    mutations = (
        ('accept-with-no-slot', '  | remaining <= 0 = Nothing', '  | remaining < 0 = Nothing', 'accept-admission'),
        ('accept-consumes-nothing', '  | otherwise = Just (remaining - 1)', '  | otherwise = Just (remaining)',
         'accept-consumes-one'),
        ('accept-consumes-two', '  | otherwise = Just (remaining - 1)', '  | otherwise = Just (remaining - 2)',
         'accept-consumes-one'),
        ('release-not-capped', 'slotsAfterRelease total remaining = min total (remaining + 1)',
         'slotsAfterRelease total remaining = remaining + 1', 'release-returns-one'),
        ('release-returns-nothing', 'slotsAfterRelease total remaining = min total (remaining + 1)',
         'slotsAfterRelease total remaining = min total remaining', 'release-returns-one'),
        ('release-refills-all', 'slotsAfterRelease total remaining = min total (remaining + 1)',
         'slotsAfterRelease total remaining = max total (remaining + 1)', 'accept-then-release'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
