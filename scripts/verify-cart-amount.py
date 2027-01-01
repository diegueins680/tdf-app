#!/usr/bin/env python3
"""Source-derived contract of the marketplace cart subtotal in TDF.Commerce.Money.

checkedCartSubtotal and narrowCartAmount are read from the pinned source and
lowered with scripts/lib/haskell_expr.py; an unrecognized shape fails closed.
Int values range over the whole signed 64-bit domain. The list functions of the
module (checkedCheckoutSubtotals, checkedCartTotal) are not read.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/cart-amount-function.json'
SCRIPT = 'scripts/verify-cart-amount.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Money.hs'
LOW, HIGH = -2**63, 2**63 - 1


def either(rows, decide):
    """(accepted, value) of the first alternative whose guard holds."""
    import z3
    accepted, value = decide(rows[-1][1])
    for guard, outcome in reversed(rows[:-1]):
        chosen, amount = decide(outcome)
        accepted, value = z3.If(guard, chosen, accepted), z3.If(guard, amount, value)
    return accepted, value


def condition(text, scope):
    value = hs.lower(text, scope)
    if value.kind != 'Bool':
        raise hs.Unsupported('Guard is not Boolean: ' + text)
    return value.term


def rejected(text):
    import z3
    if not re.fullmatch(r'Left "[^"]*"', text):
        raise hs.Unsupported('Unsupported result: ' + text)
    return z3.BoolVal(False), z3.IntVal(0)  # the value of a rejection is never read


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if re.findall(r'(?m)^import .*$', text) != ['import Data.Int (Int32, Int64)', 'import Data.Text (Text)']:
        raise hs.Unsupported('Unexpected imports')
    narrow_rows = hs.guards(hs.definition(source, 'narrowCartAmount', ['exact']))
    subtotal_rows = hs.guards(hs.definition(source, 'checkedCartSubtotal', ['quantity', 'unit']))

    def narrow(exact):
        if exact.kind != 'Integer':
            raise hs.Unsupported('narrowCartAmount takes an Integer')
        scope = {'exact': exact, 'fromInteger': hs.from_integer('Int')}

        def decide(result):
            match = re.fullmatch(r'Right \((.+)\)', result)
            if not match:
                return rejected(result)
            value = hs.lower(match.group(1), scope)
            if value.kind != 'Int':
                raise hs.Unsupported('narrowCartAmount must return an Int')
            return z3.BoolVal(True), value.term
        return either([(condition(guard, scope), result) for guard, result in narrow_rows], decide)
    quantity, unit, exact = z3.Ints('quantity unit exact')
    scope = {'quantity': hs.Value(quantity, 'Int'), 'unit': hs.Value(unit, 'Int')}

    def decide(result):
        match = re.fullmatch(r'narrowCartAmount \((.+)\)', result)
        if not match:
            return rejected(result)
        return narrow(hs.lower(match.group(1), scope))
    accepted, value = either([(condition(guard, scope), result) for guard, result in subtotal_rows], decide)
    narrow_accepted, narrow_value = narrow(hs.Value(exact, 'Integer'))
    return {'quantity': quantity, 'unit': unit, 'exact': exact, 'accepted': accepted, 'value': value,
            'narrow_accepted': narrow_accepted, 'narrow_value': narrow_value,
            'domain': z3.And(quantity >= LOW, quantity <= HIGH, unit >= LOW, unit <= HIGH)}


def obligations(t):
    """Negations of the claims. The right-hand sides restate PAY-CHECKOUT-001, not the source."""
    import z3
    quantity, unit, exact = t['quantity'], t['unit'], t['exact']
    product = quantity * unit  # over the mathematical integers
    return {
        'subtotal-admission': z3.And(t['domain'], z3.Xor(
            t['accepted'], z3.And(quantity > 0, unit >= 0, product <= HIGH))),
        'subtotal-exact': z3.And(t['domain'], t['accepted'],
                                 z3.Not(z3.And(t['value'] == product, t['value'] >= 0))),
        'narrow-exact': z3.And(exact >= LOW, z3.Or(z3.Xor(t['narrow_accepted'], exact <= HIGH),
                                                   z3.And(t['narrow_accepted'], t['narrow_value'] != exact))),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    product = t['quantity'] * t['unit']
    yield 'witness-large-subtotal-accepted', z3.And(t['domain'], t['accepted'], t['quantity'] > 1,
                                                    t['value'] > 2**62), 'sat'
    yield 'witness-overflow-rejected', z3.And(t['domain'], z3.Not(t['accepted']), t['quantity'] > 0,
                                              t['unit'] > 0, product > HIGH), 'sat'
    # Boundary of the contract: narrowCartAmount has no lower check. It is not exported
    # and both callers pass non-negative values.
    yield 'witness-narrow-below-minimum-wraps', z3.And(t['exact'] < LOW, t['narrow_accepted'],
                                                       t['narrow_value'] != t['exact']), 'sat'
    mutations = (
        ('zero-quantity', '| quantity <= 0 || unit < 0 =', '| quantity < 0 || unit < 0 =', 'subtotal-admission'),
        ('zero-price-rejected', '| quantity <= 0 || unit < 0 =', '| quantity <= 0 || unit <= 0 =', 'subtotal-admission'),
        ('maximum-rejected', '| exact > toInteger (maxBound :: Int) =', '| exact >= toInteger (maxBound :: Int) =', 'narrow-exact'),
        ('narrow-before-multiplying', 'narrowCartAmount (toInteger quantity * toInteger unit)',
         'narrowCartAmount (toInteger (quantity * unit))', 'subtotal-admission'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'NIA', problems))
