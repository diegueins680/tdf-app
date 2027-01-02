#!/usr/bin/env python3
"""Source-derived contract of calculateMerchMoney in TDF.Commerce.Merch.

The guards, the local definitions and the fields of the returned record are
read from the source by a reader that accepts only the shapes present: refusing
guards with a written message, local Integer definitions in any order, and a
record that gives every declared field once, each an argument as given or
fromInteger of a computed amount. All six arguments range over their whole
types; computed amounts are unbounded integers, as in the source. One claim
shows that every amount fits 64 bits, so the stored value is the computed
amount; the other claims are stated on the computed amounts. An unrecognized
shape fails closed. The prices and quantities the subtotal comes from, the
discount terms, the shipping rules, the processor cost recorded later (MKT-
MERCH-FEE-001) and the rows the checkout stores are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/merch-order-money-function.json'
SCRIPT = 'scripts/verify-merch-order-money.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/Merch.hs'
MUTATIONS = (
    ('commission-on-the-whole-total',
     '    commission = commissionBase * toInteger commissionBps `div` 10000',
     '    commission = total * toInteger commissionBps `div` 10000', 'commission-is-the-floor-of-the-rate'),
    ('processor-fee-not-taken',
     '    sellerNet = total - commission - toInteger processorFee',
     '    sellerNet = total - commission', 'total-is-conserved'),
    ('negative-seller-net',
     '  | sellerNet < 0 = Left "Seller net cannot be negative"\n',
     '', 'seller-net-is-not-negative'),
    ('discount-above-the-subtotal',
     '  | discount < 0 || discount > subtotal =',
     '  | discount < 0 =', 'never-priced-outside-the-limits'),
    ('rate-above-the-whole',
     'commissionBps < 0 || commissionBps > 10000 =',
     'commissionBps < 0 || commissionBps > 20000 =', 'never-priced-outside-the-limits'),
    ('total-above-64-bits',
     '  | total <= 0 || total > toInteger (maxBound :: Int64) = Left "Payable',
     '  | total <= 0 = Left "Payable', 'every-amount-fits-64-bits'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'calculateMerchMoney'
    PARAMETERS = (('subtotal', 'Int64'), ('discount', 'Int64'), ('tax', 'Int64'), ('shipping', 'Int64'),
                  ('processorFee', 'Int64'), ('commissionBps', 'Int'))
    RECORD = 'MerchMoney'
    head = (NAME + '\n  :: ' + ' -> '.join(kind for _, kind in PARAMETERS) + ' -> Either Text ' + RECORD
            + '\n' + NAME + ' ' + ' '.join(name for name, _ in PARAMETERS) + '\n')
    if text.count(head) != 1 or len(re.findall(r'(?m)^' + NAME + r'\b', text)) != 2:
        raise hs.Unsupported('Expected one signature and one clause of ' + NAME)
    rest = text.split(head)[1]
    following = re.search(r'\n(?=\S)', rest)
    block = rest[:following.start()] if following else rest
    if block.count('\n  where\n') != 1 or not block.startswith('  | '):
        raise hs.Unsupported('Expected guards followed by one where block')
    guarded, where = block.split('\n  where\n')

    # The local definitions, in any order: a name, at most one parameter, one expression.
    written = {}
    for piece in re.split(r'\n(?=    \S)', where.rstrip()):
        local = re.fullmatch(r"([a-z][A-Za-z0-9]*)((?: [a-z][A-Za-z0-9]*)?) = (.+)", ' '.join(piece.split()))
        if not piece.startswith('    ') or local is None or local.group(1) in written or ' where ' in local.group(3):
            raise hs.Unsupported('Unsupported local definition: ' + piece.strip())
        written[local.group(1)] = (local.group(2).strip(), local.group(3))
    scope = {name: m.variable(name, kind) for name, kind in PARAMETERS}
    # `any` and `div` are read here as the Prelude ones: no local definition, parameter, definition of
    # the module or import may give either name another meaning.
    SPECIAL = ('any', 'div')
    if set(written) & (set(scope) | set(m.names) | set(hs.builtins()) | set(SPECIAL)) or any(hs.taken(name) for name in written):
        raise hs.Unsupported('A local definition hides another name')
    if re.search(r"(?m)^(?:" + '|'.join(SPECIAL) + r")\b(?!')", text) \
            or any(re.search(r"(?<![A-Za-z0-9_'.])(?:" + '|'.join(SPECIAL) + r")(?![A-Za-z0-9_'])", block)
                   for block in re.split(r'\n(?=\S)', text) if block.startswith('import')):
        raise hs.Unsupported('any and div must be the ones of the Prelude')
    pending = set()
    divisions = []

    def local(name):
        """The value of a local definition, lowered once, after the local definitions it names."""
        if name in scope:
            return scope[name]
        if name in pending:
            raise hs.Unsupported('Local definitions that name each other: ' + name)
        pending.add(name)
        parameter, body = written[name]
        for other in written:
            if other != name and other != parameter and re.search(r'(?<![A-Za-z0-9_.\'])' + other + r'(?![A-Za-z0-9_\'])', body):
                local(other)
        if parameter:
            if parameter in scope or parameter in written or parameter in SPECIAL or parameter in hs.builtins() or hs.taken(parameter):
                raise hs.Unsupported('A parameter hides another name: ' + parameter)
            known = dict(scope)
            scope[name] = hs.Function(1, lambda value, body=body, parameter=parameter, known=known:
                                      hs.lower(body, {**known, parameter: value}))
        else:
            # The translator divides only by a literal. One definition divides by a local amount in one branch:
            # it is read here, and the claim division-is-defined shows the divisor is positive wherever it is read.
            divided = re.fullmatch(r"if ([a-z][A-Za-z0-9]*) then \((.+)\) `div` ([a-z][A-Za-z0-9]*) else (.+)", body)
            if divided is not None and 'div` ' + divided.group(3) not in divided.group(2) + divided.group(4):
                test, above, below, other = (hs.lower(part, scope) for part in divided.groups())
                if (test.kind, above.kind, below.kind, other.kind) != ('Bool', 'Integer', 'Integer', 'Integer') or divisions:
                    raise hs.Unsupported('Unsupported division in ' + name)
                divisions.append((name, below.term))
                scope[name] = hs.Value(z3.If(test.term, above.term / below.term, other.term), 'Integer')
            else:
                scope[name] = hs.lower(body, scope)
            if scope[name].kind != 'Integer':
                raise hs.Unsupported('A local amount must be an Integer: ' + name)
        pending.discard(name)
        return scope[name]

    for name in written:
        local(name)

    def condition(guard):
        """A guard: a Boolean expression, or `any` of a local test or of (> bound) over a written list."""
        over = re.fullmatch(r"any ([a-z][A-Za-z0-9]*|\(> [a-z][A-Za-z0-9]*\)) \[([^\[\]]+)\]", guard)
        if over is None:
            value = hs.lower(guard, scope)
            if value.kind != 'Bool':
                raise hs.Unsupported('Non-Boolean guard: ' + guard)
            return value.term
        test, items = over.group(1), [item.strip() for item in over.group(2).split(',')]
        if any(re.fullmatch(r'[a-z][A-Za-z0-9]*', item) is None for item in items):
            raise hs.Unsupported('Unsupported list in guard: ' + guard)
        tests = []
        for item in items:
            expression = item + ' ' + test[1:-1] if test.startswith('(') else test + ' ' + item
            value = hs.lower(expression, scope)
            if value.kind != 'Bool':
                raise hs.Unsupported('Non-Boolean test in guard: ' + guard)
            tests.append(value.term)
        return z3.Or(*tests)

    def reads(expression, seen=None):
        """The local definitions an expression reads, directly or through other local definitions."""
        seen = set() if seen is None else seen
        for other in written:
            if other not in seen and re.search(r"(?<![A-Za-z0-9_.'])" + other + r"(?![A-Za-z0-9_'])", expression):
                seen.add(other)
                reads(written[other][1], seen)
        return seen

    alternatives = [' '.join(piece.split()) for piece in re.split(r'\n  \| ', '\n' + guarded)[1:]]
    refused, before_division = [], None
    for alternative in alternatives[:-1]:
        parts = re.fullmatch(r'(.+?) = Left "([^"\\]+)"', alternative)
        if parts is None or ' = ' in parts.group(1):
            raise hs.Unsupported('Every guard but the last must refuse with a written message: ' + alternative)
        if before_division is None and divisions and divisions[0][0] in reads(parts.group(1)):
            before_division = len(refused)
        refused.append(condition(parts.group(1)))
    if divisions:
        raise hs.Unsupported('No division by a local amount is expected')
    result = re.fullmatch(r'otherwise = Right ' + RECORD + r' \{ (.+) \}', alternatives[-1])
    if result is None or len(refused) < 1:
        raise hs.Unsupported('The last alternative must build a ' + RECORD)
    fields, exact = {}, {}
    for item in result.group(1).split(' , '):
        field = re.fullmatch(r"([a-z][A-Za-z0-9]*) = (.+)", item)
        if field is None or field.group(1) in fields:
            raise hs.Unsupported('Unsupported field: ' + item)
        value = hs.lower(field.group(2), {**scope, 'fromInteger': hs.from_integer('Int64')})
        if value.kind not in ('Int64', 'Int'):
            raise hs.Unsupported('A field must be a 64-bit amount: ' + item)
        fields[field.group(1)] = value.term
        # The same amount before it is stored: the unbounded integer handed to fromInteger, or the argument itself.
        inner = re.fullmatch(r'fromInteger (\(.+\)|[a-z][A-Za-z0-9]*)', field.group(2))
        amount = hs.lower(inner.group(1), scope) if inner else scope.get(field.group(2))
        if not isinstance(amount, hs.Value) or amount.kind != ('Integer' if inner else value.kind) or (inner and value.kind != 'Int64'):
            raise hs.Unsupported('Unsupported amount in field: ' + item)
        exact[field.group(1)] = amount.term
    declared = hs.record_fields(m.text, RECORD)
    if [name for name, _ in declared] != list(fields) or [of for _, of in declared] != ['Int64'] * 5 + ['Int'] + ['Int64'] * 3:
        raise hs.Unsupported('The result must give every declared field once, in order')


    accepted = z3.Not(z3.Or(*refused))
    subtotal, discount, tax, shipping, cost, rate = (scope[name].term for name, _ in PARAMETERS)
    NAMES = ('merchProductSubtotalMinor', 'merchDiscountMinor', 'merchTaxMinor', 'merchShippingMinor', 'merchProcessorFeeMinor',
             'merchCommissionBps', 'merchCommissionMinor', 'merchSellerNetMinor', 'merchTotalMinor')
    if [name for name, _ in declared] != list(NAMES):
        raise hs.Unsupported('The fields of the record are not the ones the claims name')
    (kept_subtotal, kept_discount, kept_tax, kept_shipping, kept_cost, kept_rate,
     commission, seller, total) = (exact[name] for name in NAMES)
    claims = {
        'every-amount-fits-64-bits': z3.And(accepted, z3.Or(*[z3.Or(exact[name] < -2**63, exact[name] > 2**63 - 1) for name, _ in declared])),
        'never-priced-outside-the-limits': z3.And(accepted, z3.Not(z3.And(
            subtotal > 0, discount >= 0, discount <= subtotal, tax >= 0, shipping >= 0, cost >= 0, rate >= 0, rate <= 10000))),
        'inputs-are-kept': z3.And(accepted, z3.Or(kept_subtotal != subtotal, kept_discount != discount, kept_tax != tax,
                                                   kept_shipping != shipping, kept_cost != cost, kept_rate != rate)),
        'total-is-the-sum': z3.And(accepted, total != subtotal - discount + tax + shipping),
        'total-is-positive': z3.And(accepted, total <= 0),
        'commission-is-the-floor-of-the-rate': z3.And(accepted, z3.Not(z3.And(
            10000 * commission <= (subtotal - discount) * rate, 10000 * (commission + 1) > (subtotal - discount) * rate))),
        'commission-within-the-discounted-products': z3.And(accepted, z3.Or(commission < 0, commission > subtotal - discount)),
        'total-is-conserved': z3.And(accepted, total != seller + commission + cost),
        'seller-net-is-not-negative': z3.And(accepted, seller < 0),
    }
    order = z3.And(subtotal == 10000, discount == 1000, tax == 1350, shipping == 500, rate == 1000)
    witnesses = {
        'order-with-commission-and-cost': z3.And(order, cost == 300, accepted, total == 10850, commission == 900, seller == 9650),
        'commission-rounded-down': z3.And(subtotal == 999, discount == 0, tax == 0, shipping == 0, cost == 0, rate == 1050,
                                          accepted, commission == 104, seller == 895),
        'cost-above-what-is-left': z3.And(order, cost == 9951, z3.Not(accepted)),
        'full-discount-with-shipping': z3.And(subtotal == 500, discount == 500, tax == 0, shipping == 300, cost == 0, rate == 10000,
                                              accepted, total == 300, commission == 0, seller == 300),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
