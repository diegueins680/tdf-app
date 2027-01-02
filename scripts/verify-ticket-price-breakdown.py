#!/usr/bin/env python3
"""Source-derived contract of calculateTicketPriceWithTaxMode in TDF.Commerce.EventTickets.

The guards, the local definitions and the fields of the returned breakdown are
read from the source by a reader that accepts only the shapes present: refusing
guards with a written message, `any` of a local test or of a bound over a
written list, local Integer definitions in any order, and a breakdown that
gives every declared field once. roundBasisPoints is read from its own
definition. All seven arguments range over their whole types; intermediate
amounts are unbounded integers, as in the source, and each field is fromInteger
of such an amount (or the discount as given); one claim per amount shows that
it is not negative and another that it is not above the largest 64-bit value
(each claim after the first is proven with the claims before it as lemmas,
which is sound because those are proven here in the same order), so the stored
value is the computed amount, and the other claims are stated on the computed
amounts. The included tax divides by a computed amount, which the general
translator does not read: the proof program reads that one expression and
proves the divisor positive where the lazy evaluation first reads it. An
unrecognized shape fails closed. Which rates and tax mode an approved policy
stores, the per-order limit of the policy, the ledger entries and the checkout
that calls the function are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/ticket-price-breakdown-function.json'
SCRIPT = 'scripts/verify-ticket-price-breakdown.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/EventTickets.hs'
MUTATIONS = (
    ('face-value-above-64-bits',
     '  | gross > maxInt64 = Left "Ticket face value is too large"\n',
     '', 'face-value-fits-64-bits'),
    ('rates-not-checked',
     '  | any invalidBasisPoints [buyerFeeBps, organizerFeeBps, taxBps] =\n      Left "Ticket fee and tax rates must be between 0 and 10000 basis points"\n',
     '', 'division-is-defined'),
    ('thousand-tickets',
     '  | quantity <= 0 || quantity > 100 =',
     '  | quantity <= 0 || quantity > 1000 =', 'never-priced-outside-the-limits'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'calculateTicketPriceWithTaxMode'
    PARAMETERS = (('taxIncluded', 'Bool'), ('unitPrice', 'Int64'), ('quantity', 'Int'), ('discount', 'Int64'),
                  ('buyerFeeBps', 'Int'), ('organizerFeeBps', 'Int'), ('taxBps', 'Int'))
    RECORD = 'TicketPriceBreakdown'
    head = (NAME + '\n  :: ' + ' -> '.join(kind for _, kind in PARAMETERS[:6]) + ' -> Int\n  -> Either Text ' + RECORD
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
    m.use('roundBasisPoints')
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
    scope['roundBasisPoints'] = m.names['roundBasisPoints']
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
    if len(divisions) != 1 or not before_division:
        raise hs.Unsupported('Expected one division by a local amount, read only after a refusing guard')
    result = re.fullmatch(r'otherwise = Right ' + RECORD + r' \{ (.+) \}', alternatives[-1])
    if result is None or len(refused) < 1:
        raise hs.Unsupported('The last alternative must build a ' + RECORD)
    fields, exact = {}, {}
    for item in result.group(1).split(' , '):
        field = re.fullmatch(r"([a-z][A-Za-z0-9]*) = (.+)", item)
        if field is None or field.group(1) in fields:
            raise hs.Unsupported('Unsupported field: ' + item)
        value = hs.lower(field.group(2), {**scope, 'fromInteger': hs.from_integer('Int64')})
        if value.kind != 'Int64':
            raise hs.Unsupported('A field of the breakdown must be an Int64: ' + item)
        fields[field.group(1)] = value.term
        # The same amount before it is stored: the unbounded integer handed to fromInteger, or the argument itself.
        inner = re.fullmatch(r'fromInteger (\(.+\)|[a-z][A-Za-z0-9]*)', field.group(2))
        amount = hs.lower(inner.group(1), scope) if inner else scope.get(field.group(2))
        if not isinstance(amount, hs.Value) or amount.kind != ('Integer' if inner else 'Int64'):
            raise hs.Unsupported('Unsupported amount in field: ' + item)
        exact[field.group(1)] = amount.term
    declared = hs.record_fields(m.text, RECORD)
    if [name for name, _ in declared] != list(fields) or any(of != 'Int64' for _, of in declared):
        raise hs.Unsupported('The breakdown must give every declared field once, in order')

    accepted = z3.Not(z3.Or(*refused))
    included = scope['taxIncluded'].term
    unit, quantity, discount = (scope[name].term for name in ('unitPrice', 'quantity', 'discount'))
    buyer_rate, organizer_rate, tax_rate = (scope[name].term for name in ('buyerFeeBps', 'organizerFeeBps', 'taxBps'))
    NAMES = ('tpbGrossFaceValueMinor', 'tpbDiscountMinor', 'tpbNetFaceValueMinor', 'tpbBuyerFeeMinor', 'tpbOrganizerFeeMinor',
             'tpbTaxMinor', 'tpbCheckoutTotalMinor', 'tpbOrganizerPayableMinor', 'tpbPlatformFeeMinor')
    if [name for name, _ in declared] != list(NAMES):
        raise hs.Unsupported('The fields of the record are not the ones the claims name')
    gross, given, net, buyer, organizer, tax, total, payable, platform = (exact[name] for name in NAMES)
    rate = lambda value: z3.And(value >= 0, value <= 10000)
    # Nearest whole unit, a half rounded up: 10000 * part is within half a unit of amount * rate.
    rounded = lambda part, amount, basis: z3.And(10000 * part <= amount * basis + 5000, 10000 * part > amount * basis - 5000)
    LABELS = ('face-value', 'discount', 'net-face-value', 'buyer-fee', 'organizer-fee', 'tax', 'checkout-total', 'organizer-payable', 'platform-fee')
    # What each claim states of a priced order. A claim is proven as: priced, the claims before it, and not this one, has no solution.
    # Using the earlier claims as lemmas is sound because each of them is proven here in the same way, in this order.
    stated = {
        'division-is-defined': None,
        'never-priced-outside-the-limits': z3.And(
            unit > 0, quantity >= 1, quantity <= 100, discount >= 0, discount <= unit * quantity,
            rate(buyer_rate), rate(organizer_rate), rate(tax_rate)),
        'face-value': z3.And(gross == unit * quantity, given == discount, net == unit * quantity - discount),
        'platform-fee-is-both-fees': platform == buyer + organizer,
        'total-is-conserved': total == payable + platform + tax,
        'tax-inclusive-total-is-the-advertised-price': z3.Implies(included, total == net + buyer),
        'tax-exclusive-total-adds-the-tax': z3.Implies(z3.Not(included), total == net + buyer + tax),
        'buyer-fee-is-the-rounded-rate': rounded(buyer, net, buyer_rate),
        'organizer-fee-is-the-rounded-rate': rounded(organizer, net, organizer_rate),
        'added-tax-is-the-rounded-rate': z3.Implies(z3.Not(included), rounded(tax, net + buyer, tax_rate)),
        'included-tax-is-the-rounded-share': z3.Implies(included, z3.And(
            2 * (10000 + tax_rate) * tax <= 2 * (net + buyer) * tax_rate + (10000 + tax_rate),
            2 * (10000 + tax_rate) * tax > 2 * (net + buyer) * tax_rate - (10000 + tax_rate))),
        **{label + '-is-not-negative': exact[name] >= 0 for label, (name, _) in zip(LABELS, declared)},
        'organizer-fee-within-the-net-face-value': organizer <= net,
        'organizer-fee-and-included-tax-within-the-net-face-value': organizer + z3.If(included, tax, 0) <= net,
        **{label + '-fits-64-bits': exact[name] <= 2**63 - 1 for label, (name, _) in zip(LABELS, declared)},
    }
    claims, lemmas = {}, []
    for name, statement in stated.items():
        if statement is None:
            claims[name] = z3.And(z3.Not(z3.Or(*refused[:before_division])), divisions[0][1] <= 0)
        else:
            claims[name] = z3.And(accepted, *lemmas, z3.Not(statement))
            lemmas.append(statement)
    order = z3.And(unit == 1000, quantity == 2, discount == 0, buyer_rate == 200, organizer_rate == 200, tax_rate == 1500)
    witnesses = {
        'tax-inside-the-price': z3.And(order, included, accepted, total == 2040, tax == 266, payable == 1694, platform == 80),
        'tax-added-to-the-price': z3.And(order, z3.Not(included), accepted, total == 2346, tax == 306, payable == 1960),
        'organizer-fee-and-included-tax-above-the-net': z3.And(unit == 1000, quantity == 1, discount == 0, buyer_rate == 0,
                                                             organizer_rate == 10000, tax_rate == 1500, included, z3.Not(accepted)),
        'hundred-tickets-fully-discounted': z3.And(unit == 500, quantity == 100, discount == 50000, accepted, total == 0, payable == 0),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
