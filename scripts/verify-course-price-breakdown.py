#!/usr/bin/env python3
"""Source-derived contract of calculateCoursePriceWith in TDF.Commerce.CourseCheckout.

The guards, the local definitions and the fields of the returned breakdown are
read from the source by a reader that accepts only the shapes present. The
amount due now is read from one exact expression: the total for a full-payment
course, and for a deposit course the answer of applyDepositPolicy, imported
from TDF.Commerce.DepositPolicy. That answer is an input: a deposit or full
payment, where a deposit is assumed to be at least 1 and below the total the
function was given, as its own proven contract states; nothing is assumed when
the total does not fit 64 bits. The other arguments range over their whole
types and computed amounts are unbounded integers. An unrecognized shape fails
closed. The deposit policy and its values (PAY-DEPOSIT-POLICY-FUNCTION-001),
the approved course policy that supplies mode and rates, and the checkout that
stores the breakdown are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/course-price-breakdown-function.json'
SCRIPT = 'scripts/verify-course-price-breakdown.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/CourseCheckout.hs'
MUTATIONS = (
    ('balance-not-reduced',
     '      , cpbBalanceMinor = fromInteger (total - dueNow)',
     '      , cpbBalanceMinor = fromInteger total', 'due-now-plus-balance-is-the-total'),
    ('tax-not-added',
     '    total = subtotal + tax\n',
     '    total = subtotal\n', 'total-is-price-plus-rounded-tax'),
    ('deposit-of-nothing',
     '(depositBps <= 0 || depositBps >= 10000)',
     '(depositBps < 0 || depositBps >= 10000)', 'never-priced-outside-the-limits'),
    ('full-payment-at-any-rate',
     '  | paymentMode == CourseFullPayment && depositBps /= 10000 =\n      Left "Full-payment courses must charge 10000 basis points at checkout"\n',
     '', 'never-priced-outside-the-limits'),
    ('total-above-64-bits',
     '  | any (> maxInt64) [tax, total, dueNow] = Left "Course total is too large"\n',
     '', 'every-amount-fits-64-bits'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'calculateCoursePriceWith'
    PARAMETERS = (('priceMinor', 'Int64'), ('taxBps', 'Int'), ('paymentMode', 'CoursePaymentMode'), ('depositBps', 'Int'))
    RECORD = 'CoursePriceBreakdown'
    head = (NAME + '\n  :: DepositPolicy\n' + ''.join('  -> ' + kind + '\n' for _, kind in PARAMETERS) + '  -> Either Text ' + RECORD
            + '\n' + NAME + ' depositPolicy ' + ' '.join(name for name, _ in PARAMETERS) + '\n')
    IMPORT = ('import           TDF.Commerce.DepositPolicy\n'
              '  ( DepositOutcome (..), DepositPolicy, applyDepositPolicy, defaultDepositPolicy )\n')
    if text.count(IMPORT) != 1 or len(re.findall(r'\bapplyDepositPolicy\b', text)) != 2 or len(re.findall(r'\b(?:DepositOf|FullPaymentNow)\b', text)) != 2:
        raise hs.Unsupported('applyDepositPolicy must be the imported function of TDF.Commerce.DepositPolicy, applied once')
    DUE = ('case paymentMode of CourseFullPayment -> total CourseDeposit -> case applyDepositPolicy depositPolicy (fromInteger total) '
           '(fromInteger (roundBasisPoints total depositBps)) of DepositOf raised -> toInteger raised FullPaymentNow -> total')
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
    scope.update({name: m.names[name] for name in m.types['CoursePaymentMode']})
    if 'depositPolicy' in written or 'raised' in written:
        raise hs.Unsupported('A local definition hides another name')
    pending = set()
    divisions, outcome = [], []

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
            if body == DUE and name == 'dueNow' and not outcome:
                # What applyDepositPolicy answers is left open: a deposit or the full total. Its own contract
                # (PAY-DEPOSIT-POLICY-FUNCTION-001) is assumed: a deposit is at least 1 and below the total it was given.
                # The total it is given is fromInteger total, which is total when total fits 64 bits; otherwise nothing is assumed.
                full = hs.lower('paymentMode == CourseFullPayment', scope)
                whole = local('total')
                deposit, raised = z3.Bool('policy_gives_a_deposit'), z3.Int('policy_deposit')
                m.constraints += [raised >= -2**63, raised <= 2**63 - 1,
                                  z3.Implies(z3.And(deposit, whole.term >= -2**63, whole.term <= 2**63 - 1),
                                             z3.And(whole.term > 0, raised >= 1, raised < whole.term))]
                outcome.extend([deposit, raised])
                scope[name] = hs.Value(z3.If(full.term, whole.term, z3.If(deposit, raised, whole.term)), 'Integer')
            elif divided is not None and 'div` ' + divided.group(3) not in divided.group(2) + divided.group(4):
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
    if divisions or len(outcome) != 2:
        raise hs.Unsupported('Expected the amount due now to be read from the deposit policy, and no division by a local amount')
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
    if [name for name, _ in declared] != list(fields) or any(of != 'Int64' for _, of in declared) or len(declared) != 5:
        raise hs.Unsupported('The breakdown must give every declared field once, in order')


    accepted = z3.Not(z3.Or(*refused))
    price, tax_rate, deposit_rate = (scope[name].term for name in ('priceMinor', 'taxBps', 'depositBps'))
    full = hs.lower('paymentMode == CourseFullPayment', scope).term
    by_deposit = hs.lower('paymentMode == CourseDeposit', scope).term
    NAMES = ('cpbSubtotalMinor', 'cpbTaxMinor', 'cpbTotalMinor', 'cpbDueNowMinor', 'cpbBalanceMinor')
    if [name for name, _ in declared] != list(NAMES):
        raise hs.Unsupported('The fields of the record are not the ones the claims name')
    subtotal, tax, total, due, balance = (exact[name] for name in NAMES)
    deposit, raised = outcome
    claims = {
        'every-amount-fits-64-bits': z3.And(accepted, z3.Or(*[z3.Or(exact[name] < -2**63, exact[name] > 2**63 - 1) for name, _ in declared])),
        'never-priced-outside-the-limits': z3.And(accepted, z3.Not(z3.And(
            price > 0, tax_rate >= 0, tax_rate <= 10000, z3.Implies(by_deposit, z3.And(deposit_rate >= 1, deposit_rate <= 9999)),
            z3.Implies(full, deposit_rate == 10000)))),
        'total-is-price-plus-rounded-tax': z3.And(accepted, z3.Not(z3.And(
            subtotal == price, total == price + tax, 10000 * tax <= price * tax_rate + 5000, 10000 * tax > price * tax_rate - 5000))),
        'due-now-plus-balance-is-the-total': z3.And(accepted, due + balance != total),
        'full-payment-charges-the-total': z3.And(accepted, full, z3.Or(due != total, balance != 0)),
        'due-now-within-the-total': z3.And(accepted, z3.Or(due < 1, due > total, balance < 0)),
        'a-deposit-leaves-a-balance': z3.And(accepted, by_deposit, deposit, balance < 1),
    }
    course = z3.And(price == 10000, tax_rate == 1500)
    witnesses = {
        'full-payment': z3.And(course, full, deposit_rate == 10000, accepted, tax == 1500, total == 11500, due == 11500, balance == 0),
        'deposit': z3.And(course, by_deposit, deposit_rate == 3000, deposit, raised == 3450, accepted, due == 3450, balance == 8050),
        'deposit-turned-into-full-payment': z3.And(course, by_deposit, deposit_rate == 9500, z3.Not(deposit), accepted, due == 11500, balance == 0),
        'full-payment-at-a-deposit-rate': z3.And(course, full, deposit_rate == 5000, z3.Not(accepted)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
