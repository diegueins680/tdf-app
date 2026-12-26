"""Restricted Haskell expression lowering for source-derived SMT suites.

Only total integer and Boolean expressions over named values are accepted:
literals, variables, + - *, `div` by a positive literal, comparisons, && ||,
`elem` of a written-out list,
if/then/else, `(maxBound :: Int)` and `(minBound :: Int64)` style bounds, and
applications of functions supplied by the caller. Two kinds of value that are
not numbers are also accepted, for equality and pattern matching only:
constructors of a data type whose constructors take no fields, and `Maybe` of
a number or of such a constructor (`Just e`, `Nothing`). Every value
carries its Haskell type; Int and Int64 arithmetic wraps at 64 bits exactly as
GHC does on a 64-bit target, Integer arithmetic is exact, and mixing types
without an explicit conversion is refused. Anything else raises Unsupported.
"""
import re

BITS = 64
KEYWORDS = {'if', 'then', 'else', 'let', 'in', 'case', 'of', 'where', 'do'}
FIXED = ('Int', 'Int64')
TOKEN = re.compile(r"\s*(?:(\d+)|([A-Za-z_][A-Za-z0-9_']*)|(`div`|`elem`)|(::|<=|>=|==|/=|&&|\|\||[-+*<>()\[\],]))")


class Unsupported(ValueError):
    pass


class Value:
    """A lowered term and its type. `inferred` marks a fixed-width type that the caller
    chose for a fromInteger result and that nothing in the expression has confirmed yet."""
    def __init__(self, term, kind, inferred=False):
        self.term, self.kind, self.inferred = term, kind, inferred


def data(name):
    """Kind of a data type whose constructors take no fields."""
    return 'data ' + name


def optional(kind):
    """Kind of `Maybe kind`; its term is the pair (present, payload)."""
    return 'Maybe ' + kind


def unconfirmed(*values):
    """True when no operand has a declared type: GHC would then default to Integer."""
    typed = [value for value in values if value.kind != 'literal']
    return bool(typed) and all(value.inferred for value in typed)


class Function:
    def __init__(self, arity, apply):
        self.arity, self.apply = arity, apply


def tokenize(text):
    tokens, position = [], 0
    text = text.rstrip()
    while position < len(text):
        match = TOKEN.match(text, position)
        if not match:
            raise Unsupported('Unsupported token at: ' + text[position:position + 20])
        number, name, backtick, symbol = match.groups()
        tokens.append(('int', int(number)) if number is not None else ('name', name) if name
                      else ('op', backtick.strip('`')) if backtick else ('op', symbol))
        position = match.end()
    return tokens


def parse(text):
    tokens = tokenize(text)
    index = 0

    def peek():
        return tokens[index] if index < len(tokens) else (None, None)

    def take(expected=None):
        nonlocal index
        token = peek()
        if token[0] is None or (expected is not None and token != expected):
            raise Unsupported('Unexpected end or token in: ' + text)
        index += 1
        return token

    def expression():
        if peek() == ('name', 'if'):
            take()
            condition = expression()
            take(('name', 'then'))
            accepted = expression()
            take(('name', 'else'))
            return ('if', condition, accepted, expression())
        return disjunction()

    def disjunction():
        left = conjunction()
        if peek() == ('op', '||'):
            take()
            return ('bin', '||', left, disjunction())
        return left

    def conjunction():
        left = comparison()
        if peek() == ('op', '&&'):
            take()
            return ('bin', '&&', left, conjunction())
        return left

    def comparison():
        left = additive()
        if peek() == ('op', 'elem'):
            # `elem` has the precedence of a comparison; only a written-out, non-empty list is accepted.
            take()
            take(('op', '['))
            items = [expression()]
            while peek() == ('op', ','):
                take()
                items.append(expression())
            take(('op', ']'))
            if peek()[0] == 'op' and peek()[1] in ('<', '<=', '>', '>=', '==', '/=', 'elem'):
                raise Unsupported('Chained comparison in: ' + text)
            return ('elem', left, items)
        if peek()[0] == 'op' and peek()[1] in ('<', '<=', '>', '>=', '==', '/='):
            operator = take()[1]
            right = additive()
            if peek()[0] == 'op' and peek()[1] in ('<', '<=', '>', '>=', '==', '/=', 'elem'):
                raise Unsupported('Chained comparison in: ' + text)
            return ('bin', operator, left, right)
        return left

    def additive():
        left = multiplicative()
        while peek() in (('op', '+'), ('op', '-')):
            left = ('bin', take()[1], left, multiplicative())
        return left

    def multiplicative():
        left = application()
        while peek() in (('op', '*'), ('op', 'div')):
            left = ('bin', take()[1], left, application())
        return left

    def starts_atom():
        kind, value = peek()
        return kind == 'int' or (kind == 'name' and value not in KEYWORDS) or (kind, value) == ('op', '(')

    def atom():
        kind, value = take()
        if kind == 'int':
            return ('int', value)
        if kind == 'name' and value not in KEYWORDS:
            return ('name', value)
        if (kind, value) == ('op', '('):
            inner = expression()
            if peek() == ('op', '::'):
                take()
                kind, annotation = take()
                if kind != 'name':
                    raise Unsupported('Unsupported type annotation in: ' + text)
                inner = ('bound', inner, annotation)
            take(('op', ')'))
            return inner
        raise Unsupported('Unsupported expression: ' + text)

    def application():
        head = atom()
        arguments = []
        while starts_atom():
            arguments.append(atom())
        if not arguments:
            return head
        if head[0] != 'name':
            raise Unsupported('Only named functions can be applied: ' + text)
        return ('app', head[1], arguments)

    tree = expression()
    if index != len(tokens):
        raise Unsupported('Trailing tokens in: ' + text)
    return tree


def wrap(term):
    """Two's-complement result of a 64-bit operation, as a mathematical integer."""
    return (term + 2**(BITS - 1)) % 2**BITS - 2**(BITS - 1)


def builtins():
    import z3

    def numeric(*values):
        kinds = {v.kind for v in values if v.kind != 'literal'}
        if len(kinds) > 1 or not kinds <= {'Int', 'Int64', 'Integer'}:
            raise Unsupported('Operands of different or non-numeric types')
        kind = kinds.pop() if kinds else 'Integer'
        if kind in FIXED:
            # GHC reads a literal at the operand's type; outside that range it would wrap.
            for value in values:
                if value.kind == 'literal' and not -2**(BITS - 1) <= value.term.as_long() < 2**(BITS - 1):
                    raise Unsupported('Literal outside the 64-bit range beside a fixed-width operand')
        return kind

    def extreme(larger):
        def apply(left, right):
            kind = numeric(left, right)
            choose = left.term >= right.term if larger else left.term <= right.term
            return Value(z3.If(choose, left.term, right.term), kind, unconfirmed(left, right))
        return Function(2, apply)

    def to_integer(value):
        if value.kind not in FIXED:
            raise Unsupported('toInteger of a non-fixed-width value')
        if value.inferred:
            raise Unsupported('toInteger of a fromInteger result whose type nothing fixes')
        return Value(value.term, 'Integer')

    def boolean_not(value):
        if value.kind != 'Bool':
            raise Unsupported('not of a non-Boolean value')
        return Value(z3.Not(value.term), 'Bool')

    def just(value):
        if value.inferred or not (value.kind in ('Int', 'Int64', 'Integer') or value.kind.startswith('data ')):
            raise Unsupported('Just of a value without a declared number or constructor type')
        return Value((z3.BoolVal(True), value.term), optional(value.kind))

    def parity(wanted):
        def apply(value):
            if value.kind not in ('Int', 'Int64', 'Integer') or value.inferred:
                raise Unsupported('even or odd of a value without a declared number type')
            return Value(value.term % 2 == wanted, 'Bool')
        return Function(1, apply)
    return {'max': extreme(True), 'min': extreme(False), 'toInteger': Function(1, to_integer),
            'not': Function(1, boolean_not), 'even': parity(0), 'odd': parity(1),
            'Just': Function(1, just), 'Nothing': Value(None, 'Nothing'), 'otherwise': Value(z3.BoolVal(True), 'Bool'),
            'True': Value(z3.BoolVal(True), 'Bool'), 'False': Value(z3.BoolVal(False), 'Bool'),
            '__numeric__': numeric}


def from_integer(kind):
    """fromInteger at a fixed-width result type chosen by the caller.

    The type is only assumed, so the result is marked inferred. The mark is dropped
    when the value meets an operand of a declared type; an inferred value that
    reaches toInteger or a comparison with nothing else to fix its type is refused,
    because GHC would default it to Integer and not wrap. A caller that lowers a
    whole result must check its kind against the function's signature.
    """
    def apply(value):
        if value.kind not in ('Integer', 'literal') or kind not in FIXED:
            raise Unsupported('fromInteger of a non-Integer value')
        return Value(wrap(value.term), kind, True)
    return Function(1, apply)


def equality(left, right):
    """Equality of two constructors or two Maybe values as a term; None for other kinds."""
    import z3
    if left.kind == right.kind and left.kind.startswith('data '):
        return left.term == right.term
    if left.kind == 'Nothing' and right.kind.startswith('Maybe '):
        return z3.Not(right.term[0])
    if right.kind == 'Nothing' and left.kind.startswith('Maybe '):
        return z3.Not(left.term[0])
    if left.kind == right.kind and left.kind.startswith('Maybe '):
        return z3.And(left.term[0] == right.term[0], z3.Implies(left.term[0], left.term[1] == right.term[1]))
    return None


def lower(text, environment):
    """Lower one expression. environment maps names to Value or Function."""
    import z3
    scope = {**builtins(), **environment}
    numeric = scope['__numeric__']

    def visit(node):
        tag = node[0]
        if tag == 'int':
            return Value(z3.IntVal(node[1]), 'literal')
        if tag == 'name':
            value = scope.get(node[1])
            if not isinstance(value, Value):
                raise Unsupported('Unknown or unapplied name: ' + node[1])
            return value
        if tag == 'bound':
            limits = {('name', 'maxBound'): 2**(BITS - 1) - 1, ('name', 'minBound'): -2**(BITS - 1)}
            if node[1] not in limits or node[2] not in FIXED:
                raise Unsupported('Only maxBound and minBound of Int or Int64 may be annotated')
            return Value(z3.IntVal(limits[node[1]]), node[2])
        if tag == 'app':
            function = scope.get(node[1])
            if not isinstance(function, Function) or function.arity != len(node[2]):
                raise Unsupported('Unknown function or wrong argument count: ' + node[1])
            return function.apply(*[visit(argument) for argument in node[2]])
        if tag == 'if':
            condition, accepted, rejected = (visit(part) for part in node[1:])
            if condition.kind != 'Bool':
                raise Unsupported('Non-Boolean condition')
            if accepted.kind == rejected.kind == 'Bool':
                return Value(z3.If(condition.term, accepted.term, rejected.term), 'Bool')
            if accepted.kind == rejected.kind and accepted.kind.startswith('data '):
                return Value(z3.If(condition.term, accepted.term, rejected.term), accepted.kind)
            kind = numeric(accepted, rejected)
            return Value(z3.If(condition.term, accepted.term, rejected.term), kind,
                         unconfirmed(accepted, rejected))
        if tag == 'elem':
            # Membership in a written-out list is the disjunction of the equalities, as Prelude's elem.
            return Value(z3.Or(*[visit(('bin', '==', node[1], item)).term for item in node[2]]), 'Bool')
        operator, left, right = node[1], visit(node[2]), visit(node[3])
        if operator in ('&&', '||'):
            if left.kind != 'Bool' or right.kind != 'Bool':
                raise Unsupported('Non-Boolean operand of ' + operator)
            return Value((z3.And if operator == '&&' else z3.Or)(left.term, right.term), 'Bool')
        if operator in ('==', '/='):
            equal = equality(left, right)
            if equal is not None:
                return Value(equal if operator == '==' else z3.Not(equal), 'Bool')
        kind = numeric(left, right)
        if operator in ('<', '<=', '>', '>=', '==', '/='):
            if unconfirmed(left, right):
                raise Unsupported('Comparison of fromInteger results whose type nothing fixes')
            compare = {'<': lambda a, b: a < b, '<=': lambda a, b: a <= b, '>': lambda a, b: a > b,
                       '>=': lambda a, b: a >= b, '==': lambda a, b: a == b, '/=': lambda a, b: a != b}[operator]
            return Value(compare(left.term, right.term), 'Bool')
        if operator == 'div':
            if node[3][0] != 'int' or node[3][1] <= 0:
                raise Unsupported('div is accepted only with a positive literal divisor')
            # Floor for a positive divisor, as Haskell's div; the quotient cannot leave the 64-bit range.
            return Value(left.term / right.term, kind, unconfirmed(left, right))
        result = {'+': left.term + right.term, '-': left.term - right.term, '*': left.term * right.term}[operator]
        return Value(wrap(result) if kind in FIXED else result, kind, unconfirmed(left, right))

    return visit(parse(text))


def strip_comments(text):
    lines = []
    for line in text.splitlines():
        if re.fullmatch(r'\{-# [A-Za-z0-9_,=\- ]+ #-\}', line):
            continue  # compiler pragma
        if '{-' in line or '-}' in line:
            raise Unsupported('Block comments are not supported')
        code, marker, _ = line.partition('--')
        if marker and '"' in code:
            raise Unsupported('Comment marker after a string literal is not supported')
        lines.append(code.rstrip())
    return '\n'.join(lines)


def definition(source, name, parameters):
    """Text of the single top-level definition `name parameters ...`, comments removed.

    The definition must be preceded by its type signature and ends at the next
    line that starts in column one. A second clause of the same name is refused.
    """
    text = strip_comments(source)
    head = name + ''.join(' ' + parameter for parameter in parameters)
    starts = [m.start() for m in re.finditer(r'(?m)^' + re.escape(name) + r'\b(?!\s*::|\s*\n\s*::)', text)]
    if len(starts) != 1 or len(re.findall(r'(?m)^' + re.escape(name) + r'\s*(?:\n\s*)?::', text)) != 1:
        raise Unsupported('Expected one signature and one clause of ' + name)
    rest = text[starts[0]:]
    following = re.search(r'\n(?=\S)', rest)
    block = rest[:following.start()] if following else rest
    if not (block.startswith(head + '\n') or block.startswith(head + ' ')):
        raise Unsupported('Unexpected parameters of ' + name)
    return ' '.join(block[len(head):].split())


def guards(body):
    """[(guard, result)] of a body made only of `| guard = result` alternatives, last otherwise."""
    if not body.startswith('| '):
        raise Unsupported('Expected a guarded definition')
    rows = []
    for alternative in body[2:].split(' | '):
        if alternative.count(' = ') != 1:
            raise Unsupported('Unsupported guard alternative: ' + alternative)
        guard, result = alternative.split(' = ')
        rows.append((guard.strip(), result.strip()))
    if rows[-1][0] != 'otherwise' or any(guard == 'otherwise' for guard, _ in rows[:-1]):
        raise Unsupported('Guards must end in exactly one otherwise')
    return rows


def constructors(source, name):
    """Constructor names of `data name = A | B | ... deriving (Eq, ...)`, none of which takes a field."""
    text = strip_comments(source)
    found = re.findall(r'(?m)^(?:data|newtype|type) ' + re.escape(name) + r'\b([^\n]*(?:\n[ \t]+[^\n]*)*)', text)
    if len(found) != 1:
        raise Unsupported('Expected one declaration of ' + name)
    match = re.fullmatch(r"= ([A-Z][A-Za-z0-9_']*(?: \| [A-Z][A-Za-z0-9_']*)*) deriving \(([A-Za-z, ]*)\)",
                         ' '.join(found[0].split()))
    if not match or not re.search(r'(?m)^data ' + re.escape(name) + r'\b', text):
        raise Unsupported('Expected constructors without fields and a deriving clause in ' + name)
    # Equality of constructors is read as identity. Deriving Eq in the declaration guarantees it:
    # a hand-written instance anywhere else would then be a duplicate that does not compile.
    if 'Eq' not in [derived.strip() for derived in match.group(2).split(',')]:
        raise Unsupported('Expected ' + name + ' to derive Eq in its declaration')
    names = match.group(1).split(' | ')
    if len(set(names)) != len(names):
        raise Unsupported('Repeated constructor in ' + name)
    return names


def enumeration(name, names):
    """Values of the constructors of a data type, numbered in declaration order.

    A variable of the type is an integer the caller keeps between 0 and len(names) - 1.
    """
    import z3
    return {constructor: Value(z3.IntVal(index), data(name)) for index, constructor in enumerate(names)}


def clauses(source, name):
    """[(patterns, body)] of every clause of the top-level function `name`, in source order.

    The clauses must follow one another directly after the type signature. Each
    body is `= expression` or guards, joined to one line.
    """
    text = strip_comments(source)
    blocks = re.split(r'\n(?=\S)', text)
    signature = re.compile(re.escape(name) + r'\s*(?:\n\s*)?::')
    own = [index for index, block in enumerate(blocks) if re.match(re.escape(name) + r'\b', block)]
    signed = [index for index in own if signature.match(blocks[index])]
    defined = [index for index in own if index not in signed]
    if len(signed) != 1 or not defined or defined != list(range(signed[0] + 1, signed[0] + 1 + len(defined))):
        raise Unsupported('Expected one signature directly followed by the clauses of ' + name)
    rows = []
    for index in defined:
        rest = ' '.join(blocks[index].split())[len(name):]
        cuts = [position for position in (rest.find(' = '), rest.find(' | ')) if position >= 0]
        if not cuts:
            raise Unsupported('Clause without a body in ' + name)
        rows.append((rest[:min(cuts)].strip(), rest[min(cuts) + 1:]))
    return rows


PATTERN = re.compile(r"\s*(?:\(Just ([a-z_][A-Za-z0-9_']*)\)|([A-Za-z_][A-Za-z0-9_']*))")


def match(patterns, arguments, environment):
    """(condition, bindings) of one clause's patterns against the argument Values.

    A pattern is `_`, a variable, a constructor named in the environment,
    `Nothing` or `(Just variable)`.
    """
    import z3
    found, position = [], 0
    while position < len(patterns):
        token = PATTERN.match(patterns, position)
        if not token:
            raise Unsupported('Unsupported pattern: ' + patterns)
        found.append(token.groups())
        position = token.end()
    if len(found) != len(arguments):
        raise Unsupported('Wrong number of patterns: ' + patterns)
    conditions, bindings = [], {}

    def bind(variable, value):
        if variable in KEYWORDS or variable in bindings:
            raise Unsupported('Unsupported or repeated variable in pattern: ' + patterns)
        if variable != '_':
            bindings[variable] = value

    for (inside, plain), argument in zip(found, arguments):
        if inside is not None or plain == 'Nothing':
            if not argument.kind.startswith('Maybe '):
                raise Unsupported('Maybe pattern against another type: ' + patterns)
            present, payload = argument.term
            conditions.append(present if inside is not None else z3.Not(present))
            if inside is not None:
                bind(inside, Value(payload, argument.kind[len('Maybe '):]))
        elif plain[0].isupper():
            constructor = environment.get(plain)
            if not isinstance(constructor, Value) or constructor.kind != argument.kind \
                    or not argument.kind.startswith('data '):
                raise Unsupported('Unknown constructor or wrong type in pattern: ' + plain)
            conditions.append(argument.term == constructor.term)
        else:
            bind(plain, argument)
    return z3.And(*conditions) if conditions else z3.BoolVal(True), bindings


def function(source, name, arguments, environment, kind, domain):
    """Value of `name` applied to the argument Values: the first matching clause decides.

    `kind` is the result type of the signature, a number, Bool or a data kind,
    which the caller checks. `domain` constrains the variables behind the
    arguments; within it the clauses and their guards must cover every case, or
    the definition is refused, because Haskell would fail at run time there.
    """
    import z3
    rows = []
    for patterns, body in clauses(source, name):
        condition, bindings = match(patterns, arguments, environment)
        scope = {**environment, **bindings}
        # An unguarded clause is unconditional: `otherwise` is not looked up, a pattern may bind that name.
        for guard, result in ([(None, body[2:])] if body.startswith('= ') else guards(body)):
            accepted = Value(z3.BoolVal(True), 'Bool') if guard is None else lower(guard, scope)
            value = lower(result, scope)
            if accepted.kind != 'Bool':
                raise Unsupported('Non-Boolean guard in ' + name)
            if value.kind == 'literal' and kind in ('Int', 'Int64', 'Integer'):
                if kind in FIXED and not -2**(BITS - 1) <= value.term.as_long() < 2**(BITS - 1):
                    raise Unsupported('Literal result outside the 64-bit range in ' + name)
            elif value.kind != kind or value.inferred or kind.startswith('Maybe '):
                raise Unsupported('Unexpected result type in ' + name)
            rows.append((z3.And(condition, accepted.term), value.term))
    solver = z3.Solver()
    solver.set(timeout=30_000)
    solver.add(domain, z3.Not(z3.Or(*[condition for condition, _ in rows])))
    if solver.check() != z3.unsat:
        raise Unsupported('Clauses of ' + name + ' do not cover every case')
    term = rows[-1][1]
    for condition, result in reversed(rows[:-1]):
        term = z3.If(condition, result, term)
    return Value(term, kind)
