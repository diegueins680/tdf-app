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
TOKEN = re.compile(r"\s*(?:(\d+)|(Set\.fromList|T\.[a-z][A-Za-z0-9_']*|[A-Za-z_][A-Za-z0-9_']*)"
                   r"|(`div`|`elem`|`notElem`|`Set\.member`|`T\.[a-z][A-Za-z0-9_']*`)"
                   r'|"((?:[^"\\\n]|\\[\\\'"nrt])*)"|(\'(?:[^\'\\\n]|\\[\\\'"nrt0]|\\x[0-9a-fA-F]{1,6})\')|(::|->|<=|>=|==|/=|&&|\|\||[-+*<>()\[\],\\=]))')
COMPARISONS = ('<', '<=', '>', '>=', '==', '/=', 'elem', 'notElem', 'Set.member')
ESCAPES = {'\\': 92, "'": 39, '"': 34, 'n': 10, 'r': 13, 't': 9, '0': 0}
CASE = '__case__'  # stands for the case expression that ends a clause
SECTION = '__section__'  # the character a section such as (== '-') is applied to


class Unsupported(ValueError):
    pass


class Value:
    """A lowered term and its type. `inferred` marks a fixed-width type that the caller
    chose for a fromInteger result and that nothing in the expression has confirmed yet."""
    def __init__(self, term, kind, inferred=False, parts=None):
        self.term, self.kind, self.inferred, self.parts = term, kind, inferred, parts


class Category:
    """The general category of a character, as a value of GeneralCategory.

    Compared with a constructor it is membership of the character in that category's
    ranges. Its term, the position of the category among the constructors, is built only
    when something else asks for it: it is a decision tree over every range of the table.
    """
    kind, inferred, parts = 'data GeneralCategory', False, None

    def __init__(self, character):
        self.character, self.tree = character, None

    @property
    def term(self):
        if self.tree is None:
            self.tree = category_of(self.character)
        return self.tree


def identical(left, right):
    """Equality of two values of one constructor type or of two texts or characters."""
    import z3
    for one, other in ((left, right), (right, left)):
        if isinstance(one, Category) and not isinstance(other, Category) and z3.is_int_value(other.term):
            tables = unicode_tables()
            return within(one.character, tables['classes'][tables['classOrder'][other.term.as_long()]])
    if isinstance(left.term, Slice) or isinstance(right.term, Slice):
        return same_text(left, right)
    return left.term == right.term


class Slice:
    """A text as a run of characters: `length` code points of `base`, from position `offset`.

    `base` is a function from positions to code points. A text that is a parameter starts at
    position 0 of its own function; a text cut out of another one (T.strip, T.take, ...)
    is another run of the same function, so nothing is copied and nothing is assumed about
    the characters outside the run.
    """
    def __init__(self, base, offset, length):
        self.base, self.offset, self.length = base, offset, length

    def at(self, position):
        return self.base(self.offset + position)


class Texts:
    """Fresh names and the defining constraints of the texts of one module."""
    def __init__(self, constraints):
        self.constraints, self.count, self.bound = constraints, 0, 0

    def fresh(self, stem):
        import z3
        if self.bound:
            raise Unsupported('A text is cut inside a function over characters')
        self.count += 1
        return z3.Int('%s_%d' % (stem, self.count))

    def position(self):
        import z3
        self.count += 1
        return z3.Int('position_%d' % self.count)

    def variable(self, name):
        """A text parameter: any length from 0, every character a code point."""
        import z3
        base, length, position = z3.Function(name, z3.IntSort(), z3.IntSort()), z3.Int(name + '_length'), self.position()
        self.constraints += [length >= 0, z3.ForAll([position], z3.And(base(position) >= 0, base(position) <= 0x10FFFF))]
        return Value(Slice(base, z3.IntVal(0), length), 'Text')

    def every(self, text, holds, first=None, last=None):
        """`holds` of the character at every position from `first` up to, not including, `last` of the run."""
        import z3
        position = self.position()
        first = z3.IntVal(0) if first is None else first
        last = text.length if last is None else last
        self.bound += 1
        try:
            body = holds(text.at(position))
        finally:
            self.bound -= 1
        return z3.ForAll([position], z3.Implies(z3.And(position >= first, position < last), body))

    def some(self, text, holds, first=None, last=None):
        import z3
        return z3.Not(self.every(text, lambda character: z3.Not(holds(character)), first, last))

    def contains(self, text, needle):
        """The literal `needle` is written somewhere in the run."""
        import z3
        if not written(needle):
            return z3.BoolVal(True)
        position = self.position()
        return z3.Exists([position], z3.And(position >= 0, starts(text, needle, at=position)))

    def leading(self, text, holds):
        """Number of characters at the start of the run for which `holds`: the longest such prefix."""
        import z3
        count = self.fresh('leading')
        self.constraints += [count >= 0, count <= text.length, self.every(text, holds, last=count),
                             z3.Implies(count < text.length, z3.Not(holds(text.at(count))))]
        return count

    def trailing(self, text, holds):
        """Number of characters at the end of the run for which `holds`: the longest such suffix."""
        import z3
        count = self.fresh('trailing')
        self.constraints += [count >= 0, count <= text.length, self.every(text, holds, first=text.length - count),
                             z3.Implies(count < text.length, z3.Not(holds(text.at(text.length - count - 1))))]
        return count


class TextFunction:
    """One function of Data.Text, applied to argument nodes. See text_functions."""
    def __init__(self, arity, apply):
        self.arity, self.apply_to = arity, apply

    def apply(self, texts, arguments, visit, test):
        if len(arguments) != self.arity:
            raise Unsupported('A function of Data.Text must be applied to all of its arguments')
        return self.apply_to(texts, arguments, visit, test)


def text_functions(space):
    """The functions of strict Data.Text the translator reads, under the qualifier T.

    Each is the definition of the text package on a run of characters. T.length counts
    characters. T.strip and its two halves remove the characters for which Data.Char.isSpace
    holds; `space` is that test, or None when the Unicode tables are not the compiler's,
    and then those three are not available. T.take, T.drop, T.takeEnd and T.dropEnd treat a
    negative count as 0 and a count beyond the length as the length. A function that cuts a
    text gives a run of the same characters, defined by its length and position.
    """
    import z3

    def run(visit, node):
        value = visit(node)
        if value.kind != 'Text' or not isinstance(value.term, Slice):
            raise Unsupported('A function of Data.Text needs a text read as characters')
        return value.term

    def count(visit, node, text):
        value = visit(node)
        if value.kind not in ('Int', 'literal') or value.inferred:
            raise Unsupported('A count of characters must be an Int')
        return z3.If(value.term < 0, 0, z3.If(value.term > text.length, text.length, value.term))

    def cut(text, skipped, kept):
        return Value(Slice(text.base, text.offset + skipped, kept), 'Text')

    def one(build):
        return TextFunction(1, lambda texts, nodes, visit, test: build(texts, run(visit, nodes[0])))

    def tested(build):
        return TextFunction(2, lambda texts, nodes, visit, test: build(texts, test(nodes[0]), run(visit, nodes[1])))

    def counted(build):
        def apply(texts, nodes, visit, test):
            text = run(visit, nodes[1])
            return build(text, count(visit, nodes[0], text))
        return TextFunction(2, apply)

    def affix(position):
        def apply(texts, nodes, visit, test):
            needle, text = visit(nodes[0]), run(visit, nodes[1])
            if written(needle) is None:
                raise Unsupported('The text looked for must be a string literal')
            return Value(position(texts, text, needle), 'Bool')
        return TextFunction(2, apply)

    def around(texts, holds, text):
        before = texts.leading(text, holds)
        rest = Slice(text.base, text.offset + before, text.length - before)
        return cut(text, before, rest.length - texts.trailing(rest, holds))

    known = {
        'T.null': one(lambda texts, text: Value(text.length == 0, 'Bool')),
        'T.length': one(lambda texts, text: Value(text.length, 'Int')),
        'T.all': tested(lambda texts, holds, text: Value(texts.every(text, holds), 'Bool')),
        'T.any': tested(lambda texts, holds, text: Value(texts.some(text, holds), 'Bool')),
        'T.isPrefixOf': affix(lambda texts, text, needle: starts(text, needle)),
        'T.isSuffixOf': affix(lambda texts, text, needle: ends(text, needle)),
        'T.isInfixOf': affix(lambda texts, text, needle: texts.contains(text, needle)),
        'T.take': counted(lambda text, kept: cut(text, 0, kept)),
        'T.drop': counted(lambda text, skipped: cut(text, skipped, text.length - skipped)),
        'T.takeEnd': counted(lambda text, kept: cut(text, text.length - kept, kept)),
        'T.dropEnd': counted(lambda text, skipped: cut(text, 0, text.length - skipped)),
        'T.dropWhile': tested(lambda texts, holds, text: (
            lambda before: cut(text, before, text.length - before))(texts.leading(text, holds))),
        'T.takeWhile': tested(lambda texts, holds, text: cut(text, 0, texts.leading(text, holds))),
        'T.dropWhileEnd': tested(lambda texts, holds, text: cut(text, 0, text.length - texts.trailing(text, holds))),
        'T.takeWhileEnd': tested(lambda texts, holds, text: (
            lambda after: cut(text, text.length - after, after))(texts.trailing(text, holds))),
        'T.dropAround': tested(around),
    }
    if space is not None:
        known.update({
            'T.strip': one(lambda texts, text: around(texts, space, text)),
            'T.stripStart': one(lambda texts, text: (
                lambda before: cut(text, before, text.length - before))(texts.leading(text, space))),
            'T.stripEnd': one(lambda texts, text: cut(text, 0, text.length - texts.trailing(text, space))),
        })
    return known


def written(value):
    """The characters of a string literal, or None for any other value."""
    return getattr(value, 'written', None)


def ends(text, suffix):
    """The literal `suffix` is written at the end of the run `text`."""
    import z3
    return z3.And(text.length >= len(written(suffix)), starts(text, suffix, at=text.length - len(written(suffix))))


def text_literal(characters):
    import z3
    value = Value(z3.StringVal(characters), 'Text')
    value.written = characters
    return value


def same_text(left, right):
    """Equality of two texts of which at least one is a run of characters."""
    import z3
    if left.kind != 'Text' or right.kind != 'Text':
        raise Unsupported('A text compared with a value of another type')
    for one, other in ((left, right), (right, left)):
        if written(other) is not None:
            return starts(one.term, other, whole=True)
    if not (isinstance(left.term, Slice) and isinstance(right.term, Slice)):
        raise Unsupported('A text read as characters compared with one that is not')
    one, other = left.term, right.term
    if one.base.eq(other.base) and one.offset.eq(other.offset):
        return one.length == other.length
    position = z3.Int('same_text_position')
    return z3.And(one.length == other.length,
                  z3.ForAll([position], z3.Implies(z3.And(position >= 0, position < one.length),
                                                   one.at(position) == other.at(position))))


def starts(text, prefix, at=None, whole=False):
    """The literal `prefix` is written in the run `text` from position `at` (default 0); `whole`: and nothing else is."""
    import z3
    characters = written(prefix)
    at = z3.IntVal(0) if at is None else at
    fits = text.length == len(characters) if whole else text.length >= at + len(characters)
    return z3.And(fits, *[text.at(at + index) == ord(character) for index, character in enumerate(characters)])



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
        number, name, backtick, string, character, symbol = match.groups()
        if character is not None:
            inner = character[1:-1]
            point = ord(inner) if len(inner) == 1 else int(inner[2:], 16) if inner[1] == 'x' else ESCAPES[inner[1]]
            if point > 0x10FFFF:
                raise Unsupported('Character literal outside the code point range')
            tokens.append(('chr', point))
            position = match.end()
            continue
        tokens.append(('int', int(number)) if number is not None else ('name', name) if name
                      else ('op', backtick.strip('`')) if backtick
                      else ('str', re.sub(r'\\(.)', lambda escape: chr(ESCAPES[escape.group(1)]), string))
                      if string is not None else ('op', symbol))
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
        if peek() == ('name', 'let'):
            # One binding on the line of `let`; a block of bindings is not read.
            take()
            kind, name = take()
            if kind != 'name' or name in KEYWORDS:
                raise Unsupported('Unsupported let in: ' + text)
            take(('op', '='))
            value = expression()
            take(('name', 'in'))
            return ('let', name, value, expression())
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
        if peek() in (('op', 'elem'), ('op', 'notElem')):
            # `elem` has the precedence of a comparison; only a written-out, non-empty list
            # or a string literal annotated as String is accepted.
            negated = take()[1] == 'notElem'
            if peek() == ('op', '['):
                take()
                items = [expression()]
                while peek() == ('op', ','):
                    take()
                    items.append(expression())
                take(('op', ']'))
                node = ('elem', left, items)
            else:
                node = ('within', left, atom())
            if peek()[0] == 'op' and peek()[1] in COMPARISONS:
                raise Unsupported('Chained comparison in: ' + text)
            return ('negated', node) if negated else node
        if peek()[0] == 'op' and peek()[1].startswith('T.'):
            # `x `T.isPrefixOf` y` is T.isPrefixOf x y. A backtick operator without a fixity
            # declaration binds tighter than arithmetic, so only applications may stand beside it.
            name = take()[1]
            right = additive()
            if left[0] == 'bin' or right[0] == 'bin' or (peek()[0] == 'op' and peek()[1] in COMPARISONS):
                raise Unsupported('Unsupported operand of `' + name + '` in: ' + text)
            return ('app', name, [left, right])
        if peek() == ('op', 'Set.member'):
            take()
            right = additive()
            if peek()[0] == 'op' and peek()[1] in COMPARISONS:
                raise Unsupported('Chained comparison in: ' + text)
            return ('member', left, right)
        if peek()[0] == 'op' and peek()[1] in ('<', '<=', '>', '>=', '==', '/='):
            operator = take()[1]
            right = additive()
            if peek()[0] == 'op' and peek()[1] in COMPARISONS:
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
        return kind in ('int', 'str', 'chr') or (kind == 'name' and value not in KEYWORDS) \
            or (kind, value) in (('op', '('), ('op', '['))

    def atom():
        kind, value = take()
        if kind == 'int':
            return ('int', value)
        if kind == 'name' and value not in KEYWORDS:
            return ('name', value)
        if kind in ('str', 'chr'):
            return (kind, value)
        if (kind, value) == ('op', '['):
            items = []
            if peek() != ('op', ']'):
                items.append(expression())
                while peek() == ('op', ','):
                    take()
                    items.append(expression())
            take(('op', ']'))
            return ('list', items)
        if (kind, value) == ('op', '(') and peek() == ('op', '\\'):
            take()
            kind, name = take()
            if kind != 'name' or name in KEYWORDS:
                raise Unsupported('Unsupported lambda in: ' + text)
            take(('op', '->'))
            body = expression()
            take(('op', ')'))
            return ('lambda', name, body)
        if (kind, value) == ('op', '(') and peek()[0] == 'op' and peek()[1] in ('==', '/='):
            # A section such as (== '-'): the test of one character against the operand.
            operator = take()[1]
            operand = additive()
            take(('op', ')'))
            return ('lambda', SECTION, ('bin', operator, ('name', SECTION), operand))
        if (kind, value) == ('op', '('):
            inner = expression()
            if peek() == ('op', ','):
                items = [inner]
                while peek() == ('op', ','):
                    take()
                    items.append(expression())
                take(('op', ')'))
                return ('tuple', items)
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
        if value.inferred or not (value.kind in ('Int', 'Int64', 'Integer', 'Text') or value.kind.startswith('data ')):
            raise Unsupported('Just of a value without a declared number, text or constructor type')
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


TABLE_TESTS = ('isSpace', 'isAlphaNum', 'isAlpha', 'isLetter', 'isUpper', 'isLower', 'isPunctuation', 'isSymbol',
               'isPrint', 'isSeparator', 'isMark', 'isNumber', 'isHexDigit', 'isOctDigit', 'isLatin1')
_TABLES = []


def unicode_tables():
    """Code-point tables of Data.Char for one version of base, generated by scripts/lib/unicode-tables.hs."""
    if not _TABLES:
        import json
        from pathlib import Path
        tables = json.loads((Path(__file__).resolve().parent/'unicode_tables.json').read_text())
        if len(tables['classOrder']) != len(tables['classRanges']):
            raise Unsupported('The category table does not give one list of ranges per category')
        tables['classes'] = dict(zip(tables['classOrder'], tables['classRanges']))
        _TABLES.append(tables)
    return _TABLES[0]


def within(character, ranges):
    """`character` lies in one of the closed code-point ranges."""
    import z3
    return z3.Or(*[character == low if low == high else z3.And(character >= low, character <= high)
                   for low, high in ranges])


def category_of(character):
    """Position of the general category of `character` in GeneralCategory's declaration order."""
    import z3
    tables = unicode_tables()
    order = tables['classOrder']
    runs = sorted((low, high, order.index(name)) for name, ranges in tables['classes'].items()
                  for low, high in ranges)
    if runs[0][0] != 0 or runs[-1][1] != 0x10FFFF or any(a[1] + 1 != b[0] for a, b in zip(runs, runs[1:])):
        raise Unsupported('The category table does not cover every code point exactly once')

    def tree(first, last):
        if first == last:
            return z3.IntVal(runs[first][2])
        middle = (first + last) // 2
        return z3.If(character <= runs[middle][1], tree(first, middle), tree(middle + 1, last))
    return tree(0, len(runs) - 1)


def characters(tables=False):
    """Tests of Data.Char.

    Five are fixed ranges of code points in every version of base. With `tables`, the tests
    and the general category that depend on the Unicode tables are added, read from the
    table file; the caller confirms first that the file belongs to the project's compiler.
    """
    import z3

    def test(condition):
        def apply(value):
            if value.kind != 'Char':
                raise Unsupported('Character test of a value that is not a character')
            return Value(condition(value.term), 'Bool')
        return Function(1, apply)
    known = {'isDigit': test(lambda c: z3.And(c >= 48, c <= 57)),
             'isAsciiLower': test(lambda c: z3.And(c >= 97, c <= 122)),
             'isAsciiUpper': test(lambda c: z3.And(c >= 65, c <= 90)),
             'isAscii': test(lambda c: c < 128),
             'isControl': test(lambda c: z3.Or(c <= 31, z3.And(c >= 127, c <= 159)))}
    if tables:
        for name in TABLE_TESTS:
            known[name] = test(lambda c, ranges=unicode_tables()['predicates'][name]: within(c, ranges))

        def category(value):
            if value.kind != 'Char':
                raise Unsupported('generalCategory of a value that is not a character')
            return Category(value.term)
        known['generalCategory'] = Function(1, category)
    return known


def categories():
    """Constructors of Data.Char.GeneralCategory, in declaration order."""
    return enumeration('GeneralCategory', unicode_tables()['classOrder'])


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
    if left.kind == right.kind and (left.kind.startswith('data ') or left.kind in ('Text', 'Char')):
        return identical(left, right)
    if left.kind == 'Nothing' and right.kind.startswith('Maybe '):
        return z3.Not(right.term[0])
    if right.kind == 'Nothing' and left.kind.startswith('Maybe '):
        return z3.Not(left.term[0])
    if left.kind == right.kind and left.kind.startswith('Maybe '):
        return z3.And(left.term[0] == right.term[0], z3.Implies(left.term[0], left.term[1] == right.term[1]))
    return None


def same(left, right):
    """Equality of two members of a written-out set: constructors, texts, or tuples of them."""
    import z3
    if left.kind != right.kind:
        raise Unsupported('Members of different types')
    if left.parts is not None:
        return z3.And(*[same(one, other) for one, other in zip(left.parts, right.parts)])
    if left.kind.startswith('data ') or left.kind == 'Text':
        return identical(left, right)
    raise Unsupported('Only constructors, texts and tuples of them can be members of a set')


def lower(text, environment):
    """Lower one expression. environment maps names to Value or Function."""
    import z3
    scope = {**builtins(), **environment}
    numeric = scope['__numeric__']

    def test(node):
        """The character test an argument names or writes as a lambda: code point term -> Boolean term."""
        if node[0] == 'name' and isinstance(scope.get(node[1]), Function) and scope[node[1]].arity == 1:
            def named(character):
                result = scope[node[1]].apply(Value(character, 'Char'))
                if result.kind != 'Bool':
                    raise Unsupported('A character test must give a Boolean: ' + node[1])
                return result.term
            return named
        if node[0] != 'lambda':
            raise Unsupported('Unknown character test: ' + (node[1] if node[0] == 'name' else 'not a name or a lambda'))

        def written_out(character):
            hidden = scope.get(node[1])
            if node[1] in KEYWORDS or isinstance(hidden, (Function, TextFunction)):
                raise Unsupported('Lambda parameter hides a function: ' + node[1])
            scope[node[1]] = Value(character, 'Char')
            try:
                result = visit(node[2])
            finally:
                if hidden is None:
                    del scope[node[1]]
                else:
                    scope[node[1]] = hidden
            if result.kind != 'Bool':
                raise Unsupported('A character test must give a Boolean')
            return result.term
        return written_out

    def visit(node):
        tag = node[0]
        if tag == 'int':
            return Value(z3.IntVal(node[1]), 'literal')
        if tag == 'name':
            value = scope.get(node[1])
            if not isinstance(value, Value):
                raise Unsupported('Unknown or unapplied name: ' + node[1])
            return value
        if tag == 'bound' and node[1][0] == 'str' and node[2] == 'String':
            return Value(node[1][1], 'String')
        if tag == 'bound':
            limits = {('name', 'maxBound'): 2**(BITS - 1) - 1, ('name', 'minBound'): -2**(BITS - 1)}
            if node[1] not in limits or node[2] not in FIXED:
                raise Unsupported('Only maxBound and minBound of Int or Int64 may be annotated')
            return Value(z3.IntVal(limits[node[1]]), node[2])
        if tag == 'str':
            return text_literal(node[1])
        if tag == 'let':
            if node[1] in scope or node[1] in KEYWORDS:
                raise Unsupported('let reuses a visible name: ' + node[1])
            scope[node[1]] = visit(node[2])
            try:
                return visit(node[3])
            finally:
                del scope[node[1]]
        if tag == 'lambda':
            raise Unsupported('A function is accepted only as the test of a text function')
        if tag == 'app' and isinstance(scope.get(node[1]), TextFunction):
            return scope[node[1]].apply(scope['__texts__'], node[2], visit, test)
        if tag == 'chr':
            return Value(z3.IntVal(node[1]), 'Char')
        if tag == 'within':
            # Membership of a character in a string literal: one of its characters.
            element, collection = visit(node[1]), visit(node[2])
            if element.kind != 'Char' or collection.kind != 'String':
                raise Unsupported('elem needs a written-out list, or a character and a String literal')
            return Value(z3.Or(*[element.term == ord(character) for character in collection.term]), 'Bool')
        if tag == 'negated':
            return Value(z3.Not(visit(node[1]).term), 'Bool')
        if tag == 'tuple':
            parts = [visit(part) for part in node[1]]
            if any(part.kind in ('literal', 'Nothing') or part.inferred or part.kind.startswith('Set ') for part in parts):
                raise Unsupported('Tuple component without a declared type')
            return Value(tuple(part.term for part in parts), 'tuple (' + ', '.join(part.kind for part in parts) + ')',
                         parts=parts)
        if tag == 'list':
            raise Unsupported('A list is accepted only after elem or Set.fromList')
        if tag == 'app' and node[1] == 'Set.fromList':
            # A set written out in full; membership is then the disjunction of the equalities.
            if 'Set.fromList' in scope or len(node[2]) != 1 or node[2][0][0] != 'list':
                raise Unsupported('Set.fromList is accepted only with a written-out list')
            items = [visit(item) for item in node[2][0][1]]
            if len({item.kind for item in items}) != 1:
                raise Unsupported('Set.fromList needs a non-empty list of one type')
            same(items[0], items[0])
            return Value(items, 'Set ' + items[0].kind)
        if tag == 'member':
            element, collection = visit(node[1]), visit(node[2])
            if collection.kind != 'Set ' + element.kind:
                raise Unsupported('Set.member needs an element of the type of the set')
            return Value(z3.Or(*[same(element, item) for item in collection.term]), 'Bool')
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
            if isinstance(accepted.term, Slice) or isinstance(rejected.term, Slice):
                raise Unsupported('A choice between texts read as characters is not supported')
            if accepted.kind == rejected.kind and (accepted.kind.startswith('data ') or accepted.kind == 'Text'):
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
        compare = {'<': lambda a, b: a < b, '<=': lambda a, b: a <= b, '>': lambda a, b: a > b,
                   '>=': lambda a, b: a >= b}
        if left.kind == right.kind == 'Char' and operator in compare:
            return Value(compare[operator](left.term, right.term), 'Bool')  # characters are ordered by code point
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


SYMBOLS = '!#$%&*+./<=>?@\\^|~:'
CHARACTER = re.compile(r"'(?:\\.[^'\n]*|[^\\'\n])'")


def strip_comments(text):
    """The source with its comments blanked, columns and lines kept.

    Line comments, nested block comments and pragmas are removed; string and
    character literals are copied, so a comment marker inside one is not a
    comment. A run of dashes beside an operator character is an operator, as in
    Haskell. A string that does not close on its line is refused.
    """
    out, index, depth = [], 0, 0
    while index < len(text):
        character = text[index]
        if depth:
            if text.startswith('{-', index):
                depth, index = depth + 1, index + 2
                out.append('  ')
            elif text.startswith('-}', index):
                depth, index = depth - 1, index + 2
                out.append('  ')
            else:
                out.append('\n' if character == '\n' else ' ')
                index += 1
        elif text.startswith('{-', index):
            depth, index = 1, index + 2
            out.append('  ')
        elif character == '"':
            end = index + 1
            while end < len(text) and text[end] != '"':
                if text[end] == '\n':
                    raise Unsupported('String literal that does not close on its line')
                end += 2 if text[end] == '\\' else 1
            if end >= len(text):
                raise Unsupported('Unclosed string literal')
            out.append(text[index:end + 1])
            index = end + 1
        elif character == "'":
            before = text[index - 1] if index else ' '
            literal = CHARACTER.match(text, index)
            if literal and not (before.isalnum() or before in "_'"):
                out.append(literal.group())
                index = literal.end()
            else:
                out.append(character)
                index += 1
        elif text.startswith('--', index):
            end = index
            while end < len(text) and text[end] == '-':
                end += 1
            before = text[index - 1] if index else ' '
            after = text[end] if end < len(text) else '\n'
            if before in SYMBOLS or after in SYMBOLS:
                out.append(text[index:end])
                index = end
            else:
                while index < len(text) and text[index] != '\n':
                    index += 1
        else:
            out.append(character)
            index += 1
    if depth:
        raise Unsupported('Unclosed block comment')
    return '\n'.join(line.rstrip() for line in ''.join(out).split('\n'))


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
    found = re.findall(r'(?m)^(?:data|newtype|type) ' + re.escape(name) + r'\b([^\n]*(?:\n(?:[ \t]+[^\n]*)?)*)', text)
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


def ordered(source, name):
    """Require `data name` to derive Ord in its declaration.

    Data.Set finds a member with `compare`. Membership of a written-out set is read as
    equality with one of its members, which holds for the derived ordering; a hand-written
    Ord instance could make unequal constructors compare equal. Deriving Ord in the
    declaration rules such an instance out, as it does for Eq.
    """
    constructors(source, name)
    found = re.search(r'(?m)^data ' + re.escape(name) + r'\b[^\n]*(?:\n(?:[ \t]+[^\n]*)?)*', strip_comments(source))
    derived = re.search(r'deriving \(([A-Za-z, ]*)\)\s*$', found.group(0))
    if 'Ord' not in [each.strip() for each in derived.group(1).split(',')]:
        raise Unsupported('Expected ' + name + ' to derive Ord in its declaration, as a member of a set')


def enumeration(name, names):
    """Values of the constructors of a data type, numbered in declaration order.

    A variable of the type is an integer the caller keeps between 0 and len(names) - 1.
    """
    import z3
    return {constructor: Value(z3.IntVal(index), data(name)) for index, constructor in enumerate(names)}


def layout(lines, name):
    """Items of an indented block: a line at the first line's indentation starts one, deeper lines continue it."""
    base = len(lines[0]) - len(lines[0].lstrip())
    items = []
    for line in lines:
        indent = len(line) - len(line.lstrip())
        if indent == base:
            items.append(line.strip())
        elif indent > base:
            items[-1] += ' ' + line.strip()
        else:
            raise Unsupported('Unexpected indentation in ' + name)
    return [' '.join(item.split()) for item in items]


def structured(source, name):
    """[(patterns, body, case, bindings)] of every clause of the top-level function `name`, in source order.

    The clauses must follow one another directly after the type signature. Each
    body is `= expression` or guards, joined to one line. A clause may end in one
    `case scrutinee of` with its alternatives on the following lines: the body
    then holds CASE in its place and `case` is (scrutinee, [alternative]). A
    clause may close with `where` alone on a line followed by `name = expression`
    bindings: `bindings` is [(name, expression)]. A binding `name parameter = expression`
    is a test of one character and gives (name, expression, parameter).
    """
    text = strip_comments(source)
    if CASE in text:
        raise Unsupported('Reserved name in the source')
    blocks = re.split(r'\n(?=\S)', text)
    signature = re.compile(re.escape(name) + r'\s*(?:\n\s*)?::')
    own = [index for index, block in enumerate(blocks) if re.match(re.escape(name) + r'\b', block)]
    signed = [index for index in own if signature.match(blocks[index])]
    defined = [index for index in own if index not in signed]
    if len(signed) != 1 or not defined or defined != list(range(signed[0] + 1, signed[0] + 1 + len(defined))):
        raise Unsupported('Expected one signature directly followed by the clauses of ' + name)
    rows = []
    for index in defined:
        lines = [line for line in blocks[index].split('\n') if line.strip()]
        if any('\t' in line for line in lines):
            raise Unsupported('Tab in the definition of ' + name)
        bindings, case = [], None
        marks = [number for number, line in enumerate(lines) if re.match(r'\s+where\b', line)]
        if marks:
            if lines[marks[0]].strip() != 'where' or marks[0] + 1 == len(lines):
                raise Unsupported('Unsupported where in ' + name)
            for item in layout(lines[marks[0] + 1:], name):
                found = re.fullmatch(r"([a-z_][A-Za-z0-9_']*)((?: [a-z_][A-Za-z0-9_']*)?) = (.+)", item)
                if not found:
                    raise Unsupported('Unsupported where binding in ' + name)
                # (name, expression), or (name, expression, parameter) for a function of one character.
                bindings.append((found.group(1), found.group(3)) + ((found.group(2).strip(),) if found.group(2) else ()))
            lines = lines[:marks[0]]
        heads = [number for number, line in enumerate(lines) if re.search(r'\bcase\b', line)]
        if heads:
            found = re.fullmatch(r'(.*)\bcase (.+) of', lines[heads[0]])
            if len(heads) != 1 or not found or re.search(r'\bcase\b', found.group(1) + found.group(2)) \
                    or heads[0] + 1 == len(lines):
                raise Unsupported('Unsupported case expression in ' + name)
            case = (found.group(2).strip(), layout(lines[heads[0] + 1:], name))
            lines = lines[:heads[0]] + [found.group(1) + CASE]
        rest = ' '.join(' '.join(lines).split())[len(name):]
        cuts = [position for position in (rest.find(' = '), rest.find(' | ')) if position >= 0]
        if not cuts:
            raise Unsupported('Clause without a body in ' + name)
        rows.append((rest[:min(cuts)].strip(), rest[min(cuts) + 1:], case, bindings))
    return rows


def clauses(source, name):
    """[(patterns, body)] of every clause of `name`; a case expression or a where block is refused."""
    rows = structured(source, name)
    if any(case is not None or bindings for _, _, case, bindings in rows):
        raise Unsupported('case and where need the function reader: ' + name)
    return [(patterns, body) for patterns, body, _, _ in rows]


PATTERN = re.compile(r"\s*(?:\(Just ([a-z_][A-Za-z0-9_']*)\)|\"([^\"\\\n]*)\"|([A-Za-z_][A-Za-z0-9_']*))")


def match(patterns, arguments, environment):
    """(condition, bindings) of one clause's patterns against the argument Values.

    A pattern is `_`, a variable, a constructor named in the environment,
    `True`, `False`, a string literal, `Nothing` or `(Just variable)`.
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

    for (inside, literal, plain), argument in zip(found, arguments):
        if literal is not None:
            if argument.kind != 'Text':
                raise Unsupported('String pattern against another type: ' + patterns)
            conditions.append(identical(argument, text_literal(literal)))
        elif plain in ('True', 'False'):
            if argument.kind != 'Bool':
                raise Unsupported('Boolean pattern against another type: ' + patterns)
            conditions.append(argument.term if plain == 'True' else z3.Not(argument.term))
        elif inside is not None or plain == 'Nothing':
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
            conditions.append(identical(argument, constructor))
        else:
            bind(plain, argument)
    return z3.And(*conditions) if conditions else z3.BoolVal(True), bindings


def case_patterns(pattern, count, tupled):
    """Patterns of one case alternative in the form `match` reads."""
    if tupled and pattern == '_':
        return ' '.join('_' * count)
    if tupled:
        if not (pattern.startswith('(') and pattern.endswith(')')):
            raise Unsupported('Expected a tuple pattern: ' + pattern)
        parts = [part.strip() for part in pattern[1:-1].split(',')]
    else:
        parts = [pattern]
    found = []
    for part in parts:
        inside = re.fullmatch(r"Just ([a-z_][A-Za-z0-9_']*)|\(Just ([a-z_][A-Za-z0-9_']*)\)", part)
        if inside:
            found.append('(Just ' + (inside.group(1) or inside.group(2)) + ')')
        elif re.fullmatch(r"[A-Za-z_][A-Za-z0-9_']*|\"[^\"\\\n,()]*\"", part):
            found.append(part)
        else:
            raise Unsupported('Unsupported pattern: ' + pattern)
    return ' '.join(found)


def alternatives(case, scope, kind, domain, name):
    """Value of a case expression: the first alternative whose pattern and guard hold decides."""
    import z3
    scrutinee, items = case
    subject = lower(scrutinee, scope)
    arguments = subject.parts if subject.parts is not None else [subject]
    rows = []
    for item in items:
        if ' -> ' not in item:
            raise Unsupported('Unsupported case alternative in ' + name)
        if ' | ' in item.split(' -> ')[0]:
            pattern, _, guarded = item.partition(' | ')
            pairs = []
            for alternative in guarded.split(' | '):
                if alternative.count(' -> ') != 1:
                    raise Unsupported('Unsupported guard in a case alternative of ' + name)
                pairs.append(tuple(part.strip() for part in alternative.split(' -> ')))
        else:
            pattern, result = item.split(' -> ', 1)
            pairs = [(None, result.strip())]
        condition, bound = match(case_patterns(pattern.strip(), len(arguments), subject.parts is not None),
                                 arguments, scope)
        inner = {**scope, **bound}
        for guard, result in pairs:
            accepted = Value(z3.BoolVal(True), 'Bool') if guard is None else lower(guard, inner)
            if accepted.kind != 'Bool':
                raise Unsupported('Non-Boolean guard in ' + name)
            rows.append((z3.And(condition, accepted.term), lower(result, inner)))
    return decide(rows, kind, domain, name)


def decide(rows, kind, domain, name):
    """Value chosen by the first row whose condition holds; within `domain` the rows must cover every case."""
    import z3
    maybe = kind.startswith('Maybe ')
    terms = []
    for _, value in rows:
        if value.kind == 'literal' and kind in ('Int', 'Int64', 'Integer'):
            if kind in FIXED and not -2**(BITS - 1) <= value.term.as_long() < 2**(BITS - 1):
                raise Unsupported('Literal result outside the 64-bit range in ' + name)
            terms.append(value.term)
        elif maybe and value.kind == 'Nothing':
            terms.append((z3.BoolVal(False), z3.StringVal('') if kind == 'Maybe Text' else z3.IntVal(0)))
        elif value.kind != kind or value.inferred:
            raise Unsupported('Unexpected result type in ' + name)
        else:
            terms.append(value.term)
    solver = z3.Solver()
    solver.set(timeout=30_000)
    solver.add(domain, z3.Not(z3.Or(*[condition for condition, _ in rows])))
    if solver.check() != z3.unsat:
        raise Unsupported('Clauses of ' + name + ' do not cover every case')
    if kind.startswith(('Set ', 'tuple ')):
        if len(rows) != 1:
            raise Unsupported('A set or a tuple must have one unconditional definition: ' + name)
        return rows[0][1]

    def choose(condition, accepted, rejected):
        if maybe:
            return tuple(z3.If(condition, one, other) for one, other in zip(accepted, rejected))
        return z3.If(condition, accepted, rejected)
    term = terms[-1]
    for (condition, _), result in reversed(list(zip(rows, terms))[:-1]):
        term = choose(condition, result, term)
    return Value(term, kind)


def function(source, name, arguments, environment, kind, domain):
    """Value of `name` applied to the argument Values: the first matching clause decides.

    `kind` is the result type of the signature, which the caller checks. `domain`
    constrains the variables behind the arguments; within it the clauses and
    their guards must cover every case, or the definition is refused, because
    Haskell would fail at run time there. A where binding may not reuse a name
    that is already visible, and a case expression must itself cover every case
    of its clause.
    """
    import z3
    reserved = builtins()
    rows = []
    for patterns, body, case, bindings in structured(source, name):
        condition, bound = match(patterns, arguments, environment)
        scope = {**environment, **bound}
        for local, expression, *parameter in bindings:
            if local in scope or local in reserved or local in KEYWORDS:
                raise Unsupported('where binding reuses a visible name in ' + name)
            if parameter:
                if parameter[0] in scope or parameter[0] in reserved or parameter[0] in KEYWORDS:
                    raise Unsupported('where binding reuses a visible name in ' + name)

                def local_test(value, expression=expression, parameter=parameter[0], scope=scope):
                    if value.kind != 'Char':
                        raise Unsupported('A local function is read only as a test of one character')
                    return lower(expression, {**scope, parameter: value})
                scope[local] = Function(1, local_test)
            else:
                scope[local] = lower(expression, scope)
        if case is not None:
            if not body.startswith('= '):
                raise Unsupported('case under guards is not supported in ' + name)
            scope[CASE] = alternatives(case, scope, kind if body == '= ' + CASE else 'Bool',
                                       z3.And(domain, condition), name)
        # An unguarded clause is unconditional: `otherwise` is not looked up, a pattern may bind that name.
        for guard, result in ([(None, body[2:])] if body.startswith('= ') else guards(body)):
            accepted = Value(z3.BoolVal(True), 'Bool') if guard is None else lower(guard, scope)
            if accepted.kind != 'Bool':
                raise Unsupported('Non-Boolean guard in ' + name)
            rows.append((z3.And(condition, accepted.term), lower(result, scope)))
    return decide(rows, kind, domain, name)
