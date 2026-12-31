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
import functools
import re

BITS = 64
KEYWORDS = {'if', 'then', 'else', 'let', 'in', 'case', 'of', 'where', 'do'}
FIXED = ('Int', 'Int64')
TOKEN = re.compile(r"\s*(?:(\d+)|(Set\.fromList|BL\.fromStrict|TE\.encodeUtf8|T\.[a-z][A-Za-z0-9_']*|[A-Za-z_][A-Za-z0-9_']*)"
                   r"|(`div`|`elem`|`notElem`|`Set\.member`|`T\.[a-z][A-Za-z0-9_']*`)"
                   r'|"((?:[^"\\\n]|\\[\\\'"nrt])*)"|(\'(?:[^\'\\\n]|\\[\\\'"nrt0]|\\x[0-9a-fA-F]{1,6})\')|(::|->|<\$>|>>=|<>|<=|>=|==|/=|&&|\|\||\$(?=\s)|(?<=\s)\.(?=\s)|[-+*<>()\[\]{},\\=]))')
COMPARISONS = ('<', '<=', '>', '>=', '==', '/=', 'elem', 'notElem', 'Set.member')
ESCAPES = {'\\': 92, "'": 39, '"': 34, 'n': 10, 'r': 13, 't': 9, '0': 0}
CASE = '__case__'  # stands for the case expression that ends a clause
SECTION = '__section__'  # the character a section such as (== '-') is applied to
COMPOSED = '__composed_%d__'  # the value a composition `f . g` is applied to
COUNTER = iter(range(1, 1 << 62))


class Unsupported(ValueError):
    pass


def taken(name):
    """True for a name a binding may not use: a keyword, or a name the parser reads as an error of Servant."""
    return name in KEYWORDS or re.fullmatch(r'err[1-5][0-9][0-9]|errBody', name) is not None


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


def part_of(run, text):
    """The run is consecutive characters of the text, in their places; an empty run is a part of every text.

    A contract that describes a result by where it starts and how long it is states this too:
    the two numbers say nothing of a text that was built or chosen apart from the input.
    """
    import z3
    position = z3.Int('part_position')
    before = run.offset - text.offset
    return z3.Or(run.length == 0, z3.And(
        before >= 0, before + run.length <= text.length,
        z3.ForAll([position], z3.Implies(z3.And(position >= 0, position < run.length),
                                         run.at(position) == text.at(before + position)))))


def identical(left, right):
    """Equality of two values of one constructor type or of two texts or characters."""
    import z3
    for one, other in ((left, right), (right, left)):
        if isinstance(one, Category) and not isinstance(other, Category) and z3.is_int_value(other.term):
            tables = unicode_tables()
            return within(one.character, tables['classes'][tables['classOrder'][other.term.as_long()]])
    if isinstance(left.term, (Slice, Converted)) or isinstance(right.term, (Slice, Converted)):
        return same_text(left, right)
    return left.term == right.term


class Slice:
    """A text as a run of characters: `length` code points of `base`, from position `offset`.

    `base` is a function from positions to code points. A text that is a parameter starts at
    position 0 of its own function; a text cut out of another one (T.strip, T.take, ...)
    is another run of the same function, so nothing is copied and nothing is assumed about
    the characters outside the run. A text built from others (a literal, `<>`, a choice
    between unrelated texts) has a base that is computed from theirs position by position;
    it also keeps what it was built from (`written`, `pieces`, `choice`) for whoever
    describes it.
    """
    def __init__(self, base, offset, length):
        self.base, self.offset, self.length = base, offset, length

    def at(self, position):
        return self.base(self.offset + position)

    def shares(self, other):
        """Both are runs of one declared function, so that a run of it is given by two numbers."""
        import z3
        return isinstance(self.base, z3.FuncDeclRef) and isinstance(other.base, z3.FuncDeclRef) and self.base.eq(other.base)


class Converted:
    """T.toLower, T.toUpper or T.toCaseFold of a run of characters.

    The text package converts a text character by character: each character of `source`
    becomes one, two or three characters, whatever stands beside it. So the converted text
    is not a run of the same characters, and its positions are not those of the source.
    Everything said about it is said through the source: a test of all or of some of its
    characters is a test of what each source character becomes; it equals a literal when
    the source is one of the spellings that convert to the literal.
    """
    def __init__(self, source, mapping):
        self.source, self.mapping = source, mapping


_CASES = {}
CONVERSIONS = ('toLower', 'toUpper', 'toCaseFold')
SPELLINGS = 256


def case_table(mapping):
    """{code point: the code points it becomes} for the characters `mapping` changes.

    Generated by scripts/lib/case-tables.hs from one version of the text package.
    """
    if not _CASES:
        import json
        from pathlib import Path
        tables = json.loads((Path(__file__).resolve().parent/'case_tables.json').read_text())
        for name in CONVERSIONS:
            rows = {code: tuple(result) for code, result in tables[name]}
            if len(rows) != len(tables[name]) or any(not 1 <= len(result) <= 3 or result == (code,) for code, result in rows.items()):
                raise Unsupported('The case table is not one changed result of one to three characters per character')
            _CASES[name] = rows
        _CASES['versions'] = {key: tables[key] for key in ('compiler', 'text', 'resolver')}
    return _CASES[mapping]


def case_versions():
    case_table(CONVERSIONS[0])
    return _CASES['versions']


def case_runs(mapping):
    """The changed characters of `mapping` as disjoint runs in order: (low, high, step, results).

    A run of more than one character holds characters that each become one character at the
    same distance, every code point (step 1) or every second one (step 2, the others between
    them unchanged); `results` is then that distance. A single character carries its results.
    """
    table = case_table(mapping)
    runs = []
    for code in sorted(table):
        result = table[code]
        distance = result[0] - code if len(result) == 1 else None
        last = runs[-1] if runs else None
        if distance is not None and last and last[3] == distance and code - last[1] == last[2] and last[1] > last[0]:
            last[1] = code
        elif (distance is not None and last and last[3] == distance and last[0] == last[1]
              and code - last[1] in (1, 2) and not isinstance(last[3], tuple)):
            last[1], last[2] = code, code - last[1]
        else:
            runs.append([code, code, 1, distance if distance is not None else result])
    # A step-2 run must not hold another changed character between its members.
    checked = []
    for low, high, step, results in runs:
        if step == 2 and any(code in table for code in range(low + 1, high, 2)):
            checked += [[code, code, 1, results] for code in range(low, high + 1, 2)]
        else:
            checked.append([low, high, step, results])
    checked.sort()
    if any(one[1] >= other[0] for one, other in zip(checked, checked[1:])):
        raise Unsupported('The case table does not split into disjoint runs')
    return checked


def converted_characters(mapping, character):
    """(width, [first, second, third]) of what `mapping` makes of the character term.

    The second and third are read only where the width says there are that many. The terms
    are search trees over the runs of changed characters, so that a solver splits on a
    character a logarithmic number of times.
    """
    import z3
    zero = z3.IntVal(0)

    def leaf(run):
        low, high, step, results = run
        if isinstance(results, tuple):
            return (z3.IntVal(len(results)), *[z3.IntVal(output) for output in results], *[zero] * (3 - len(results)))
        moved = character + results
        if step == 2:
            moved = z3.If((character - low) % 2 == 0, moved, character)
        return (z3.IntVal(1), moved, zero, zero)

    def tree(runs):
        if not runs:
            return (z3.IntVal(1), character, zero, zero)
        middle = len(runs) // 2
        low, high = runs[middle][0], runs[middle][1]
        below, here, above = tree(runs[:middle]), leaf(runs[middle]), tree(runs[middle + 1:])
        return tuple(z3.If(character < low, under, z3.If(character <= high, at, over))
                     for under, at, over in zip(below, here, above))
    width, *outputs = tree(case_runs(mapping))
    return width, outputs


def convert_written(mapping, characters):
    table = case_table(mapping)
    return ''.join(chr(output) for character in characters for output in table.get(ord(character), (ord(character),)))


def spellings(mapping, characters, open_start=False, open_end=False):
    """Every way to write a source whose conversion is the literal: lists of sets of code points.

    One source character per set. With `open_end` the conversion only has to start with the
    literal, so the last source character may become more than the literal's end; with
    `open_start` it only has to end with it.
    """
    table = case_table(mapping)
    wanted = [ord(character) for character in characters]
    sources = {}
    for code, result in table.items():
        sources.setdefault(result, set()).add(code)
    for code in set(wanted):
        if code not in table:
            sources.setdefault((code,), set()).add(code)
    longer = [result for result in sources if len(result) > 1]
    found = []

    def extend(position, chosen):
        if len(found) > SPELLINGS:
            raise Unsupported('Too many spellings convert to the literal')
        if position == len(wanted):
            found.append(chosen)
            return
        for result, codes in sources.items():
            if tuple(wanted[position:position + len(result)]) == result:
                extend(position + len(result), chosen + [codes])
        if open_end:
            rest = tuple(wanted[position:])
            codes = set().union(*[sources[result] for result in longer if len(result) > len(rest) and result[:len(rest)] == rest] or [set()])
            if codes:
                found.append(chosen + [codes])
    extend(0, [])
    if open_start:
        for cut in range(1, min(3, len(wanted) + 1)):
            head = tuple(wanted[:cut])
            codes = set().union(*[sources[result] for result in longer if len(result) > cut and result[-cut:] == head] or [set()])
            if codes:
                extend(cut, [codes])
    return [[sorted(codes) for codes in spelling] for spelling in found]


def converts_to(text, literal, open_start=False, open_end=False):
    """The converted text equals the literal, or starts (`open_end`) or ends (`open_start`) with it."""
    import z3
    source, cases = text.source, []
    for spelling in spellings(text.mapping, written(literal), open_start, open_end):
        size = len(spelling)
        first = source.length - size if open_start else z3.IntVal(0)
        fits = source.length >= size if (open_start or open_end) else source.length == size
        cases.append(z3.And(fits, *[z3.Or(*[source.at(first + index) == code for code in codes])
                                    for index, codes in enumerate(spelling)]))
    return z3.Or(*cases) if cases else z3.BoolVal(False)


def spans(codes):
    """The sorted code points as closed ranges."""
    found = []
    for code in codes:
        if found and found[-1][1] == code - 1:
            found[-1][1] = code
        else:
            found.append([code, code])
    return found


def changed_by(mapping):
    """The characters `mapping` changes, as closed ranges."""
    return spans(sorted(case_table(mapping)))


def converted_test(mapping, holds, every):
    """`holds` of every (or of some) character that a source character becomes.

    When the test depends on the character alone, the changed characters that pass are
    worked out from the table here, and the solver is given two lists of ranges: the
    changed characters, and those among them that pass. An unchanged character passes
    when the test holds of it.
    """
    import z3
    table, probe = case_table(mapping), z3.Int('probe_character')
    body, passing = holds(probe), []
    for code, result in table.items():
        verdicts = [z3.simplify(z3.substitute(body, (probe, z3.IntVal(output)))) for output in result]
        if not all(z3.is_true(verdict) or z3.is_false(verdict) for verdict in verdicts):
            passing = None
            break
        if (all if every else any)(z3.is_true(verdict) for verdict in verdicts):
            passing.append(code)
    if passing is not None:
        changed, passed = spans(sorted(table)), spans(sorted(passing))
        return lambda character: z3.Or(within(character, passed),
                                       z3.And(z3.Not(within(character, changed)), holds(character)))

    def of_source(character):
        width, outputs = converted_characters(mapping, character)
        parts = [holds(outputs[0]), *[z3.Implies(width > index, holds(outputs[index])) if every
                                       else z3.And(width > index, holds(outputs[index])) for index in (1, 2)]]
        return z3.And(*parts) if every else z3.Or(*parts)
    return of_source


def keeps_test(mapping, ranges):
    """The table shows that a character passes the range test exactly when everything it becomes does,
    and that no character becomes several of which one passes."""
    inside = lambda code: any(low <= code <= high for low, high in ranges)
    return all((len(result) == 1 and inside(code) == inside(result[0])) or
               (len(result) > 1 and not inside(code) and not any(inside(output) for output in result))
               for code, result in case_table(mapping).items())


def run_of(term):
    """The text term as a run of characters; a literal becomes the run of its characters."""
    import z3
    if isinstance(term, Slice):
        return term
    if z3.is_app_of(term, z3.Z3_OP_ITE) and z3.is_string(term):
        # A choice between literals made earlier, now beside a text read as characters.
        condition, accepted, rejected = term.children()
        return either(condition, run_of(accepted), run_of(rejected))
    if not z3.is_string_value(term):
        raise Unsupported('A text that is not read as characters beside one that is')
    characters = [ord(character) for character in
                  re.sub(r'\\u\{([0-9a-fA-F]+)\}', lambda found: chr(int(found.group(1), 16)), term.as_string())]

    def base(position):
        result = z3.IntVal(0)
        for index in reversed(range(len(characters))):
            result = z3.If(position == index, z3.IntVal(characters[index]), result)
        return result
    literal = Slice(base, z3.IntVal(0), z3.IntVal(len(characters)))
    literal.written = ''.join(map(chr, characters))
    return literal


def joined(left, right):
    """`left <> right` of two texts."""
    import z3
    if left.kind != 'Text' or right.kind != 'Text':
        raise Unsupported('<> is read only between texts')
    if written(left) is not None and written(right) is not None:
        return text_literal(written(left) + written(right))
    if not isinstance(left.term, Slice) and not isinstance(right.term, Slice):
        raise Unsupported('<> needs a text read as characters')
    one, other = run_of(left.term), run_of(right.term)
    whole = Slice(lambda position: z3.If(position < one.length, one.at(position), other.at(position - one.length)),
                  z3.IntVal(0), one.length + other.length)
    whole.pieces = [*getattr(one, 'pieces', [one]), *getattr(other, 'pieces', [other])]
    return Value(whole, 'Text')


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
        # The bound variable is a position of the underlying function, not of the run, so
        # that every statement about the characters reads the function at the variable itself.
        position = self.position()
        first = text.offset if first is None else text.offset + first
        last = text.offset + (text.length if last is None else last)
        self.bound += 1
        try:
            body = holds(text.base(position))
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
    holds; `space` is that test, or None when the tables are not the compiler's, and then
    those three and the case conversions (T.toLower, T.toUpper, T.toCaseFold: see Converted)
    are not available. T.take, T.drop, T.takeEnd and T.dropEnd treat a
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

    def text_of(visit, node):
        value = visit(node)
        return value.term if value.kind == 'Text' and isinstance(value.term, Converted) else None

    def one(build, converted=None):
        def apply(texts, nodes, visit, test):
            changed = text_of(visit, nodes[0]) if converted else None
            return converted(texts, changed) if changed is not None else build(texts, run(visit, nodes[0]))
        return TextFunction(1, apply)

    def tested(build, converted=None):
        def apply(texts, nodes, visit, test):
            changed = text_of(visit, nodes[1]) if converted else None
            if changed is not None:
                return converted(texts, test(nodes[0]), changed)
            return build(texts, test(nodes[0]), run(visit, nodes[1]))
        return TextFunction(2, apply)

    def becomes(holds, text, every):
        return converted_test(text.mapping, holds, every)

    def converted_length(texts, text):
        # The number of characters before each source position, counted in the converted text.
        if texts.bound:
            raise Unsupported('A text is measured inside a function over characters')
        texts.count += 1
        before, position, source = z3.Function('converted_%d' % texts.count, z3.IntSort(), z3.IntSort()), texts.position(), text.source
        texts.constraints += [before(0) == 0, z3.ForAll([position], z3.Implies(
            z3.And(position >= 0, position < source.length),
            z3.And(before(position + 1) == before(position) + converted_characters(text.mapping, source.at(position))[0],
                   before(position + 1) >= position + 1, before(position + 1) <= 3 * (position + 1))))]
        return Value(before(source.length), 'Int')

    def convert(mapping):
        def apply(texts, nodes, visit, test):
            value = visit(nodes[0])
            if value.kind != 'Text':
                raise Unsupported('A function of Data.Text needs a text')
            if written(value) is not None:
                return text_literal(convert_written(mapping, written(value)))
            if not isinstance(value.term, Slice):
                raise Unsupported('A case conversion needs a text read as characters that is not itself converted')
            return Value(Converted(value.term, mapping), 'Text')
        return TextFunction(1, apply)

    def stripped(build):
        """T.strip and its halves; on a converted text when the table shows that white space stays white space."""
        def changed(texts, text):
            if not keeps_test(text.mapping, unicode_tables()['predicates']['isSpace']):
                raise Unsupported('White space is not kept by the conversion')
            return Value(Converted(build(texts, text.source).term, text.mapping), 'Text')
        return one(build, changed)

    def counted(build):
        def apply(texts, nodes, visit, test):
            text = run(visit, nodes[1])
            return build(text, count(visit, nodes[0], text))
        return TextFunction(2, apply)

    def affix(position, converted=None):
        def apply(texts, nodes, visit, test):
            needle = visit(nodes[0])
            if written(needle) is None:
                raise Unsupported('The text looked for must be a string literal')
            changed = text_of(visit, nodes[1]) if converted else None
            if changed is not None:
                return Value(converted(changed, needle), 'Bool')
            return Value(position(texts, run(visit, nodes[1]), needle), 'Bool')
        return TextFunction(2, apply)

    def around(texts, holds, text):
        before = texts.leading(text, holds)
        rest = Slice(text.base, text.offset + before, text.length - before)
        return cut(text, before, rest.length - texts.trailing(rest, holds))

    def pack(texts, arguments, visit, test):
        # T.pack of a String that is known when the definition is read: a literal.
        string = visit(arguments[0])
        if string.kind != 'String':
            raise Unsupported('T.pack is read only of a String literal or of the digits of a constant')
        return text_literal(string.term)

    known = {
        'T.pack': TextFunction(1, pack),
        'T.null': one(lambda texts, text: Value(text.length == 0, 'Bool'),
                      lambda texts, text: Value(text.source.length == 0, 'Bool')),
        'T.length': one(lambda texts, text: Value(text.length, 'Int'), converted_length),
        'T.all': tested(lambda texts, holds, text: Value(texts.every(text, holds), 'Bool'),
                        lambda texts, holds, text: Value(texts.every(text.source, becomes(holds, text, True)), 'Bool')),
        'T.any': tested(lambda texts, holds, text: Value(texts.some(text, holds), 'Bool'),
                        lambda texts, holds, text: Value(texts.some(text.source, becomes(holds, text, False)), 'Bool')),
        'T.isPrefixOf': affix(lambda texts, text, needle: starts(text, needle),
                              lambda text, needle: converts_to(text, needle, open_end=True)),
        'T.isSuffixOf': affix(lambda texts, text, needle: ends(text, needle),
                              lambda text, needle: converts_to(text, needle, open_start=True)),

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
            'T.toLower': convert('toLower'), 'T.toUpper': convert('toUpper'), 'T.toCaseFold': convert('toCaseFold'),
            'T.strip': stripped(lambda texts, text: around(texts, space, text)),
            'T.stripStart': stripped(lambda texts, text: (
                lambda before: cut(text, before, text.length - before))(texts.leading(text, space))),
            'T.stripEnd': stripped(lambda texts, text: cut(text, 0, text.length - texts.trailing(text, space))),
        })
    return known


def written(value):
    """The characters of a string literal, or None for any other value."""
    return getattr(value, 'written', None)


def either(condition, accepted, rejected):
    """`accepted` when the condition holds, else `rejected`: two terms of one type.

    Between two runs of the same characters the choice is the choice of where the run starts
    and how long it is; between unrelated texts it is made position by position.
    """
    import z3
    if accepted is rejected:
        return accepted
    if isinstance(accepted, Converted) and isinstance(rejected, Converted) and accepted.mapping == rejected.mapping:
        return Converted(either(condition, accepted.source, rejected.source), accepted.mapping)
    if isinstance(accepted, Converted) or isinstance(rejected, Converted):
        raise Unsupported('A choice between a converted text and another text')
    if isinstance(accepted, Slice) or isinstance(rejected, Slice):
        accepted, rejected = run_of(accepted), run_of(rejected)
        if accepted.shares(rejected):
            return Slice(accepted.base, z3.If(condition, accepted.offset, rejected.offset),
                         z3.If(condition, accepted.length, rejected.length))
        chosen = Slice(lambda position: z3.If(condition, accepted.at(position), rejected.at(position)),
                       z3.IntVal(0), z3.If(condition, accepted.length, rejected.length))
        chosen.choice = (condition, accepted, rejected)
        return chosen
    return z3.If(condition, accepted, rejected)


def absent(kind, like=None):
    """The term of Nothing at an optional type; its unused payload is shaped like `like`."""
    import z3
    if isinstance(like, Converted):
        return (z3.BoolVal(False), like)
    if isinstance(like, Slice):
        return (z3.BoolVal(False), Slice(like.base, z3.IntVal(0), z3.IntVal(0)))
    return (z3.BoolVal(False), z3.StringVal('') if kind == 'Maybe Text' else z3.IntVal(0))


TOLD = -1  # in place of a status, for a refusal that is a text and not an error of Servant


def statuses(term):
    """The numbers a status term chooses between."""
    import z3
    found, seen, pending = set(), set(), [term]
    while pending:
        one = pending.pop()
        if one.get_id() in seen:
            continue
        seen.add(one.get_id())
        if z3.is_int_value(one):
            found.add(one.as_long())
        elif z3.is_app_of(one, z3.Z3_OP_ITE):
            pending += [one.arg(1), one.arg(2)]
        else:
            raise Unsupported('A status that is not a choice between numbers')
    return found


def as_bytes(value):
    """The value as a byte string read as text: UTF-8 bytes of a text, or an ASCII literal."""
    if value.kind == 'Bytes':
        return value
    if value.kind == 'Text' and written(value) is not None and written(value).isascii():
        return Value(value.term, 'Bytes')
    raise Unsupported('A byte string that is neither an ASCII literal nor the UTF-8 bytes of a text')


def encodings():
    """TE.encodeUtf8 and BL.fromStrict: the lazy byte string of the UTF-8 bytes of a text, read as that text."""
    def encode(value):
        if value.kind != 'Text':
            raise Unsupported('TE.encodeUtf8 of a value that is not a text')
        return Value(value.term, 'Utf8')

    def lazy(value):
        if value.kind != 'Utf8':
            raise Unsupported('BL.fromStrict of a value that is not the UTF-8 bytes of a text')
        return Value(value.term, 'Bytes')
    return {'TE.encodeUtf8': Function(1, encode), 'BL.fromStrict': Function(1, lazy)}


def blank(kind, like=None):
    """A term of the kind that is never read; `like` is a term of the kind whose texts it is shaped after."""
    import z3
    if kind == 'Unit':
        return None
    if kind == 'Bool':
        return z3.BoolVal(False)
    if kind.startswith('Maybe '):
        return absent(kind, None if like is None else like[1])
    if kind == 'Text':
        return absent('Maybe Text', like)[1]
    return z3.IntVal(0)


def pick(condition, accepted, rejected, kind):
    """`accepted` when the condition holds, else `rejected`: two terms of the kind."""
    import z3
    if kind == 'Unit':
        return None
    if kind in ('Left', 'Error'):
        return (z3.If(condition, accepted[0], rejected[0]), either(condition, accepted[1], rejected[1]))
    if kind.startswith('Maybe '):
        return (z3.If(condition, accepted[0], rejected[0]), either(condition, accepted[1], rejected[1]))
    if kind.startswith('Either '):
        return (z3.If(condition, accepted[0], rejected[0]),
                pick(condition, accepted[1], rejected[1], kind[len('Either '):]),
                z3.If(condition, accepted[2], rejected[2]), either(condition, accepted[3], rejected[3]))
    return either(condition, accepted, rejected)


def fit(value, kind, like, name):
    """Term of the value at the wanted kind: a literal, Nothing and a refusal take the type around them.

    `like` is a term of the kind, or None; a payload that is never read is shaped after it.
    """
    import z3
    if kind.startswith('Either '):
        inner = kind[len('Either '):]
        if value.kind == 'Left':
            return (z3.BoolVal(False), blank(inner, None if like is None else like[1]), value.term[0], value.term[1])
        if value.kind.startswith('Either '):
            accepted, payload, status, body = value.term
            return (accepted, fit(Value(payload, value.kind[len('Either '):], value.inferred), inner,
                                  None if like is None else like[1], name), status, body)
        raise Unsupported('Unexpected result type in ' + name)
    if value.kind == 'literal' and kind in ('Int', 'Int64', 'Integer'):
        if kind in FIXED and not -2**(BITS - 1) <= value.term.as_long() < 2**(BITS - 1):
            raise Unsupported('Literal result outside the 64-bit range in ' + name)
        return value.term
    if value.kind == 'Nothing' and kind.startswith('Maybe '):
        return absent(kind, None if like is None else like[1])
    if kind == 'Bytes':
        return as_bytes(value).term
    if value.kind != kind or value.inferred:
        raise Unsupported('Unexpected result type in ' + name)
    return value.term


def merged(one, other):
    """The kind two results of a choice share, when one of them is a refusal or a result that may be refused."""
    if one == other:
        return one
    if 'Left' in (one, other):
        return other if one == 'Left' else one
    if one.startswith('Either ') and other.startswith('Either '):
        kinds = {one[len('Either '):], other[len('Either '):]}
        typed = [kind for kind in kinds if kind not in ('Nothing', 'literal')]
        if len(typed) == 1 and (('Nothing' in kinds and typed[0].startswith('Maybe '))
                                or ('literal' in kinds and typed[0] in ('Int', 'Int64', 'Integer'))):
            return 'Either ' + typed[0]
    raise Unsupported('A choice between results of different types')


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
        if written(other) is not None and isinstance(one.term, Converted):
            return converts_to(one.term, other)
        if written(other) is not None:
            return starts(one.term, other, whole=True)
    if not (isinstance(left.term, Slice) and isinstance(right.term, Slice)):
        raise Unsupported('A text read as characters compared with one that is not, or with a converted text')
    one, other = left.term, right.term
    if one.shares(other) and one.offset.eq(other.offset):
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
            if kind != 'name' or taken(name):
                raise Unsupported('Unsupported let in: ' + text)
            take(('op', '='))
            value = expression()
            take(('name', 'in'))
            return ('let', name, value, expression())
        left = disjunction()
        while peek() == ('op', '>>='):
            # infixl 1: the optional value on the left, a function to an optional value on the right.
            take()
            left = ('bind', left, application())
        if peek() == ('op', '$'):
            # infixr 0: everything after it is the last argument of the function before it.
            take()
            last = expression()
            if left[0] == 'lambda' and left[1].startswith('__composed_'):
                return ('apply', left, last)
            if left[0] == 'name':
                return ('app', left[1], [last])
            if left[0] == 'app':
                return ('app', left[1], [*left[2], last])
            raise Unsupported('Only a named function can stand before $ in: ' + text)
        return left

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
        if peek() == ('op', '<$>'):
            # infixl 4, as the comparisons: the function on the left, an optional value on the right.
            take()
            right = additive()
            if peek()[0] == 'op' and peek()[1] in COMPARISONS + ('<$>',):
                raise Unsupported('Chained <$> in: ' + text)
            return ('fmap', left, right)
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
        if peek() == ('op', '<>'):
            # infixr 6: beside + and - it would be a fixity error, so only <> may follow.
            take()
            right = additive()
            if right[0] == 'bin':
                raise Unsupported('<> beside arithmetic in: ' + text)
            return ('concat', left, right)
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
        if kind == 'name' and re.fullmatch(r'err[1-5][0-9][0-9]', value):
            # A Servant error, alone or with its body replaced. A record update binds tighter than application.
            body = None
            if peek() == ('op', '{'):
                take()
                take(('name', 'errBody'))
                take(('op', '='))
                body = expression()
                take(('op', '}'))
            return ('error', int(value[3:]), body)
        if kind == 'name' and value not in KEYWORDS:
            if peek() == ('op', '{'):
                # A named error with its body replaced.
                take()
                take(('name', 'errBody'))
                take(('op', '='))
                body = expression()
                take(('op', '}'))
                return ('update', value, body)
            return ('name', value)
        if (kind, value) == ('op', '(') and peek() == ('op', ')'):
            take()
            return ('unit',)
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
            if kind != 'name' or taken(name):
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
        # infixr 9: a composition binds tighter than every other operator and looser than application.
        # `f . g x . h` is the function of one value v that gives f (g x (h v)); each stage is a
        # named function, alone or applied to its first arguments.
        first = plain_application()
        if peek() != ('op', '.'):
            return first
        stages = [first]
        while peek() == ('op', '.'):
            take()
            stages.append(plain_application())
        if any(stage[0] not in ('name', 'app') or (stage[0] == 'name' and not re.match(r"[a-z_]|[A-Z][A-Za-z0-9_']*\.", stage[1])
                                                    and stage[1] not in ('Just', 'Right', 'Left'))
               for stage in stages):
            raise Unsupported('A composition is read only of named functions: ' + text)
        variable = COMPOSED % next(COUNTER)
        body = ('name', variable)
        for stage in reversed(stages):
            body = ('app', stage[1], [body]) if stage[0] == 'name' else ('app', stage[1], [*stage[2], body])
        return ('lambda', variable, body)

    def plain_application():
        head = atom()
        arguments = []
        while starts_atom():
            arguments.append(atom())
        if not arguments:
            return head
        if head[0] == 'lambda' and head[1].startswith('__composed_') and len(arguments) == 1:
            return ('apply', head, arguments[0])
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

    def left(value):
        if value.kind == 'Text' and not value.inferred:
            # A refusal that is a text (Either Text a): the text is its message and TOLD stands for its status.
            return Value((z3.IntVal(TOLD), value.term), 'Left')
        if value.kind != 'Error':
            raise Unsupported('Left is read only with a Servant error or a text')
        return Value(value.term, 'Left')

    def right(value):
        if not (value.kind in ('Int', 'Int64', 'Integer', 'Text', 'Bool', 'literal', 'Nothing', 'Unit')
                or value.kind.startswith(('data ', 'Maybe '))):
            raise Unsupported('Right of a value that is not a number, a text, a constructor or an optional value')
        return Value((z3.BoolVal(True), value.term, z3.IntVal(0), z3.StringVal('')), 'Either ' + value.kind, value.inferred)

    def show(value):
        # The decimal digits of a number that is known when the definition is read; a sign stands before a negative one.
        number = z3.simplify(value.term) if value.kind in ('Int', 'Int64', 'Integer', 'literal') else None
        if number is None or not z3.is_int_value(number) or value.inferred:
            raise Unsupported('show is read only of a number that is a constant')
        return Value(str(number.as_long()), 'String')

    def parity(wanted):
        def apply(value):
            if value.kind not in ('Int', 'Int64', 'Integer') or value.inferred:
                raise Unsupported('even or odd of a value without a declared number type')
            return Value(value.term % 2 == wanted, 'Bool')
        return Function(1, apply)
    return {'max': extreme(True), 'min': extreme(False), 'toInteger': Function(1, to_integer),
            'not': Function(1, boolean_not), 'even': parity(0), 'odd': parity(1),
            'Left': Function(1, left), 'Right': Function(1, right), 'pure': Function(1, right), 'show': Function(1, show),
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
    if left.kind.startswith('record ') or right.kind.startswith('record '):
        raise Unsupported('A record is read only through its fields')
    if left.kind == right.kind and (left.kind.startswith('data ') or left.kind in ('Text', 'Char')):
        return identical(left, right)
    if left.kind == 'Nothing' and right.kind.startswith('Maybe '):
        return z3.Not(right.term[0])
    if right.kind == 'Nothing' and left.kind.startswith('Maybe '):
        return z3.Not(left.term[0])
    if left.kind == right.kind and left.kind.startswith('Maybe '):
        inner = left.kind[len('Maybe '):]
        return z3.And(left.term[0] == right.term[0],
                      z3.Implies(left.term[0], identical(Value(left.term[1], inner), Value(right.term[1], inner))))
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
            if taken(node[1]) or isinstance(hidden, (Function, TextFunction)):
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

    def applied(function, value):
        """The function node (a name, a partial application or a lambda) applied to one more value."""
        if function[0] == 'name':
            return visit(('app', function[1], [('value', value)]))
        if function[0] == 'app':
            return visit(('app', function[1], [*function[2], ('value', value)]))
        if function[0] == 'lambda' and function[1] != SECTION:
            if function[1] in scope or taken(function[1]):
                raise Unsupported('A lambda reuses a visible name: ' + function[1])
            scope[function[1]] = value
            try:
                return visit(function[2])
            finally:
                del scope[function[1]]
        raise Unsupported('Unsupported function operand')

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
        if tag == 'unit':
            return Value(None, 'Unit')
        if tag == 'error':
            allowed = scope.get('__errors__')
            if allowed is not True and not (isinstance(allowed, frozenset) and 'err%d' % node[1] in allowed
                                            and (node[2] is None or 'errBody' in allowed)):
                raise Unsupported('An error is read only as one of Servant, imported from it')
            if node[2] is None:
                body = z3.StringVal('')
            else:
                # The body is a byte string and is read as text: the UTF-8 bytes of a text stand for
                # that text, and a literal gives one byte for each character, which is the text
                # itself only while every character is ASCII.
                body = as_bytes(visit(node[2])).term
            return Value((z3.IntVal(node[1]), body), 'Error')
        if tag == 'update':
            allowed = scope.get('__errors__')
            if allowed is not True and not (isinstance(allowed, frozenset) and 'errBody' in allowed):
                raise Unsupported('An error is read only as one of Servant, imported from it')
            given = visit(('name', node[1]))
            if given.kind != 'Error':
                raise Unsupported('Only the body of an error is replaced')
            return Value((given.term[0], as_bytes(visit(node[2])).term), 'Error')
        if tag == 'let':
            if node[1] in scope or taken(node[1]):
                raise Unsupported('let reuses a visible name: ' + node[1])
            scope[node[1]] = visit(node[2])
            try:
                return visit(node[3])
            finally:
                del scope[node[1]]
        if tag == 'lambda':
            raise Unsupported('A function is accepted only as the test of a text function')
        if tag == 'apply':
            return applied(node[1], visit(node[2]))
        if tag == 'app' and node[1] == 'maybe' and 'maybe' not in scope and len(node[2]) == 3:
            # Prelude's maybe: the default without a value, the function of the value otherwise.
            given = visit(node[2][2])
            if not given.kind.startswith('Maybe '):
                raise Unsupported('maybe is read only of an optional value of a declared type')
            result = applied(node[2][1], Value(given.term[1], given.kind[len('Maybe '):]))
            return visit(('if', ('value', Value(given.term[0], 'Bool')), ('value', result), node[2][0]))
        if tag == 'app' and node[1] in scope.get('__maybe__', ()) and node[1] not in scope:
            # Data.Maybe's fromMaybe, isJust and isNothing, when the module imports them.
            given = visit(node[2][-1])
            if not given.kind.startswith('Maybe '):
                raise Unsupported(node[1] + ' is read only of an optional value of a declared type')
            if node[1] == 'fromMaybe' and len(node[2]) == 2:
                return visit(('if', ('value', Value(given.term[0], 'Bool')),
                              ('value', Value(given.term[1], given.kind[len('Maybe '):])), node[2][0]))
            if node[1] in ('isJust', 'isNothing') and len(node[2]) == 1:
                return Value(given.term[0] if node[1] == 'isJust' else z3.Not(given.term[0]), 'Bool')
            raise Unsupported('Wrong number of arguments of ' + node[1])
        if tag == 'concat':
            left, right = visit(node[1]), visit(node[2])
            if 'Bytes' in (left.kind, right.kind):
                return Value(joined(Value(as_bytes(left).term, 'Text'), Value(as_bytes(right).term, 'Text')).term, 'Bytes')
            return joined(left, right)
        if tag == 'value':
            return node[1]
        if tag == 'fmap' or (tag == 'app' and node[1] == 'fmap' and 'fmap' not in scope and len(node[2]) == 2):
            function, optional_node = (node[1], node[2]) if tag == 'fmap' else node[2]
            given = visit(optional_node)
            if given.kind.startswith('Either '):
                # Over a result that may be refused: the function is applied to the accepted value.
                accepted, payload, status, body = given.term
                result = applied(function, Value(payload, given.kind[len('Either '):]))
                if result.kind.startswith('Either ') or result.kind in ('Nothing', 'literal', 'Left', 'Error') or result.inferred:
                    raise Unsupported('fmap needs a function to a value of a declared type')
                return Value((accepted, result.term, status, body), 'Either ' + result.kind)
            if not given.kind.startswith('Maybe '):
                raise Unsupported('fmap is read only over an optional value or a result that may be refused')
            result = applied(function, Value(given.term[1], given.kind[len('Maybe '):]))
            if result.kind.startswith('Maybe ') or result.kind in ('Nothing', 'literal') or result.inferred:
                raise Unsupported('fmap needs a function to a value of a declared type that is not optional')
            return Value((given.term[0], result.term), optional(result.kind))
        if tag == 'bind':
            given = visit(node[1])
            if given.kind.startswith('Either '):
                # The first refusal stands; otherwise the function decides with the accepted value.
                accepted, payload, status, body = given.term
                result = applied(node[2], Value(payload, given.kind[len('Either '):]))
                if not result.kind.startswith('Either ') or result.inferred:
                    raise Unsupported('>>= needs a function to a result of a declared type that may be refused')
                then, value, code, message = result.term
                return Value((z3.And(accepted, then), value, z3.If(accepted, code, status), either(accepted, message, body)),
                             result.kind)
            if not given.kind.startswith('Maybe '):
                raise Unsupported('>>= is read only on an optional value or a result that may be refused')
            result = applied(node[2], Value(given.term[1], given.kind[len('Maybe '):]))
            if not result.kind.startswith('Maybe '):
                raise Unsupported('>>= needs a function to an optional value of a declared type')
            return Value((z3.And(given.term[0], result.term[0]), result.term[1]), result.kind)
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
            if accepted.kind == rejected.kind and (accepted.kind.startswith('data ') or accepted.kind == 'Text'):
                return Value(either(condition.term, accepted.term, rejected.term), accepted.kind)
            optionals = {accepted.kind, rejected.kind} - {'Nothing'}
            if len(optionals) == 1 and next(iter(optionals)).startswith('Maybe '):
                # Nothing on one side takes the type of the other; its payload is never read.
                kind = optionals.pop()
                present = next(value for value in (accepted, rejected) if value.kind == kind).term[1]
                one, other = (absent(kind, present) if value.kind == 'Nothing' else value.term for value in (accepted, rejected))
                return Value((z3.If(condition.term, one[0], other[0]), either(condition.term, one[1], other[1])), kind)
            if any(value.kind == 'Left' or value.kind.startswith('Either ') for value in (accepted, rejected)):
                kind = merged(accepted.kind, rejected.kind)
                like = next((value.term for value in (accepted, rejected) if value.kind == kind), None)
                return Value(pick(condition.term, fit(accepted, kind, like, 'a choice'),
                                  fit(rejected, kind, like, 'a choice'), kind), kind)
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


@functools.lru_cache(maxsize=16)
def strip_comments(text):
    """The source with its comments blanked, columns and lines kept.

    The answer depends only on the text, and a module is read many times for one
    contract, so the last answers are kept.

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
        # A guard holds no `=` of its own: the first one ends it. The result may hold the `=` of a record update.
        if ' = ' not in alternative or '{' in alternative.split(' = ')[0]:
            raise Unsupported('Unsupported guard alternative: ' + alternative)
        guard, result = alternative.split(' = ', 1)
        if ' = ' in re.sub(r'\{[^{}]*\}', '', result):
            raise Unsupported('Unsupported guard alternative: ' + alternative)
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


def record_fields(source, name):
    """Fields of `data name = name { field :: Type, ... } deriving (...)`, in declaration order.

    The type has that one constructor, written with record syntax, so a value of it is exactly
    its fields and each field name is the function that gives that field. A strictness mark on a
    field changes nothing for defined values and is dropped.
    """
    text = strip_comments(source)
    found = re.findall(r'(?m)^(?:data|newtype|type) ' + re.escape(name) + r'\b([^\n]*(?:\n(?:[ \t]+[^\n]*)?)*)', text)
    if len(found) != 1:
        raise Unsupported('Expected one declaration of ' + name)
    match = re.fullmatch(r"= " + re.escape(name) + r" \{ ([^{}]*) \}(?: deriving(?: stock)? \(([A-Za-z, ]*)\))?",
                         ' '.join(found[0].split()))
    if not match or not re.search(r'(?m)^data ' + re.escape(name) + r'\b', text):
        raise Unsupported('Expected one constructor with named fields in ' + name)
    fields = []
    for item in match.group(1).split(' , '):
        field = re.fullmatch(r"([a-z][A-Za-z0-9_']*) :: !?([^!{}=|].*)", item.strip())
        if not field:
            raise Unsupported('Unsupported field in ' + name + ': ' + item.strip())
        fields.append((field.group(1), field.group(2)))
    names = [field for field, _ in fields]
    if len(set(names)) != len(names) or any(
            len(re.findall(r'\b' + re.escape(field) + r'\s*::', text)) != 1
            or re.search(r'(?m)^' + re.escape(field) + r"\b(?!')", text) for field in names):
        raise Unsupported('A field name of ' + name + ' is declared or defined more than once')
    if re.search(r'\{-#\s*LANGUAGE\b[^#]*\b(?:DuplicateRecordFields|OverloadedRecordDot|NoFieldSelectors)\b[^#]*#-\}', source):
        raise Unsupported('Field selectors must be the plain ones of the language')
    return fields


def record(name):
    """Kind of a data type of one constructor with named fields; its term maps each field to its Value."""
    return 'record ' + name


class Fields(dict):
    """The readable fields of a record input, by name. Asking for any other field is refused."""
    def __missing__(self, field):
        raise Unsupported('The field ' + str(field) + ' is of a type that is not read')


def selector(name, field):
    """The function a field name is: the field of a value of its record type.

    A field of a type that no input can have is not among the fields of the value: reading it is refused.
    """
    def apply(value):
        if value.kind != record(name) or not isinstance(value.term, dict):
            raise Unsupported('The field ' + field + ' is read only of a ' + name)
        if field not in value.term:
            raise Unsupported('The field ' + field + ' of ' + name + ' is of a type that is not read')
        return value.term[field]
    return Function(1, apply)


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


def case_items(lines, name):
    """Alternatives of a case block, as `layout` gives the items of a block.

    An alternative that ends in `-> case scrutinee of`, with the alternatives of that case on
    deeper lines, is (pattern, (scrutinee, alternatives)). A `case` anywhere else is refused.
    """
    base = len(lines[0]) - len(lines[0].lstrip())
    groups = []
    for line in lines:
        indent = len(line) - len(line.lstrip())
        if indent == base:
            groups.append([line])
        elif indent > base:
            groups[-1].append(line)
        else:
            raise Unsupported('Unexpected indentation in ' + name)
    items = []
    for group in groups:
        heads = [number for number, line in enumerate(group) if re.search(r'\bcase\b', line)]
        if not heads:
            items.append(' '.join(' '.join(line.strip() for line in group).split()))
            continue
        opening = ' '.join(' '.join(line.strip() for line in group[:heads[0] + 1]).split())
        found = re.fullmatch(r'(.+?) -> case (.+) of', opening)
        if not found or re.search(r'\bcase\b', found.group(1) + found.group(2)) or '|' in found.group(1) \
                or heads[0] + 1 == len(group):
            raise Unsupported('Unsupported case expression in ' + name)
        items.append((found.group(1).strip(), (found.group(2).strip(), case_items(group[heads[0] + 1:], name))))
    return items


def guarded_cases(lines, first, name):
    """(lines, cases) of a clause whose guards start one per line at `first`, some ending in a case.

    A guard line starts with `| ` at the indentation of the first one; deeper lines continue it. A
    guard may end in `case scrutinee of` with the alternatives on its deeper lines: a numbered
    stand-in takes the place of that case and `cases` is [(stand-in, (scrutinee, alternatives))].
    """
    base = len(lines[first]) - len(lines[first].lstrip())
    groups = []
    for line in lines[first:]:
        indent = len(line) - len(line.lstrip())
        if indent == base and line.lstrip().startswith('| '):
            groups.append([line])
        elif indent > base:
            groups[-1].append(line)
        else:
            raise Unsupported('Unexpected indentation in ' + name)
    kept, cases = list(lines[:first]), []
    for group in groups:
        heads = [number for number, line in enumerate(group) if re.search(r'\bcase\b', line)]
        if not heads:
            kept.extend(group)
            continue
        found = re.fullmatch(r'(.*)\bcase (.+) of', group[heads[0]])
        if not found or re.search(r'\bcase\b', found.group(1) + found.group(2)) or heads[0] + 1 == len(group):
            raise Unsupported('Unsupported case expression in ' + name)
        stand_in = CASE + str(len(cases))
        cases.append((stand_in, (found.group(2).strip(), case_items(group[heads[0] + 1:], name))))
        kept.extend(group[:heads[0]] + [found.group(1) + stand_in])
    return kept, cases


def structured(source, name):
    """[(patterns, body, case, bindings)] of every clause of the top-level function `name`, in source order.

    The clauses must follow one another directly after the type signature. Each
    body is `= expression` or guards, joined to one line. A clause may end in one
    `case scrutinee of` with its alternatives on the following lines: the body
    then holds CASE in its place; an
    alternative may itself end in a case (see case_items). `case` is a list of
    (stand-in, (scrutinee, [alternative])): one entry for a clause that ends in a case, and one
    for each guard that ends in a case when the guards are written one per line (see guarded_cases). A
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
            opened = re.fullmatch(r'(\s+)where(\s+)(\S.*)', lines[marks[0]])
            if opened:
                # The first binding on the line of `where`: the block starts at its column.
                column = len(opened.group(1)) + len('where') + len(opened.group(2))
                lines = lines[:marks[0]] + [opened.group(1) + 'where', ' ' * column + opened.group(3)] + lines[marks[0] + 1:]
            if lines[marks[0]].strip() != 'where' or marks[0] + 1 == len(lines):
                raise Unsupported('Unsupported where in ' + name)
            for item in layout(lines[marks[0] + 1:], name):
                found = re.fullmatch(r"([a-z_][A-Za-z0-9_']*)((?: [a-z_][A-Za-z0-9_']*)*) ([=|] .+)", item)
                if not found:
                    raise Unsupported('Unsupported where binding in ' + name)
                # (name, body, parameters): the body is `= expression` or guarded alternatives.
                bindings.append((found.group(1), found.group(3), tuple(found.group(2).split())))
            lines = lines[:marks[0]]
        heads = [number for number, line in enumerate(lines) if re.search(r'\bcase\b', line)]
        guarded = [number for number, line in enumerate(lines) if number and line.lstrip().startswith('| ')]
        if heads and guarded and guarded[0] <= heads[0]:
            lines, case = guarded_cases(lines, guarded[0], name)
        elif heads:
            found = re.fullmatch(r'(.*)\bcase (.+) of', lines[heads[0]])
            if not found or re.search(r'\bcase\b', found.group(1) + found.group(2)) or heads[0] + 1 == len(lines):
                raise Unsupported('Unsupported case expression in ' + name)
            case = [(CASE, (found.group(2).strip(), case_items(lines[heads[0] + 1:], name)))]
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


PATTERN = re.compile(r"\s*(?:\(Just (?P<inside>[a-z_][A-Za-z0-9_']*)\)|\(Just \"(?P<justliteral>[^\"\\\n]*)\"\)"
                     r"|\(Right \(Just (?P<rightjust>[a-z_][A-Za-z0-9_']*)\)\)|(?P<rightnothing>\(Right Nothing\))"
                     r"|\(Right (?P<right>[a-z_][A-Za-z0-9_']*)\)|(?P<left>\(Left _\))|\(Left (?P<lefterror>[a-z_][A-Za-z0-9_']*)\)"
                     r"|\"(?P<literal>[^\"\\\n]*)\"|(?P<wild>[A-Z][A-Za-z0-9_']*)\{\.\.\}|(?P<plain>[A-Za-z_][A-Za-z0-9_']*))")


def match(patterns, arguments, environment):
    """(condition, bindings) of one clause's patterns against the argument Values.

    A pattern is `_`, a variable, a constructor named in the environment,
    `True`, `False`, a string literal, `Nothing`, `(Just variable)`, `(Just "literal")`,
    `(Right variable)`, `(Right (Just variable))`, `(Right Nothing)`, `(Left _)` or
    `(Left variable)`; the last names an error of Servant. `Name{..}` against a record input
    names every field that is read by its field name; a field of an unread type stays unnamed.
    """
    import z3
    found, position = [], 0
    while position < len(patterns):
        token = PATTERN.match(patterns, position)
        if not token:
            raise Unsupported('Unsupported pattern: ' + patterns)
        found.append(token.groupdict())
        position = token.end()
    if len(found) != len(arguments):
        raise Unsupported('Wrong number of patterns: ' + patterns)
    conditions, bindings = [], {}

    def bind(variable, value):
        if taken(variable) or variable in bindings:
            raise Unsupported('Unsupported or repeated variable in pattern: ' + patterns)
        if variable != '_':
            bindings[variable] = value

    for token, argument in zip(found, arguments):
        inside, right, left, literal, plain = (token[key] for key in ('inside', 'right', 'left', 'literal', 'plain'))
        if token['wild'] is not None:
            if argument.kind != record(token['wild']) or not isinstance(argument.term, dict):
                raise Unsupported('Record pattern against another type: ' + patterns)
            for field, value in argument.term.items():
                bind(field, value)
        elif token['rightjust'] is not None or token['rightnothing'] is not None:
            # An accepted optional value: present with its payload, or absent.
            if not argument.kind.startswith('Either Maybe '):
                raise Unsupported('Right (Just ...) or Right Nothing against another type: ' + patterns)
            present, payload = argument.term[1]
            conditions.append(z3.And(argument.term[0], present if token['rightjust'] is not None else z3.Not(present)))
            if token['rightjust'] is not None:
                bind(token['rightjust'], Value(payload, argument.kind[len('Either Maybe '):]))
        elif token['lefterror'] is not None:
            # A refusal that is named: the error of Servant it carries, to be given again with Left.
            if not argument.kind.startswith('Either ') or not statuses(argument.term[2]) <= {0} | set(range(100, 600)):
                raise Unsupported('A named refusal must be an error of Servant: ' + patterns)
            conditions.append(z3.Not(argument.term[0]))
            bind(token['lefterror'], Value((argument.term[2], argument.term[3]), 'Error'))
        elif token['justliteral'] is not None:
            if argument.kind != 'Maybe Text':
                raise Unsupported('Just of a string pattern against another type: ' + patterns)
            present, payload = argument.term
            conditions.append(z3.And(present, identical(Value(payload, 'Text'), text_literal(token['justliteral']))))
        elif right is not None or left is not None:
            if not argument.kind.startswith('Either '):
                raise Unsupported('Right or Left pattern against another type: ' + patterns)
            conditions.append(argument.term[0] if right is not None else z3.Not(argument.term[0]))
            if right is not None:
                bind(right, Value(argument.term[1], argument.kind[len('Either '):]))
        elif literal is not None:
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
        elif re.fullmatch(r"\(?Right ([a-z_][A-Za-z0-9_']*)\)?", part) and part.count('(') == part.count(')'):
            found.append('(Right ' + re.search(r"Right ([a-z_][A-Za-z0-9_']*)", part).group(1) + ')')
        elif part in ('Left _', '(Left _)'):
            found.append('(Left _)')
        elif re.fullmatch(r"\(?Left [a-z][A-Za-z0-9_']*\)?", part) and part.count('(') == part.count(')'):
            found.append('(' + part.strip('()') + ')')
        elif re.fullmatch(r"\(?Right \(Just [a-z_][A-Za-z0-9_']*\)\)?", part) and part.count('(') == part.count(')'):
            found.append('(Right (Just ' + re.search(r"Just ([a-z_][A-Za-z0-9_']*)", part).group(1) + '))')
        elif part in ('Right Nothing', '(Right Nothing)'):
            found.append('(Right Nothing)')
        elif re.fullmatch(r'\(?Just "[^"\\\n,()]*"\)?', part) and part.count('(') == part.count(')'):
            found.append('(' + part.strip('()') + ')')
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
        if isinstance(item, tuple):
            # An alternative that ends in a case of its own: that case decides where the pattern holds.
            pattern, nested = item
            condition, bound = match(case_patterns(pattern, len(arguments), subject.parts is not None), arguments, scope)
            rows.append((condition, alternatives(nested, {**scope, **bound}, kind, z3.And(domain, condition), name)))
            continue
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
    like = next((value.term for _, value in rows if value.kind == kind and not value.inferred), None)
    terms = [fit(value, kind, like, name) for _, value in rows]
    solver = z3.Solver()
    solver.set(timeout=30_000)
    solver.add(domain, z3.Not(z3.Or(*[condition for condition, _ in rows])))
    if solver.check() != z3.unsat:
        raise Unsupported('Clauses of ' + name + ' do not cover every case')
    if kind.startswith(('Set ', 'tuple ')):
        if len(rows) != 1:
            raise Unsupported('A set or a tuple must have one unconditional definition: ' + name)
        return rows[0][1]

    term = terms[-1]
    for (condition, _), result in reversed(list(zip(rows, terms))[:-1]):
        term = pick(condition, result, term, kind)
    return Value(term, kind)


POINT = "argument'"
BIND = re.compile(r"\(>>= *([A-Za-z_][A-Za-z0-9_.']*)\)")
STAGE = re.compile(r"[A-Za-z_][A-Za-z0-9_.']*(?: +(?:\(\)|[A-Za-z0-9_.']+))*")


def stages(body):
    """The functions of a composition `f . g . h`, outermost first, each a plain application.

    Composition binds tighter than every other operator, so a stage that holds an operator
    outside parentheses would not be an operand of the composition: it is refused.
    """
    found, depth, start, position = [], 0, 0, 0
    outline = []
    while position < len(body):
        character = body[position]
        if character in '"\'' and not (character == "'" and position and (body[position - 1].isalnum() or body[position - 1] in "_'")):
            end = position + 1
            while end < len(body) and body[end] != character:
                end += 2 if body[end] == '\\' else 1
            if end >= len(body):
                raise Unsupported('Unclosed literal in a composition')
            if depth == 0:
                outline.append('0')
            position = end + 1
            continue
        if character == '(':
            if depth == 0:
                outline.append('()')
            depth += 1
        elif character == ')':
            depth -= 1
            if depth < 0:
                raise Unsupported('Unbalanced parentheses in a composition')
        elif depth == 0 and body.startswith(' . ', position):
            found.append((body[start:position].strip(), ''.join(outline).strip()))
            outline, start, position = [], position + 3, position + 3
            continue
        elif depth == 0:
            outline.append(character)
        position += 1
    if depth:
        raise Unsupported('Unbalanced parentheses in a composition')
    found.append((body[start:].strip(), ''.join(outline).strip()))
    for stage, shape in found:
        if shape == '()' and BIND.fullmatch(stage):
            continue
        if not STAGE.fullmatch(shape) or shape.split()[0] in KEYWORDS:
            raise Unsupported('A definition without parameters is read only as a composition of plain applications')
    return [stage for stage, _ in found]


def pointed(rows, arguments, name):
    """The clauses, with a definition written without its one parameter given that parameter.

    `name = f . g` means `name x = f (g x)`, and a stage `(>>= f)` means `x >>= f`.
    """
    if len(arguments) != 1 or len(rows) != 1:
        return rows
    patterns, body, case, bindings = rows[0]
    if patterns.strip() or case is not None or not body.startswith('= '):
        return rows
    if POINT in body or any(POINT in ' '.join(map(str, binding)) for binding in bindings):
        raise Unsupported('Reserved name in ' + name)
    written_out = POINT
    for stage in reversed(stages(body[2:])):
        section = BIND.fullmatch(stage)
        written_out = '(%s >>= %s)' % (written_out, section.group(1)) if section else '(%s %s)' % (stage, written_out)
    return [(POINT, '= ' + written_out, None, bindings)]


def local_value(body, scope, domain, name):
    """Value of a where binding: `= expression`, or guarded alternatives that cover every case within the domain."""
    if body.startswith('= '):
        return lower(body[2:], scope)
    rows = []
    for guard, result in guards(body):
        accepted = lower(guard, scope)
        if accepted.kind != 'Bool':
            raise Unsupported('Non-Boolean guard in ' + name)
        rows.append((accepted.term, lower(result, scope)))
    kinds = {value.kind for _, value in rows}
    numbers = kinds - {'literal'}
    if 'literal' in kinds and len(numbers) == 1 and next(iter(numbers)) in ('Int', 'Int64', 'Integer'):
        kind = next(iter(numbers))
    else:
        kind = rows[0][1].kind
        for _, value in rows[1:]:
            kind = kind if value.kind == kind else merged(kind, value.kind)
    if kind in ('literal', 'Nothing', 'Left') or any(value.inferred for _, value in rows):
        raise Unsupported('Guarded where binding without a declared type in ' + name)
    return decide(rows, kind, domain, name)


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
    for patterns, body, case, bindings in pointed(structured(source, name), arguments, name):
        condition, bound = match(patterns, arguments, environment)
        scope = {**environment, **bound}
        locals_ = [local for local, _, _ in bindings]
        if len(set(locals_)) != len(locals_):
            raise Unsupported('where binding defined twice in ' + name)
        active, values_left = set(), []
        for local, written_body, parameters in bindings:
            if local in scope or local in reserved or taken(local):
                raise Unsupported('where binding reuses a visible name in ' + name)
            if len(set(parameters)) != len(parameters) or any(
                    parameter in scope or parameter in reserved or taken(parameter) or parameter in locals_
                    for parameter in parameters):
                raise Unsupported('where binding reuses a visible name in ' + name)
            if parameters:
                # A local function: its body is read anew for the values it is applied to, with every
                # binding of the block in sight. One that reaches itself again is refused.
                def applied_local(*values, local=local, written_body=written_body, parameters=parameters, scope=scope,
                                  where=z3.And(domain, condition)):
                    if any(value.inferred or value.kind in ('Nothing', 'Left') for value in values):
                        raise Unsupported('A local function is applied only to values of a declared type')
                    if local in active:
                        raise Unsupported('A local function that calls itself in ' + name)
                    active.add(local)
                    try:
                        return local_value(written_body, {**scope, **dict(zip(parameters, values))}, where, name)
                    finally:
                        active.discard(local)
                scope[local] = Function(len(parameters), applied_local)
            else:
                values_left.append((local, written_body))
        # The values of the block, each after the ones it names: the order they are written in does not matter.
        while values_left:
            waiting = []
            for local, written_body in values_left:
                try:
                    scope[local] = local_value(written_body, scope, z3.And(domain, condition), name)
                except Unsupported as error:
                    missing = re.fullmatch(r"(?:Unknown function or wrong argument count|Unknown or unapplied name|Unknown character test): "
                                           r"([A-Za-z_][A-Za-z0-9_']*)", str(error))
                    if not missing or missing.group(1) not in [other for other, _ in values_left if other != local]:
                        raise
                    waiting.append((local, written_body))
            if len(waiting) == len(values_left):
                raise Unsupported('where bindings that need each other in ' + name)
            values_left = waiting
        if case is not None and body.startswith('= '):
            (_, expression), = case
            scope[CASE] = alternatives(expression, scope, kind if body == '= ' + CASE else 'Bool',
                                       z3.And(domain, condition), name)
        elif case is not None:
            # A guard whose result is a case, or `Just $` a case: the case has the type of that result.
            # Each case must cover every value by itself, not only the ones its guard lets through.
            results = [result for _, result in guards(body)]
            for stand_in, expression in case:
                if results.count(stand_in) == 1:
                    of = kind
                elif results.count('Just $ ' + stand_in) == 1 and kind.startswith('Maybe '):
                    of = kind[len('Maybe '):]
                else:
                    raise Unsupported('Unsupported case under a guard in ' + name)
                if sum(result.count(stand_in) for result in results) != 1 or stand_in in ' '.join(g for g, _ in guards(body)):
                    raise Unsupported('Unsupported case under a guard in ' + name)
                scope[stand_in] = alternatives(expression, scope, of, z3.And(domain, condition), name)
        # An unguarded clause is unconditional: `otherwise` is not looked up, a pattern may bind that name.
        for guard, result in ([(None, body[2:])] if body.startswith('= ') else guards(body)):
            accepted = Value(z3.BoolVal(True), 'Bool') if guard is None else lower(guard, scope)
            if accepted.kind != 'Bool':
                raise Unsupported('Non-Boolean guard in ' + name)
            rows.append((z3.And(condition, accepted.term), lower(result, scope)))
    return decide(rows, kind, domain, name)
