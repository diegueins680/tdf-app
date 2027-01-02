"""Shared reading and problem generation for source-derived function contracts.

A producer builds a Module from the pinned source, declares its variables,
applies the named definitions and states its claims; everything is lowered by
haskell_expr, so an unrecognized shape fails closed. The module context is
checked on every run, in place of a manual review of the surrounding file:
the file must not redefine a name the translator gives a fixed meaning, define
an operator, hide or replace the Prelude, or use the C preprocessor.
"""
import argparse
from pathlib import Path
import re
import sys

import haskell_expr as hs
import smt_suite

LOW, HIGH = -2**63, 2**63 - 1
NUMBERS = ('Int', 'Int64', 'Integer')
RESERVED = ('max', 'min', 'not', 'otherwise', 'toInteger', 'fromInteger', 'even', 'odd', 'elem', 'div', 'maybe',
            'Just', 'Nothing', 'True', 'False', 'maxBound', 'minBound', 'Left', 'Right', 'pure', 'show')


KEYWORDS = ('module', 'import', 'data', 'type', 'newtype', 'class', 'instance', 'deriving', 'foreign', 'default',
            'infix', 'infixl', 'infixr', 'pattern', 'where')


OPERATOR = r'!#$%&*+./<=>?@\\^|~:-'
EXPRESSION_WORDS = ('let', 'if', 'case', 'do', 'mdo', 'proc', 'of', 'then', 'else', 'in')


def declares(block):
    """True when a top-level block that starts with a name is a signature or a definition of that name.

    A signature is the names, a comma between them, and `::`. A definition has, outside every
    bracket, an `=` or a guard's `|` that is not part of an operator, and nothing before the
    first of them that only an expression holds: an expression keyword, a `$` or a lambda. A
    block without one is an expression, which Template Haskell takes as a declaration splice:
    `makeInstances (0 :: Int)` has its `::` only inside a bracket, and in
    `makeInstances $ let depth = 1 in depth` the `=` belongs to the `let`.
    """
    if re.match(r"[a-z_][A-Za-z0-9_']*(?:\s*,\s*[a-z_][A-Za-z0-9_']*)*\s*::", block):
        return True
    depth = 0
    for index, character in enumerate(block):
        if character in '([{':
            depth += 1
        elif character in ')]}':
            depth -= 1
        elif (character in '=|' and depth == 0 and block[index - 1] not in OPERATOR
              and block[index + 1:index + 2] not in tuple(OPERATOR)):
            return not re.search(r"(?<![A-Za-z0-9_'])(?:" + '|'.join(EXPRESSION_WORDS) + r")(?![A-Za-z0-9_'])|[$\\]",
                                 block[:index])
    return False


def separated(block):
    """True when a semicolon of a top-level block may separate top-level declarations.

    A semicolon inside a bracket belongs to what the bracket holds. Outside every bracket it is
    accepted only on an indented line that is, from its start, nothing but case alternatives:
    each part has a `->` outside every bracket with no `$`, `\\` or `=` before it. Such a part is
    neither a declaration nor an expression, so it cannot be a declaration of the module or a
    splice. Any other semicolon is taken for one that ends the declaration and starts another.
    """
    depth = 0
    for line in block.split('\n'):
        parts, start, opened = [], 0, depth
        for index, character in enumerate(line):
            if character in '([{':
                depth += 1
            elif character in ')]}':
                depth -= 1
            elif character == ';' and depth == 0:
                parts.append(line[start:index])
                start = index + 1
        if not parts:
            continue
        if opened != 0 or not line[:1].isspace():
            return True
        for part in parts + [line[start:]]:
            inner = 0
            for index, character in enumerate(part):
                if character in '([{':
                    inner += 1
                elif character in ')]}':
                    inner -= 1
                elif inner == 0 and part.startswith('->', index):
                    if not part[:index].strip() or re.search(r'[$\\=]', part[:index]):
                        return True
                    break
            else:
                return True
    return False


def spliced(text):
    """True when the module, comments removed, may hold a declaration splice, a quotation or a quoted name.

    With the extension on and none of these in the module, every declaration is the one written
    in the file. A splice inside a definition gives only an expression of that definition, and
    the translator refuses the body that holds it, as it refuses every `$`. A tick before an opening
    bracket that holds something is a promoted list or tuple of a type, not a quoted name.

    After the module header every top-level block must start with a declaration keyword or be a
    signature or a definition (see `declares`). Any other block is taken for a splice: one that
    starts with an expression keyword, with a qualified or a constructor name, or with a bracket.
    A block with a semicolon that may end a declaration is taken for one too (see `separated`):
    `import Generator; $(makeInstances)` is an import and a splice.
    """
    # One pass, so that a quote inside a character literal does not open a string: '"' = "&quot;".
    bare = re.sub(r'"(?:[^"\\\n]|\\\s+\\|\\.)*"' r"|(?<![A-Za-z0-9_'])'(?:[^'\\\n]|\\[^'\n]*)'",
                  lambda literal: '""' if literal.group().startswith('"') else "' '", text)
    if re.search(r"(?m)^\$|\[[A-Za-z_]*\||\|\]|(?<![A-Za-z0-9_'])'{1,2}(?:[A-Za-z_]|\[\]|\(\)|\(,)", bare):
        return True
    header = re.search(r'(?ms)^module\b.*?\bwhere\b', bare)
    for block in re.split(r'\n(?=\S)', bare[header.end():] if header else bare):
        if not block.strip():
            continue
        if separated(block):
            return True
        head = re.match(r"[a-z_][A-Za-z0-9_']*", block)
        if not head or head.group() in EXPRESSION_WORDS:
            return True
        if head.group() not in KEYWORDS and not declares(block):
            return True
    return False


def check_context(text, source):
    """Refuse a module whose own declarations could change what the read expressions mean."""
    for pragma in re.findall(r'\{-#\s*(?:LANGUAGE|OPTIONS_GHC|OPTIONS)\b([^#]*)#-\}', source):
        if re.search(r'\b(NoImplicitPrelude|RebindableSyntax|CPP|OverloadedLists|Strict|QuasiQuotes)\b'
                     r'|-X|-cpp|-F', pragma):
            raise hs.Unsupported('Module replaces the Prelude or changes the meaning of expressions')
        if re.search(r'\bTemplateHaskell(?:Quotes)?\b', pragma) and spliced(text):
            raise hs.Unsupported('Module holds a Template Haskell declaration splice, quotation or quoted name')
    for name in RESERVED:
        if re.search(r'(?m)^' + re.escape(name) + r"\b(?!')", text):
            raise hs.Unsupported('Module redefines ' + name)
    # A definition written between its arguments: a `max` b = ...
    if re.search(r"(?m)^\S[^\n=]*`(?:" + '|'.join(RESERVED) + r")`[^\n=]*=", text):
        raise hs.Unsupported('Module redefines a reserved name in infix form')
    if re.search(r'(?m)^\(', text) or re.search(r'(?m)^infix[lr]? ', text) \
            or re.search(r"(?m)^[a-z_][A-Za-z0-9_']* +[!#$%&*+./<=>?@\\^|~:-]+ +[a-z_][A-Za-z0-9_']* +=", text):
        raise hs.Unsupported('Module defines an operator')
    # Any import of the Prelude, also with a package name, `safe` or `qualified` before it.
    if re.search(r'(?m)^import\s+(?:[^\n(]*\s)?Prelude\b', text):
        raise hs.Unsupported('Module imports the Prelude explicitly')
    if re.search(r'(?m)^#', text):
        raise hs.Unsupported('Module uses the C preprocessor')


def unicode_tables_current():
    """True when scripts/lib/unicode_tables.json and case_tables.json were generated for the resolver in tdf-hq/stack.yaml."""
    try:
        stack = (smt_suite.ROOT/'tdf-hq/stack.yaml').read_text()
    except OSError:
        return False
    resolvers = re.findall(r'(?m)^(?:resolver|snapshot):[ \t]*(\S+)[ \t]*$', stack)
    return resolvers == [hs.unicode_tables()['resolver']] == [hs.case_versions()['resolver']]


def character_imports(text):
    """(whole, names, constructors) of the imports of Data.Char.

    Whether the module is imported whole, the names its import lists give, and the
    constructors of GeneralCategory they give ('..' for all of them).
    """
    whole, names, constructors = False, set(), set()
    for found in re.finditer(r'(?m)^import +Data\.Char\b', text):
        rest = text[found.end():]
        following = rest.lstrip()
        if following.startswith('('):
            depth = 0
            for index, character in enumerate(following):
                depth += (character == '(') - (character == ')')
                if depth == 0:
                    break
            else:
                raise hs.Unsupported('Unclosed import list of Data.Char')
            inner = following[1:index]
            for listed in re.findall(r'\bGeneralCategory\s*\(([^()]*)\)', inner):
                constructors |= {name.strip() for name in listed.split(',')}
            while re.search(r'\([^()]*\)', inner):
                inner = re.sub(r'\([^()]*\)', '', inner)
            names |= {name.strip() for name in inner.split(',')}
        elif re.match(r'[ \t]*(\n(?=\S)|\n*\Z)', rest) or re.match(r'[ \t]*\n\n', rest):
            whole = True
        # an import that hides names or renames the module gives nothing here
    return whole, names, constructors


class Module:
    def __init__(self, source):
        self.source = source
        self.text = hs.strip_comments(source)
        check_context(self.text, source)
        self.names, self.constraints, self.types, self.records = {}, [], {}, {}
        self.reading = set()  # records whose fields are being read
        # The character tests the translator knows are available only as Data.Char's, imported by
        # name or with the whole module, and not when the module defines the name itself.
        # The tests that depend on the Unicode tables, and the general category, are available
        # only while the table file is the one generated for the backend's resolver.
        whole, listed, constructors = character_imports(self.text)
        tables = unicode_tables_current()
        for name, test in hs.characters(tables).items():
            if (whole or name in listed) and not re.search(r'(?m)^' + name + r"\b(?!')", self.text):
                self.names[name] = test
        if tables:
            for name, value in hs.categories().items():
                if whole or '..' in constructors or name in constructors:
                    self.names[name] = value
        # fromMaybe, isJust and isNothing are Data.Maybe's when the module imports them from it, by name
        # or with the whole module, and defines none of them itself.
        listed = [name.strip() for names in re.findall(r'(?m)^import +Data\.Maybe +\(([^()\n]*)\)$', self.text)
                  for name in names.split(',')]
        whole = re.search(r'(?m)^import +Data\.Maybe$', self.text)
        self.names['__maybe__'] = frozenset(
            name for name in ('fromMaybe', 'isJust', 'isNothing')
            if (whole or name in listed) and not re.search(r'(?m)^' + name + r"\b(?!')", self.text))
        # The functions of Data.Text are read only under the qualifier T of the strict module,
        # and only when nothing else in the module is imported under that qualifier.
        self.texts = hs.Texts(self.constraints)
        self.names['__texts__'] = self.texts
        if len(re.findall(r'(?m)^import +qualified +Data\.Text +as +T$', self.text)) == 1 \
                and len(re.findall(r'\bas +T\b', self.text)) == 1:
            space = hs.characters(True)['isSpace'] if tables else None
            self.names.update(hs.text_functions(
                None if space is None else lambda character: space.apply(hs.Value(character, 'Char')).term))

    def kind(self, written):
        """Translator kind of a written type; a data type is read from its declaration."""
        written = written.strip()
        if written.startswith('(') and written.endswith(')'):
            written = written[1:-1].strip()
        if written in NUMBERS or written in ('Bool', 'Char'):
            return written
        if written == 'ServerError':
            self.servant()
            return 'Error'
        if written == 'BL.ByteString':
            self.servant()
            if self.names.get('__utf8__') is not True:
                raise hs.Unsupported('BL must be the qualifier of the lazy byte strings')
            return 'Bytes'
        if written == 'T.Text' and len(re.findall(r'(?m)^import +qualified +Data\.Text +as +T$', self.text)) == 1 \
                and len(re.findall(r'\bas +T\b', self.text)) == 1 \
                and re.search(r'\{-#\s*LANGUAGE\b[^#]*\bOverloadedStrings\b[^#]*#-\}', self.source):
            return 'Text'
        if written == 'Text':
            # Equality of string literals is read as equality of their characters.
            if len(re.findall(r'(?m)^import +Data\.Text +\((?:[^)\n]*, *)?Text(?:, *[^)\n]*)?\)$', self.text)) != 1 \
                    or re.search(r'(?m)^(?:type|data|newtype) +Text\b', self.text) \
                    or not re.search(r'\{-#\s*LANGUAGE\b[^#]*\bOverloadedStrings\b[^#]*#-\}', self.source):
                raise hs.Unsupported('Text must be the strict text type with string literals enabled')
            return written
        members = re.fullmatch(r"Set ([A-Z][A-Za-z0-9_']*)", written)
        if members:
            kind = self.kind(members.group(1))
            if not kind.startswith('data '):
                raise hs.Unsupported('Only a set of constructors is supported')
            return 'Set ' + kind
        refusable = re.fullmatch(r'Either (ServerError|Text|T\.Text) (.+)', written)
        if refusable:
            # The refusal is an error of Servant or a text; call() checks which one a definition gives.
            if refusable.group(1) == 'ServerError':
                self.servant()
            else:
                self.kind(refusable.group(1))
            payload = refusable.group(2).strip()
            if re.fullmatch(r"[a-z][A-Za-z0-9_']*", payload):
                return 'Left'  # a refusal at any type
            accepted = 'Unit' if payload == '()' else self.kind(payload)
            if accepted.startswith('record '):
                raise hs.Unsupported('A record is read only as an input, not as a result')
            return 'Either ' + accepted
        inner = re.fullmatch(r"Maybe ((?:T\.)?[A-Z][A-Za-z0-9_']*)", written)
        if inner:
            kind = self.kind(inner.group(1))
            if kind == 'Bool':
                raise hs.Unsupported('Maybe Bool is not supported')
            if kind.startswith('record '):
                raise hs.Unsupported('A record is read only as an input, not as an optional value')
            return hs.optional(kind)
        if not re.fullmatch(r"[A-Z][A-Za-z0-9_']*", written):
            raise hs.Unsupported('Unsupported type: ' + written)
        if written in self.records:
            return hs.record(written)
        if written not in self.types:
            try:
                names = hs.constructors(self.source, written)
            except hs.Unsupported as refused:
                try:
                    fields = hs.record_fields(self.source, written)
                except hs.Unsupported:
                    raise refused
                # Every field is of a type an input can have; the field names become the selectors.
                if written in self.reading:
                    raise hs.Unsupported('A record that holds itself: ' + written)
                # A field of a type no input can have stays in the record without a value: its selector refuses.
                readable = []
                self.reading.add(written)
                try:
                    for field, of in fields:
                        try:
                            kind = self.kind(of)
                        except hs.Unsupported:
                            continue
                        if not (kind.startswith(('Set ', 'Either ', 'record ')) or kind in ('Left', 'Error', 'Bytes')):
                            readable.append((field, of))
                finally:
                    self.reading.discard(written)
                if any(field in self.names or field in hs.builtins() or hs.taken(field) for field, _ in fields):
                    raise hs.Unsupported('Unsupported field in ' + written)
                self.records[written] = readable
                self.names.update({field: hs.selector(written, field) for field, _ in fields})
                return hs.record(written)
            self.types[written] = names
            values = hs.enumeration(written, self.types[written])
            if set(values) & set(self.names):
                raise hs.Unsupported('Constructor name used twice: ' + written)
            self.names.update(values)
        return hs.data(written)

    def servant(self):
        """Let the bodies name Servant's errors: `errNNN`, alone or with `errBody` replaced.

        The names are Servant's only when the module imports Servant whole and without a qualifier:
        another definition of one of them in scope would then be an ambiguity GHC refuses.
        A literal body needs string literals enabled; the UTF-8 bytes of a text are read only
        under the qualifiers BL and TE of the lazy byte strings and of Data.Text.Encoding.
        """
        if '__errors__' in self.names:
            return
        listed = [names for names in re.findall(r'(?m)^import +Servant(?:\.Server)? +\(([^\n]*)\)$', self.text)]
        whole = re.search(r'(?m)^import +Servant(?:\.Server)?$', self.text)
        allowed = frozenset(name.strip() for names in listed for name in re.sub(r'\([^()]*\)', '', names).split(','))
        if not (whole or 'ServerError' in allowed) \
                or re.search(r"(?m)^(?:err[0-9]+|errBody)\b(?!')", self.text) \
                or re.search(r'(?m)^(?:type|data|newtype) +ServerError\b', self.text) \
                or not re.search(r'\{-#\s*LANGUAGE\b[^#]*\bOverloadedStrings\b[^#]*#-\}', self.source):
            raise hs.Unsupported('ServerError must be the error of Servant, imported whole, with string literals enabled')
        self.names['__errors__'] = True if whole else allowed
        if all(len(re.findall(r'(?m)^import +qualified +' + module + r' +as +' + alias + r'$', self.text)) == 1
               and len(re.findall(r'\bas +' + alias + r'\b', self.text)) == 1
               for module, alias in ((r'Data\.ByteString\.Lazy', 'BL'), (r'Data\.Text\.Encoding', 'TE'))):
            self.names['__utf8__'] = True
            self.names.update(hs.encodings())

    def signature(self, name):
        """Kinds of the parameters and of the result, from the one-line type signature."""
        found = re.findall(r'(?m)^' + re.escape(name) + r' :: ([^\n=]+)$', self.text)
        if not found:
            # The signature laid out over several lines: the type follows on indented lines.
            found = [' '.join(written.split()) for written in re.findall(
                r'(?m)^' + re.escape(name) + r'[ \t]*\n[ \t]+::((?:[^\n=]*\n[ \t]+)*[^\n=]*)$', self.text)]
        if len(found) != 1 or '=>' in found[0] or len(re.findall(r'(?m)^' + re.escape(name) + r'\s*(?:\n\s+)?::', self.text)) != 1:
            raise hs.Unsupported('Expected one plain signature of ' + name)
        kinds = [self.kind(part) for part in found[0].split(' -> ')]
        return kinds[:-1], kinds[-1]

    def variable(self, name, written):
        """A named input of the given written type, ranging over the whole type."""
        import z3
        kind = self.kind(written)
        if kind.startswith('record '):
            # One input for every field. A text field is read as characters, like text_input.
            fields = {}
            for field, of in self.records[kind[len('record '):]]:
                inner = self.kind(of)
                fields[field] = (self.text_input(name + '_' + field) if inner == 'Text'
                                 else self.optional_text_input(name + '_' + field) if inner == 'Maybe Text'
                                 else self.variable(name + '_' + field, of))
            return hs.Value(hs.Fields(fields), kind)
        if kind == 'Bool':
            return hs.Value(z3.Bool(name), kind)
        if kind == 'Text':
            return hs.Value(z3.String(name), kind)
        if kind.startswith(('Set ', 'Either ')) or kind in ('Left', 'Error', 'Bytes'):
            raise hs.Unsupported('A set or a result that may be refused cannot be an input')
        if kind.startswith('Maybe '):
            payload = z3.String(name) if kind == 'Maybe Text' else z3.Int(name)
            self._range(payload, kind[len('Maybe '):])
            return hs.Value((z3.Bool('has_' + name), payload), kind)
        term = z3.Int(name)
        self._range(term, kind)
        return hs.Value(term, kind)

    def text_input(self, name):
        """A named text input read as characters: any length, every character any code point.

        The functions of Data.Text are read on such a text. `variable` gives a text that
        can only be compared with string literals.
        """
        self.strict_text()
        return self.texts.variable(name)

    def optional_text_input(self, name):
        """A named optional text input: absent, or a text read as characters."""
        import z3
        self.strict_text()
        return hs.Value((z3.Bool('has_' + name), self.texts.variable(name).term), 'Maybe Text')

    def given(self, value, kind):
        """An argument written as a literal, at the declared type of the parameter it is given for."""
        import z3
        if value.kind == 'literal' and kind in NUMBERS:
            if kind in hs.FIXED and not LOW <= value.term.as_long() <= HIGH:
                raise hs.Unsupported('Literal argument outside the 64-bit range')
            return hs.Value(value.term, kind)
        if value.kind == kind == 'Text' and hs.written(value) is not None:
            # A literal text, as the run of its characters: the functions of Data.Text read it.
            return hs.Value(hs.run_of(value.term), 'Text')
        return value

    def strict_text(self):
        """Require the strict text type, under its own name or as T.Text."""
        try:
            self.kind('Text')
        except hs.Unsupported:
            self.kind('T.Text')

    def _range(self, term, kind):
        if kind in hs.FIXED:
            self.constraints += [term >= LOW, term <= HIGH]
        elif kind == 'Char':
            self.constraints += [term >= 0, term <= 0x10FFFF]
        elif kind.startswith('data '):
            self.constraints += [term >= 0, term < len(self.types[kind[len('data '):]])]

    def constructor(self, name):
        value = self.names.get(name)
        if not isinstance(value, hs.Value) or not value.kind.startswith('data '):
            raise hs.Unsupported('Unknown constructor: ' + name)
        return value.term

    def domain(self):
        import z3
        return z3.And(*self.constraints) if self.constraints else z3.BoolVal(True)

    def call(self, name, *arguments):
        """Value of the top-level definition `name` applied to argument Values of its declared types."""
        parameters, result = self.signature(name)
        if [argument.kind for argument in arguments] != parameters or any(a.inferred for a in arguments):
            raise hs.Unsupported('Arguments do not match the signature of ' + name)
        if 'Set.' in repr(hs.structured(self.source, name)) and (
                len(re.findall(r'(?m)^import qualified Data\.Set as Set$', self.text)) != 1
                or len(re.findall(r'\bas +Set\b', self.text)) != 1):
            raise hs.Unsupported('Set must be the qualified name of Data.Set')
        if 'Set.' in repr(hs.structured(self.source, name)):
            # Every constructor the body can name belongs to a type read so far.
            for written in self.types:
                hs.ordered(self.source, written)
        if result.startswith('record '):
            raise hs.Unsupported('A record is read only as an input, not as a result')
        value = hs.function(self.source, name, list(arguments), self.names, result, self.domain())
        if result == 'Left' or result.startswith('Either '):
            # The refusals are of the declared type: texts for Either Text, errors of Servant otherwise.
            written = re.findall(r'(?m)^' + re.escape(name) + r'\s*(?:\n\s+)?::[^=]*?\bEither\s+(ServerError|Text|T\.Text)\b', self.text)
            given = hs.statuses(value.term[0] if result == 'Left' else value.term[2])
            allowed = {0, hs.TOLD} if written != ['ServerError'] else {0} | set(range(100, 600))
            if len(written) != 1 or not given <= allowed:
                raise hs.Unsupported('Refusals of another type than the declared one in ' + name)
        return value

    def use(self, *names):
        """Let the bodies read later refer to these other top-level definitions of the module."""
        for name in names:
            parameters, _ = self.signature(name)
            if name in self.names:
                raise hs.Unsupported('Name used twice: ' + name)
            if parameters:
                self.names[name] = hs.Function(len(parameters), lambda *values, name=name, kinds=tuple(parameters): self.call(
                    name, *[self.given(value, kind) for value, kind in zip(values, kinds)]))
            else:
                self.names[name] = self.call(name)


def problems(build, mutations):
    """Problem generator for smt_suite.run from a producer's build function and source mutations.

    build(module) returns (claims, witnesses): negated claims that must be unsatisfiable and
    witnesses that must be satisfiable, both conjoined with the variables' ranges. Each
    mutation (name, old, new, claim) must apply exactly once and make that claim fail.
    """
    def generate(source):
        import z3
        module = Module(source)
        claims, witnesses = build(module)
        domain = module.domain()
        return ({name: z3.And(domain, formula) for name, formula in claims.items()},
                {name: z3.And(domain, formula) for name, formula in witnesses.items()})

    def run(source):
        claims, witnesses = generate(source)
        for name, formula in claims.items():
            yield name, formula, 'unsat'
        for name, formula in witnesses.items():
            yield 'witness-' + name, formula, 'sat'
        for name, old, new, claim in mutations:
            if source.count(old) != 1 or old == new:
                raise ValueError('Source mutation did not apply: ' + name)
            yield 'control-' + name, generate(source.replace(old, new))[0][claim], 'sat'
    return run


def main(description, contract, script, logic, generator):
    parser = argparse.ArgumentParser(description=description)
    parser.add_argument('--output', type=Path, required=True)
    return smt_suite.run(parser.parse_args().output.resolve(), contract, script, logic, generator)
