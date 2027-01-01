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
RESERVED = ('max', 'min', 'not', 'otherwise', 'toInteger', 'fromInteger', 'even', 'odd', 'elem', 'div',
            'Just', 'Nothing', 'True', 'False', 'maxBound', 'minBound')


def check_context(text, source):
    """Refuse a module whose own declarations could change what the read expressions mean."""
    for pragma in re.findall(r'\{-#\s*(?:LANGUAGE|OPTIONS_GHC|OPTIONS)\b([^#]*)#-\}', source):
        if re.search(r'\b(NoImplicitPrelude|RebindableSyntax|CPP|OverloadedLists|Strict|QuasiQuotes|TemplateHaskell)\b'
                     r'|-X|-cpp|-F', pragma):
            raise hs.Unsupported('Module replaces the Prelude or changes the meaning of expressions')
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
        self.names, self.constraints, self.types = {}, [], {}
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
        inner = re.fullmatch(r"Maybe ([A-Z][A-Za-z0-9_']*)", written)
        if inner:
            kind = self.kind(inner.group(1))
            if kind == 'Bool':
                raise hs.Unsupported('Maybe Bool is not supported')
            return hs.optional(kind)
        if not re.fullmatch(r"[A-Z][A-Za-z0-9_']*", written):
            raise hs.Unsupported('Unsupported type: ' + written)
        if written not in self.types:
            self.types[written] = hs.constructors(self.source, written)
            values = hs.enumeration(written, self.types[written])
            if set(values) & set(self.names):
                raise hs.Unsupported('Constructor name used twice: ' + written)
            self.names.update(values)
        return hs.data(written)

    def signature(self, name):
        """Kinds of the parameters and of the result, from the one-line type signature."""
        found = re.findall(r'(?m)^' + re.escape(name) + r' :: ([^\n=]+)$', self.text)
        if len(found) != 1 or '=>' in found[0]:
            raise hs.Unsupported('Expected one plain one-line signature of ' + name)
        kinds = [self.kind(part) for part in found[0].split(' -> ')]
        return kinds[:-1], kinds[-1]

    def variable(self, name, written):
        """A named input of the given written type, ranging over the whole type."""
        import z3
        kind = self.kind(written)
        if kind == 'Bool':
            return hs.Value(z3.Bool(name), kind)
        if kind == 'Text':
            return hs.Value(z3.String(name), kind)
        if kind.startswith('Set '):
            raise hs.Unsupported('A set cannot be an input')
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
        self.kind('Text')
        return self.texts.variable(name)

    def optional_text_input(self, name):
        """A named optional text input: absent, or a text read as characters."""
        import z3
        self.kind('Text')
        return hs.Value((z3.Bool('has_' + name), self.texts.variable(name).term), 'Maybe Text')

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
        return hs.function(self.source, name, list(arguments), self.names, result, self.domain())

    def use(self, *names):
        """Let the bodies read later refer to these other top-level definitions of the module."""
        for name in names:
            parameters, _ = self.signature(name)
            if name in self.names:
                raise hs.Unsupported('Name used twice: ' + name)
            if parameters:
                self.names[name] = hs.Function(len(parameters), lambda *values, name=name: self.call(name, *values))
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
