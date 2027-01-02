#!/usr/bin/env python3
"""Source-derived contract of validatePartySelectorKind in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-party-selector-kind-function.json'
SCRIPT = 'scripts/verify-server-validate-party-selector-kind.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validatePartySelectorKind raw =\n  case T.toLower (T.strip (fromMaybe "any" raw)) of\n    "any" -> Right "any"\n    "person" -> Right "person"\n    "organization" -> Right "organization"\n    _ -> Left err400 { errBody = "kind must be any, person, or organization" }',
     'validatePartySelectorKind raw =\n  case T.toLower (T.strip (fromMaybe "anyx" raw)) of\n    "any" -> Right "any"\n    "person" -> Right "person"\n    "organization" -> Right "organization"\n    _ -> Left err400 { errBody = "kind must be any, person, or organization" }', 'no-text'),
    ('changed-literal-2',
     'validatePartySelectorKind raw =\n  case T.toLower (T.strip (fromMaybe "any" raw)) of\n    "any" -> Right "any"\n    "person" -> Right "person"\n    "organization" -> Right "organization"\n    _ -> Left err400 { errBody = "kind must be any, person, or organization" }',
     'validatePartySelectorKind raw =\n  case T.toLower (T.strip (fromMaybe "any" raw)) of\n    "any" -> Right "any"\n    "personx" -> Right "person"\n    "organization" -> Right "organization"\n    _ -> Left err400 { errBody = "kind must be any, person, or organization" }', 'case-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validatePartySelectorKind', optional)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(ok, same(payload, 'any')))),
        'case-1': z3.And(given, z3.And(is_('any'), z3.Not(z3.And(ok, same(payload, 'any'))))),
        'case-2': z3.And(given, z3.And(z3.Not(is_('any')), is_('person'), z3.Not(z3.And(ok, same(payload, 'person'))))),
        'case-3': z3.And(given, z3.And(z3.Not(is_('any')), z3.Not(is_('person')), is_('organization'), z3.Not(z3.And(ok, same(payload, 'organization'))))),
        'other-texts': z3.And(given, z3.And(z3.Not(is_('any')), z3.Not(is_('person')), z3.Not(is_('organization')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'kind must be any, person, or organization'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('any')), z3.And(ok, same(payload, 'any'))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('person')), z3.And(ok, same(payload, 'person'))),
        'text-3': z3.And(given, fc.hs.same_text(value, lit('organization')), z3.And(ok, same(payload, 'organization'))),
        'no-text': z3.And(z3.Not(given), z3.And(ok, same(payload, 'any'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
