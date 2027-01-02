#!/usr/bin/env python3
"""Source-derived contract of validateBudgetLineTypeInput and parseBudgetLineType in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). parseBudgetLineType is read from the same module. An unrecognized
shape fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-budget-line-type-input-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-budget-line-type-input.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateBudgetLineTypeInput raw =\n    case parseBudgetLineType raw of\n        Just lineTypeVal -> Right lineTypeVal\n        Nothing -> Left err400{errBody = "budget line type must be income or expense"}',
     'validateBudgetLineTypeInput raw =\n    case parseBudgetLineType raw of\n        Just lineTypeVal -> Right lineTypeVal\n        Nothing -> Left err400{errBody = "budget line type must be income or expensex"}', 'other-texts'),
    ('changed-source-2',
     'validateBudgetLineTypeInput raw =\n    case parseBudgetLineType raw of\n        Just lineTypeVal -> Right lineTypeVal\n        Nothing -> Left err400{errBody = "budget line type must be income or expense"}',
     'validateBudgetLineTypeInput raw =\n    case parseBudgetLineType (T.drop 1 raw) of\n        Just lineTypeVal -> Right lineTypeVal\n        Nothing -> Left err400{errBody = "budget line type must be income or expense"}', 'case-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('parseBudgetLineType')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateBudgetLineTypeInput', value)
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
        'case-1': z3.And(is_('income'), z3.Not(z3.And(ok, same(payload, 'income')))),
        'case-2': z3.And(z3.Not(is_('income')), is_('expense'), z3.Not(z3.And(ok, same(payload, 'expense')))),
        'other-texts': z3.And(z3.Not(is_('income')), z3.Not(is_('expense')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'budget line type must be income or expense')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('income')), z3.And(ok, same(payload, 'income'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('expense')), z3.And(ok, same(payload, 'expense'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('')), z3.And(z3.Not(ok), status == 400, same(body, 'budget line type must be income or expense'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
