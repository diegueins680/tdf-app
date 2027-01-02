#!/usr/bin/env python3
"""Source-derived contract of internalReportTypeForCategoryCode in TDF.ServerFeedback.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. An unrecognized shape
fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-feedback-internal-report-type-for-category-code-function.json'
SCRIPT = 'scripts/verify-server-feedback-internal-report-type-for-category-code.py'
SOURCE = 'tdf-hq/src/TDF/ServerFeedback.hs'
MUTATIONS = (
    ('changed-literal-1',
     'internalReportTypeForCategoryCode rawCode = case T.toLower (T.strip rawCode) of\n  "bug" -> Just "error"\n  "suggestion" -> Just "suggestion"\n  "idea" -> Just "idea"\n  "question" -> Just "question"\n  "accessibility" -> Just "accessibility"\n  "permissions" -> Just "permissions"\n  "performance" -> Just "performance"\n  "content_translation" -> Just "content_translation"\n  _ -> Nothing',
     'internalReportTypeForCategoryCode rawCode = case T.toLower (T.strip rawCode) of\n  "bugx" -> Just "error"\n  "suggestion" -> Just "suggestion"\n  "idea" -> Just "idea"\n  "question" -> Just "question"\n  "accessibility" -> Just "accessibility"\n  "permissions" -> Just "permissions"\n  "performance" -> Just "performance"\n  "content_translation" -> Just "content_translation"\n  _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'internalReportTypeForCategoryCode rawCode = case T.toLower (T.strip rawCode) of\n  "bug" -> Just "error"\n  "suggestion" -> Just "suggestion"\n  "idea" -> Just "idea"\n  "question" -> Just "question"\n  "accessibility" -> Just "accessibility"\n  "permissions" -> Just "permissions"\n  "performance" -> Just "performance"\n  "content_translation" -> Just "content_translation"\n  _ -> Nothing',
     'internalReportTypeForCategoryCode rawCode = case T.toLower (T.strip rawCode) of\n  "ug" -> Just "error"\n  "suggestion" -> Just "suggestion"\n  "idea" -> Just "idea"\n  "question" -> Just "question"\n  "accessibility" -> Just "accessibility"\n  "permissions" -> Just "permissions"\n  "performance" -> Just "performance"\n  "content_translation" -> Just "content_translation"\n  _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('internalReportTypeForCategoryCode', value)
    has, payload = found.term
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
        'case-1': z3.And(is_('bug'), z3.Not(z3.And(has, same(payload, 'error')))),
        'case-2': z3.And(z3.Not(is_('bug')), is_('suggestion'), z3.Not(z3.And(has, same(payload, 'suggestion')))),
        'case-3': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), is_('idea'), z3.Not(z3.And(has, same(payload, 'idea')))),
        'case-4': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), is_('question'), z3.Not(z3.And(has, same(payload, 'question')))),
        'case-5': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), z3.Not(is_('question')), is_('accessibility'), z3.Not(z3.And(has, same(payload, 'accessibility')))),
        'case-6': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), z3.Not(is_('question')), z3.Not(is_('accessibility')), is_('permissions'), z3.Not(z3.And(has, same(payload, 'permissions')))),
        'case-7': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), z3.Not(is_('question')), z3.Not(is_('accessibility')), z3.Not(is_('permissions')), is_('performance'), z3.Not(z3.And(has, same(payload, 'performance')))),
        'case-8': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), z3.Not(is_('question')), z3.Not(is_('accessibility')), z3.Not(is_('permissions')), z3.Not(is_('performance')), is_('content_translation'), z3.Not(z3.And(has, same(payload, 'content_translation')))),
        'other-texts': z3.And(z3.Not(is_('bug')), z3.Not(is_('suggestion')), z3.Not(is_('idea')), z3.Not(is_('question')), z3.Not(is_('accessibility')), z3.Not(is_('permissions')), z3.Not(is_('performance')), z3.Not(is_('content_translation')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('bug')), z3.And(has, same(payload, 'error'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('  suggestion')), z3.And(has, same(payload, 'suggestion'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('idea')), z3.And(has, same(payload, 'idea'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
