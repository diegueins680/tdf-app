#!/usr/bin/env python3
"""Source-derived contract of validateCampaignAutomationStatus in TDF.CampaignAutomation.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/campaign-automation-validate-campaign-automation-status-function.json'
SCRIPT = 'scripts/verify-campaign-automation-validate-campaign-automation-status.py'
SOURCE = 'tdf-hq/src/TDF/CampaignAutomation.hs'
MUTATIONS = (
    ('drop-1-for-strip',
     'validateCampaignAutomationStatus rawStatus =\n  let status = T.toLower (T.strip rawStatus)\n  in if status `elem` ["draft", "active", "paused", "completed"]\n       then Right status\n       else Left "status must be draft, active, paused, or completed"',
     'validateCampaignAutomationStatus rawStatus =\n  let status = T.toLower (T.drop 1 rawStatus)\n  in if status `elem` ["draft", "active", "paused", "completed"]\n       then Right status\n       else Left "status must be draft, active, paused, or completed"', 'dropped-characters'),
    ('to-case-fold-for-to-lower',
     'validateCampaignAutomationStatus rawStatus =\n  let status = T.toLower (T.strip rawStatus)\n  in if status `elem` ["draft", "active", "paused", "completed"]\n       then Right status\n       else Left "status must be draft, active, paused, or completed"',
     'validateCampaignAutomationStatus rawStatus =\n  let status = T.toCaseFold (T.strip rawStatus)\n  in if status `elem` ["draft", "active", "paused", "completed"]\n       then Right status\n       else Left "status must be draft, active, paused, or completed"', 'converted-result'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('validateCampaignAutomationStatus', value)
    accepted, payload, status, body = found.term
    present, result = accepted, payload
    whole = result
    result = whole.source
    made = lambda c: fc.hs.converted_characters(whole.mapping, c)
    same_outputs = lambda one, other: z3.And(one[0] == other[0], *[z3.Implies(one[0] > k, one[1][k] == other[1][k]) for k in range(3)])
    before = result.offset - text.offset
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    same = lambda run, characters: fc.hs.same_text(fc.hs.Value(run, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(status == code, same_runs(body, pieces))
    tables = fc.hs.unicode_tables()
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(text.length >= 5, some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 5, result.length <= 9), every(result, result_allowed)))),
        'converted-result': z3.And(present, z3.Not(every(result, lambda c: same_outputs(made(c), fc.hs.converted_characters('toLower', c))))),
        'settled-result': z3.And(present, z3.Not(every(result, fc.hs.converted_test(whole.mapping, lambda c: z3.Not(fc.hs.within(c, fc.hs.changed_by('toLower'))), True)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('status must be draft, active, paused, or completed')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'draft '), same(whole, 'draft')),
        'another-result': z3.And(present, same(text, 'draft'), same(whole, 'draft')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('status must be draft, active, paused, or completed')]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
