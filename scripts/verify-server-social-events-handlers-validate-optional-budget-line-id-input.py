#!/usr/bin/env python3
"""Source-derived contract of validateOptionalBudgetLineIdInput in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length, and may be absent. The functions of Data.Text the body uses are read as
the text package defines them on such a sequence, and characters are compared
by code point. The result is read as a part of the input: where it starts and
how long it is. A refusal is an error of Servant: its status is the number in
the name of the error, and its message is the body, read as text (a literal
body is ASCII, so its bytes are its characters). The tests of Data.Char are
read from the tables of base-4.20.2.0. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-optional-budget-line-id-input-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-optional-budget-line-id-input.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateOptionalBudgetLineIdInput Nothing = Right Nothing\nvalidateOptionalBudgetLineIdInput (Just raw)\n    | T.null stripped =\n        Left\n            err400\n                { errBody = "budgetLineId must be omitted or null when no budget line should be linked"\n                }\n    | otherwise = Right (Just stripped)\n  where\n    stripped = T.strip raw',
     'validateOptionalBudgetLineIdInput Nothing = Right Nothing\nvalidateOptionalBudgetLineIdInput (Just raw)\n    | T.null stripped =\n        Left\n            err400\n                { errBody = "budgetLineId must be omitted or null when no budget line should be linked"\n                }\n    | otherwise = Right (Just stripped)\n  where\n    stripped = T.stripStart raw', 'result-text'),
    ('take-1-for-strip',
     'validateOptionalBudgetLineIdInput Nothing = Right Nothing\nvalidateOptionalBudgetLineIdInput (Just raw)\n    | T.null stripped =\n        Left\n            err400\n                { errBody = "budgetLineId must be omitted or null when no budget line should be linked"\n                }\n    | otherwise = Right (Just stripped)\n  where\n    stripped = T.strip raw',
     'validateOptionalBudgetLineIdInput Nothing = Right Nothing\nvalidateOptionalBudgetLineIdInput (Just raw)\n    | T.null stripped =\n        Left\n            err400\n                { errBody = "budgetLineId must be omitted or null when no budget line should be linked"\n                }\n    | otherwise = Right (Just stripped)\n  where\n    stripped = T.take 1 raw', 'present-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.optional_text_input('value')
    given, text = value.term
    found = m.call('validateOptionalBudgetLineIdInput', value)
    accepted, payload, status, body = found.term
    present, result = z3.And(accepted, payload[0]), payload[1]
    whole = result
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
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'present-when': present != z3.And(given, z3.And(some(text, given_needed_1))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(result.length >= 1, z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'without-a-text': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'never-empty-handed': z3.And(given, accepted, z3.Not(payload[0])),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('budgetLineId must be omitted or null when no budget line should be linked')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(given, z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('budgetLineId must be omitted or null when no budget line should be linked')]), given, same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
