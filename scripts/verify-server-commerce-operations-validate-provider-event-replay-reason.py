#!/usr/bin/env python3
"""Source-derived contract of validateProviderEventReplayReason in TDF.Server.CommerceOperations.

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

CONTRACT = 'formal/system/server-commerce-operations-validate-provider-event-replay-reason-function.json'
SCRIPT = 'scripts/verify-server-commerce-operations-validate-provider-event-replay-reason.py'
SOURCE = 'tdf-hq/src/TDF/Server/CommerceOperations.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateProviderEventReplayReason rawReason =\n  let reason = T.strip rawReason\n  in if T.length reason < 8 || T.length reason > 500\n       then Left "Replay reason must contain 8 to 500 characters"\n       else if T.any isControl reason\n         then Left "Replay reason contains unsupported control characters"\n         else Right reason',
     'validateProviderEventReplayReason rawReason =\n  let reason = T.stripStart rawReason\n  in if T.length reason < 8 || T.length reason > 500\n       then Left "Replay reason must contain 8 to 500 characters"\n       else if T.any isControl reason\n         then Left "Replay reason contains unsupported control characters"\n         else Right reason', 'result-text'),
    ('drop-1-for-strip',
     'validateProviderEventReplayReason rawReason =\n  let reason = T.strip rawReason\n  in if T.length reason < 8 || T.length reason > 500\n       then Left "Replay reason must contain 8 to 500 characters"\n       else if T.any isControl reason\n         then Left "Replay reason contains unsupported control characters"\n         else Right reason',
     'validateProviderEventReplayReason rawReason =\n  let reason = T.drop 1 rawReason\n  in if T.length reason < 8 || T.length reason > 500\n       then Left "Replay reason must contain 8 to 500 characters"\n       else if T.any isControl reason\n         then Left "Replay reason contains unsupported control characters"\n         else Right reason', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('validateProviderEventReplayReason', value)
    accepted, payload, status, body = found.term
    present, result = accepted, payload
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
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Control'])))
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Control'])))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(text.length >= 8, some(text, given_needed_1), some(text, given_needed_2)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 8, result.length <= 500), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('Replay reason contains unsupported control characters')]), refusal(-1, [lit('Replay reason must contain 8 to 500 characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' 99999999'), same(whole, '99999999')),
        'another-result': z3.And(present, same(text, 'aaaaaaa0'), same(whole, 'aaaaaaa0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('Replay reason contains unsupported control characters')]), z3.BoolVal(True)),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit('Replay reason must contain 8 to 500 characters')]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
