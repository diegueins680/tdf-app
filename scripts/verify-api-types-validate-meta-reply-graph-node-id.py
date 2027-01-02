#!/usr/bin/env python3
"""Source-derived contract of validateMetaReplyGraphNodeId and isMetaReplyGraphNodeIdChar and isMetaReplyGraphNodeIdAtom in TDF.API.Types.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. isMetaReplyGraphNodeIdChar, isMetaReplyGraphNodeIdAtom are
read from the same module. An unrecognized shape fails closed. What callers do
with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-types-validate-meta-reply-graph-node-id-function.json'
SCRIPT = 'scripts/verify-api-types-validate-meta-reply-graph-node-id.py'
SOURCE = 'tdf-hq/src/TDF/API/Types.hs'
MUTATIONS = (
    ('changed-test-f7d8',
     'validateMetaReplyGraphNodeId senderId\n  | not (T.any isMetaReplyGraphNodeIdAtom senderId)\n      || T.any (not . isMetaReplyGraphNodeIdChar) senderId =\n      Left\n        ( "senderId must be a Graph node id using only ASCII letters, numbers, "\n            <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        )\n  | otherwise =\n      Right senderId',
     'validateMetaReplyGraphNodeId senderId\n  | not (T.any isMetaReplyGraphNodeIdAtom senderId)\n      || T.any (isMetaReplyGraphNodeIdChar) senderId =\n      Left\n        ( "senderId must be a Graph node id using only ASCII letters, numbers, "\n            <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        )\n  | otherwise =\n      Right senderId', 'present-when'),
    ('changed-message-476d',
     'validateMetaReplyGraphNodeId senderId\n  | not (T.any isMetaReplyGraphNodeIdAtom senderId)\n      || T.any (not . isMetaReplyGraphNodeIdChar) senderId =\n      Left\n        ( "senderId must be a Graph node id using only ASCII letters, numbers, "\n            <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        )\n  | otherwise =\n      Right senderId',
     'validateMetaReplyGraphNodeId senderId\n  | not (T.any isMetaReplyGraphNodeIdAtom senderId)\n      || T.any (not . isMetaReplyGraphNodeIdChar) senderId =\n      Left\n        ( "senderId must be a Graph node id using only ASCII letters, numbers, x"\n            <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        )\n  | otherwise =\n      Right senderId', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isMetaReplyGraphNodeIdChar')
    m.use('isMetaReplyGraphNodeIdAtom')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateMetaReplyGraphNodeId', value)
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
    given_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    result_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    claims = {
        'present-when': present != z3.And(every(text, given_allowed), some(text, given_needed_1)),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(before == 0, text.length - before - result.length == 0))),
        'result-text': z3.And(present, z3.Not(z3.And(every(result, result_allowed), some(result, result_needed_1)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit("senderId must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number")])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit("senderId must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number")]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
