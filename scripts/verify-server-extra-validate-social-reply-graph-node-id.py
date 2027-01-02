#!/usr/bin/env python3
"""Source-derived contract of validateSocialReplyGraphNodeId and isGraphNodeIdChar and isGraphNodeIdAtom in TDF.ServerExtra.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). isGraphNodeIdChar, isGraphNodeIdAtom are read
from the same module. An unrecognized shape fails closed. What callers do with
the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-validate-social-reply-graph-node-id-function.json'
SCRIPT = 'scripts/verify-server-extra-validate-social-reply-graph-node-id.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('changed-test-f7d8',
     'validateSocialReplyGraphNodeId senderId\n  | not (T.any isGraphNodeIdAtom senderId)\n      || T.any (not . isGraphNodeIdChar) senderId =\n      Left err400\n        { errBody =\n            "senderId must be a Graph node id using only ASCII letters, numbers, "\n              <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        }\n  | otherwise =\n      Right senderId',
     'validateSocialReplyGraphNodeId senderId\n  | not (T.any isGraphNodeIdAtom senderId)\n      || T.any (isGraphNodeIdChar) senderId =\n      Left err400\n        { errBody =\n            "senderId must be a Graph node id using only ASCII letters, numbers, "\n              <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        }\n  | otherwise =\n      Right senderId', 'present-when'),
    ('err422-for-err400',
     'validateSocialReplyGraphNodeId senderId\n  | not (T.any isGraphNodeIdAtom senderId)\n      || T.any (not . isGraphNodeIdChar) senderId =\n      Left err400\n        { errBody =\n            "senderId must be a Graph node id using only ASCII letters, numbers, "\n              <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        }\n  | otherwise =\n      Right senderId',
     'validateSocialReplyGraphNodeId senderId\n  | not (T.any isGraphNodeIdAtom senderId)\n      || T.any (not . isGraphNodeIdChar) senderId =\n      Left err422\n        { errBody =\n            "senderId must be a Graph node id using only ASCII letters, numbers, "\n              <> "\'.\', \'_\' or \'-\' with at least one letter or number"\n        }\n  | otherwise =\n      Right senderId', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isGraphNodeIdChar')
    m.use('isGraphNodeIdAtom')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateSocialReplyGraphNodeId', value)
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
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit("senderId must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number")])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit("senderId must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number")]), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
