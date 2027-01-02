#!/usr/bin/env python3
"""Source-derived contract of validateInstagramRecipientId and isGraphNodeIdChar and isGraphNodeIdAtom and nonEmptyText in TDF.Services.InstagramMessaging.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is a text, its message; the translator writes -1 where an error would
have its status. The tests of Data.Char are read from the tables of
base-4.20.2.0. isGraphNodeIdChar, isGraphNodeIdAtom, nonEmptyText are read from
the same module. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/services-instagram-messaging-validate-instagram-recipient-id-function.json'
SCRIPT = 'scripts/verify-services-instagram-messaging-validate-instagram-recipient-id.py'
SOURCE = 'tdf-hq/src/TDF/Services/InstagramMessaging.hs'
MUTATIONS = (
    ('1-length-for-length',
     'validateInstagramRecipientId rawRecipientId =\n  case nonEmptyText rawRecipientId of\n    Nothing ->\n      Left "Instagram recipient id requerido"\n    Just recipientId\n      | T.any isSpace recipientId ->\n          Left "Instagram recipient id must not contain whitespace"\n      | T.any isControl recipientId ->\n          Left "Instagram recipient id must not contain control characters"\n      | T.length recipientId > 256 ->\n          Left "Instagram recipient id must be 256 characters or fewer"\n      | not (T.any isGraphNodeIdAtom recipientId)\n          || T.any (not . isGraphNodeIdChar) recipientId ->\n          Left\n            ( "Instagram recipient id must be a Graph node id using only "\n                <> "ASCII letters, numbers, \'.\', \'_\' or \'-\' with at least one "\n                <> "letter or number (256 chars max)"\n            )\n      | otherwise ->\n          Right recipientId',
     'validateInstagramRecipientId rawRecipientId =\n  case nonEmptyText rawRecipientId of\n    Nothing ->\n      Left "Instagram recipient id requerido"\n    Just recipientId\n      | T.any isSpace recipientId ->\n          Left "Instagram recipient id must not contain whitespace"\n      | T.any isControl recipientId ->\n          Left "Instagram recipient id must not contain control characters"\n      | 1 + T.length recipientId > 256 ->\n          Left "Instagram recipient id must be 256 characters or fewer"\n      | not (T.any isGraphNodeIdAtom recipientId)\n          || T.any (not . isGraphNodeIdChar) recipientId ->\n          Left\n            ( "Instagram recipient id must be a Graph node id using only "\n                <> "ASCII letters, numbers, \'.\', \'_\' or \'-\' with at least one "\n                <> "letter or number (256 chars max)"\n            )\n      | otherwise ->\n          Right recipientId', 'result-text'),
    ('changed-message-d257',
     'validateInstagramRecipientId rawRecipientId =\n  case nonEmptyText rawRecipientId of\n    Nothing ->\n      Left "Instagram recipient id requerido"\n    Just recipientId\n      | T.any isSpace recipientId ->\n          Left "Instagram recipient id must not contain whitespace"\n      | T.any isControl recipientId ->\n          Left "Instagram recipient id must not contain control characters"\n      | T.length recipientId > 256 ->\n          Left "Instagram recipient id must be 256 characters or fewer"\n      | not (T.any isGraphNodeIdAtom recipientId)\n          || T.any (not . isGraphNodeIdChar) recipientId ->\n          Left\n            ( "Instagram recipient id must be a Graph node id using only "\n                <> "ASCII letters, numbers, \'.\', \'_\' or \'-\' with at least one "\n                <> "letter or number (256 chars max)"\n            )\n      | otherwise ->\n          Right recipientId',
     'validateInstagramRecipientId rawRecipientId =\n  case nonEmptyText rawRecipientId of\n    Nothing ->\n      Left "Instagram recipient id requeridox"\n    Just recipientId\n      | T.any isSpace recipientId ->\n          Left "Instagram recipient id must not contain whitespace"\n      | T.any isControl recipientId ->\n          Left "Instagram recipient id must not contain control characters"\n      | T.length recipientId > 256 ->\n          Left "Instagram recipient id must be 256 characters or fewer"\n      | not (T.any isGraphNodeIdAtom recipientId)\n          || T.any (not . isGraphNodeIdChar) recipientId ->\n          Left\n            ( "Instagram recipient id must be a Graph node id using only "\n                <> "ASCII letters, numbers, \'.\', \'_\' or \'-\' with at least one "\n                <> "letter or number (256 chars max)"\n            )\n      | otherwise ->\n          Right recipientId', 'refusals'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isGraphNodeIdChar')
    m.use('isGraphNodeIdAtom')
    m.use('nonEmptyText')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateInstagramRecipientId', value)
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
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95), (97, 122))])
    result_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (65, 90), (97, 122))])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(some(text, given_needed_1)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed), some(result, result_needed_1)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(-1, [lit('Instagram recipient id must be 256 characters or fewer')]), refusal(-1, [lit("Instagram recipient id must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number (256 chars max)")]), refusal(-1, [lit('Instagram recipient id must not contain control characters')]), refusal(-1, [lit('Instagram recipient id must not contain whitespace')]), refusal(-1, [lit('Instagram recipient id requerido')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' 9'), same(whole, '9')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(-1, [lit('Instagram recipient id must be 256 characters or fewer')]), same(text, '00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(-1, [lit("Instagram recipient id must be a Graph node id using only ASCII letters, numbers, '.', '_' or '-' with at least one letter or number (256 chars max)")]), same(text, ':')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(-1, [lit('Instagram recipient id must not contain control characters')]), z3.BoolVal(True)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
