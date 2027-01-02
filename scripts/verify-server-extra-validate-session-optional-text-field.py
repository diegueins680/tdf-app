#!/usr/bin/env python3
"""Source-derived contract of validateSessionOptionalTextField and isUnsafeSessionRequiredTextChar and maxSessionRequiredTextChars in TDF.ServerExtra.

The text ranges over every finite sequence of Unicode code points, of any
length, and may be absent. The functions of Data.Text the body uses are read as
the text package defines them on such a sequence, and characters are compared
by code point. The result is read as a part of the input: where it starts and
how long it is. The first parameter is the name of the field: any text. The
claims hold for every such name. A refusal is an error of Servant: its status
is the number in the name of the error, and its message is the body, read as
text (a literal body is ASCII, so its bytes are its characters). The tests of
Data.Char are read from the tables of base-4.20.2.0.
isUnsafeSessionRequiredTextChar, maxSessionRequiredTextChars are read from the
same module. An unrecognized shape fails closed. What callers do with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-validate-session-optional-text-field-function.json'
SCRIPT = 'scripts/verify-server-extra-validate-session-optional-text-field.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateSessionOptionalTextField _ Nothing = Right Nothing\nvalidateSessionOptionalTextField fieldName (Just rawValue) =\n  let cleanValue = T.strip rawValue\n  in if T.null cleanValue\n       then Right Nothing\n       else if T.length cleanValue > maxSessionRequiredTextChars\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must be "\n                         <> T.pack (show maxSessionRequiredTextChars)\n                         <> " characters or fewer"\n                     )\n                 )\n           }\n       else if T.any isUnsafeSessionRequiredTextChar cleanValue\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must not contain control characters or hidden formatting characters"\n                     )\n                 )\n           }\n       else Right (Just cleanValue)',
     'validateSessionOptionalTextField _ Nothing = Right Nothing\nvalidateSessionOptionalTextField fieldName (Just rawValue) =\n  let cleanValue = T.stripStart rawValue\n  in if T.null cleanValue\n       then Right Nothing\n       else if T.length cleanValue > maxSessionRequiredTextChars\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must be "\n                         <> T.pack (show maxSessionRequiredTextChars)\n                         <> " characters or fewer"\n                     )\n                 )\n           }\n       else if T.any isUnsafeSessionRequiredTextChar cleanValue\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must not contain control characters or hidden formatting characters"\n                     )\n                 )\n           }\n       else Right (Just cleanValue)', 'result-text'),
    ('take-1-for-strip',
     'validateSessionOptionalTextField _ Nothing = Right Nothing\nvalidateSessionOptionalTextField fieldName (Just rawValue) =\n  let cleanValue = T.strip rawValue\n  in if T.null cleanValue\n       then Right Nothing\n       else if T.length cleanValue > maxSessionRequiredTextChars\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must be "\n                         <> T.pack (show maxSessionRequiredTextChars)\n                         <> " characters or fewer"\n                     )\n                 )\n           }\n       else if T.any isUnsafeSessionRequiredTextChar cleanValue\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must not contain control characters or hidden formatting characters"\n                     )\n                 )\n           }\n       else Right (Just cleanValue)',
     'validateSessionOptionalTextField _ Nothing = Right Nothing\nvalidateSessionOptionalTextField fieldName (Just rawValue) =\n  let cleanValue = T.take 1 rawValue\n  in if T.null cleanValue\n       then Right Nothing\n       else if T.length cleanValue > maxSessionRequiredTextChars\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must be "\n                         <> T.pack (show maxSessionRequiredTextChars)\n                         <> " characters or fewer"\n                     )\n                 )\n           }\n       else if T.any isUnsafeSessionRequiredTextChar cleanValue\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 ( TE.encodeUtf8\n                     ( fieldName\n                         <> " must not contain control characters or hidden formatting characters"\n                     )\n                 )\n           }\n       else Right (Just cleanValue)', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isUnsafeSessionRequiredTextChar')
    m.use('maxSessionRequiredTextChars')
    value = m.optional_text_input('value')
    given, text = value.term
    label = m.text_input('label')
    found = m.call('validateSessionOptionalTextField', label, value)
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
    given_needed_1 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    empty_allowed = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(given, z3.And(some(text, given_needed_1), some(text, given_needed_2))))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 160), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'without-a-text': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'no-result-when': z3.And(given, accepted, z3.Not(payload[0])) != z3.And(given, z3.And(every(text, empty_allowed))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [label, lit(' must be 160 characters or fewer')]), refusal(400, [label, lit(' must not contain control characters or hidden formatting characters')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' a'), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
        'no-result': z3.And(given, z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must be 160 characters or fewer')]), given, same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [label, lit(' must not contain control characters or hidden formatting characters')]), given),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
