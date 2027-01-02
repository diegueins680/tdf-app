#!/usr/bin/env python3
"""Source-derived contract of validateAssetSearchQuery and isUnsafeAssetSearchQueryChar and assetSearchQueryMaxLength in TDF.ServerExtra.

The text ranges over every finite sequence of Unicode code points, of any
length, and may be absent. The functions of Data.Text the body uses are read as
the text package defines them on such a sequence, and characters are compared
by code point. The result is read as a part of the input: where it starts and
how long it is. A refusal is an error of Servant: its status is the number in
the name of the error, and its message is the body, read as text (a literal
body is ASCII, so its bytes are its characters). The tests of Data.Char are
read from the tables of base-4.20.2.0. isUnsafeAssetSearchQueryChar,
assetSearchQueryMaxLength are read from the same module. An unrecognized shape
fails closed. What callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-extra-validate-asset-search-query-function.json'
SCRIPT = 'scripts/verify-server-extra-validate-asset-search-query.py'
SOURCE = 'tdf-hq/src/TDF/ServerExtra.hs'
MUTATIONS = (
    ('strip-start-for-strip',
     'validateAssetSearchQuery Nothing = Right Nothing\nvalidateAssetSearchQuery (Just rawQuery) =\n  let cleanQuery = T.strip rawQuery\n  in if T.null cleanQuery\n       then Right Nothing\n       else if T.length cleanQuery > assetSearchQueryMaxLength\n         then\n           Left err400\n             { errBody =\n                 BL.fromStrict\n                   ( TE.encodeUtf8\n                       ( "q must be "\n                           <> T.pack (show assetSearchQueryMaxLength)\n                           <> " characters or fewer"\n                       )\n                   )\n             }\n         else if T.any isUnsafeAssetSearchQueryChar cleanQuery\n           then\n             Left err400\n               { errBody =\n                   "q must not contain control characters, hidden formatting characters, or non-ASCII spaces"\n               }\n           else Right (Just (T.toCaseFold cleanQuery))',
     'validateAssetSearchQuery Nothing = Right Nothing\nvalidateAssetSearchQuery (Just rawQuery) =\n  let cleanQuery = T.stripStart rawQuery\n  in if T.null cleanQuery\n       then Right Nothing\n       else if T.length cleanQuery > assetSearchQueryMaxLength\n         then\n           Left err400\n             { errBody =\n                 BL.fromStrict\n                   ( TE.encodeUtf8\n                       ( "q must be "\n                           <> T.pack (show assetSearchQueryMaxLength)\n                           <> " characters or fewer"\n                       )\n                   )\n             }\n         else if T.any isUnsafeAssetSearchQueryChar cleanQuery\n           then\n             Left err400\n               { errBody =\n                   "q must not contain control characters, hidden formatting characters, or non-ASCII spaces"\n               }\n           else Right (Just (T.toCaseFold cleanQuery))', 'result-text'),
    ('take-1-for-strip',
     'validateAssetSearchQuery Nothing = Right Nothing\nvalidateAssetSearchQuery (Just rawQuery) =\n  let cleanQuery = T.strip rawQuery\n  in if T.null cleanQuery\n       then Right Nothing\n       else if T.length cleanQuery > assetSearchQueryMaxLength\n         then\n           Left err400\n             { errBody =\n                 BL.fromStrict\n                   ( TE.encodeUtf8\n                       ( "q must be "\n                           <> T.pack (show assetSearchQueryMaxLength)\n                           <> " characters or fewer"\n                       )\n                   )\n             }\n         else if T.any isUnsafeAssetSearchQueryChar cleanQuery\n           then\n             Left err400\n               { errBody =\n                   "q must not contain control characters, hidden formatting characters, or non-ASCII spaces"\n               }\n           else Right (Just (T.toCaseFold cleanQuery))',
     'validateAssetSearchQuery Nothing = Right Nothing\nvalidateAssetSearchQuery (Just rawQuery) =\n  let cleanQuery = T.take 1 rawQuery\n  in if T.null cleanQuery\n       then Right Nothing\n       else if T.length cleanQuery > assetSearchQueryMaxLength\n         then\n           Left err400\n             { errBody =\n                 BL.fromStrict\n                   ( TE.encodeUtf8\n                       ( "q must be "\n                           <> T.pack (show assetSearchQueryMaxLength)\n                           <> " characters or fewer"\n                       )\n                   )\n             }\n         else if T.any isUnsafeAssetSearchQueryChar cleanQuery\n           then\n             Left err400\n               { errBody =\n                   "q must not contain control characters, hidden formatting characters, or non-ASCII spaces"\n               }\n           else Right (Just (T.toCaseFold cleanQuery))', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isUnsafeAssetSearchQueryChar')
    m.use('assetSearchQueryMaxLength')
    value = m.optional_text_input('value')
    given, text = value.term
    found = m.call('validateAssetSearchQuery', value)
    accepted, payload, status, body = found.term
    present, result = z3.And(accepted, payload[0]), payload[1]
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
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    given_needed_2 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), z3.And(fc.hs.within(c, tables['predicates']['isSpace']), c != 32), z3.And(fc.hs.within(c, tables['predicates']['isSeparator']), c != 32)))
    result_first_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    result_last_character = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    empty_allowed = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(given, z3.And(some(text, given_needed_1), some(text, given_needed_2))))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 120), every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'converted-result': z3.And(present, z3.Not(every(result, lambda c: same_outputs(made(c), fc.hs.converted_characters('toCaseFold', c))))),
        'settled-result': z3.And(present, z3.Not(every(result, fc.hs.converted_test(whole.mapping, lambda c: z3.Not(fc.hs.within(c, fc.hs.changed_by('toCaseFold'))), True)))),
        'without-a-text': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'no-result-when': z3.And(given, accepted, z3.Not(payload[0])) != z3.And(given, z3.And(every(text, empty_allowed))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('q must be 120 characters or fewer')]), refusal(400, [lit('q must not contain control characters, hidden formatting characters, or non-ASCII spaces')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(given, z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('q must be 120 characters or fewer')]), given, same(text, '000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000a')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('q must not contain control characters, hidden formatting characters, or non-ASCII spaces')]), given),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
