#!/usr/bin/env python3
"""Source-derived contract of validateSocialSyncExternalPostId and isHiddenSocialSyncIdentityChar in TDF.Server.SocialSync.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. A
refusal is an error of Servant: its status is the number in the name of the
error, and its message is the body, read as text (a literal body is ASCII, so
its bytes are its characters). The tests of Data.Char are read from the tables
of base-4.20.2.0. isHiddenSocialSyncIdentityChar is read from the same module.
An unrecognized shape fails closed. What callers do with the result are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-sync-validate-social-sync-external-post-id-function.json'
SCRIPT = 'scripts/verify-server-social-sync-validate-social-sync-external-post-id.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialSync.hs'
MUTATIONS = (
    ('take-1-for-strip',
     'validateSocialSyncExternalPostId raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed\n       then Left err400\n         { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId is required")\n         }\n       else if T.length trimmed > 256\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must be 256 characters or fewer")\n           }\n       else if T.any isSpace trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain whitespace")\n           }\n       else if T.any isControl trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain control characters")\n           }\n       else if T.any isHiddenSocialSyncIdentityChar trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must not contain hidden formatting characters")\n           }\n       else if T.any (not . isAscii) trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must contain visible ASCII characters only")\n           }\n       else Right trimmed',
     'validateSocialSyncExternalPostId raw =\n  let trimmed = T.take 1 raw\n  in if T.null trimmed\n       then Left err400\n         { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId is required")\n         }\n       else if T.length trimmed > 256\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must be 256 characters or fewer")\n           }\n       else if T.any isSpace trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain whitespace")\n           }\n       else if T.any isControl trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain control characters")\n           }\n       else if T.any isHiddenSocialSyncIdentityChar trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must not contain hidden formatting characters")\n           }\n       else if T.any (not . isAscii) trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must contain visible ASCII characters only")\n           }\n       else Right trimmed', 'present-only-when'),
    ('drop-1-for-strip',
     'validateSocialSyncExternalPostId raw =\n  let trimmed = T.strip raw\n  in if T.null trimmed\n       then Left err400\n         { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId is required")\n         }\n       else if T.length trimmed > 256\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must be 256 characters or fewer")\n           }\n       else if T.any isSpace trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain whitespace")\n           }\n       else if T.any isControl trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain control characters")\n           }\n       else if T.any isHiddenSocialSyncIdentityChar trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must not contain hidden formatting characters")\n           }\n       else if T.any (not . isAscii) trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must contain visible ASCII characters only")\n           }\n       else Right trimmed',
     'validateSocialSyncExternalPostId raw =\n  let trimmed = T.drop 1 raw\n  in if T.null trimmed\n       then Left err400\n         { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId is required")\n         }\n       else if T.length trimmed > 256\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must be 256 characters or fewer")\n           }\n       else if T.any isSpace trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain whitespace")\n           }\n       else if T.any isControl trimmed\n         then Left err400\n           { errBody = BL.fromStrict (TE.encodeUtf8 "externalPostId must not contain control characters")\n           }\n       else if T.any isHiddenSocialSyncIdentityChar trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must not contain hidden formatting characters")\n           }\n       else if T.any (not . isAscii) trimmed\n         then Left err400\n           { errBody =\n               BL.fromStrict\n                 (TE.encodeUtf8 "externalPostId must contain visible ASCII characters only")\n           }\n       else Right trimmed', 'dropped-characters'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isHiddenSocialSyncIdentityChar')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateSocialSyncExternalPostId', value)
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
    given_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format'])))
    given_needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['predicates']['isSpace']), fc.hs.within(c, tables['predicates']['isSeparator'])))
    given_needed_2 = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((8232, 8233),)], fc.hs.within(c, tables['classes']['Format']), fc.hs.within(c, tables['classes']['Control'])))
    given_needed_3 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((0, 127),)])
    dropped_before = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    dropped_after = lambda c: z3.Or(fc.hs.within(c, tables['predicates']['isSpace']))
    result_allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 126),)])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(every(text, given_allowed), some(text, given_needed_1), some(text, given_needed_2), some(text, given_needed_3)))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.And(result.length >= 1, result.length <= 256), every(result, result_allowed)))),
        'refusals': z3.And(z3.Not(accepted), z3.Not(z3.Or(refusal(400, [lit('externalPostId is required')]), refusal(400, [lit('externalPostId must be 256 characters or fewer')]), refusal(400, [lit('externalPostId must contain visible ASCII characters only')]), refusal(400, [lit('externalPostId must not contain control characters')]), refusal(400, [lit('externalPostId must not contain hidden formatting characters')]), refusal(400, [lit('externalPostId must not contain whitespace')])))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, ' 9'), same(whole, '9')),
        'another-result': z3.And(present, same(text, 'a'), same(whole, 'a')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
        'refusal-1': z3.And(z3.Not(accepted), refusal(400, [lit('externalPostId is required')]), same(text, '')),
        'refusal-2': z3.And(z3.Not(accepted), refusal(400, [lit('externalPostId must be 256 characters or fewer')]), same(text, 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa')),
        'refusal-3': z3.And(z3.Not(accepted), refusal(400, [lit('externalPostId must contain visible ASCII characters only')]), same(text, 'ኍ')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
