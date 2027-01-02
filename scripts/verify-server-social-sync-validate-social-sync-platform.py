#!/usr/bin/env python3
"""Source-derived contract of validateSocialSyncPlatform and normalizePlatform in TDF.Server.SocialSync.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). normalizePlatform is read from the same module. An unrecognized
shape fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-sync-validate-social-sync-platform-function.json'
SCRIPT = 'scripts/verify-server-social-sync-validate-social-sync-platform.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialSync.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateSocialSyncPlatform raw =\n  case normalizePlatform raw of\n    "instagram" -> Right "instagram"\n    "facebook" -> Right "facebook"\n    "tiktok" -> Right "tiktok"\n    "linkedin" -> Right "linkedin"\n    _ ->\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "platform must be one of: instagram, facebook, tiktok, linkedin")\n        }',
     'validateSocialSyncPlatform raw =\n  case normalizePlatform raw of\n    "instagramx" -> Right "instagram"\n    "facebook" -> Right "facebook"\n    "tiktok" -> Right "tiktok"\n    "linkedin" -> Right "linkedin"\n    _ ->\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "platform must be one of: instagram, facebook, tiktok, linkedin")\n        }', 'case-1'),
    ('changed-literal-2',
     'validateSocialSyncPlatform raw =\n  case normalizePlatform raw of\n    "instagram" -> Right "instagram"\n    "facebook" -> Right "facebook"\n    "tiktok" -> Right "tiktok"\n    "linkedin" -> Right "linkedin"\n    _ ->\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "platform must be one of: instagram, facebook, tiktok, linkedin")\n        }',
     'validateSocialSyncPlatform raw =\n  case normalizePlatform raw of\n    "nstagram" -> Right "instagram"\n    "facebook" -> Right "facebook"\n    "tiktok" -> Right "tiktok"\n    "linkedin" -> Right "linkedin"\n    _ ->\n      Left err400\n        { errBody = BL.fromStrict (TE.encodeUtf8 "platform must be one of: instagram, facebook, tiktok, linkedin")\n        }', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalizePlatform')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateSocialSyncPlatform', value)
    ok, payload, status, body = found.term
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
        'case-1': z3.And(is_('instagram'), z3.Not(z3.And(ok, same(payload, 'instagram')))),
        'case-2': z3.And(z3.Not(is_('instagram')), is_('facebook'), z3.Not(z3.And(ok, same(payload, 'facebook')))),
        'case-3': z3.And(z3.Not(is_('instagram')), z3.Not(is_('facebook')), is_('tiktok'), z3.Not(z3.And(ok, same(payload, 'tiktok')))),
        'case-4': z3.And(z3.Not(is_('instagram')), z3.Not(is_('facebook')), z3.Not(is_('tiktok')), is_('linkedin'), z3.Not(z3.And(ok, same(payload, 'linkedin')))),
        'other-texts': z3.And(z3.Not(is_('instagram')), z3.Not(is_('facebook')), z3.Not(is_('tiktok')), z3.Not(is_('linkedin')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'platform must be one of: instagram, facebook, tiktok, linkedin')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('instagram')), z3.And(ok, same(payload, 'instagram'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('facebook')), z3.And(ok, same(payload, 'facebook'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('tiktok')), z3.And(ok, same(payload, 'tiktok'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
