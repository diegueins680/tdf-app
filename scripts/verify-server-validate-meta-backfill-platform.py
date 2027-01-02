#!/usr/bin/env python3
"""Source-derived contract of validateMetaBackfillPlatform and metaBackfillBadRequest in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. The tests of Data.Char
are read from the tables of base-4.20.2.0. A refusal is an error of Servant:
its status is the number in the name of the error, and its message is the body,
read as text (a literal body is ASCII, so its bytes are its characters).
metaBackfillBadRequest is read from the same module. An unrecognized shape
fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-meta-backfill-platform-function.json'
SCRIPT = 'scripts/verify-server-validate-meta-backfill-platform.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateMetaBackfillPlatform Nothing = pure "all"\nvalidateMetaBackfillPlatform (Just raw) =\n  case T.toCaseFold (T.strip raw) of\n    "instagram" -> pure "instagram"\n    "facebook" -> pure "facebook"\n    "all" -> pure "all"\n    _ -> metaBackfillBadRequest "platform must be one of: all, instagram, facebook"',
     'validateMetaBackfillPlatform Nothing = pure "allx"\nvalidateMetaBackfillPlatform (Just raw) =\n  case T.toCaseFold (T.strip raw) of\n    "instagram" -> pure "instagram"\n    "facebook" -> pure "facebook"\n    "all" -> pure "all"\n    _ -> metaBackfillBadRequest "platform must be one of: all, instagram, facebook"', 'no-text'),
    ('changed-literal-2',
     'validateMetaBackfillPlatform Nothing = pure "all"\nvalidateMetaBackfillPlatform (Just raw) =\n  case T.toCaseFold (T.strip raw) of\n    "instagram" -> pure "instagram"\n    "facebook" -> pure "facebook"\n    "all" -> pure "all"\n    _ -> metaBackfillBadRequest "platform must be one of: all, instagram, facebook"',
     'validateMetaBackfillPlatform Nothing = pure "all"\nvalidateMetaBackfillPlatform (Just raw) =\n  case T.toCaseFold (T.strip raw) of\n    "instagramx" -> pure "instagram"\n    "facebook" -> pure "facebook"\n    "all" -> pure "all"\n    _ -> metaBackfillBadRequest "platform must be one of: all, instagram, facebook"', 'case-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('metaBackfillBadRequest')
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validateMetaBackfillPlatform', optional)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toCaseFold (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(ok, same(payload, 'all')))),
        'case-1': z3.And(given, z3.And(is_('instagram'), z3.Not(z3.And(ok, same(payload, 'instagram'))))),
        'case-2': z3.And(given, z3.And(z3.Not(is_('instagram')), is_('facebook'), z3.Not(z3.And(ok, same(payload, 'facebook'))))),
        'case-3': z3.And(given, z3.And(z3.Not(is_('instagram')), z3.Not(is_('facebook')), is_('all'), z3.Not(z3.And(ok, same(payload, 'all'))))),
        'other-texts': z3.And(given, z3.And(z3.Not(is_('instagram')), z3.Not(is_('facebook')), z3.Not(is_('all')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'platform must be one of: all, instagram, facebook'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('instagram')), z3.And(ok, same(payload, 'instagram'))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('facebook')), z3.And(ok, same(payload, 'facebook'))),
        'text-3': z3.And(given, fc.hs.same_text(value, lit('all')), z3.And(ok, same(payload, 'all'))),
        'no-text': z3.And(z3.Not(given), z3.And(ok, same(payload, 'all'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
