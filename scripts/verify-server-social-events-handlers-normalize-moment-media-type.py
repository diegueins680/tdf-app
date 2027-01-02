#!/usr/bin/env python3
"""Source-derived contract of normalizeMomentMediaType in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. An unrecognized shape
fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-normalize-moment-media-type-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-normalize-moment-media-type.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'normalizeMomentMediaType raw =\n    case T.toLower (T.strip raw) of\n        "image" -> Just "image"\n        "photo" -> Just "image"\n        "picture" -> Just "image"\n        "video" -> Just "video"\n        "clip" -> Just "video"\n        "audio" -> Just "audio"\n        "text" -> Just "text"\n        _ -> Nothing',
     'normalizeMomentMediaType raw =\n    case T.toLower (T.strip raw) of\n        "imagex" -> Just "image"\n        "photo" -> Just "image"\n        "picture" -> Just "image"\n        "video" -> Just "video"\n        "clip" -> Just "video"\n        "audio" -> Just "audio"\n        "text" -> Just "text"\n        _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'normalizeMomentMediaType raw =\n    case T.toLower (T.strip raw) of\n        "image" -> Just "image"\n        "photo" -> Just "image"\n        "picture" -> Just "image"\n        "video" -> Just "video"\n        "clip" -> Just "video"\n        "audio" -> Just "audio"\n        "text" -> Just "text"\n        _ -> Nothing',
     'normalizeMomentMediaType raw =\n    case T.toLower (T.strip raw) of\n        "mage" -> Just "image"\n        "photo" -> Just "image"\n        "picture" -> Just "image"\n        "video" -> Just "video"\n        "clip" -> Just "video"\n        "audio" -> Just "audio"\n        "text" -> Just "text"\n        _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('normalizeMomentMediaType', value)
    has, payload = found.term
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
        'case-1': z3.And(z3.Or(is_('image'), is_('photo'), is_('picture')), z3.Not(z3.And(has, same(payload, 'image')))),
        'case-2': z3.And(z3.Not(z3.Or(is_('image'), is_('photo'), is_('picture'))), z3.Or(is_('clip'), is_('video')), z3.Not(z3.And(has, same(payload, 'video')))),
        'case-3': z3.And(z3.Not(z3.Or(is_('image'), is_('photo'), is_('picture'))), z3.Not(z3.Or(is_('clip'), is_('video'))), is_('audio'), z3.Not(z3.And(has, same(payload, 'audio')))),
        'case-4': z3.And(z3.Not(z3.Or(is_('image'), is_('photo'), is_('picture'))), z3.Not(z3.Or(is_('clip'), is_('video'))), z3.Not(is_('audio')), is_('text'), z3.Not(z3.And(has, same(payload, 'text')))),
        'other-texts': z3.And(z3.Not(z3.Or(is_('image'), is_('photo'), is_('picture'))), z3.Not(z3.Or(is_('clip'), is_('video'))), z3.Not(is_('audio')), z3.Not(is_('text')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('photo')), z3.And(has, same(payload, 'image'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('clip')), z3.And(has, same(payload, 'video'))),
        'text-3': z3.And(fc.hs.same_text(value, lit(' audio')), z3.And(has, same(payload, 'audio'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
