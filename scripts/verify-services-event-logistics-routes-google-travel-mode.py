#!/usr/bin/env python3
"""Source-derived contract of googleTravelMode in TDF.Services.EventLogisticsRoutes.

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

CONTRACT = 'formal/system/services-event-logistics-routes-google-travel-mode-function.json'
SCRIPT = 'scripts/verify-services-event-logistics-routes-google-travel-mode.py'
SOURCE = 'tdf-hq/src/TDF/Services/EventLogisticsRoutes.hs'
MUTATIONS = (
    ('changed-literal-1',
     'googleTravelMode rawMode =\n    case T.toCaseFold (T.strip rawMode) of\n        "walk" -> "WALK"\n        "bicycle" -> "BICYCLE"\n        "two_wheeler" -> "TWO_WHEELER"\n        "transit" -> "TRANSIT"\n        _ -> "DRIVE"',
     'googleTravelMode rawMode =\n    case T.toCaseFold (T.strip rawMode) of\n        "walkx" -> "WALK"\n        "bicycle" -> "BICYCLE"\n        "two_wheeler" -> "TWO_WHEELER"\n        "transit" -> "TRANSIT"\n        _ -> "DRIVE"', 'case-1'),
    ('changed-literal-2',
     'googleTravelMode rawMode =\n    case T.toCaseFold (T.strip rawMode) of\n        "walk" -> "WALK"\n        "bicycle" -> "BICYCLE"\n        "two_wheeler" -> "TWO_WHEELER"\n        "transit" -> "TRANSIT"\n        _ -> "DRIVE"',
     'googleTravelMode rawMode =\n    case T.toCaseFold (T.strip rawMode) of\n        "alk" -> "WALK"\n        "bicycle" -> "BICYCLE"\n        "two_wheeler" -> "TWO_WHEELER"\n        "transit" -> "TRANSIT"\n        _ -> "DRIVE"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('googleTravelMode', value)
    payload = found.term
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
        'case-1': z3.And(is_('walk'), z3.Not(same(payload, 'WALK'))),
        'case-2': z3.And(z3.Not(is_('walk')), is_('bicycle'), z3.Not(same(payload, 'BICYCLE'))),
        'case-3': z3.And(z3.Not(is_('walk')), z3.Not(is_('bicycle')), is_('two_wheeler'), z3.Not(same(payload, 'TWO_WHEELER'))),
        'case-4': z3.And(z3.Not(is_('walk')), z3.Not(is_('bicycle')), z3.Not(is_('two_wheeler')), is_('transit'), z3.Not(same(payload, 'TRANSIT'))),
        'other-texts': z3.And(z3.Not(is_('walk')), z3.Not(is_('bicycle')), z3.Not(is_('two_wheeler')), z3.Not(is_('transit')), z3.Not(same(payload, 'DRIVE'))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('walk')), same(payload, 'WALK')),
        'text-2': z3.And(fc.hs.same_text(value, lit('bicycle')), same(payload, 'BICYCLE')),
        'text-3': z3.And(fc.hs.same_text(value, lit('TwO_WHeElEr')), same(payload, 'TWO_WHEELER')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
