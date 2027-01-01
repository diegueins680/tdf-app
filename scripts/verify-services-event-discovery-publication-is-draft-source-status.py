#!/usr/bin/env python3
"""Source-derived contract of isDraftSourceStatus in TDF.Services.EventDiscoveryPublication.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
tests of Data.Char are read from the tables of base-4.20.2.0. An unrecognized
shape fails closed. What callers do with the verdict and any normalization
before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/services-event-discovery-publication-is-draft-source-status-function.json'
SCRIPT = 'scripts/verify-services-event-discovery-publication-is-draft-source-status.py'
SOURCE = 'tdf-hq/src/TDF/Services/EventDiscoveryPublication.hs'
MUTATIONS = (
    ('other-text-accepted',
     'isDraftSourceStatus rawStatus =\n  let normalized = T.toCaseFold (T.strip rawStatus)\n   in T.isPrefixOf "draft:" normalized\n        || T.isPrefixOf "materialization_draft:" normalized',
     'isDraftSourceStatus rawStatus = (\n  let normalized = T.toCaseFold (T.strip rawStatus)\n   in T.isPrefixOf "draft:" normalized\n        || T.isPrefixOf "materialization_draft:" normalized\n  ) || rawStatus == ""', 'length-range'),
    ('other-text-accepted-2',
     'isDraftSourceStatus rawStatus =\n  let normalized = T.toCaseFold (T.strip rawStatus)\n   in T.isPrefixOf "draft:" normalized\n        || T.isPrefixOf "materialization_draft:" normalized',
     'isDraftSourceStatus rawStatus = (\n  let normalized = T.toCaseFold (T.strip rawStatus)\n   in T.isPrefixOf "draft:" normalized\n        || T.isPrefixOf "materialization_draft:" normalized\n  ) || rawStatus == " "', 'required-character'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isDraftSourceStatus', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    tables = fc.hs.unicode_tables()
    needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'length-range': z3.And(holds, z3.Not(text.length >= 6)),
        'required-character': z3.And(holds, z3.Not(some(text, needed_1))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('dRAFT:'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('a'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
