#!/usr/bin/env python3
"""Source-derived contract of validEventType in TDF.Commerce.ProviderEventStore.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the verdict and any
normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-provider-event-store-valid-event-type-function.json'
SCRIPT = 'scripts/verify-commerce-provider-event-store-valid-event-type.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderEventStore.hs'
MUTATIONS = (
    ('other-text-accepted',
     'validEventType value =\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 100\n      && T.all (\\character ->\n        (character >= \'A\' && character <= \'Z\')\n          || (character >= \'0\' && character <= \'9\')\n          || character `elem` ("._-" :: String)) normalized',
     'validEventType value = (\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 100\n      && T.all (\\character ->\n        (character >= \'A\' && character <= \'Z\')\n          || (character >= \'0\' && character <= \'9\')\n          || character `elem` ("._-" :: String)) normalized\n  ) || value == ""', 'required-character'),
    ('second-text-accepted',
     'validEventType value =\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 100\n      && T.all (\\character ->\n        (character >= \'A\' && character <= \'Z\')\n          || (character >= \'0\' && character <= \'9\')\n          || character `elem` ("._-" :: String)) normalized',
     'validEventType value = (\n  let normalized = T.strip value\n  in not (T.null normalized)\n      && T.length normalized <= 100\n      && T.all (\\character ->\n        (character >= \'A\' && character <= \'Z\')\n          || (character >= \'0\' && character <= \'9\')\n          || character `elem` ("._-" :: String)) normalized\n  ) || value == "a"', 'required-character'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('validEventType', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 46), (48, 57), (65, 90), (95, 95))])
    claims = {
        'required-character': z3.And(holds, z3.Not(some(text, needed_1))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('9'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('z'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
