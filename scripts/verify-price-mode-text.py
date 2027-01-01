#!/usr/bin/env python3
"""Source-derived contract of priceModeText in TDF.Directory.Policy.

The value ranges over the 3 constructors of PriceMode, read from the source;
the texts are compared as strings. An unrecognized shape fails closed. The
columns, constraints and clients that use the texts, and any parser of the same
texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/price-mode-text-function.json'
SCRIPT = 'scripts/verify-price-mode-text.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'priceModeText PriceOpen = "open"',
     'priceModeText PriceOpen = "suggested"', 'distinct-values'),
    ('text-changed',
     'priceModeText PriceFixed = "fixed"',
     'priceModeText PriceFixed = "fixed_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'PriceMode'), m.variable('other', 'PriceMode')
    text, other_text = m.call('priceModeText', value).term, m.call('priceModeText', other).term
    table = (('PriceOpen', 'open'), ('PriceSuggested', 'suggested'), ('PriceFixed', 'fixed'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'price-open-written': z3.And(value.term == m.constructor('PriceOpen'), text == z3.StringVal('open')),
        'price-fixed-written': z3.And(value.term == m.constructor('PriceFixed'), text == z3.StringVal('fixed')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
