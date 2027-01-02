#!/usr/bin/env python3
"""Source-derived contract of translateToMarketplaceOrderStatus in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-translate-to-marketplace-order-status-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-translate-to-marketplace-order-status.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'translateToMarketplaceOrderStatus "cancelled" = "stripe_failed"\ntranslateToMarketplaceOrderStatus "failed" = "stripe_failed"\ntranslateToMarketplaceOrderStatus s = s',
     'translateToMarketplaceOrderStatus "cancelledx" = "stripe_failed"\ntranslateToMarketplaceOrderStatus "failed" = "stripe_failed"\ntranslateToMarketplaceOrderStatus s = s', 'case-1'),
    ('changed-literal-2',
     'translateToMarketplaceOrderStatus "cancelled" = "stripe_failed"\ntranslateToMarketplaceOrderStatus "failed" = "stripe_failed"\ntranslateToMarketplaceOrderStatus s = s',
     'translateToMarketplaceOrderStatus "ancelled" = "stripe_failed"\ntranslateToMarketplaceOrderStatus "failed" = "stripe_failed"\ntranslateToMarketplaceOrderStatus s = s', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('translateToMarketplaceOrderStatus', value)
    payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('t', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'case-1': z3.And(z3.Or(is_('cancelled'), is_('failed')), z3.Not(same(payload, 'stripe_failed'))),
        'other-texts': z3.And(z3.Not(z3.Or(is_('cancelled'), is_('failed'))), z3.Not(same_runs(payload, [value]))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('failed')), same(payload, 'stripe_failed')),
        'text-2': z3.And(fc.hs.same_text(value, lit('')), same(payload, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
