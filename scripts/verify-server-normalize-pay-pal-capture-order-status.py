#!/usr/bin/env python3
"""Source-derived contract of normalizePayPalCaptureOrderStatus in TDF.Server.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. The tests of Data.Char
are read from the tables of base-4.20.2.0. An unrecognized shape fails closed.
What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-normalize-pay-pal-capture-order-status-function.json'
SCRIPT = 'scripts/verify-server-normalize-pay-pal-capture-order-status.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'normalizePayPalCaptureOrderStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "completed" -> Just "paid"\n    "approved" -> Just "paypal_pending"\n    "created" -> Just "paypal_pending"\n    "payer_action_required" -> Just "paypal_pending"\n    "payeractionrequired" -> Just "paypal_pending"\n    "pending" -> Just "paypal_pending"\n    "saved" -> Just "paypal_pending"\n    "cancelled" -> Just "cancelled"\n    "canceled" -> Just "cancelled"\n    "voided" -> Just "cancelled"\n    "failed" -> Just "paypal_failed"\n    "declined" -> Just "paypal_failed"\n    "denied" -> Just "paypal_failed"\n    "expired" -> Just "paypal_failed"\n    _ -> Nothing',
     'normalizePayPalCaptureOrderStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "completedx" -> Just "paid"\n    "approved" -> Just "paypal_pending"\n    "created" -> Just "paypal_pending"\n    "payer_action_required" -> Just "paypal_pending"\n    "payeractionrequired" -> Just "paypal_pending"\n    "pending" -> Just "paypal_pending"\n    "saved" -> Just "paypal_pending"\n    "cancelled" -> Just "cancelled"\n    "canceled" -> Just "cancelled"\n    "voided" -> Just "cancelled"\n    "failed" -> Just "paypal_failed"\n    "declined" -> Just "paypal_failed"\n    "denied" -> Just "paypal_failed"\n    "expired" -> Just "paypal_failed"\n    _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'normalizePayPalCaptureOrderStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "completed" -> Just "paid"\n    "approved" -> Just "paypal_pending"\n    "created" -> Just "paypal_pending"\n    "payer_action_required" -> Just "paypal_pending"\n    "payeractionrequired" -> Just "paypal_pending"\n    "pending" -> Just "paypal_pending"\n    "saved" -> Just "paypal_pending"\n    "cancelled" -> Just "cancelled"\n    "canceled" -> Just "cancelled"\n    "voided" -> Just "cancelled"\n    "failed" -> Just "paypal_failed"\n    "declined" -> Just "paypal_failed"\n    "denied" -> Just "paypal_failed"\n    "expired" -> Just "paypal_failed"\n    _ -> Nothing',
     'normalizePayPalCaptureOrderStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "ompleted" -> Just "paid"\n    "approved" -> Just "paypal_pending"\n    "created" -> Just "paypal_pending"\n    "payer_action_required" -> Just "paypal_pending"\n    "payeractionrequired" -> Just "paypal_pending"\n    "pending" -> Just "paypal_pending"\n    "saved" -> Just "paypal_pending"\n    "cancelled" -> Just "cancelled"\n    "canceled" -> Just "cancelled"\n    "voided" -> Just "cancelled"\n    "failed" -> Just "paypal_failed"\n    "declined" -> Just "paypal_failed"\n    "denied" -> Just "paypal_failed"\n    "expired" -> Just "paypal_failed"\n    _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('normalizePayPalCaptureOrderStatus', value)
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
        'case-1': z3.And(is_('completed'), z3.Not(z3.And(has, same(payload, 'paid')))),
        'case-2': z3.And(z3.Not(is_('completed')), z3.Or(is_('approved'), is_('created'), is_('payer_action_required'), is_('payeractionrequired'), is_('pending'), is_('saved')), z3.Not(z3.And(has, same(payload, 'paypal_pending')))),
        'case-3': z3.And(z3.Not(is_('completed')), z3.Not(z3.Or(is_('approved'), is_('created'), is_('payer_action_required'), is_('payeractionrequired'), is_('pending'), is_('saved'))), z3.Or(is_('canceled'), is_('cancelled'), is_('voided')), z3.Not(z3.And(has, same(payload, 'cancelled')))),
        'case-4': z3.And(z3.Not(is_('completed')), z3.Not(z3.Or(is_('approved'), is_('created'), is_('payer_action_required'), is_('payeractionrequired'), is_('pending'), is_('saved'))), z3.Not(z3.Or(is_('canceled'), is_('cancelled'), is_('voided'))), z3.Or(is_('declined'), is_('denied'), is_('expired'), is_('failed')), z3.Not(z3.And(has, same(payload, 'paypal_failed')))),
        'other-texts': z3.And(z3.Not(is_('completed')), z3.Not(z3.Or(is_('approved'), is_('created'), is_('payer_action_required'), is_('payeractionrequired'), is_('pending'), is_('saved'))), z3.Not(z3.Or(is_('canceled'), is_('cancelled'), is_('voided'))), z3.Not(z3.Or(is_('declined'), is_('denied'), is_('expired'), is_('failed'))), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit(' completed')), z3.And(has, same(payload, 'paid'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('saved')), z3.And(has, same(payload, 'paypal_pending'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('voided')), z3.And(has, same(payload, 'cancelled'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
