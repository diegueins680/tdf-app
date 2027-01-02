#!/usr/bin/env python3
"""Source-derived contract of parseMarketplaceCustomerReviewAction in TDF.Commerce.MarketplaceOperations.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is a text,
its message; the translator writes -1 where an error would have its status. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/commerce-marketplace-operations-parse-marketplace-customer-review-action-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-parse-marketplace-customer-review-action.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseMarketplaceCustomerReviewAction rawAction =\n  case T.toLower (T.strip rawAction) of\n    "approve" -> Right CustomerRequestApprove\n    "reject" -> Right CustomerRequestReject\n    "needs_quote" -> Right CustomerRequestNeedsQuoteAction\n    "requires_reconciliation" -> Right CustomerRequestRequireReconciliation\n    _ -> Left "Review action must be approve, reject, needs_quote, or requires_reconciliation"',
     'parseMarketplaceCustomerReviewAction rawAction =\n  case T.toLower (T.strip rawAction) of\n    "approvex" -> Right CustomerRequestApprove\n    "reject" -> Right CustomerRequestReject\n    "needs_quote" -> Right CustomerRequestNeedsQuoteAction\n    "requires_reconciliation" -> Right CustomerRequestRequireReconciliation\n    _ -> Left "Review action must be approve, reject, needs_quote, or requires_reconciliation"', 'case-1'),
    ('changed-literal-2',
     'parseMarketplaceCustomerReviewAction rawAction =\n  case T.toLower (T.strip rawAction) of\n    "approve" -> Right CustomerRequestApprove\n    "reject" -> Right CustomerRequestReject\n    "needs_quote" -> Right CustomerRequestNeedsQuoteAction\n    "requires_reconciliation" -> Right CustomerRequestRequireReconciliation\n    _ -> Left "Review action must be approve, reject, needs_quote, or requires_reconciliation"',
     'parseMarketplaceCustomerReviewAction rawAction =\n  case T.toLower (T.strip rawAction) of\n    "pprove" -> Right CustomerRequestApprove\n    "reject" -> Right CustomerRequestReject\n    "needs_quote" -> Right CustomerRequestNeedsQuoteAction\n    "requires_reconciliation" -> Right CustomerRequestRequireReconciliation\n    _ -> Left "Review action must be approve, reject, needs_quote, or requires_reconciliation"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseMarketplaceCustomerReviewAction', value)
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
        'case-1': z3.And(is_('approve'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestApprove')))),
        'case-2': z3.And(z3.Not(is_('approve')), is_('reject'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestReject')))),
        'case-3': z3.And(z3.Not(is_('approve')), z3.Not(is_('reject')), is_('needs_quote'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestNeedsQuoteAction')))),
        'case-4': z3.And(z3.Not(is_('approve')), z3.Not(is_('reject')), z3.Not(is_('needs_quote')), is_('requires_reconciliation'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestRequireReconciliation')))),
        'other-texts': z3.And(z3.Not(is_('approve')), z3.Not(is_('reject')), z3.Not(is_('needs_quote')), z3.Not(is_('requires_reconciliation')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Review action must be approve, reject, needs_quote, or requires_reconciliation')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('approve')), z3.And(ok, payload == m.constructor('CustomerRequestApprove'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('reject')), z3.And(ok, payload == m.constructor('CustomerRequestReject'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('NEEDs_QUOTE')), z3.And(ok, payload == m.constructor('CustomerRequestNeedsQuoteAction'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
