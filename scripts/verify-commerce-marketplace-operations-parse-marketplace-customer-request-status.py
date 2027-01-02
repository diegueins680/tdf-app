#!/usr/bin/env python3
"""Source-derived contract of parseMarketplaceCustomerRequestStatus in TDF.Commerce.MarketplaceOperations.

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

CONTRACT = 'formal/system/commerce-marketplace-operations-parse-marketplace-customer-request-status-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-parse-marketplace-customer-request-status.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseMarketplaceCustomerRequestStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "submitted" -> Right CustomerRequestSubmitted\n    "needs_quote" -> Right CustomerRequestNeedsQuote\n    "approved" -> Right CustomerRequestApproved\n    "rejected" -> Right CustomerRequestRejected\n    _ -> Left "Unknown marketplace customer request status"',
     'parseMarketplaceCustomerRequestStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "submittedx" -> Right CustomerRequestSubmitted\n    "needs_quote" -> Right CustomerRequestNeedsQuote\n    "approved" -> Right CustomerRequestApproved\n    "rejected" -> Right CustomerRequestRejected\n    _ -> Left "Unknown marketplace customer request status"', 'case-1'),
    ('changed-literal-2',
     'parseMarketplaceCustomerRequestStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "submitted" -> Right CustomerRequestSubmitted\n    "needs_quote" -> Right CustomerRequestNeedsQuote\n    "approved" -> Right CustomerRequestApproved\n    "rejected" -> Right CustomerRequestRejected\n    _ -> Left "Unknown marketplace customer request status"',
     'parseMarketplaceCustomerRequestStatus rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "ubmitted" -> Right CustomerRequestSubmitted\n    "needs_quote" -> Right CustomerRequestNeedsQuote\n    "approved" -> Right CustomerRequestApproved\n    "rejected" -> Right CustomerRequestRejected\n    _ -> Left "Unknown marketplace customer request status"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseMarketplaceCustomerRequestStatus', value)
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
        'case-1': z3.And(is_('submitted'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestSubmitted')))),
        'case-2': z3.And(z3.Not(is_('submitted')), is_('needs_quote'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestNeedsQuote')))),
        'case-3': z3.And(z3.Not(is_('submitted')), z3.Not(is_('needs_quote')), is_('approved'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestApproved')))),
        'case-4': z3.And(z3.Not(is_('submitted')), z3.Not(is_('needs_quote')), z3.Not(is_('approved')), is_('rejected'), z3.Not(z3.And(ok, payload == m.constructor('CustomerRequestRejected')))),
        'other-texts': z3.And(z3.Not(is_('submitted')), z3.Not(is_('needs_quote')), z3.Not(is_('approved')), z3.Not(is_('rejected')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown marketplace customer request status')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('submitted')), z3.And(ok, payload == m.constructor('CustomerRequestSubmitted'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('nEEDS_quOte')), z3.And(ok, payload == m.constructor('CustomerRequestNeedsQuote'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('approved')), z3.And(ok, payload == m.constructor('CustomerRequestApproved'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
