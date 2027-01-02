#!/usr/bin/env python3
"""Source-derived contract of parseMarketplaceCustomerRequestKind in TDF.Commerce.MarketplaceOperations.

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

CONTRACT = 'formal/system/commerce-marketplace-operations-parse-marketplace-customer-request-kind-function.json'
SCRIPT = 'scripts/verify-commerce-marketplace-operations-parse-marketplace-customer-request-kind.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/MarketplaceOperations.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseMarketplaceCustomerRequestKind rawKind =\n  case T.toLower (T.strip rawKind) of\n    "sale_cancellation" -> Right SaleCancellationRequest\n    "sale_return" -> Right SaleReturnRequest\n    "rental_cancellation" -> Right RentalCancellationRequest\n    "rental_extension" -> Right RentalExtensionRequest\n    "rental_dispute" -> Right RentalDisputeRequest\n    _ -> Left "Unknown marketplace customer request type"',
     'parseMarketplaceCustomerRequestKind rawKind =\n  case T.toLower (T.strip rawKind) of\n    "sale_cancellationx" -> Right SaleCancellationRequest\n    "sale_return" -> Right SaleReturnRequest\n    "rental_cancellation" -> Right RentalCancellationRequest\n    "rental_extension" -> Right RentalExtensionRequest\n    "rental_dispute" -> Right RentalDisputeRequest\n    _ -> Left "Unknown marketplace customer request type"', 'case-1'),
    ('changed-literal-2',
     'parseMarketplaceCustomerRequestKind rawKind =\n  case T.toLower (T.strip rawKind) of\n    "sale_cancellation" -> Right SaleCancellationRequest\n    "sale_return" -> Right SaleReturnRequest\n    "rental_cancellation" -> Right RentalCancellationRequest\n    "rental_extension" -> Right RentalExtensionRequest\n    "rental_dispute" -> Right RentalDisputeRequest\n    _ -> Left "Unknown marketplace customer request type"',
     'parseMarketplaceCustomerRequestKind rawKind =\n  case T.toLower (T.strip rawKind) of\n    "ale_cancellation" -> Right SaleCancellationRequest\n    "sale_return" -> Right SaleReturnRequest\n    "rental_cancellation" -> Right RentalCancellationRequest\n    "rental_extension" -> Right RentalExtensionRequest\n    "rental_dispute" -> Right RentalDisputeRequest\n    _ -> Left "Unknown marketplace customer request type"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseMarketplaceCustomerRequestKind', value)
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
        'case-1': z3.And(is_('sale_cancellation'), z3.Not(z3.And(ok, payload == m.constructor('SaleCancellationRequest')))),
        'case-2': z3.And(z3.Not(is_('sale_cancellation')), is_('sale_return'), z3.Not(z3.And(ok, payload == m.constructor('SaleReturnRequest')))),
        'case-3': z3.And(z3.Not(is_('sale_cancellation')), z3.Not(is_('sale_return')), is_('rental_cancellation'), z3.Not(z3.And(ok, payload == m.constructor('RentalCancellationRequest')))),
        'case-4': z3.And(z3.Not(is_('sale_cancellation')), z3.Not(is_('sale_return')), z3.Not(is_('rental_cancellation')), is_('rental_extension'), z3.Not(z3.And(ok, payload == m.constructor('RentalExtensionRequest')))),
        'case-5': z3.And(z3.Not(is_('sale_cancellation')), z3.Not(is_('sale_return')), z3.Not(is_('rental_cancellation')), z3.Not(is_('rental_extension')), is_('rental_dispute'), z3.Not(z3.And(ok, payload == m.constructor('RentalDisputeRequest')))),
        'other-texts': z3.And(z3.Not(is_('sale_cancellation')), z3.Not(is_('sale_return')), z3.Not(is_('rental_cancellation')), z3.Not(is_('rental_extension')), z3.Not(is_('rental_dispute')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown marketplace customer request type')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('SAle_cAncELLATIoN')), z3.And(ok, payload == m.constructor('SaleCancellationRequest'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('saLE_retuRn')), z3.And(ok, payload == m.constructor('SaleReturnRequest'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('REntAL_cANCellaTiON')), z3.And(ok, payload == m.constructor('RentalCancellationRequest'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
