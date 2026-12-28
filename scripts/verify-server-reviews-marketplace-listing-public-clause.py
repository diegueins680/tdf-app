#!/usr/bin/env python3
"""Source-derived contract of marketplaceListingPublicClause in TDF.Server.Reviews.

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

CONTRACT = 'formal/system/server-reviews-marketplace-listing-public-clause-function.json'
SCRIPT = 'scripts/verify-server-reviews-marketplace-listing-public-clause.py'
SOURCE = 'tdf-hq/src/TDF/Server/Reviews.hs'
MUTATIONS = (
    ('changed-literal-1',
     'marketplaceListingPublicClause listing =\n  listing <> ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item " <>\n  "JOIN marketplace_sale_fulfillment_event delivered " <>\n  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n  "AND delivered.created_at=" <> listing <> ".updated_at)"',
     'marketplaceListingPublicClause listing =\n  listing <> ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item x" <>\n  "JOIN marketplace_sale_fulfillment_event delivered " <>\n  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n  "AND delivered.created_at=" <> listing <> ".updated_at)"', 'every-text'),
    ('changed-literal-2',
     'marketplaceListingPublicClause listing =\n  listing <> ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item " <>\n  "JOIN marketplace_sale_fulfillment_event delivered " <>\n  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n  "AND delivered.created_at=" <> listing <> ".updated_at)"',
     'marketplaceListingPublicClause listing =\n  listing <> "active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item " <>\n  "JOIN marketplace_sale_fulfillment_event delivered " <>\n  "ON delivered.order_id=public_item.order_id AND delivered.to_status=\'delivered\' " <>\n  "WHERE public_item.listing_id=" <> listing <> ".id " <>\n  "AND delivered.created_at=" <> listing <> ".updated_at)"', 'every-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('marketplaceListingPublicClause', value)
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
        'every-text': z3.Not(same_runs(payload, [value, lit(".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item JOIN marketplace_sale_fulfillment_event delivered ON delivered.order_id=public_item.order_id AND delivered.to_status='delivered' WHERE public_item.listing_id="), value, lit('.id AND delivered.created_at='), value, lit('.updated_at)')])),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('')), same(payload, ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item JOIN marketplace_sale_fulfillment_event delivered ON delivered.order_id=public_item.order_id AND delivered.to_status='delivered' WHERE public_item.listing_id=.id AND delivered.created_at=.updated_at)")),
        'text-2': z3.And(fc.hs.same_text(value, lit('0')), same(payload, "0.active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item JOIN marketplace_sale_fulfillment_event delivered ON delivered.order_id=public_item.order_id AND delivered.to_status='delivered' WHERE public_item.listing_id=0.id AND delivered.created_at=0.updated_at)")),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
