#!/usr/bin/env python3
"""Source-derived contract of signalBucket in TDF.Artists.Enrichment.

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

CONTRACT = 'formal/system/artists-enrichment-signal-bucket-function.json'
SCRIPT = 'scripts/verify-artists-enrichment-signal-bucket.py'
SOURCE = 'tdf-hq/src/TDF/Artists/Enrichment.hs'
MUTATIONS = (
    ('changed-literal-1',
     'signalBucket source\n  | source == "artist_profile" = "profile"\n  | source == "party_role" = "role"\n  | source == "artist_release" = "catalog"\n  | source == "service_order.artist_id" = "service_order"\n  | source == "service_storefront_order.artist_name" = "service_storefront"\n  | source == "catalog_credit.party_id" = "catalog_credit"\n  | source == "artist_promo_slot.artist_party_id" = "promotion"\n  | source == "engagement_event.target_artist_id" = "engagement"\n  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n  | source == "band" = "band"\n  | source == "band_member.party_id" = "band_member"\n  | "live_session" `T.isPrefixOf` source = "live_session"\n  | source == "pipeline_card.artist" = "pipeline"\n  | source == "social_artist_profile" = "social_profile"\n  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n  | source == "artist_genre.artist_id" = "social_genre"\n  | source == "artist_follow.artist_id" = "fan_relationship"\n  | source == "external_artist_ref" = "external_event_provider"\n  | "social_sync" `T.isPrefixOf` source = "social_sync"\n  | otherwise = source',
     'signalBucket source\n  | source == "artist_profilex" = "profile"\n  | source == "party_role" = "role"\n  | source == "artist_release" = "catalog"\n  | source == "service_order.artist_id" = "service_order"\n  | source == "service_storefront_order.artist_name" = "service_storefront"\n  | source == "catalog_credit.party_id" = "catalog_credit"\n  | source == "artist_promo_slot.artist_party_id" = "promotion"\n  | source == "engagement_event.target_artist_id" = "engagement"\n  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n  | source == "band" = "band"\n  | source == "band_member.party_id" = "band_member"\n  | "live_session" `T.isPrefixOf` source = "live_session"\n  | source == "pipeline_card.artist" = "pipeline"\n  | source == "social_artist_profile" = "social_profile"\n  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n  | source == "artist_genre.artist_id" = "social_genre"\n  | source == "artist_follow.artist_id" = "fan_relationship"\n  | source == "external_artist_ref" = "external_event_provider"\n  | "social_sync" `T.isPrefixOf` source = "social_sync"\n  | otherwise = source', 'case-1'),
    ('changed-literal-2',
     'signalBucket source\n  | source == "artist_profile" = "profile"\n  | source == "party_role" = "role"\n  | source == "artist_release" = "catalog"\n  | source == "service_order.artist_id" = "service_order"\n  | source == "service_storefront_order.artist_name" = "service_storefront"\n  | source == "catalog_credit.party_id" = "catalog_credit"\n  | source == "artist_promo_slot.artist_party_id" = "promotion"\n  | source == "engagement_event.target_artist_id" = "engagement"\n  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n  | source == "band" = "band"\n  | source == "band_member.party_id" = "band_member"\n  | "live_session" `T.isPrefixOf` source = "live_session"\n  | source == "pipeline_card.artist" = "pipeline"\n  | source == "social_artist_profile" = "social_profile"\n  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n  | source == "artist_genre.artist_id" = "social_genre"\n  | source == "artist_follow.artist_id" = "fan_relationship"\n  | source == "external_artist_ref" = "external_event_provider"\n  | "social_sync" `T.isPrefixOf` source = "social_sync"\n  | otherwise = source',
     'signalBucket source\n  | source == "rtist_profile" = "profile"\n  | source == "party_role" = "role"\n  | source == "artist_release" = "catalog"\n  | source == "service_order.artist_id" = "service_order"\n  | source == "service_storefront_order.artist_name" = "service_storefront"\n  | source == "catalog_credit.party_id" = "catalog_credit"\n  | source == "artist_promo_slot.artist_party_id" = "promotion"\n  | source == "engagement_event.target_artist_id" = "engagement"\n  | "fan_" `T.isPrefixOf` source = "fan_relationship"\n  | source == "band" = "band"\n  | source == "band_member.party_id" = "band_member"\n  | "live_session" `T.isPrefixOf` source = "live_session"\n  | source == "pipeline_card.artist" = "pipeline"\n  | source == "social_artist_profile" = "social_profile"\n  | source `elem` ["event_artist", "event_live_broadcast.artist_id"] = "event"\n  | source == "artist_genre.artist_id" = "social_genre"\n  | source == "artist_follow.artist_id" = "fan_relationship"\n  | source == "external_artist_ref" = "external_event_provider"\n  | "social_sync" `T.isPrefixOf` source = "social_sync"\n  | otherwise = source', 'case-20'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('signalBucket', value)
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
        'case-1': z3.And(is_('artist_profile'), z3.Not(same(payload, 'profile'))),
        'case-2': z3.And(z3.Not(is_('artist_profile')), is_('party_role'), z3.Not(same(payload, 'role'))),
        'case-3': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), is_('artist_release'), z3.Not(same(payload, 'catalog'))),
        'case-4': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), is_('service_order.artist_id'), z3.Not(same(payload, 'service_order'))),
        'case-5': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), is_('service_storefront_order.artist_name'), z3.Not(same(payload, 'service_storefront'))),
        'case-6': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), is_('catalog_credit.party_id'), z3.Not(same(payload, 'catalog_credit'))),
        'case-7': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), is_('artist_promo_slot.artist_party_id'), z3.Not(same(payload, 'promotion'))),
        'case-8': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), is_('engagement_event.target_artist_id'), z3.Not(same(payload, 'engagement'))),
        'case-9': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.And(fc.hs.starts(text, lit('fan_'))), z3.Not(same(payload, 'fan_relationship'))),
        'case-10': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), is_('band'), z3.Not(same(payload, 'band'))),
        'case-11': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), is_('band_member.party_id'), z3.Not(same(payload, 'band_member'))),
        'case-12': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.And(fc.hs.starts(text, lit('live_session'))), z3.Not(same(payload, 'live_session'))),
        'case-13': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), is_('pipeline_card.artist'), z3.Not(same(payload, 'pipeline'))),
        'case-14': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), is_('social_artist_profile'), z3.Not(same(payload, 'social_profile'))),
        'case-15': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id')), z3.Not(same(payload, 'event'))),
        'case-16': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Not(z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id'))), is_('artist_genre.artist_id'), z3.Not(same(payload, 'social_genre'))),
        'case-17': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Not(z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id'))), z3.Not(is_('artist_genre.artist_id')), is_('artist_follow.artist_id'), z3.Not(same(payload, 'fan_relationship'))),
        'case-18': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Not(z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id'))), z3.Not(is_('artist_genre.artist_id')), z3.Not(is_('artist_follow.artist_id')), is_('external_artist_ref'), z3.Not(same(payload, 'external_event_provider'))),
        'case-19': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Not(z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id'))), z3.Not(is_('artist_genre.artist_id')), z3.Not(is_('artist_follow.artist_id')), z3.Not(is_('external_artist_ref')), z3.And(fc.hs.starts(text, lit('social_sync'))), z3.Not(same(payload, 'social_sync'))),
        'case-20': z3.And(z3.Not(is_('artist_profile')), z3.Not(is_('party_role')), z3.Not(is_('artist_release')), z3.Not(is_('service_order.artist_id')), z3.Not(is_('service_storefront_order.artist_name')), z3.Not(is_('catalog_credit.party_id')), z3.Not(is_('artist_promo_slot.artist_party_id')), z3.Not(is_('engagement_event.target_artist_id')), z3.Not(z3.And(fc.hs.starts(text, lit('fan_')))), z3.Not(is_('band')), z3.Not(is_('band_member.party_id')), z3.Not(z3.And(fc.hs.starts(text, lit('live_session')))), z3.Not(is_('pipeline_card.artist')), z3.Not(is_('social_artist_profile')), z3.Not(z3.Or(is_('event_artist'), is_('event_live_broadcast.artist_id'))), z3.Not(is_('artist_genre.artist_id')), z3.Not(is_('artist_follow.artist_id')), z3.Not(is_('external_artist_ref')), z3.Not(z3.And(fc.hs.starts(text, lit('social_sync')))), z3.And(z3.Not(fc.hs.starts(text, lit('fan_'))), z3.Not(fc.hs.starts(text, lit('live_session'))), z3.Not(fc.hs.starts(text, lit('social_sync')))), z3.Not(same_runs(payload, [value]))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('artist_profile')), same(payload, 'profile')),
        'text-2': z3.And(fc.hs.same_text(value, lit('party_role')), same(payload, 'role')),
        'text-3': z3.And(fc.hs.same_text(value, lit('artist_release')), same(payload, 'catalog')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
