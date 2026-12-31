#!/usr/bin/env python3
"""Source-derived contract of favoriteTargetEligibilitySql in TDF.Server.Directory.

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

CONTRACT = 'formal/system/server-directory-favorite-target-eligibility-sql-function.json'
SCRIPT = 'scripts/verify-server-directory-favorite-target-eligibility-sql.py'
SOURCE = 'tdf-hq/src/TDF/Server/Directory.hs'
MUTATIONS = (
    ('changed-literal-1',
     'favoriteTargetEligibilitySql targetKind = case targetKind of\n  "event" ->\n    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)"\n  "venue" ->\n    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n  "profile" ->\n    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n  "classified" ->\n    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status=\'published\' AND item.moderation_status=\'allowed\' AND item.expires_at>CURRENT_TIMESTAMP)"\n  _ -> "FALSE"',
     'favoriteTargetEligibilitySql targetKind = case targetKind of\n  "eventx" ->\n    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)"\n  "venue" ->\n    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n  "profile" ->\n    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n  "classified" ->\n    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status=\'published\' AND item.moderation_status=\'allowed\' AND item.expires_at>CURRENT_TIMESTAMP)"\n  _ -> "FALSE"', 'case-1'),
    ('changed-literal-2',
     'favoriteTargetEligibilitySql targetKind = case targetKind of\n  "event" ->\n    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)"\n  "venue" ->\n    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n  "profile" ->\n    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n  "classified" ->\n    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status=\'published\' AND item.moderation_status=\'allowed\' AND item.expires_at>CURRENT_TIMESTAMP)"\n  _ -> "FALSE"',
     'favoriteTargetEligibilitySql targetKind = case targetKind of\n  "vent" ->\n    "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)"\n  "venue" ->\n    "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))"\n  "profile" ->\n    "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))"\n  "classified" ->\n    "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status=\'published\' AND item.moderation_status=\'allowed\' AND item.expires_at>CURRENT_TIMESTAMP)"\n  _ -> "FALSE"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('favoriteTargetEligibilitySql', value)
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
        'case-1': z3.And(is_('event'), z3.Not(same(payload, 'EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)'))),
        'case-2': z3.And(z3.Not(is_('event')), is_('venue'), z3.Not(same(payload, 'EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))'))),
        'case-3': z3.And(z3.Not(is_('event')), z3.Not(is_('venue')), is_('profile'), z3.Not(same(payload, 'EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))'))),
        'case-4': z3.And(z3.Not(is_('event')), z3.Not(is_('venue')), z3.Not(is_('profile')), is_('classified'), z3.Not(same(payload, "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND item.expires_at>CURRENT_TIMESTAMP)"))),
        'other-texts': z3.And(z3.Not(is_('event')), z3.Not(is_('venue')), z3.Not(is_('profile')), z3.Not(is_('classified')), z3.Not(same(payload, 'FALSE'))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('event')), same(payload, 'EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)')),
        'text-2': z3.And(fc.hs.same_text(value, lit('venue')), same(payload, 'EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))')),
        'text-3': z3.And(fc.hs.same_text(value, lit('profile')), same(payload, 'EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
