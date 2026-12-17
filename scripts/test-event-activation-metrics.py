"""Only used in the disposable, completely migrated browser database."""
import json


def verify(root, sql, artist):
    report = (root / 'scripts/event-activation.sql').read_text()
    assert 'REPEATABLE READ READ ONLY' in report
    assert isinstance(artist, int) and artist > 0
    fan = int(sql("SELECT id FROM party WHERE primary_email='activation.visitor@persona.test'"))
    # Move the just-verified browser journey into a mature synthetic cohort.
    # These changes only affect the owned database that the runner discards.
    sql(f"""
      UPDATE user_onboarding_progress SET signup_completed_at=now()-interval '12 days' WHERE party_id={fan};
      UPDATE event_rsvp SET created_at=now()-interval '11 days',updated_at=now()-interval '11 days'
        WHERE event_id=919143004 AND party_id='{fan}';
      UPDATE fan_follow SET created_at=now()-interval '10 days'
        WHERE fan_party_id={fan} AND artist_party_id={artist};
      INSERT INTO social_event(id,organizer_party_id,title,start_time,end_time,event_type_id,workflow_state_id,metadata)
        SELECT 919143005,organizer_party_id,'Second gig',start_time,end_time,event_type_id,workflow_state_id,metadata
        FROM social_event WHERE id=919143004;
      INSERT INTO event_artist(event_id,artist_id) VALUES (919143005,919143004);
      INSERT INTO event_rsvp(event_id,party_id,status,show_on_profile,created_at,updated_at)
        VALUES (919143005,'{fan}','declined',false,now()-interval '9 days',now()-interval '9 days');
    """)

    def counts():
        data = json.loads(sql(report))
        assert set(data) == {'schema_version', 'source', 'periods', 'collected_at'}
        assert data['source'] == 'event-activation-retained-state'
        periods = data['periods']
        assert periods['previous']['retained_follows'] == 0
        return periods['current']

    # The native and web rows describe one relationship.
    sql(f"""INSERT INTO artist_follow(artist_id,follower_party_id,created_at)
        VALUES (919143004,'{fan}',now()-interval '9 days')""")
    first = counts()
    assert first['recorded_signups'] == first['signups_with_positive_rsvp_7d'] == 1
    assert first['retained_follows'] == first['follows_after_lineup_rsvp_7d'] == 1
    assert first['follows_with_later_lineup_rsvp_7d'] == first['rsvp_follow_rsvp_pairs'] == 0
    target = f"WHERE event_id=919143005 AND party_id='{fan}'"
    sql("UPDATE event_rsvp SET status='maybe' " + target)
    assert counts()['rsvp_follow_rsvp_pairs'] == 1
    # Exact upper bound and a later privacy-only edit must not create evidence.
    sql(f"""UPDATE event_rsvp SET updated_at=(SELECT created_at + interval '168 hours'
        FROM fan_follow WHERE fan_party_id={fan} AND artist_party_id={artist}) {target}""")
    assert counts()['rsvp_follow_rsvp_pairs'] == 0
    sql("UPDATE event_rsvp SET show_on_profile=true, updated_at=now() " + target)
    assert counts()['follows_with_later_lineup_rsvp_7d'] == 0
    sql(f'DELETE FROM fan_follow WHERE fan_party_id={fan} AND artist_party_id={artist}')
    assert counts()['follows_after_lineup_rsvp_7d'] == 1
