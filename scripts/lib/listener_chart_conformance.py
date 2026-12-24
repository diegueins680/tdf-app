"""Exercise listener publication using the compiled server and the harness's isolated accounts."""
import json


def verify_listener_charts(sql, request, check, actor):
    owner = int(actor('fan', 'chart-owner'))
    visitor = int(actor('fan', 'chart-visitor'))
    owner_token, visitor_token = 'fixture-chart-owner', 'fixture-chart-visitor'
    own = '/music/me/top-songs'
    publish = own + '/published'
    shared = f'/music/listeners/{owner}/top-songs'
    setting = "flag_key='music_releases.public' AND environment='sandbox'"
    enabled = sql('SELECT enabled FROM revenue_feature_flag WHERE ' + setting)
    assert enabled in ('t', 'f')
    sql(f"INSERT INTO artist_profile(artist_party_id,slug,created_at) VALUES ({owner},'chart-fixture',now())")
    sql('UPDATE revenue_feature_flag SET enabled=true WHERE ' + setting)

    def expect_chart(path, token, published):
        status, body = request(path, token=token)
        return status == 200 and json.loads(body) == {'published': published, 'songs': []}

    try:
        status, body = request(f'/music/artists/{owner}/songs?offset=0', token=None)
        check('anonymous artist track list dispatches to the real handler', status == 200 and json.loads(body) == [])
        check('unlisted artist is unavailable', request(f'/music/artists/{visitor}/songs', token=None)[0] == 404)
        check('owner read and write require a session',
              request(own, token=None)[0] == 401 and request(publish, True, token=None)[0] == 401)
        check('new owner sees a private chart', expect_chart(own, owner_token, False))
        check('new chart is unavailable to visitors', request(shared, token=visitor_token)[0] == 404)
        for _ in range(2):
            check('owner can publish idempotently', request(publish, True, token=owner_token)[0] == 200)
        check('guest sees published chart', expect_chart(shared, None, True))
        check('visitor still owns a private chart', expect_chart(own, visitor_token, False))
        check('visitor can withdraw only their own chart',
              request(publish, False, token=visitor_token)[0] == 200 and expect_chart(shared, None, True))
        check('only the publishing account has a visibility row',
              sql(f'SELECT party_id FROM music_shared_listener_chart WHERE party_id IN ({owner},{visitor})') == str(owner))
        for _ in range(2):
            check('owner can withdraw idempotently', request(publish, False, token=owner_token)[0] == 200)
        check('guest and member lose access after withdrawal',
              all(request(shared, token=t)[0] == 404 for t in (None, visitor_token)))
        check('owner retains the private chart', expect_chart(own, owner_token, False))
    finally:
        sql("UPDATE revenue_feature_flag SET enabled=" + ('true' if enabled == 't' else 'false') + ' WHERE ' + setting)
