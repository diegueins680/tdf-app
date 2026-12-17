#!/usr/bin/env python3
"""Run the four flag-gated rankings through the compiled API with their flags on.

Each ranking is merged behind an environment flag that is off by default, and no
other test serves a request with a flag on. This starts the compiled API on an
owned full-schema database twice, flags off and then on, and compares what a fan
receives:

  FAN_MULTI_SIGNAL_RECOMMENDATIONS_ENABLED  GET /fans/me/recommendations
  EVENT_AFFINITY_ORDER_ENABLED              GET /social-events/events?scope=for_you
  SOCIAL_DISCOVER_AFFINITY_ENABLED          GET /social/v2/discover
  FAN_FEED_AFFINITY_ENABLED                 GET /fans/me/clubs/{artistId}/feed

It is a test over one small fixture, not a proof. Directory semantic search needs
an embedding provider and is not covered.
"""
import argparse
import json
import os
from pathlib import Path
import re
import signal
import socket
import subprocess
import time
import urllib.error
import urllib.request
import uuid

FLAGS = ('FAN_MULTI_SIGNAL_RECOMMENDATIONS_ENABLED', 'EVENT_AFFINITY_ORDER_ENABLED',
         'SOCIAL_DISCOVER_AFFINITY_ENABLED', 'FAN_FEED_AFFINITY_ENABLED')
PASSWORD = 'synthetic-ranking-password-141'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--binary', required=True)
    parser.add_argument('--output', required=True)
    args = parser.parse_args()
    root = Path(__file__).resolve().parent.parent
    binary = Path(args.binary).resolve()
    assert binary.is_file() and not (root / '.env').exists()
    output = Path(args.output).resolve()
    output.mkdir(parents=True, mode=0o700, exist_ok=False)
    ci = os.environ.get('GITHUB_ACTIONS') == 'true'
    native = os.environ.get('TDF_TEST_NATIVE_POSTGRES') == '1'
    assert ci or native, 'Only the CI service or an explicit native test server is allowed'
    assert not any(os.environ.get(key) for key in ('PGHOSTADDR', 'PGSERVICE', 'PGSERVICEFILE', 'PGOPTIONS'))
    host = 'postgres' if ci and not native else '127.0.0.1'
    port = '5432' if ci and not native else os.environ.get('TDF_TEST_NATIVE_POSTGRES_PORT', '55486')
    role = 'postgres' if ci and not native else os.environ.get('TDF_TEST_NATIVE_POSTGRES_USER', 'postgres')
    assert port.isdigit() and 0 < int(port) < 65536
    assert re.fullmatch(r'[a-z_][a-z0-9_]*', role)
    env = {key: value for key, value in os.environ.items()
           if key in ('HOME', 'PATH', 'USER', 'LOGNAME', 'SHELL', 'LANG', 'LC_CTYPE', 'TZ', 'TMPDIR')}
    if ci or os.environ.get('TDF_TEST_POSTGRES_PASSWORD'):
        assert os.environ.get('TDF_TEST_POSTGRES_PASSWORD'), 'Explicit test password required'
        env['PGPASSWORD'] = os.environ['TDF_TEST_POSTGRES_PASSWORD']
    database = 'tdf_ranking_flags_test_' + uuid.uuid4().hex[:12]
    routing = ['-h', host, '-p', port, '-U', role, '-w']
    manifest = json.loads((root / 'scripts/production-migrations.json').read_text())
    expected_ids = sorted(entry['id'] for entry in manifest['migrations'])
    report = {'status': 'NOT_EXECUTED', 'head': subprocess.check_output(
        ['git', 'rev-parse', 'HEAD'], cwd=root, text=True).strip(),
        'requests': [], 'assertions': [], 'database': database}
    owned = False
    server = None
    backend_log = None
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with socket.socket() as probe:
        probe.bind(('127.0.0.1', 0))
        api_port = probe.getsockname()[1]
    origin = f'http://127.0.0.1:{api_port}'

    def run(command, timeout=300):
        result = subprocess.run(command, cwd=root, env=env, capture_output=True, timeout=timeout)
        assert result.returncode == 0, (command[0], result.stderr.decode()[-1500:])
        return result.stdout

    def sql(statement):
        return run(['psql', *routing, '-d', database, '-XqAt', '-v', 'ON_ERROR_STOP=1',
                    '-c', statement]).decode().strip()

    def apply(path):
        run(['psql', *routing, '-d', database, '-Xq', '-v', 'ON_ERROR_STOP=1', '-f', str(path)])

    def check(label, condition, detail=None):
        assert condition, (label, detail)
        report['assertions'].append(label)

    def request(path, token=None, body=None, method='GET', expected=200):
        headers = {'Authorization': 'Bearer ' + token} if token else {}
        data = None
        if body is not None:
            data = json.dumps(body).encode()
            headers['Content-Type'] = 'application/json'
        call = urllib.request.Request(origin + path, data=data, headers=headers, method=method)
        try:
            response = opener.open(call, timeout=30)
        except urllib.error.HTTPError as error:
            response = error
        raw = response.read()
        report['requests'].append({'method': method, 'path': path, 'status': response.status})
        assert response.status == expected, (method, path, response.status, raw[:400])
        return json.loads(raw) if raw else None

    def start(flag_value, phase):
        nonlocal server, backend_log
        assets = output / 'assets'
        assets.mkdir(exist_ok=True)
        runtime_env = {**env, 'APP_ENV': 'test', 'APP_PORT': str(api_port),
                       'DATABASE_URL': f'postgresql://{role}@{host}:{port}/{database}',
                       'RESET_DB': 'false', 'RUN_MIGRATIONS': 'false',
                       'AUTO_APPLY_PRODUCTION_MIGRATIONS': 'false', 'SEED_DB': 'false',
                       'EVENT_DISCOVERY_ENABLED': 'false', 'ARTIST_ENRICHMENT_ENABLED': 'false',
                       'EVENT_LOGISTICS_RECHECK_ENABLED': 'false', 'OPERATIONS_WORKER_ENABLED': 'false',
                       'SOCIAL_V2_ENABLED': 'true',
                       'HQ_ASSETS_DIR': str(assets), 'DEFAULT_LOCALE': 'es',
                       **{flag: flag_value for flag in FLAGS}}
        backend_log = (output / f'backend-{phase}.log').open('wb')
        server = subprocess.Popen([str(binary)], cwd=root, env=runtime_env,
                                  stdin=subprocess.DEVNULL, stdout=backend_log,
                                  stderr=subprocess.STDOUT, start_new_session=True)
        for _ in range(240):
            assert server.poll() is None, 'Owned API exited during startup'
            try:
                with opener.open(origin + '/health', timeout=1) as response:
                    if response.status == 200:
                        return
            except OSError:
                pass
            time.sleep(.5)
        raise AssertionError('Owned API startup deadline')

    def stop():
        nonlocal server, backend_log
        if server and server.poll() is None:
            os.killpg(server.pid, signal.SIGTERM)
            try:
                server.wait(timeout=20)
            except subprocess.TimeoutExpired:
                os.killpg(server.pid, signal.SIGKILL)
                server.wait(timeout=10)
        server = None
        if backend_log:
            backend_log.close()
            backend_log = None

    def grant(party, code):
        sql("INSERT INTO party_security_role(party_id,role_id,approval_mode,active,created_at,version) "
            f"SELECT {party},id,'bootstrap',true,now(),1 FROM security_role WHERE code='{code}' "
            "ON CONFLICT DO NOTHING")

    def login(label):
        session = request('/login', body={'username': f'ranking.{label}@persona.test', 'password': PASSWORD},
                          method='POST')
        return session['token']

    try:
        run(['createdb', *routing, database])
        owned = True
        apply(root / 'scripts/__tests__/fixtures/production-schema-20260814.sql')
        apply(root / 'scripts/__tests__/fixtures/catalog-production-source-fixture.sql')
        (output / 'migrations.sql').write_bytes(run(['node', 'scripts/render-production-migration-batch.mjs']))
        apply(output / 'migrations.sql')
        ledger = json.loads(sql("SELECT coalesce(jsonb_agg(migration_id ORDER BY migration_id),'[]'::jsonb) "
                                "FROM tdf_schema_migration"))
        check('The complete canonical migration manifest is installed', ledger == expected_ids)
        report['migrationCount'] = len(expected_ids)

        # Accounts are created by the API itself; roles, artist profiles and the
        # follow graph are fixture rows.
        start('false', 'off')
        party = {}
        for label in ('fan', 'peer1', 'peer2', 'peer3', 'artist1', 'artist2', 'artist3', 'artist4'):
            account = request('/signup', method='POST', body={
                'firstName': 'Synthetic', 'lastName': label, 'email': f'ranking.{label}@persona.test',
                'password': PASSWORD, 'termsAccepted': True, 'termsVersion': 'tdf-account-terms-v1'})
            party[label] = int(account['partyId'])
        artists = [party[f'artist{n}'] for n in (1, 2, 3, 4)]
        a1, a2, a3, a4 = artists
        for label in ('fan', 'peer1', 'peer2', 'peer3'):
            grant(party[label], 'fan')
        for index, artist in enumerate(artists, start=1):
            grant(artist, 'artist')
            sql("INSERT INTO artist_profile(artist_party_id,slug,created_at) "
                f"VALUES({artist},'ranking-artist-{index}',now())")
        # The fan follows artist 1. Two peers follow artists 1 and 2, one peer
        # follows artists 1 and 3, nobody follows artist 4.
        follows = [('fan', a1), ('peer1', a1), ('peer1', a2), ('peer2', a1), ('peer2', a2),
                   ('peer3', a1), ('peer3', a3)]
        sql("INSERT INTO fan_follow(fan_party_id,artist_party_id,created_at) VALUES " +
            ','.join(f"({party[fan]},{artist},now())" for fan, artist in follows))
        # Social v2 is switched on for the fixture and the three peers opt into
        # Discover. Without evidence Discover orders them by a hash of the day, so
        # the roles are chosen from the order observed now, with the flags off and
        # before any interaction: the peer listed last becomes the author the fan
        # reacts to, and enabling the flag has to move that peer to the front.
        sql("UPDATE social_v2_runtime SET enabled=true")
        sql("INSERT INTO social_v2_preference(party_id,discoverable) VALUES " +
            ','.join(f"({party[label]},true)" for label in ('peer1', 'peer2', 'peer3')))
        sql(f"INSERT INTO fan_club(artist_party_id,name) VALUES({a1},'Synthetic ranking club')")
        peer_label = {party[label]: label for label in ('peer1', 'peer2', 'peer3')}
        observed_on = sql('SELECT current_date')
        baseline = [item['partyId'] for item in request('/social/v2/discover?limit=50', login('fan'))['items']]
        check('flags off: Discover offers exactly the three peers who opted in',
              sorted(baseline) == sorted(peer_label), baseline)
        second, third, target = (peer_label[peer] for peer in baseline)
        # The peers post in artist 1's club through the API, the target first. The
        # fan reacts to the target's post, the fan's only interaction evidence, and
        # another peer reacts to the next post, so the two older posts have one
        # reaction each and the newest has none.
        posts = {}
        for label in (target, second, third):
            created = request(f'/fans/me/clubs/{a1}/posts', login(label), method='POST', body={
                'fcpReqTitle': None, 'fcpReqContent': f'Synthetic post by {label}',
                'fcpReqParentId': None, 'fcpReqMediaUrls': []})
            posts[label] = created['fcpId']
        # Three public events on consecutive days; the list shows the latest
        # first. The earliest has the artist the fan follows in its lineup, the
        # second an artist the fan has no signal for, the last no lineup.
        state = sql("SELECT state.id FROM workflow_state state JOIN workflow_definition workflow "
                    "ON workflow.id=state.workflow_id WHERE workflow.code='social-event-lifecycle' "
                    "AND state.code='on_sale' AND state.active AND workflow.active")
        assert uuid.UUID(state)
        events = [918760001, 918760002, 918760003]
        for day, event in enumerate(events, start=1):
            sql("INSERT INTO social_event(id,title,start_time,end_time,price_cents,workflow_state_id,metadata,"
                f"event_type_id) VALUES({event},'Synthetic ranking event {day}',now()+interval '{day} days',"
                f"now()+interval '{day} days 2 hours',0,'{state}','{{\"isPublic\":true,\"currency\":\"USD\"}}',"
                "(SELECT id FROM event_type WHERE code='concert'))")
        for event, artist in ((events[1], a4), (events[0], a1)):
            lineup = sql(f"INSERT INTO social_artist_profile(party_id,name) VALUES('{artist}','Synthetic lineup "
                         f"{artist}') RETURNING id").splitlines()[0]
            sql(f"INSERT INTO event_artist(event_id,artist_id) VALUES({event},{lineup})")
        token = login('fan')
        fan = party['fan']
        reaction = sql("SELECT r.id FROM content_reaction_type r JOIN catalog_definition c ON c.id=r.catalog_id "
                       "WHERE c.code='content-reaction-types' AND r.code='heart'")
        request(f"/fans/me/clubs/{a1}/posts/{posts[target]}/react", token, method='POST',
                body={'crrReactionTypeId': reaction})
        request(f"/fans/me/clubs/{a1}/posts/{posts[second]}/react", login(third), method='POST',
                body={'crrReactionTypeId': reaction})

        def observe():
            recommendations = request('/fans/me/recommendations?limit=6', token)
            events = request('/social-events/events?scope=for_you&limit=200', token)
            discover = request('/social/v2/discover?limit=50', token)
            feed = request(f'/fans/me/clubs/{a1}/feed?sort=hot', token)
            return recommendations, events, discover, feed

        def check_recommendations(phase, rows):
            ids = [row['arecArtistId'] for row in rows]
            check(f'{phase}: recommendations are distinct, at most the limit, and only other listed artists '
                  'the fan does not follow',
                  len(ids) == len(set(ids)) <= 6 and set(ids) <= {a2, a3, a4}, rows)
            check(f'{phase}: every recommendation names a known reason and only followed artists as seeds',
                  all(row['arecReason'] in ('similar_fans', 'popular')
                      and set(row['arecSeedArtistIds']) <= {a1} for row in rows), rows)

        off = observe()
        check_recommendations('flags off', off[0])
        check('flags off: the follows-only ranking puts the artist two peers share first, then the one a '
              'single peer shares',
              [(row['arecArtistId'], row['arecReason']) for row in off[0]][:2]
              == [(a2, 'similar_fans'), (a3, 'similar_fans')], off[0])
        report['off'] = {'recommendations': off[0], 'events': [row.get('eventId') for row in off[1]], 'discover': off[2],
                         'feed': [row['fcfId'] for row in off[3]]}
        stop()

        start('true', 'on')
        # With the flag on the server stores a similarity generation at start, in
        # the background. Wait for it: before it exists the handler answers with
        # the popularity fallback, which says nothing about the stored ranking.
        for _ in range(120):
            generation = sql("SELECT coalesce((SELECT jsonb_build_object('artists',artist_count,'pairs',pair_count)"
                             "::text FROM artist_similarity_generation ORDER BY id DESC LIMIT 1),'')")
            if generation:
                break
            time.sleep(.5)
        check('flags on: the server stored a similarity generation at start', bool(generation))
        report['generation'] = json.loads(generation)
        # Artists 1 and 2 share two fans; artists 1 and 3 share one, below the
        # minimum support of two, so the stored generation holds exactly one pair.
        check('flags on: the stored generation holds the one pair two fans support',
              report['generation'] == {'artists': 3, 'pairs': 1}, report['generation'])
        token = login('fan')
        on = observe()
        check_recommendations('flags on', on[0])
        # The stored ranking keeps the supported pair and, unlike the follows-only
        # ranking, has no evidence for artist 3, which it lists as popular. An
        # ignored flag, an empty answer or the fallback without a generation
        # would each fail this.
        check('flags on: the stored ranking recommends the supported artist as similar and the '
              'single-fan artist only as popular',
              [(row['arecArtistId'], row['arecReason'], row['arecSeedArtistIds']) for row in on[0]]
              == [(a2, 'similar_fans', [a1]), (a3, 'popular', [])], on[0])
        check('flags on: the answer differs from the follows-only ranking',
              [(row['arecArtistId'], row['arecReason']) for row in on[0]]
              != [(row['arecArtistId'], row['arecReason']) for row in off[0]])
        # Migrations may seed events of their own (the SpaceTrip production
        # edition), so compare only the order of the events this test created.
        def listed(rows):
            return [int(row['eventId']) for row in rows if int(row['eventId']) in events]

        check('flags off: the three events are listed latest first', listed(off[1]) == events[::-1], listed(off[1]))
        check('flags on: the event list is a permutation of the list with the flag off',
              sorted(json.dumps(row, sort_keys=True) for row in on[1])
              == sorted(json.dumps(row, sort_keys=True) for row in off[1]))
        check('flags on: the event with the followed artist leads and the others keep their order',
              listed(on[1]) == [events[0], events[2], events[1]], listed(on[1]))
        check('flags on: the club feed holds the same items as with the flag off',
              sorted(json.dumps(row, sort_keys=True) for row in on[3])
              == sorted(json.dumps(row, sort_keys=True) for row in off[3]))

        def discovered(payload):
            return [item['partyId'] for item in payload['items']]

        assert sql('SELECT current_date') == observed_on, 'The day changed during the test; run it again'
        check('flags off: Discover keeps the order observed before the interactions, with the author '
              'the fan reacted to last',
              discovered(off[2]) == baseline and baseline[-1] == party[target], off[2])
        check('flags on: Discover offers the same people and moves the author the fan reacted to from '
              'last to first',
              discovered(on[2]) == [party[target], party[second], party[third]], on[2])
        def feed_ids(rows):
            return [row['fcfId'] for row in rows]

        check('flags off: the hot feed orders the two posts with one reaction newest first, then the '
              'post without reactions',
              feed_ids(off[3]) == [posts[second], posts[target], posts[third]], feed_ids(off[3]))
        check('flags on: the hot feed puts the post of the author the fan reacted to first and keeps '
              'the others in order',
              feed_ids(on[3]) == [posts[target], posts[second], posts[third]], feed_ids(on[3]))
        check('flags on: the fan is never offered to themself',
              str(fan) not in json.dumps([row['arecArtistId'] for row in on[0]]))
        report['on'] = {'recommendations': on[0], 'events': [row.get('eventId') for row in on[1]], 'discover': on[2],
                        'feed': [row['fcfId'] for row in on[3]]}
        report['status'] = 'PASS'
    finally:
        stop()
        if owned:
            subprocess.run(['dropdb', *routing, '--if-exists', database], cwd=root, env=env,
                           capture_output=True, timeout=120)
        (output / 'report.json').write_text(json.dumps(report, indent=2, sort_keys=True) + '\n')
    print(f"Ranking flags verified through the API: {len(report['assertions'])} assertions, "
          f"{len(report['requests'])} requests.")


if __name__ == '__main__':
    main()
