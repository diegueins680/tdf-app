#!/usr/bin/env python3
"""Compare a finite reference model with the shipped PostgreSQL functions."""
import itertools
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[2]
MIGRATIONS = (
    'init_schema', '2026-07-12_notification_table', '2026-08-05_artist_enrichment',
    '2026-08-13_unified_checkout_core', '2026-09-04_access_request_notification_types',
    '2026-09-11_music_release_platform', '2026-09-15_music_version_parties',
    '2026-09-15_music_party_details', '2026-09-15_music_preview_ranges',
    '2026-09-16_music_playback_identity', '2026-10-30_artist_featured_track',
    '2026-11-06_music_media_health', '2026-12-02_listener_charts',
)


def query(data, statement):
    binary = Path(os.environ['PG_BIN']) / 'postgres'
    # Single-user PostgreSQL runs real transactions in an owned, socket-free cluster.
    command = [binary, '--single', '-j', '-D', data, 'postgres']
    sql = '\n'.join(line for line in statement.splitlines() if line.strip()) + '\n\n'
    run = subprocess.run(command, input=sql, text=True, capture_output=True, check=True)
    if re.search(r'\b(ERROR|FATAL|PANIC):', run.stderr):
        raise RuntimeError(run.stderr[:4000])
    return [json.loads(row) for row in re.findall(r'\d+: result = "(.*)"\s+\(typeid', run.stdout)]


def seed(data, duration_ms=180000):
    for name in MIGRATIONS:
        query(data, (ROOT / 'tdf-hq/sql' / (name + '.sql')).read_text())
    source = (ROOT / 'tdf-hq/test/TDF/MusicPublicationSpec.hs').read_text()
    block = source.split('[ "CREATE OR REPLACE FUNCTION music_spec_publishable', 1)[1].split(']) []', 1)[0]
    fixture = '\n'.join(json.loads(x) for x in re.findall(r'"(?:[^"\\]|\\.)*"',
                           '"CREATE OR REPLACE FUNCTION music_spec_publishable' + block))
    # One public territory gives the model both authorized and denied viewers.
    fixture = fixture.replace("ARRAY['Worldwide'],'full','none'", "ARRAY['EC'],'full','none'")
    fixture = fixture.replace("slug,180000,", f"slug,{duration_ms},")
    query(data, fixture)
    query(data, """
      INSERT INTO party(display_name) VALUES ('Music publication spec'),('Visitor');
      DO $$ BEGIN FOR n IN 1..12 LOOP PERFORM music_spec_publishable('same-title'); END LOOP; END $$;
      UPDATE music_release_version SET state='scheduled',scheduled_by=created_by,
        release_at_utc=clock_timestamp()+interval '1 millisecond',release_timezone='UTC';
    """)
    query(data, 'SELECT music_publish_due(50);')
    rows = query(data, """SELECT json_build_object('r',r.id,'v',t.release_version_id,
        'owner',p.artist_party_id,'guest',(SELECT id FROM party WHERE display_name='Visitor'))::text AS result
        FROM music_recording r JOIN music_release_track t ON t.recording_id=r.id
        JOIN music_public_release p ON p.release_version_id=t.release_version_id ORDER BY r.id""")
    assert len(rows) == 12
    return rows


def rank(counts, ages, ids, published, owner_view, allowed):
    if not published and not owner_view:
        return None
    candidates = [i for i, count in enumerate(counts) if count and allowed]
    candidates.sort(key=lambda i: (-counts[i], ages[i], ids[i]))
    return [(ids[i], counts[i]) for i in candidates[:10]]


def chart_query(owner, viewer, country):
    return f"SELECT COALESCE(music_listener_chart({owner},{viewer},'{country}'),'null')::text AS result;"


def play(row, owner, age, delta=30000):
    return f"""SELECT music_record_playback_event(gen_random_uuid(),gen_random_uuid(),0,{owner},NULL,
      '{row['v']}','{row['r']}','progress',{delta},{delta},NULL,'EC',
      now()-interval '{age} hours','{{}}');"""


def check(data, rows):
    owner, guest = rows[0]['owner'], rows[0]['guest']
    ids = [r['r'] for r in rows[:2]]
    checks = 0
    for counts in itertools.product(range(3), repeat=2):
        for ages in ((1, 2), (2, 1), (1, 1)):
            sql = ['BEGIN;', 'DELETE FROM music_playback_event;', 'DELETE FROM music_shared_listener_chart;']
            for row, count, age in zip(rows, counts, ages):
                sql.extend(play(row, owner, age) for _ in range(count))
            # Guest listens, incomplete listens, exact old boundary and future evidence are all excluded.
            sql += [play(rows[0], guest, 1), play(rows[0], owner, 1, 1000),
                    play(rows[1], owner, 720), play(rows[1], owner, -1)]
            expected = []
            for shared in (False, True):
                if shared:
                    sql.append(f'INSERT INTO music_shared_listener_chart VALUES ({owner});')
                for own_view, allowed in itertools.product((False, True), repeat=2):
                    sql.append(chart_query(owner, owner if own_view else 'NULL', 'EC' if allowed else 'US'))
                    expected.append(rank(counts, ages, ids, shared, own_view, allowed))
            sql += ['DELETE FROM music_shared_listener_chart;', chart_query(owner, 'NULL', 'EC'), 'ROLLBACK;']
            expected.append(None)
            actual = query(data, '\n'.join(sql))
            observed = [None if c is None else [(s['recordingId'], s['playCount']) for s in c['songs']] for c in actual]
            assert observed == expected, (counts, ages, observed, expected)
            checks += len(expected)
    row = rows[0]
    checks_sql = f"""
      BEGIN;
      SELECT music_set_artist_featured_track({owner},'{row['r']}',NULL,'EC');
      SELECT (SELECT item->'recordingId' FROM music_artist_profile_songs({owner},'EC',0) item LIMIT 1)::text AS result;
      SELECT count(*)::text AS result FROM music_artist_profile_songs({owner},'US',0);
      CREATE TEMP TABLE replay AS SELECT gen_random_uuid() e,gen_random_uuid() s,now() t;
      SELECT to_json(music_record_playback_event(e,s,0,{guest},NULL,'{row['v']}','{row['r']}',
        'progress',30000,30000,NULL,'EC',t,'{{}}'))::text AS result FROM replay;
      SELECT to_json(music_record_playback_event(e,s,0,{guest},NULL,'{row['v']}','{row['r']}',
        'progress',30000,30000,NULL,'EC',t,'{{}}'))::text AS result FROM replay;
      {chart_query(guest, guest, 'EC')}
      {chart_query(owner, owner, 'EC')}
      {''.join(play(r, owner, 1) for r in rows)}
      {chart_query(owner, owner, 'EC')}
      ROLLBACK;
    """
    featured, denied, inserted, duplicate, visitor, original, top = query(data, checks_sql)
    assert [featured, denied, inserted, duplicate] == [row['r'], 0, 'inserted', 'duplicate']
    assert original['songs'] == [] and [(s['recordingId'], s['playCount']) for s in visitor['songs']] == [(row['r'], 1)]
    assert [s['recordingId'] for s in top['songs']] == [r['r'] for r in rows[:10]]
    print(f'{checks} model/SQL comparisons passed, plus featured selection, replay, attribution and top-ten checks.')


if __name__ == '__main__':
    if 'PG_BIN' not in os.environ:
        os.environ['PG_BIN'] = str(Path(shutil.which('initdb') or 'initdb').resolve().parent)
    with tempfile.TemporaryDirectory(prefix='tdf-listener-chart-') as directory:
        data = Path(directory) / 'data'
        subprocess.run([Path(os.environ['PG_BIN'])/'initdb', '-D', data, '-U', 'postgres', '-A', 'trust'],
                       check=True, stdout=subprocess.DEVNULL)
        check(data, seed(data))
