#!/usr/bin/env python3
"""Built web routes, real browser audio and PostgreSQL with an HTTP fixture."""
import argparse
import io
import json
import mimetypes
import os
from pathlib import Path
import re
import subprocess
import tempfile
from urllib.parse import urlsplit
from uuid import UUID
import wave

from playwright.sync_api import sync_playwright, expect
from verify import ROOT, query, seed

DIST = ROOT / 'tdf-hq-ui/dist'
HOST = 'https://listener.test'


def recording_audio():
    output = io.BytesIO()
    with wave.open(output, 'wb') as wav:
        wav.setparams((1, 2, 8000, 0, 'NONE', ''))
        wav.writeframes(b'\x00\x00' * 8000 * 7)
    return output.getvalue()


def run(data, rows, engine, executable):
    artist, visitor = rows[0]['owner'], rows[0]['guest']
    audio = recording_audio()
    requests = []
    errors = []

    def intercept(route, identity):
        request = route.request
        path = urlsplit(request.url).path
        headers = {'Access-Control-Allow-Origin': HOST, 'Access-Control-Allow-Credentials': 'true',
                   'Access-Control-Allow-Headers': 'content-type, authorization', 'Cache-Control': 'no-store'}
        def reply(payload, status=200):
            route.fulfill(status=status, headers=headers, json=payload)
        if request.method == 'OPTIONS':
            return route.fulfill(status=204, headers=headers)
        if request.is_navigation_request():
            return route.fulfill(path=DIST/'index.html', content_type='text/html')
        if path.startswith('/assets/') and (DIST/path[1:]).is_file():
            return route.fulfill(path=DIST/path[1:], content_type=mimetypes.guess_type(path)[0])
        if path == '/session':
            return reply({'partyId': identity, 'username': 'viewer', 'displayName': 'Viewer',
                          'roles': ['Fan'], 'modules': [], 'featureFlags': []} if identity else {}, 200 if identity else 401)
        if path.endswith('/profiles/'+str(identity)):
            return reply({'sppPartyId': identity, 'sppDisplayName': 'Viewer'})
        if path == '/artists/spec/public':
            return reply({'apArtistId': artist, 'apDisplayName': 'Spec Artist', 'apSlug': 'spec'})
        if path == f'/music/artists/{artist}/songs':
            songs = query(data, f"SELECT item::text AS result FROM music_artist_profile_songs({artist},'EC',0) item;")
            return reply(songs)
        if re.fullmatch(r'/music/assets/[a-f0-9-]+/access', path):
            asset = UUID(path.split('/')[-2])
            allowed = query(data, f"SELECT to_json(music_public_asset_accessible('{asset}','EC'))::text AS result;")[0]
            return reply({'url': HOST+'/sample.wav', 'mediaType': 'audio/wav', 'expiresAt': '2099-01-01T00:00:00Z'} if allowed else {}, 200 if allowed else 403)
        if path == '/sample.wav':
            return route.fulfill(content_type='audio/wav', body=audio)
        if path in ('/music/me/playback-events', '/music/playback-events'):
            body = request.post_data_json
            auth = path == '/music/me/playback-events'
            assert auth == bool(identity)
            aid = 'NULL' if auth else "'test-guest'"
            def uuid(key): return str(UUID(body[key]))
            kind = body['eventType']
            assert kind in {'play_start','progress','pause','seek','complete','skip','error','buffering','quality_selected'}
            query(data, f"""SELECT music_record_playback_event('{uuid("eventId")}','{uuid("sessionId")}',
                  {int(body["sequenceNumber"])},{identity if auth else 'NULL'},{aid},
                  '{uuid("releaseVersionId")}','{uuid("recordingId")}','{kind}',{int(body["positionMs"])},
                  {int(body["listenedDeltaMs"])},NULL,'EC',clock_timestamp(),'{{}}');""")
            requests.append((identity,kind,body['recordingId']))
            return reply({})
        if path == '/music/me/top-songs/published':
            assert identity and request.method == 'PUT'
            query(data, f'INSERT INTO music_shared_listener_chart VALUES ({identity}) ON CONFLICT DO NOTHING;'
                  if request.post_data_json else f'DELETE FROM music_shared_listener_chart WHERE party_id={identity};')
            return reply({})
        if path == '/music/me/top-songs' or re.fullmatch(r'/music/listeners/\d+/top-songs', path):
            own = path == '/music/me/top-songs'
            owner = identity if own else int(path.split('/')[3])
            if not owner:
                return reply({},401)
            chart = query(data, f"SELECT COALESCE(music_listener_chart({owner},{identity if own else 'NULL'},'EC'),'null')::text AS result;")[0]
            return reply(chart, 200 if chart is not None else 404)
        if path.endswith('/rsvp-feed'):
            return reply({'feedItems': [], 'feedNextCursor': None})
        if '/radio/presence' in path:
            return reply(None)
        return reply([])

    with sync_playwright() as driver:
        if engine == 'chromium':
            browser = driver.chromium.launch(
                executable_path=executable or os.getenv('CHROME_BIN'),
                args=['--no-sandbox', '--disable-dev-shm-usage', '--disable-gpu', '--no-zygote', '--single-process'],
            )
        else:
            browser = driver.webkit.launch(executable_path=executable)
        def page_for(identity):
            context = browser.new_context(viewport={'width':390, 'height':844}, has_touch=True, service_workers='block')
            page = context.new_page()
            page.on('pageerror', lambda err: errors.append(str(err)))
            page.route('**/*', lambda route: intercept(route, identity))
            return page
        page = page_for(artist)
        page.goto(HOST+'/a/spec')
        hero = page.get_by_role('button', name=re.compile('Reproducir a Spec Artist'))
        expect(hero).to_be_visible(timeout=20000)
        assert not any(k == 'play_start' for _, k, _ in requests)
        hero.focus()
        page.keyboard.press('Enter')
        player = page.get_by_role('region',name='Reproductor global')
        expect(player).to_be_visible()
        page.wait_for_function("[...document.querySelectorAll('audio')].some(a => a.currentTime >= 5.5)", timeout=20000)
        owner_chart = f'/perfil/{artist}/canciones'
        page.goto(HOST+f'/perfil/{artist}')
        publish = page.get_by_role('button',name='Publicar mi lista')
        expect(publish).to_be_visible(timeout=15000)
        expect(page.get_by_text('1 escucha',exact=True)).to_be_visible()
        publish.click()
        page.get_by_role('button',name=re.compile('Reproducir Spec same-title')).click()
        page.wait_for_function("[...document.querySelectorAll('audio')].some(a => !a.paused && a.currentTime > 0)")
        page.evaluate("window.chartAudio = [...document.querySelectorAll('audio')].find(a => !a.paused)")
        page.get_by_role('link',name='Abrir enlace público').click()
        assert page.evaluate("window.chartAudio.isConnected && !window.chartAudio.paused")
        page.get_by_role('button',name='Pausar',exact=True).click()
        selected = next(r for i,k,r in requests if i == artist and k == 'play_start')
        for identity in (visitor, None):
            other = page_for(identity)
            other.goto(HOST+owner_chart)
            other.get_by_role('button',name=re.compile('Reproducir Spec same-title')).click()
            other.wait_for_function("[...document.querySelectorAll('audio')].some(a => a.currentTime >= 5.5)", timeout=20000)
            assert (identity,'play_start',selected) in requests
            other.get_by_role('button',name='Pausar',exact=True).click()
        page.get_by_role('button', name='Hacer privada').click()
        expect(page.get_by_text('Solo tú puedes ver tu lista.')).to_be_visible()
        other.reload()
        expect(other.get_by_text('Esta lista no está disponible.')).to_be_visible()
        totals = query(data, f"""SELECT jsonb_object_agg(p,n)::text AS result FROM
          (SELECT COALESCE(party_id::text,'anonymous') p,count(*) n FROM music_playback_event
           WHERE eligible_play AND recording_id='{selected}' GROUP BY 1) counts;""")[0]
        assert totals == {str(artist):1, str(visitor):1, 'anonymous':1}, totals
        assert not errors, errors
        print(f'{engine} {browser.version}: artist, private chart, publish, member/guest replay, attribution and revoke passed.')
        browser.close()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--browser', choices=['chromium', 'webkit'], default='chromium')
    parser.add_argument('--executable-path', help='Path to a compatible Playwright browser executable')
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='tdf-browser-chart-') as directory:
        data=Path(directory)/'data'
        subprocess.run([Path(os.environ['PG_BIN'])/'initdb','-D',data,'-U','postgres','-A','trust'],
                       check=True,stdout=subprocess.DEVNULL)
        run(data, seed(data, duration_ms=6000), args.browser, args.executable_path)
