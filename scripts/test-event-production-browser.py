#!/usr/bin/env python3
"""Build a synthetic, fully migrated, owned database and rehearse the actual compiled app."""
import argparse
import json
import os
from pathlib import Path
import signal
import socket
import subprocess
import tempfile
import time
import urllib.request
import uuid

ROOT = Path(__file__).resolve().parents[1]
p = argparse.ArgumentParser()
p.add_argument('--binary', required=True, type=Path)
p.add_argument('--output', required=True, type=Path)
p.add_argument('--kit', help='Optional local private production ZIP. Only aggregate import counts go to the receipt.', type=Path)
args = p.parse_args()
binary = args.binary.resolve()
out = args.output.resolve()
out.mkdir(parents=True, exist_ok=False)
assert binary.is_file() and (ROOT/'tdf-hq-ui/dist/index.html').is_file()
host = os.environ['PGHOST']
assert host == '127.0.0.1' or (Path(host).is_absolute() and Path(host).resolve().is_relative_to(Path(tempfile.gettempdir()).resolve())) or (Path(host).is_absolute() and Path(host).resolve().is_relative_to(Path('/private/tmp')))
db = 'tdf_production_rehearsal_' + uuid.uuid4().hex[:12]
env = {key: os.environ[key] for key in ('PATH','HOME','USER','LANG','TMPDIR','PGHOST','PGPORT','PGUSER','PGPASSWORD','NODE_PATH','TDF_BROWSER_CHANNEL') if key in os.environ}
env['PGDATABASE'] = db
def run(cmd, **kw):
    return subprocess.run(cmd, env=env, cwd=ROOT, check=True, **kw)
def sql(statement):
    return run(['psql','-XAtq','-v','ON_ERROR_STOP=1','-c',statement],capture_output=True,text=True).stdout.strip()
with socket.socket() as s:
    s.bind(('127.0.0.1',0)); port=s.getsockname()[1]
with socket.socket() as s:
    s.bind(('127.0.0.1',0)); ui_port=s.getsockname()[1]
origin=f'http://127.0.0.1:{port}'
opener=urllib.request.build_opener(urllib.request.ProxyHandler({}))
def post(path,body):
    request=urllib.request.Request(origin+path,json.dumps(body).encode(),{'Content-Type':'application/json'},method='POST')
    with opener.open(request,timeout=20) as reply: return json.load(reply)
def start(director,log):
    runtime={**env,'ALLOWED_ORIGINS':f'http://127.0.0.1:{ui_port}','APP_ENV':'test','APP_PORT':str(port),'HQ_ASSETS_DIR':str(out/'assets'),'DEFAULT_LOCALE':'es','CONTENT_STORAGE_UPLOADS_ENABLED':'true','TDF_EVENT_APPROVER_PARTY_ID':str(director)}
    for name in ('RESET_DB','RUN_MIGRATIONS','AUTO_APPLY_PRODUCTION_MIGRATIONS','SEED_DB','EVENT_DISCOVERY_ENABLED','ARTIST_ENRICHMENT_ENABLED','EVENT_LOGISTICS_RECHECK_ENABLED','OPERATIONS_WORKER_ENABLED'):
        runtime[name]='false'
    proc=subprocess.Popen([str(binary)],cwd=out,env=runtime,stdout=log,stderr=subprocess.STDOUT)
    try:
        for _ in range(150):
            if proc.poll() is not None: raise RuntimeError('API exited; inspect backend.log')
            try:
                if opener.open(origin+'/health',timeout=1).status==200:return proc
            except OSError: pass
            time.sleep(.2)
        raise RuntimeError('API startup deadline')
    except BaseException:
        if proc.poll() is None: proc.terminate();proc.wait(timeout=10)
        raise
(out/'assets').mkdir()
run(['createdb',db])
proc=None
try:
    with (out/'setup.log').open('wb') as setup:
        for name in ('production-schema-20260814.sql','catalog-production-source-fixture.sql'):
            run(['psql','-Xq','-v','ON_ERROR_STOP=1','-f',str(ROOT/'scripts/__tests__/fixtures'/name)],stdout=setup,stderr=setup)
        batch=run(['node','scripts/render-production-migration-batch.mjs'],capture_output=True).stdout
        run(['psql','-Xq','-v','ON_ERROR_STOP=1'],input=batch,stdout=setup,stderr=setup)
        refinement=run(['python3','formal/event-production/refine_finance.py'],capture_output=True).stdout
        run(['psql','-Xq','-v','ON_ERROR_STOP=1'],input=refinement,stdout=setup,stderr=setup)
    with (out/'backend.log').open('wb') as log:
        proc=start(0,log)
        users={}
        for role in ('direction','finance','production','jury','artist1','artist2','fan'):
            result=post('/signup',{'firstName':'Synthetic','lastName':role,'email':role+'@studio.example.test','password':'Rehearsal-studio-34217','termsAccepted':True,'termsVersion':'tdf-account-terms-v1'})
            users[role]=result['partyId']
        proc.terminate();proc.wait(timeout=10);proc=None
        proc=start(users['direction'],log)
        config={'uiPort':ui_port,'origin':origin,'users':users,'out':str(out),'dist':str(ROOT/'tdf-hq-ui/dist'),'kit':str(args.kit.resolve()) if args.kit else None}
        run(['node','scripts/test-event-production-browser.cjs'],input=json.dumps(config).encode(),timeout=480)
        assert sql("SELECT enabled FROM music_contest WHERE slug='spacetrip-2027'")=='f'
finally:
    if proc and proc.poll() is None: proc.terminate();proc.wait(timeout=10)
    run(['dropdb',db])
