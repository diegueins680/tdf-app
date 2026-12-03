#!/usr/bin/env python3
"""Build a synthetic, fully migrated, owned database and rehearse the actual compiled app."""
import argparse
import json
import os
from pathlib import Path
import wave
import io
import zipfile
from xml.sax.saxutils import escape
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
os.umask(0o077)
out.mkdir(parents=True, exist_ok=False)
assert binary.is_file() and (ROOT/'tdf-hq-ui/dist/index.html').is_file()
host = os.environ['PGHOST']
assert host == '127.0.0.1' or (Path(host).is_absolute() and Path(host).resolve().is_relative_to(Path(tempfile.gettempdir()).resolve())) or (Path(host).is_absolute() and Path(host).resolve().is_relative_to(Path('/private/tmp')))
db = 'tdf_production_rehearsal_' + uuid.uuid4().hex[:12]
env = {key: os.environ[key] for key in ('PATH','HOME','USER','LANG','TMPDIR','PGHOST','PGPORT','PGUSER','PGPASSWORD','NODE_PATH','TDF_BROWSER_CHANNEL') if key in os.environ}
env['PGDATABASE'] = db
env['COMMERCE_LOOKUP_TOKEN_SECRET'] = uuid.uuid4().hex + uuid.uuid4().hex
def run(cmd, **kw):
    return subprocess.run(cmd, env=env, cwd=ROOT, check=True, **kw)
def sql(statement):
    return run(['psql','-XAtq','-v','ON_ERROR_STOP=1','-c',statement],capture_output=True,text=True).stdout.strip()
def sample_kit():
    """Portable synthetic data in the same workbook layout as the private kit."""
    def workbook(sheets):
        output=io.BytesIO()
        with zipfile.ZipFile(output,'w',zipfile.ZIP_DEFLATED) as book:
            names=[]; rels=[]
            for index,(name,rows) in enumerate(sheets.items(),1):
                names.append(f'<sheet name="{name}" r:id="r{index}"/>')
                rels.append(f'<Relationship Id="r{index}" Target="worksheets/sheet{index}.xml"/>')
                rendered=[]
                for number,values in rows.items():
                    cells=''.join(f'<c r="{chr(65+i)}{number}" t="inlineStr"><is><t>{escape(str(v))}</t></is></c>' for i,v in enumerate(values))
                    rendered.append(f'<row r="{number}">{cells}</row>')
                book.writestr(f'xl/worksheets/sheet{index}.xml','<worksheet><sheetData>'+''.join(rendered)+'</sheetData></worksheet>')
            book.writestr('xl/workbook.xml','<workbook xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets>'+''.join(names)+'</sheets></workbook>')
            book.writestr('xl/_rels/workbook.xml.rels','<Relationships>'+''.join(rels)+'</Relationships>')
        return output.getvalue()
    sample=out/'kit-ficticio.zip'
    with zipfile.ZipFile(sample,'w',zipfile.ZIP_DEFLATED) as archive:
        archive.writestr('ensayo/presupuesto.xlsx',workbook({'Decisión':{i:['Variable '+str(i),v] for i,v in enumerate([10,10,20,15,20,15,.02,.01,2,.1],6)},
            'Costos':{2:['Costo','USD','Unidad'],3:['Escenario de ensayo',300,'jornada']},
            'Escenarios':{2:['Nombre','Bajo','Base','Alto'],3:['Entradas',10,20,30],4:['Proyectos',2,3,4],5:['Efectivo',0,100,200],6:['Especie',0,50,100]}}))
        archive.writestr('ensayo/control-operativo.xlsx',workbook({'Hitos':{3:['Hito','Responsable'],4:['Verificar escenario','Producción']}}))
    return sample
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
    runtime={**env,'ALLOWED_ORIGINS':f'http://127.0.0.1:{ui_port}','APP_ENV':'test','COMMERCE_CHECKOUT_ENV':'sandbox','COMMERCE_BANK_TRANSFER_INSTRUCTIONS':'Cuenta ficticia de ensayo sin fondos.','APP_PORT':str(port),'HQ_ASSETS_DIR':str(out/'assets'),'DEFAULT_LOCALE':'es','CONTENT_STORAGE_UPLOADS_ENABLED':'true','TDF_EVENT_APPROVER_PARTY_ID':str(director)}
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
        ranking=out/'ranking.sql'
        ranking.write_bytes(run(['python3','formal/event-production/refine_ranking.py'],capture_output=True).stdout)
        run(['psql','-Xq','-v','ON_ERROR_STOP=1','-v','ranking_refinement='+str(ranking),'-f','tdf-hq/test/integration/music_contest.sql'],stdout=setup,stderr=setup)
        refinement=run(['python3','formal/event-production/refine_finance.py'],capture_output=True).stdout
        run(['psql','-Xq','-v','ON_ERROR_STOP=1'],input=refinement,stdout=setup,stderr=setup)
    with (out/'backend.log').open('wb') as log:
        proc=start(0,log)
        users={}
        for role in ('direction','finance','production','jury','artist1','artist2','fan','admin'):
            result=post('/signup',{'firstName':'Synthetic','lastName':role,'email':role+'@studio.example.test','password':'Rehearsal-studio-34217','termsAccepted':True,'termsVersion':'tdf-account-terms-v1'})
            users[role]=result['partyId']
        proc.terminate();proc.wait(timeout=10);proc=None
        sql(f"""INSERT INTO party_security_role(party_id,role_id,approval_mode,active,created_at,version)
            SELECT {int(users['admin'])},id,'bootstrap',true,now(),1 FROM security_role WHERE code='admin'""")
        # External prerequisites for the owned sandbox shop. All applicant actions, holds,
        # payment reports and approvals run through the real service in the browser.
        fixture=(ROOT/'tdf-hq/test/integration/ticket_manual_review_fixture.sql').read_text()
        run(['psql','-Xq','-v','ON_ERROR_STOP=1'],input=fixture.encode(),stdout=subprocess.DEVNULL)
        sql(f"UPDATE social_event SET organizer_party_id='{int(users['direction'])}' WHERE id=7001")
        sql("UPDATE event_ticket_tier SET code='contest-registration',price_cents=1500,allow_transfers=false WHERE id=7001")
        sql("""INSERT INTO social_event(id,organizer_party_id,title,start_time,end_time,event_type_id,workflow_state_id,capacity)
            SELECT 7002,organizer_party_id,'Última plaza de ensayo',start_time,end_time,event_type_id,workflow_state_id,1 FROM social_event WHERE id=7001;
            INSERT INTO event_ticket_tier(id,event_id,code,name,price_cents,currency,quantity_total,quantity_sold,is_active,allow_transfers)
            VALUES(7002,7002,'general','General',1500,'USD',10,0,true,false);
            INSERT INTO event_ticket_checkout_policy(event_id,policy_version,currency,buyer_fee_bps,organizer_fee_bps,tax_bps,hold_minutes,terms_version,terms_summary,refund_policy,max_tickets_per_order)
            SELECT 7002,policy_version,currency,buyer_fee_bps,organizer_fee_bps,tax_bps,hold_minutes,terms_version,terms_summary,refund_policy,1 FROM event_ticket_checkout_policy WHERE event_id=7001;
            UPDATE event_ticket_checkout_policy SET approval_status='approved',active=true,approved_at=now(),approved_by='sandbox' WHERE event_id=7002;
            """)
        for role in ('artist1','artist2'):
            sql(f"INSERT INTO artist_profile(artist_party_id,slug,created_at) VALUES({int(users[role])},'ensayo-{role}',now())")
        with wave.open(str(out/'cancion.wav'),'wb') as audio:
            audio.setparams((1,2,8000,0,'NONE','not compressed'))
            audio.writeframes(bytes(16000*35))
        run(['ffmpeg','-loglevel','error','-f','lavfi','-i','color=size=32x32:rate=5:color=black','-t','2','-c:v','libvpx',str(out/'escena.webm')])
        proc=start(users['direction'],log)
        config={'uiPort':ui_port,'origin':origin,'users':users,'out':str(out),'dist':str(ROOT/'tdf-hq-ui/dist'),'genre':sql('SELECT code FROM genre WHERE active ORDER BY code LIMIT 1'),'kitSource':'operator-supplied' if args.kit else 'repository-generated','revision':subprocess.check_output(['git','rev-parse','HEAD'],cwd=ROOT,text=True).strip(),'kit':str(args.kit.resolve() if args.kit else sample_kit())}
        run(['node','scripts/test-event-production-browser.cjs'],input=json.dumps(config).encode(),timeout=480)
        assert sql("SELECT c.enabled OR coalesce((s.metadata::jsonb->>'isPublic')::boolean,true) OR c.registration_event IS NOT NULL FROM music_contest c JOIN event_production_edition e ON e.slug=c.slug JOIN social_event s ON s.id=e.event_id WHERE c.slug='spacetrip-2027'")=='f'
        assert sql("SELECT quantity_sold FROM event_ticket_tier WHERE id=7002")=='1'
        receipt=json.loads((out/'browser.json').read_text())
        receipt.update(originalEdition='private-draft-sales-closed', rankingCases=1024, financeStates=7, financeTransitions=70, financeRejections=51)
        (out/'browser.json').write_text(json.dumps(receipt,indent=2)+'\n')
finally:
    if proc and proc.poll() is None: proc.terminate();proc.wait(timeout=10)
    run(['dropdb',db])
