import json, sys, tempfile, threading, unittest, urllib.error, urllib.request
from pathlib import Path
from unittest.mock import patch
sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
import plans
from domain import Store, Denied, PLANS, plan_of, storage_of
from media import queue_render
from providers import Providers, Vault
from server import Server
from cryptography.fernet import Fernet

BUYER={'id':1,'name':'Banda','admin':False};ADMIN={'id':2,'name':'Admin','admin':True};OTHER={'id':3,'name':'Otra','admin':False}
SALE={'PLAN_PAYMENT_INSTRUCTIONS':'Banco X, cuenta 123, TDF Records'}

class PlanTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.store=Store(Path(self.tmp.name)/'db.sqlite');self.now=self.start=1_800_000_000.0
  for a in (BUYER,ADMIN,OTHER):self.store.user(a)
  import collections;disk=collections.namedtuple('disk','total used free')(10**13,0,10**13)
  for p in (patch.object(plans,'clock',lambda:self.now),patch('domain.time.time',lambda:self.now),patch('domain.shutil.disk_usage',lambda path:disk)):p.start();self.addCleanup(p.stop)
 def denied(self,status,fn,*a):
  with self.assertRaises(Denied) as e:fn(self.store,*a)
  self.assertEqual(e.exception.status,status)
 def plan(self,who=BUYER):
  with self.store.db() as d:return plan_of(d,who['id'],self.now)
 def paid(self,plan='artist',months=1,who=BUYER):
  rid=plans.request(self.store,who,{'plan':plan,'months':months},SALE)['id'];plans.claim(self.store,who,rid,{'reference':'TRX 991'});return rid
 def test_instructions_keep_their_line_breaks(self):
  self.assertEqual(plans.instructions({'PLAN_PAYMENT_INSTRUCTIONS':'Banco A: 1\\nBanco B: 2 '}),'Banco A: 1\nBanco B: 2')
  self.assertIsNone(plans.instructions({'PLAN_PAYMENT_INSTRUCTIONS':' '}))
 def test_plans_are_not_sold_until_payment_instructions_exist(self):
  self.denied(409,plans.request,BUYER,{'plan':'artist'},{})
  self.assertFalse(plans.summary(self.store,BUYER,{})['on_sale'])
 def test_request_shows_amount_code_and_instructions_and_allows_one_open_request(self):
  r=plans.request(self.store,BUYER,{'plan':'pro','months':3},SALE)
  self.assertEqual((r['amount_usd'],r['instructions']),(57,SALE['PLAN_PAYMENT_INSTRUCTIONS']));self.assertRegex(r['code'],'^TDF-PLAN-[0-9A-F]{8}$')
  self.denied(409,plans.request,BUYER,{'plan':'artist'},SALE)
  for bad in ({'plan':'free'},{'plan':'gold'},{'plan':'pro','months':0},{'plan':'pro','months':13},{'plan':'pro','months':True},{'plan':'pro','months':'2'}):self.denied(400,plans.request,OTHER,bad,SALE)
  self.assertEqual(self.plan(),'free')
 def test_only_another_administrator_approves_and_only_with_a_payment_reference(self):
  rid=plans.request(self.store,BUYER,{'plan':'artist'},SALE)['id']
  self.denied(409,plans.decide,ADMIN,rid,{'approve':True})
  self.denied(400,plans.claim,BUYER,rid,{'reference':' '});self.denied(404,plans.claim,OTHER,rid,{'reference':'TRX 1'})
  plans.claim(self.store,BUYER,rid,{'reference':'TRX 1'})
  self.denied(404,plans.decide,OTHER,rid,{'approve':True});self.denied(404,plans.decide,BUYER,rid,{'approve':True});self.denied(404,plans.pending,BUYER)
  self.denied(400,plans.decide,ADMIN,rid,{'approve':'yes'})
  self.assertEqual([r['id'] for r in plans.pending(self.store,ADMIN)],[rid]);self.assertEqual(self.plan(),'free')
  plans.decide(self.store,ADMIN,rid,{'approve':True})
  self.assertEqual(self.plan(),'artist');self.assertEqual(plans.pending(self.store,ADMIN),[])
  self.denied(409,plans.decide,ADMIN,rid,{'approve':True});self.denied(409,plans.decide,ADMIN,rid,{'approve':False,'note':'x'})
  with self.store.db() as d:self.assertEqual(d.execute('SELECT count(*) FROM plan_grants').fetchone()[0],1)
  own=self.paid(who=ADMIN);self.denied(403,plans.decide,ADMIN,own,{'approve':True})
  self.assertEqual(self.plan(ADMIN),'free')
 def test_decline_needs_a_reason_and_grants_nothing(self):
  rid=self.paid();self.denied(400,plans.decide,ADMIN,rid,{'approve':False})
  plans.decide(self.store,ADMIN,rid,{'approve':False,'note':'No llegó la transferencia'})
  self.assertEqual(self.plan(),'free');s=plans.summary(self.store,BUYER,SALE)
  self.assertEqual((s['requests'][0]['state'],s['requests'][0]['note']),('declined','No llegó la transferencia'))
  plans.request(self.store,BUYER,{'plan':'artist'},SALE)
 def test_cancel_only_before_a_payment_reference(self):
  rid=plans.request(self.store,BUYER,{'plan':'artist'},SALE)['id'];self.denied(404,plans.cancel,OTHER,rid);plans.cancel(self.store,BUYER,rid)
  self.denied(409,plans.claim,BUYER,rid,{'reference':'TRX 1'});self.denied(409,plans.decide,ADMIN,rid,{'approve':False,'note':'x'})
  rid=self.paid();self.denied(409,plans.cancel,BUYER,rid)
 def test_plan_ends_with_its_period_and_nothing_is_removed(self):
  plans.decide(self.store,ADMIN,self.paid('artist',2),{'approve':True});cid=self.store.create(BUYER,{'name':'N','objective':'O'})
  aid=self.store.reserve_asset(BUYER,cid,'master.wav',20_000_000_000)
  self.assertEqual(plans.summary(self.store,BUYER,SALE)['ends_at'],self.now+60*86400)
  self.now+=60*86400-1;self.assertEqual(self.plan(),'artist')
  self.now+=1;self.assertEqual(self.plan(),'free');self.assertIsNone(plans.summary(self.store,BUYER,SALE)['ends_at'])
  with self.assertRaises(Denied):self.store.reserve_asset(BUYER,cid,'otro.wav',1)
  self.assertEqual(self.store.stats(BUYER)['limit_bytes'],PLANS['free']['storage'])
  with self.store.db() as d:self.assertEqual(d.execute('SELECT reserved FROM assets WHERE id=?',(aid,)).fetchone()[0],20_000_000_000)
 def test_same_plan_extends_and_a_higher_plan_applies_at_once(self):
  plans.decide(self.store,ADMIN,self.paid('artist',1),{'approve':True});self.now+=10*86400
  plans.decide(self.store,ADMIN,self.paid('artist',1),{'approve':True})
  with self.store.db() as d:self.assertEqual(d.execute('SELECT max(ends_at) FROM plan_grants').fetchone()[0],self.start+60*86400)
  plans.decide(self.store,ADMIN,self.paid('team',1),{'approve':True});self.assertEqual(self.plan(),'team')
  self.now+=30*86400;self.assertEqual(self.plan(),'artist');self.now+=30*86400;self.assertEqual(self.plan(),'free')
 def test_limits_follow_the_plan_in_force(self):
  with self.store.db() as d:self.assertEqual(storage_of(d,BUYER['id']),5_000_000_000)
  plans.decide(self.store,ADMIN,self.paid('pro'),{'approve':True})
  with self.store.db(True) as d:
   self.assertEqual(storage_of(d,BUYER['id']),100_000_000_000);d.execute('UPDATE users SET storage_limit=100 WHERE id=1');self.assertEqual(storage_of(d,BUYER['id']),100_000_000_000);d.execute('UPDATE users SET storage_limit=100 WHERE id=3');self.assertEqual(storage_of(d,3),100);d.execute('UPDATE users SET storage_limit=NULL WHERE id=3')
  self.assertEqual(self.store.stats(BUYER)['plan'],'pro')
  ids=[self.store.create(BUYER,{'name':'N%d'%i,'objective':'O'}) for i in range(2)]
  with self.store.db(True) as d:d.execute('UPDATE campaigns SET approved_version=version,rights_confirmed=1')
  for cid in ids:self.store.status(BUYER,cid,'active')
  other=[self.store.create(OTHER,{'name':'N%d'%i,'objective':'O'}) for i in range(2)]
  with self.store.db(True) as d:d.execute('UPDATE campaigns SET approved_version=version,rights_confirmed=1')
  self.store.status(OTHER,other[0],'active')
  with self.assertRaises(Denied):self.store.status(OTHER,other[1],'active')
  with self.store.db(True) as d:d.execute('INSERT INTO assets(id,owner,campaign,name,path,reserved,status,created_at) VALUES("a",3,?,"m","a",1,"ready",0)',(other[0],))
  with self.assertRaises(Denied):queue_render(self.store,OTHER,other[0],{'source':'a','segments':[{'start':0,'duration':180}]*6})

class PlanHttpTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.config={'STATE_DIR':self.tmp.name,'MEDIA_KEY':'k','ALLOWED_ORIGINS':['https://www.tdfrecords.net'],'PUBLIC_BASE':'https://api.tdfrecords.net/campaign-platform',**SALE};self.store=Store(Path(self.tmp.name)/'db.sqlite')
  self.server=Server(('127.0.0.1',0),self.store,Providers(self.store,Vault(Fernet.generate_key()),self.config),self.config);self.thread=threading.Thread(target=self.server.serve_forever);self.thread.start();self.base='http://127.0.0.1:%d/campaign-platform'%self.server.server_address[1]
  self.patch=patch('server.upstream_actor',lambda headers,config:{'id':int(headers['Authorization'][-1]),'name':'U','admin':headers['Authorization'].endswith('admin2')});self.patch.start()
 def tearDown(self):self.patch.stop();self.server.shutdown();self.server.server_close();self.thread.join();self.tmp.cleanup()
 def req(self,path,body=None,who='user1',origin='https://www.tdfrecords.net'):
  r=urllib.request.Request(self.base+path,data=None if body is None else json.dumps(body).encode(),headers={'Authorization':'Bearer '+who,'Origin':origin,'Content-Type':'application/json'})
  try:
   with urllib.request.urlopen(r,timeout=10) as result:return result.status,json.loads(result.read())
  except urllib.error.HTTPError as e:return e.code,json.loads(e.read())
 def test_buy_review_and_activate_over_http(self):
  self.assertEqual(self.req('/session')[1]['billing']['plan'],'free')
  status,r=self.req('/plans/requests',{'plan':'artist','months':1});self.assertEqual((status,r['amount_usd']),(201,9))
  self.assertEqual(self.req('/plans/requests',{'plan':'artist'},origin='https://evil.example')[0],403)
  self.assertEqual(self.req('/plans/requests/%s/decision'%r['id'],{'approve':True},who='user3')[0],404)
  self.assertEqual(self.req('/plans/review',who='user3')[0],404)
  self.assertEqual(self.req('/plans/requests/%s/payment'%r['id'],{'reference':'TRX 77'})[1]['requests'][0]['state'],'payment_claimed')
  self.assertEqual([x['reference'] for x in self.req('/plans/review',who='admin2')[1]],['TRX 77'])
  self.assertEqual(self.req('/plans/requests/%s/decision'%r['id'],{'approve':True},who='admin2')[0],200)
  billing=self.req('/session')[1]['billing'];self.assertEqual(billing['plan'],'artist');self.assertIsNone(billing['instructions'])
  self.assertEqual(self.req('/session')[1]['usage']['limit_bytes'],25_000_000_000)

if __name__=='__main__':unittest.main()
