"""Paid plans, sold for fixed periods and switched on by an administrator.

Specification: formal/system/tu-escena-conectada-offer.md (CAMP-PLAN-001); model:
formal/campaign/PlanGrant.tla. A person asks for a plan, pays by bank transfer
with the code shown, and submits the transfer reference. An administrator other
than the buyer checks the payment and approves or declines. Approval creates one
grant with an end date; when it ends the account is on the free plan again and
nothing it stored is removed. There is no automatic charge and no renewal.
"""
import time
from domain import PLANS, RANK, Denied, plan_of, uid

PERIOD=30*86400
PAID=('artist','pro','team')
OPEN=('requested','payment_claimed')
clock=time.time

def instructions(config):
 """How to pay, or None while plans are not on sale on this installation."""
 # The value may come from an environment file, where line breaks are written as \n.
 text=str(config.get('PLAN_PAYMENT_INSTRUCTIONS') or '').replace('\\n','\n').strip()
 return text or None

def _mine(d,actor,rid):
 r=d.execute('SELECT * FROM plan_requests WHERE id=? AND owner=?',(rid,actor['id'])).fetchone()
 if not r:raise Denied('Solicitud no encontrada.',404)
 return r

def request(store,actor,data,config):
 """Ask for a paid plan for a number of 30-day periods."""
 if not instructions(config):raise Denied('La venta de planes todavía no está disponible.',409)
 plan=data.get('plan');months=data.get('months',1)
 if plan not in PAID:raise Denied('Plan inválido.')
 if type(months) is not int or not 1<=months<=12:raise Denied('Elige entre 1 y 12 meses.')
 rid=uid();code='TDF-PLAN-'+rid[:8].upper()
 with store.db(True) as d:
  if d.execute('SELECT 1 FROM plan_requests WHERE owner=? AND state IN (?,?)',(actor['id'],)+OPEN).fetchone():raise Denied('Ya tienes una solicitud de plan abierta.',409)
  d.execute('INSERT INTO plan_requests(id,owner,plan,months,amount,code,requested_at) VALUES(?,?,?,?,?,?,?)',(rid,actor['id'],plan,months,PLANS[plan]['price']*months,code,clock()))
  store.audit(d,actor['id'],'plan.request',subject=rid,details={'plan':plan,'months':months})
 return {'id':rid,'code':code,'amount_usd':PLANS[plan]['price']*months,'instructions':instructions(config)}

def claim(store,actor,rid,data):
 """Submit the bank's reference for the transfer."""
 reference=' '.join(str(data.get('reference') or '').split())
 if not 3<=len(reference)<=120:raise Denied('Escribe la referencia de la transferencia (3 a 120 caracteres).')
 with store.db(True) as d:
  r=_mine(d,actor,rid)
  if r['state']!='requested':raise Denied('Esta solicitud ya no admite una referencia.',409)
  d.execute('UPDATE plan_requests SET state="payment_claimed",reference=?,claimed_at=? WHERE id=?',(reference,clock(),rid))
  store.audit(d,actor['id'],'plan.claim',subject=rid)

def cancel(store,actor,rid):
 with store.db(True) as d:
  r=_mine(d,actor,rid)
  if r['state']!='requested':raise Denied('Solo se cancela una solicitud sin referencia de pago.',409)
  d.execute('UPDATE plan_requests SET state="cancelled",decided_at=? WHERE id=?',(clock(),rid))
  store.audit(d,actor['id'],'plan.cancel',subject=rid)

def decide(store,actor,rid,data):
 """Approve or decline after checking the payment. Administrators only, never for oneself."""
 if not actor.get('admin'):raise Denied('Solicitud no encontrada.',404)
 approve=data.get('approve');note=str(data.get('note') or '').strip()[:500]
 if type(approve) is not bool:raise Denied('Indica si apruebas la solicitud.')
 with store.db(True) as d:
  r=d.execute('SELECT * FROM plan_requests WHERE id=?',(rid,)).fetchone()
  if not r:raise Denied('Solicitud no encontrada.',404)
  if r['owner']==actor['id']:raise Denied('Otra persona administradora debe revisar tu propia solicitud.',403)
  if r['state'] not in OPEN:raise Denied('La solicitud ya fue resuelta.',409)
  if approve and r['state']!='payment_claimed':raise Denied('Falta la referencia de pago.',409)
  if not approve and not note:raise Denied('Explica por qué se rechaza.')
  now=clock()
  d.execute('UPDATE plan_requests SET state=?,decided_at=?,decided_by=?,note=? WHERE id=?',('approved' if approve else 'declined',now,actor['id'],note,rid))
  if approve:
   # A new period of the same plan starts when the one already paid ends.
   start=max(now,d.execute('SELECT coalesce(max(ends_at),0) FROM plan_grants WHERE owner=? AND plan=?',(r['owner'],r['plan'])).fetchone()[0])
   d.execute('INSERT INTO plan_grants(id,owner,plan,starts_at,ends_at,request,granted_by,created_at) VALUES(?,?,?,?,?,?,?,?)',(uid(),r['owner'],r['plan'],start,start+r['months']*PERIOD,rid,actor['id'],now))
   store.notice(d,r['owner'],'Tu plan '+r['plan']+' está activo.',severity='info')
  else:store.notice(d,r['owner'],'No pudimos confirmar el pago de tu plan: '+note)
  store.audit(d,actor['id'],'plan.approve' if approve else 'plan.decline',subject=rid)

def pending(store,actor):
 """Requests waiting for an administrator, oldest first."""
 if not actor.get('admin'):raise Denied('No encontrado.',404)
 with store.db() as d:return [dict(r) for r in d.execute('SELECT r.id,r.owner,u.display_name,r.plan,r.months,r.amount,r.code,r.reference,r.state,r.requested_at,r.claimed_at FROM plan_requests r JOIN users u ON u.id=r.owner WHERE r.state="payment_claimed" ORDER BY r.claimed_at')]

def summary(store,actor,config):
 """What the signed-in person sees: the plan in force, until when, and their requests."""
 now=clock()
 with store.db() as d:
  plan=plan_of(d,actor['id'],now)
  ends=d.execute('SELECT max(ends_at) FROM plan_grants WHERE owner=? AND plan=? AND starts_at<=? AND ends_at>?',(actor['id'],plan,now,now)).fetchone()[0]
  later=[dict(r) for r in d.execute('SELECT plan,starts_at,ends_at FROM plan_grants WHERE owner=? AND starts_at>? ORDER BY starts_at',(actor['id'],now))]
  mine=[dict(r) for r in d.execute('SELECT id,plan,months,amount,code,reference,state,requested_at,decided_at,note FROM plan_requests WHERE owner=? ORDER BY requested_at DESC LIMIT 20',(actor['id'],))]
 return {'plan':plan,'ends_at':ends,'upcoming':later,'requests':mine,'on_sale':bool(instructions(config)),'instructions':instructions(config) if any(r['state'] in OPEN for r in mine) else None,'period_days':PERIOD//86400,'rank':RANK}
