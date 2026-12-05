"""Exercise the imported original through the actual API in the owned test DB."""
def verify(apply, root, sql, request, issuer, issuer_token, reviewer, reviewer_token):
    apply(root / 'review/agenda-editorial/publication.sql')
    event = 919143252
    base = f'/social-events/event-research/editorial/{event}'
    seller = 'https://example.test/entradas/original'
    poster = 'https://example.test/afiches/original.jpg'
    venue = sql("INSERT INTO venue(name,city) VALUES('Recinto de prueba','Quito') RETURNING id")
    assert venue.isdigit()
    sql(f"""INSERT INTO social_event(id,organizer_party_id,title,start_time,timezone,venue_id,event_type_id,workflow_state_id,metadata)
        SELECT {event},'system:event-discovery','Ficha original',now()+interval '5 days','America/Guayaquil',{venue},t.id,s.id,
        '{{"isPublic":false,"ticketUrl":"{seller}","imageUrl":"{poster}"}}'
        FROM event_type t,workflow_state s JOIN workflow_definition w ON s.workflow_id=w.id
        WHERE t.code='concert' AND w.code='social-event-lifecycle' AND s.code='planning'""")
    sql(f"""INSERT INTO external_event_ref(provider,external_id,event_id,city,source_url,last_seen_at,missing_runs,source_status)
        VALUES('ticketmaster','review-fixture',{event},'Quito','{seller}',now(),0,'draft:on_sale')""")
    def approve(expected=200):
        return request(f'{base}/grant/{reviewer}',issuer_token,'review evidence','POST',expected)[0]
    def publish(token, expected=200):
        return request(base+'/publish', token,method='POST',expected=expected)[0]
    def public_rows():
        return [r for r in request('/social-events/upcoming?city=Quito&limit=200')[0]
                if str(r['publicUpcomingEventId']) == str(event)]
    assert not public_rows()
    approve(403)
    sql(f"INSERT INTO agenda_editorial_mandate VALUES({event},{issuer},now()+interval '1 hour','local fixture appointment')")
    request(f'{base}/grant/{issuer}',issuer_token,'self','POST',403)
    assert approve() is True
    publish(reviewer_token,403)
    sql(f"""INSERT INTO party_security_role(party_id,role_id,approval_mode,active,created_at,version)
        SELECT {reviewer},id,'bootstrap',true,now(),1 FROM security_role WHERE code='admin' ON CONFLICT DO NOTHING""")
    request(f'{base}/revoke/{reviewer}',issuer_token,'withdrawn','POST')
    publish(reviewer_token,403)
    assert approve() is True
    sql(f"UPDATE social_event SET updated_at=clock_timestamp() WHERE id={event}")
    publish(reviewer_token,403)
    assert approve() is True
    sql(f"UPDATE external_event_ref SET source_status='materialization_draft:active' WHERE event_id={event}")
    publish(reviewer_token,403)
    sql(f"UPDATE external_event_ref SET source_status='draft:on_sale' WHERE event_id={event}")
    publish(issuer_token,403)
    assert request(base+'/preview',reviewer_token)[0] is True
    assert publish(reviewer_token) is True and publish(reviewer_token) is True
    rows = public_rows()
    assert len(rows)==1 and rows[0]['publicUpcomingEventImageUrl']==poster
    detail=request(f'/social-events/events/{event}',reviewer_token)[0]
    assert detail['eventTicketUrl']==seller and detail['eventTicketPurchaseEnabled'] is False
    assert any(s['eventSourceUrl']==seller for s in detail['eventSources'])
    tier=sql(f"""INSERT INTO event_ticket_tier(event_id,code,name,price_cents,currency,quantity_total,quantity_sold,is_active)
        VALUES({event},'EDITORIAL','Fixture',1000,'USD',10,0,true) RETURNING id""")
    request(f'/public/events/{event}/tickets',expected=404)
    request(f'/public/events/{event}/ticket-orders',method='POST',body={'tierId':int(tier),'quantity':1,'buyerName':'Fixture',
        'buyerEmail':'fixture@example.test','termsAccepted':True},extra_headers={'Idempotency-Key':'editorial-fixture-checkout-1'},expected=404)
    assert sql(f"SELECT count(*) FROM agenda_editorial_history WHERE event_id={event} AND action='publish'")=='1'
    assert sql(f"SELECT count(*) FROM event_ticket_order WHERE event_id={event}")=='0'
    sql(f"UPDATE social_event SET metadata=jsonb_set(metadata::jsonb,'{{isPublic}}','false')::text WHERE id={event}")
    sql(f"""DO $$ BEGIN
        UPDATE social_event SET metadata=jsonb_set(metadata::jsonb,'{{isPublic}}','true')::text WHERE id={event};
        RAISE EXCEPTION USING ERRCODE='23514',MESSAGE='withdrawn listing unexpectedly revived';
        EXCEPTION WHEN raise_exception THEN NULL; END $$""")
    assert not public_rows()
    sql(f"UPDATE party_security_role p SET active=false FROM security_role r WHERE p.role_id=r.id AND p.party_id={reviewer} AND r.code='admin'")
