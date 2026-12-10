"""HTTP refinement of the two serial orders exercised under lock contention in TicketAdmissionMain."""
import json
import uuid


def check_ticket_door(sql, request, check, actors):
    organizer, recipient = actors['admin'], actors['artist']
    event = sql(f"""INSERT INTO social_event(organizer_party_id,title,start_time,end_time,
                     event_type_id,workflow_state_id)
        VALUES ('{organizer}','Door fixture',now()+interval '1 day',now()+interval '2 days',
          (SELECT id FROM event_type WHERE active ORDER BY code LIMIT 1),
          (SELECT s.id FROM workflow_state s JOIN workflow_definition w ON w.id=s.workflow_id
           WHERE w.code='social-event-lifecycle' AND s.code='planning' AND s.active LIMIT 1))
        RETURNING id""")
    tier = sql(f"""INSERT INTO event_ticket_tier(event_id,code,name,price_cents,currency,
                   quantity_total,quantity_sold,is_active,allow_transfers)
        VALUES ({event},'DOOR','Synthetic',100,'USD',2,2,true,true) RETURNING id""")
    order = sql(f"""INSERT INTO event_ticket_order(event_id,tier_id,quantity,amount_cents,
                    currency,status,purchased_at) VALUES ({event},{tier},2,200,'USD','paid',now())
                    RETURNING id""")
    for transfer_first in [False, True]:
        old = 'TDF-' + uuid.uuid4().hex.upper()
        ticket = sql(f"""INSERT INTO event_ticket(event_id,tier_ref_id,order_ref_id,code,status,
                         current_holder_party_id,original_holder_party_id)
            VALUES ({event},{tier},{order},'{old}','issued','{organizer}','{organizer}') RETURNING id""")
        invitation = uuid.uuid4().hex
        sql(f"""INSERT INTO ticket_transfer(ticket_id,from_party_id,transfer_code,expires_at)
            VALUES ({ticket},'{organizer}','{invitation}',now()+interval '1 hour')""")

        def scan(code):
            return request(f'/social-events/events/{event}/tickets/check-in',
                           {'ticketCheckInTicketCode': code}, 'fixture-admin', 'POST')

        def transfer():
            return request(f'/social-events/ticket-transfers/{invitation}/accept',
                           token='fixture-artist', method='POST')

        if transfer_first:
            # The transport observer sees success. The recipient discards the response
            # and can recover only from subsequent authenticated API calls.
            check('first acceptance commits before its response is discarded', transfer()[0] == 200)
            def transfer_snapshot():
                return sql(f"""SELECT jsonb_build_array(to_jsonb(t),to_jsonb(i))
                    FROM event_ticket t JOIN ticket_transfer i ON i.ticket_id=t.id
                    WHERE t.id={ticket} AND i.transfer_code='{invitation}'""")
            committed = transfer_snapshot()
            check('committed transfer snapshot exists', bool(committed))
            check('same recipient retry returns conflict', transfer()[0] == 409)
            check('retry preserves the complete ticket and invitation', transfer_snapshot() == committed)
            status, body = request(f'/social-events/events/{event}/tickets', token='fixture-artist')
            check('recipient can list their issued ticket after a lost response', status == 200)
            tickets = json.loads(body)
            check('recipient listing identifies the transferred ticket', len(tickets) == 1
                  and str(tickets[0]['ticketId']) == str(ticket) and tickets[0]['ticketStatus'] == 'issued')
            replacement = tickets[0]['ticketCode']
            check('accepted transfer rotates QR', replacement != old)
            check('old QR returns 404 after transfer', scan(old)[0] == 404)
            check('replacement QR checks in', scan(replacement)[0] == 200)
            check('replacement QR replay returns 409', scan(replacement)[0] == 409)
        else:
            status, body = scan(old)
            check('old QR returns checked-in ticket', status == 200 and json.loads(body)['ticketStatus'] == 'checked_in')
            check('accepting after check-in returns 409', transfer()[0] == 409)
            check('old QR replay returns 409', scan(old)[0] == 409)
        expected_holder = recipient if transfer_first else organizer
        check('committed holder matches the door outcome', sql(
            f'SELECT current_holder_party_id FROM event_ticket WHERE id={ticket}') == expected_holder)
        check('one admission audited for the ticket and organizer', sql(
            f"""SELECT count(*) FROM event_ticket_admission_audit WHERE ticket_id={ticket}
                AND actor_party_id='{organizer}' AND event_id={event} AND order_id={order}""") == '1')
