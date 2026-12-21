import unittest
from datetime import datetime, timedelta, timezone
from unittest.mock import patch

import tu_escena_followup as tec

AT = datetime(2026, 12, 5, 16, tzinfo=timezone.utc)
ACCOUNT, PEER = "100", "200"
MEMBERS = [{"id": ACCOUNT, "username": tec.ACCOUNT}, {"id": PEER, "username": "banda"}]
ROW = {"id": "th", "participants": {"data": MEMBERS}}


def message(mid, sender, recipient, body, minutes):
    return {"id": mid, "from": {"id": sender}, "to": {"data": [{"id": recipient}]},
            "created_time": (AT - timedelta(minutes=minutes)).isoformat(), "message": body}


class FakeMeta:
    account = ACCOUNT

    def __init__(self):
        self.history = [message("mid", PEER, ACCOUNT, "¿Cómo me registro?", 3),
                        message("inv", ACCOUNT, PEER, tec.SIGNUP, 90)]
        self.sent = []

    def verify_account(self):
        pass

    def conversations(self, since):
        return [ROW]

    def messages(self, cid):
        return list(self.history)

    def send(self, peer, text):
        self.sent.append((peer, text))
        return "meta-mid"


class FollowupTest(unittest.TestCase):
    def setUp(self):
        self.db = tec.ledger(":memory:")
        self.addCleanup(self.db.close)
        self.meta = FakeMeta()
        self.people = {"banda": (42, "Tu Escena Conectada invitación")}
        for name, value in [("now", lambda: AT), ("contacts", lambda: self.people)]:
            self.enterContext(patch.object(tec, name, value))
        self.notes = self.enterContext(patch.object(tec, "sql", return_value="42"))

    def tick(self, dry=False):
        return tec.run(self.meta, self.db, dry)

    def test_window_and_exact_language(self):
        self.assertTrue(tec.in_hours(AT.replace(hour=13)))
        self.assertFalse(tec.in_hours(AT.replace(hour=12, minute=59)))
        self.assertFalse(tec.in_hours(AT.replace(hour=4)))
        self.assertEqual(tec.classify(["Hola", "¿Cómo puedo descargar la app en Android?"])[1], tec.MOBILE)
        for body in ["¿Cuánto cuesta?", "¿Cómo me registro? ¿Cuánto cobran?", "How do I register?", "cuenta bloqueada", "¿Cómo me registro en el curso?"]:
            self.assertEqual(tec.classify([body]), ("review", ""))
        self.assertEqual(tec.classify(["gracias"]), ("ack", ""))
        self.assertEqual(tec.classify(["Cómo me registro", "No me escriban más"])[0], "closed")

    def test_provider_receipt_logged_once(self):
        self.assertEqual(self.tick(True), {"previsto_send": 1})
        self.assertEqual(self.meta.sent, [])
        self.notes.assert_not_called()
        self.assertEqual(self.tick(), {"sent": 1})
        self.assertEqual(self.tick(), {"ya_registrado": 1})
        self.assertEqual(self.meta.sent, [(PEER, tec.HELP)])
        self.assertIn("meta-mid", self.notes.call_args.kwargs["note"])
        self.assertIn("¿Cómo me registro?", self.notes.call_args.kwargs["note"])

    def test_failed_crm_log_retried_without_sending_again(self):
        self.notes.side_effect = RuntimeError("CRM")
        with self.assertRaises(RuntimeError):
            self.tick()
        self.notes.side_effect = None
        self.tick()
        self.assertEqual(len(self.meta.sent), 1)
        self.assertEqual(self.db.execute("SELECT logged FROM events").fetchone()[0], 1)

    def test_uncertain_outcome_blocks_resends_even_with_new_mid(self):
        with patch.object(self.meta, "send", side_effect=TimeoutError()):
            with self.assertRaises(TimeoutError):
                self.tick()
        self.meta.history[0]["id"] = "new"
        self.assertEqual(self.tick(), {"cerrado_o_por_conciliar": 1})
        self.assertIn("por conciliar", self.notes.call_args.kwargs["note"])

    def test_crashed_reservation_becomes_uncertain(self):
        self.db.execute("INSERT INTO events VALUES('k',42,'banda','200','sending','h','texto','respuesta',NULL,0)")
        self.db.commit()
        self.assertEqual(self.tick(), {"cerrado_o_por_conciliar": 1})
        self.assertEqual(self.meta.sent, [])

    def test_optout_stored_and_respected(self):
        self.meta.history[0]["message"] = "No nos interesa, gracias."
        self.assertEqual(self.tick(), {"closed": 1})
        self.meta.history[0].update(id="new", message="Cómo me registro")
        self.assertEqual(self.tick(), {"cerrado_o_por_conciliar": 1})
        self.assertEqual(self.meta.sent, [])

    def test_human_reply_between_reads(self):
        replies = self.meta.history
        with patch.object(self.meta, "messages", side_effect=[replies, [message("manual", ACCOUNT, PEER, "Ya quedó", 0)] + replies]):
            self.assertEqual(self.tick(), {"conversacion_cambio": 1})
        self.assertFalse(self.meta.sent)

    def test_expired_wrong_direction_or_receiver(self):
        for sender, recipient, age in [(ACCOUNT, PEER, 3), (PEER, "900", 3), (PEER, ACCOUNT, 1440), (PEER, ACCOUNT, -2)]:
            self.meta.history = [message("m", sender, recipient, "¿Cómo me registro?", age)]
            self.assertEqual(self.tick(), {"sin_respuesta_pendiente": 1})
        self.assertEqual(self.meta.sent, [])

    def test_commercial_and_near_expiry_go_to_staff(self):
        self.meta.history[0]["message"] = "¿Cuánto cuesta el plan para un colectivo?"
        self.assertEqual(self.tick(), {"review": 1})
        self.assertIn("Pendiente de respuesta del equipo", self.notes.call_args.kwargs["note"])
        self.meta.history = [message("m2", PEER, ACCOUNT, "Cómo me registro", 1439.5),
                             message("a", ACCOUNT, PEER, tec.SIGNUP, 1442)]
        self.assertEqual(self.tick(), {"review": 1})
        self.assertFalse(self.meta.sent)

    def test_campaign_anchor_comes_from_tdf_in_this_thread(self):
        for bad in ["https://example.com/login?utm_campaign=" + tec.CAMPAIGN,
                    "https://www.tdfrecords.net/login?utm_campaign=distinta"]:
            self.assertFalse(tec.campaign_link(bad))
        self.assertTrue(tec.campaign_link(tec.SIGNUP.replace("_", "%5F")))
        self.meta.history = [message("m", PEER, ACCOUNT, "Cómo me registro", 4),
                             message("x", PEER, ACCOUNT, tec.SIGNUP, 30)]
        self.assertEqual(self.tick(), {"verify": 1})
        self.assertIn("verificar la invitación", self.notes.call_args.kwargs["note"])
        self.meta.history[0]["id"] = "next"
        self.assertEqual(self.tick(), {"verify": 1})

    def test_the_invitation_keeps_deciding_the_help_after_the_service_answers(self):
        invitation = tec.offer.invitation("aliado", "Hola, equipo:")
        self.meta.history = [message("q2", PEER, ACCOUNT, "¿Cómo me registro?", 2),
                             message("a1", ACCOUNT, PEER, tec.MOBILE, 20),
                             message("q1", PEER, ACCOUNT, "¿Dónde descargo la app?", 25),
                             message("inv", ACCOUNT, PEER, invitation, 90)]
        self.assertEqual(self.tick(), {"sent": 1})
        self.assertEqual(self.meta.sent, [(PEER, tec.offer.help_reply("aliado"))])
        self.assertIn("/mis-clasificados", self.meta.sent[0][1].replace("%2F", "/"))

    def test_a_thread_with_only_the_app_answer_still_counts_as_invited(self):
        self.meta.history = [message("q", PEER, ACCOUNT, "¿Cómo me registro?", 2),
                             message("a", ACCOUNT, PEER, tec.MOBILE, 20)]
        self.assertEqual(self.tick(), {"sent": 1})

    def test_the_whole_thread_is_read_so_an_old_stop_is_found(self):
        rows = ([message("m%d" % i, PEER, ACCOUNT, "¿Cómo me registro?", 1 + i) for i in range(60)]
                + [message("ack", ACCOUNT, PEER, "Con gusto.", 70),
                   message("stop", PEER, ACCOUNT, "No me escriban más", 75),
                   message("inv", ACCOUNT, PEER, tec.SIGNUP, 90)])
        pages = [rows[i:i + 50] for i in range(0, len(rows), 50)]
        calls = []

        def request(path, params=None, body=None):
            calls.append(dict(params))
            index = int(params.get("after", 0))
            paging = {"next": "more", "cursors": {"after": str(index + 1)}} if index + 1 < len(pages) else {}
            return {"data": pages[index], "paging": paging}

        meta = tec.Meta(ACCOUNT, "token")
        meta.request = request
        self.assertEqual(meta.messages("thread"), rows)
        self.assertEqual(len(calls), 2)
        self.meta.messages = meta.messages
        self.assertEqual(self.tick(), {"closed": 1})
        self.assertEqual(self.meta.sent, [])

    def test_an_unreadably_long_or_broken_thread_gets_no_answer(self):
        meta = tec.Meta(ACCOUNT, "token")
        for paging in ({"next": "more", "cursors": {"after": "same"}}, {"next": "more"}):
            meta.request = lambda path, params=None, body=None, paging=paging: {
                "data": [message("m", PEER, ACCOUNT, "¿Cómo me registro?", 3)], "paging": paging}
            self.assertRaises(tec.IncompleteHistory, meta.messages, "thread")
            self.meta.messages = meta.messages
            self.assertEqual(self.tick(), {"historial_incompleto": 1})
        self.assertEqual(self.meta.sent, [])

    def test_no_matching_crm_no_campaign_link_and_ambiguous_members(self):
        self.people["banda"] = None
        self.assertEqual(self.tick(), {})
        self.people["banda"] = (42, "Tu Escena Conectada")
        self.meta.history[1]["message"] = "Otro asunto"
        self.assertEqual(self.tick(), {"verify": 1})
        self.assertFalse(self.meta.sent)
        for members in [MEMBERS + [{"id": "300"}], [dict(MEMBERS[0], username="otra"), MEMBERS[1]]]:
            self.assertIsNone(tec.peer_of({"participants": {"data": members}}, ACCOUNT))

    def test_past_stop_and_existing_crm_suppression(self):
        self.meta.history.append(message("stop", PEER, ACCOUNT, "No me contacten", 120))
        self.assertEqual(self.tick(), {"closed": 1})
        self.assertTrue(tec.blocked("[TEC-IG:closed:abc] Tu Escena Conectada"))
        self.assertTrue(tec.blocked("Seguimiento cerrado por rechazo"))
        self.assertFalse(tec.blocked("Si no te interesa, todo bien."))
        self.assertFalse(self.meta.sent)


if __name__ == "__main__":
    unittest.main()
