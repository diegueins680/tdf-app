import hashlib
import itertools
import json
import os
import tempfile
import threading
import unittest
import unittest.mock
from datetime import datetime, timedelta, timezone
from pathlib import Path
from urllib.parse import parse_qs, urlsplit

import tu_escena_followup as followup
import tu_escena_offer as offer
import tu_escena_outreach as outreach

NOON = datetime(2026, 12, 14, 12, tzinfo=offer.QUITO)
FIRST = "Hola, Ana 👋 Vimos tu trabajo."
CONTEST = "https://www.tdfrecords.net/concursos/batalla-de-bandas-2027"
CONTEST_LABELS = "?utm_source=instagram&utm_medium=dm&utm_campaign=batalla_de_bandas_2027&utm_content="
# Tu Escena Conectada as it was on main before the contest segment (177d9820d): each label
# with its address up to the campaign labels, and the SHA-256 of each text.
EARLIER_LABELS = "utm_source=instagram&utm_medium=dm&utm_campaign=tu_escena_conectada_piloto&utm_content="
EARLIER_LINKS = {
    "artista_a": "/login?signup=1&intent=artist_profile&roles=Artista&redirect=%2Fmi-artista&",
    "artista_b": "/login?signup=1&intent=artist_profile&roles=Artista&redirect=%2Fmi-artista&",
    "fan_a": "/login?signup=1&intent=follow_artists&roles=Fan&redirect=%2Ffans&",
    "fan_b": "/login?signup=1&intent=follow_artists&roles=Fan&redirect=%2Ffans&",
    "dj_productor_a": "/login?signup=1&intent=professional_tools&roles=DJ&redirect=%2Ffans&",
    "dj_productor_b": "/login?signup=1&intent=professional_tools&roles=DJ&redirect=%2Ffans&",
    "musico_a": "/login?signup=1&redirect=%2Ffans&",
    "musico_b": "/login?signup=1&redirect=%2Ffans&",
    "aliado_a": "/login?signup=1&redirect=%2Fmis-clasificados&",
    "aliado_b": "/login?signup=1&redirect=%2Fmis-clasificados&",
    "historial_cuenta": "/login?signup=1&redirect=%2Ffans&",
    "historial_app": "/app?",
}
EARLIER_BODIES = {
    "artista": "2fc9c3d3bd4a2cc11c499d63bad71b5ceff5420437ec128c347d93344ca773be",
    "fan": "17615568ca37257e7041dcce924569b38cb635171a033d2bd7d90d88e994d12f",
    "dj_productor": "377b4a2f0ad4a353dfddc73d086b0c66156324ba71fb786d081f656623e2afc7",
    "musico": "a6dd63c597b61f92ea398296c482ab78ac0a737e10f6c56de6c6d533face5221",
    "aliado": "ac1ff89e7a6bc3f94cd0e12a2452ffd696ca0d1be29214b09c12952c65c52de5",
    "historial": "659714cb2a835a16281e0ed2467790dd6796d7362fb73737b9312c2896765f76",
}
EARLIER_HELP = {
    "artista": "901f96210569693d92edcd2657dbb0c981230b8a2de6a8eb916a04cc111c2c89",
    "fan": "a076ac75192c132f89867c17395ff4301063a5b34e220f38b57e3412ebfe988e",
    "dj_productor": "af234a7c233a8c087e9ef4496cfe87d64a24b62a875638dc5ac8a465d7681aa0",
    "musico": "4e339fefe97b19be082885e413f158097abaedac8c140c9249dcbdf716c30880",
    "aliado": "8552a6fbdba337b0c28c17c3b9a4d2dcb438fa8b0b5e50497464c7157dbdae3f",
    "historial": "d01f97db1513c539d5bbe037b62b7672c3a17a1b57e5615585b00c1d2afd640a",
}
EARLIER_MOBILE = "c3f1a508f8663d445477bff047936bbe730950a2f0b0a3adfdf3c6923f9100b6"
LAST_DAY = datetime(2027, 2, 2, 12, tzinfo=offer.QUITO)
CLOSED = datetime(2027, 2, 3, tzinfo=offer.QUITO)


def digest(text):
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def every_link():
    return [(name, content, offer.link(name, content))
            for name, (_, _, contents) in offer.LINKS.items() for content in contents]


class OfferTest(unittest.TestCase):
    def test_every_link_is_canonical_and_carries_no_personal_label(self):
        for name, content, address in every_link():
            url, query = urlsplit(address), parse_qs(urlsplit(address).query)
            self.assertEqual((url.scheme, url.netloc), ("https", "www.tdfrecords.net"))
            self.assertIn(url.path, ("/login", "/app", "/concursos/batalla-de-bandas-2027"))
            campaign = "batalla_de_bandas_2027" if name == "batalla" else "tu_escena_conectada_piloto"
            self.assertEqual((query["utm_source"], query["utm_medium"], query["utm_campaign"]),
                             (["instagram"], ["dm"], [campaign]))
            self.assertEqual(query["utm_content"], [content])
            self.assertEqual(offer.link_name(address), name)
        with self.assertRaises(ValueError):
            offer.link("artista", "anabanda")

    def test_published_links_are_the_ones_the_web_application_is_tested_with(self):
        published = Path(__file__).resolve().parents[2] / "formal" / "campaign" / "offer-links.json"
        self.assertEqual(json.loads(published.read_text(encoding="utf-8")), offer.published_links(),
                         "Regenerate formal/campaign/offer-links.json from tu_escena_offer.published_links()")

    def test_segment_links_open_what_the_segment_is_offered(self):
        target = {name: dict(params) for name, (_, params, _) in offer.LINKS.items()}
        self.assertEqual(target["artista"], {"signup": "1", "intent": "artist_profile",
                                             "roles": "Artista", "redirect": "/mi-artista"})
        self.assertEqual(target["fan"]["intent"], "follow_artists")
        self.assertEqual(target["dj_productor"]["intent"], "professional_tools")
        self.assertEqual(target["aliado"], {"signup": "1", "redirect": "/mis-clasificados"})
        self.assertEqual(target["musico"], {"signup": "1", "redirect": "/fans"})

    def test_every_invitation_of_every_segment_and_label_may_be_sent(self):
        for segment, names in offer.INVITATION_LINKS.items():
            for labels in itertools.product(*(offer.LINKS[n][2] for n in names)):
                text = offer.invitation(segment, FIRST, dict(zip(names, labels)))
                self.assertEqual(offer.violations(segment, text), [], segment)
                self.assertTrue(text.endswith("— TDF Records"))
                self.assertIn("gratuita" if segment == "batalla" else "gratis", text)

    def test_each_departure_from_the_offer_is_refused(self):
        for segment in offer.SEGMENTS:
            good = offer.invitation(segment, FIRST)
            address = offer.link(offer.INVITATION_LINKS[segment][0])
            broken = {
                "enlace_no_canonico": [
                    good.replace("www.tdfrecords.net", "tdf-hq-ui.pages.dev"),
                    good.replace("https://", "http://"),
                    good.replace("utm_content=", "utm_content=anabanda_"),
                    good.replace(address, address + "&ref=ana"),
                    good.replace(address, address.replace("utm_medium=dm", "utm_medium=email")),
                    good.replace(FIRST, FIRST + " https://example.com/x")],
                "cierre": [good.replace(" — TDF Records", ""), good + "\nP. D. Escríbenos."],
                "cierre_retirado": [good.replace("— TDF Records",
                                                 "Si no te interesa, todo bien: no volvemos a escribirte. — TDF Records")],
                "promete_descarga": [good.replace(FIRST, FIRST + " Descarga la app de TDF."),
                                     good.replace(FIRST, FIRST + " Ya puedes instalar nuestra app.")],
                "primera_linea": ["\n".join(good.split("\n")[1:])],
            }
            for reason, texts in broken.items():
                for text in texts:
                    self.assertIn(reason, offer.violations(segment, text), (segment, reason))
            for other in offer.SEGMENTS:
                if other != segment:
                    self.assertTrue(offer.violations(other, good), (segment, other))

    def test_help_matches_the_invitation_the_person_received(self):
        for name, content, address in every_link():
            segment = offer.link_segment(address)
            if name == "batalla":
                # The follow-up service has no help for the contest: the team answers.
                self.assertIsNone(segment)
                continue
            answer = offer.help_reply(segment)
            self.assertTrue(answer.endswith("— TDF Records"))
            self.assertIn("gratis", answer)
            self.assertEqual([offer.link_name(u) is not None for u in offer.URL.findall(answer)], [True])
        self.assertIn("redirect=%2Fmi-artista", offer.help_reply("artista"))
        self.assertIn("redirect=%2Fmis-clasificados", offer.help_reply("aliado"))
        self.assertIn("intent=follow_artists", offer.help_reply("fan"))
        self.assertNotIn("artist_profile", offer.help_reply("musico"))
        # Invitations sent before the labels were fixed still tell their segment.
        old = offer.link("fan").replace("utm_content=fan_a", "utm_content=anabanda")
        self.assertEqual(offer.link_segment(old), "fan")
        self.assertIsNone(offer.link_segment(old.replace(offer.CAMPAIGN, "otra")))

    def test_follow_up_answers_with_the_help_of_the_invited_segment(self):
        self.assertEqual(followup.classify(["¿Cómo me registro?"], "fan"), ("send", offer.help_reply("fan")))
        self.assertEqual(followup.campaign_link("Hola " + offer.link("aliado")), "aliado")

    def test_the_app_is_offered_for_testing_and_never_as_a_download(self):
        for text in [offer.MOBILE_REPLY, offer.invitation("historial", FIRST)]:
            self.assertIsNone(offer.APP_DOWNLOAD.search(text))
            self.assertIn("/app?", text)
        self.assertIn("Ayúdanos a probarla", offer.MOBILE_REPLY)
        self.assertIn("pronto", offer.MOBILE_REPLY)

    def test_decide_is_total_and_orders_its_reasons(self):
        day = offer.local_day(NOON)
        for status, hours, used in itertools.product(
                ("new", "reserved", "sent", "uncertain", "refused", "optout"), (True, False), (0, 1, 2)):
            entries = {"q%d" % i: ("sent", day, "o") for i in range(used)}
            if status != "new":
                entries["p"] = (status, day if status in ("reserved", "sent", "uncertain") else None, "o")
            reason = offer.decide(entries, "p", day, hours, limit=2)
            expected = ("fuera_de_horario" if not hours else
                        {"reserved": "ya_invitado", "sent": "ya_invitado", "uncertain": "por_conciliar",
                         "refused": "excluido", "optout": "excluido"}.get(status)
                        or ("cupo_completo" if used >= 2 else "ok"))
            self.assertEqual(reason, expected, (status, hours, used))
        self.assertEqual(offer.decide({"p": ("reserved", "2026-12-13", "o")}, "p", day, True), "por_conciliar")
        self.assertEqual((offer.DAILY_LIMIT, offer.OPEN_HOUR, offer.CLOSE_HOUR), (20, 8, 23))
        self.assertFalse(offer.in_hours(NOON.replace(hour=7, minute=59)))
        self.assertTrue(offer.in_hours(NOON.replace(hour=22, minute=59)))
        self.assertFalse(offer.in_hours(NOON.replace(hour=23)))


class ContestOfferTest(unittest.TestCase):
    def test_the_contest_address_is_the_contest_page_with_its_own_campaign_label(self):
        self.assertEqual(offer.link("batalla"), CONTEST + CONTEST_LABELS + "batalla_a")
        self.assertEqual(offer.link("batalla", "batalla_a"), CONTEST + CONTEST_LABELS + "batalla_a")
        self.assertEqual(offer.link("batalla", "batalla_b"), CONTEST + CONTEST_LABELS + "batalla_b")
        self.assertEqual(offer.LINKS["batalla"][1], ())
        self.assertEqual(offer.LANDING["batalla"], "/concursos/batalla-de-bandas-2027")
        self.assertEqual(offer.INVITATION_LINKS["batalla"], ("batalla",))
        for label in ("batalla_c", "artista_a", "anabanda"):
            with self.assertRaises(ValueError):
                offer.link("batalla", label)

    def test_only_the_exact_contest_address_is_recognised(self):
        good = offer.link("batalla")
        for label in ("batalla_a", "batalla_b"):
            self.assertEqual(offer.link_name(offer.link("batalla", label)), "batalla")
        for other in (good.replace("batalla_de_bandas_2027", "tu_escena_conectada_piloto"),
                      good.replace("batalla-de-bandas-2027", "spacetrip-2027"),
                      good.replace("?", "?signup=1&"), good.replace("utm_content=batalla_a", "utm_content=artista_a"),
                      good + "&ref=ana", good + "#bases", good.replace("https://", "http://"),
                      good.replace("www.tdfrecords.net", "tdfrecords.net"), CONTEST,
                      offer.link("artista").replace("tu_escena_conectada_piloto", "batalla_de_bandas_2027")):
            self.assertIsNone(offer.link_name(other), other)
        # The follow-up service answers only in threads invited to Tu Escena Conectada.
        self.assertIsNone(offer.link_segment(good))
        self.assertIsNone(followup.campaign_link(offer.invitation("batalla", FIRST)))
        self.assertFalse(followup.invites(offer.invitation("batalla", FIRST)))

    def test_the_contest_invitation_is_the_fixed_text_and_passes_the_same_rules(self):
        text = offer.invitation("batalla", FIRST, {"batalla": "batalla_b"})
        self.assertEqual(text, FIRST + "\n"
                         "Soy Diego de TDF Records. Abrimos Batalla de Bandas 2027: una convocatoria gratuita "
                         "para proyectos con música original, de cualquier género. La banda ganadora graba "
                         "una sesión en vivo en nuestro estudio en Quito (hasta 5 temas, audio y video, mezcla "
                         "y masterización).\n"
                         "Se postula con una canción hasta el 2 de febrero:\n"
                         + CONTEST + CONTEST_LABELS + "batalla_b — TDF Records")
        self.assertEqual(offer.violations("batalla", text), [])
        self.assertEqual(offer.violations("batalla", text, LAST_DAY), [])
        self.assertEqual(offer.violations("artista", text), ["enlaces_de_otro_segmento"])
        self.assertEqual(offer.violations("batalla", offer.invitation("artista", FIRST)),
                         ["enlaces_de_otro_segmento"])
        self.assertEqual(offer.violations("batalla", text + "\n" + offer.link("artista") + " — TDF Records"),
                         ["enlaces_de_otro_segmento"])
        self.assertEqual(offer.violations("batalla", text.replace(" — TDF Records", "")), ["cierre"])
        self.assertEqual(offer.violations("batalla", text.split("\n", 1)[1]), ["primera_linea"])
        retired = text.replace("— TDF Records", "Si no te interesa, no volvemos a escribir. — TDF Records")
        self.assertEqual(offer.violations("batalla", retired), ["cierre_retirado"])
        self.assertEqual(offer.violations("batalla", text.replace("batalla_b", "anabanda")), ["enlace_no_canonico"])

    def test_the_contest_invitation_ends_when_applications_close(self):
        # The text names the last day; the next day in Quito starts the refusal.
        self.assertIn("hasta el 2 de febrero", offer.BODIES["batalla"])
        self.assertEqual(offer.CLOSES, {"batalla": CLOSED})
        self.assertEqual(CLOSED.utcoffset(), timedelta(hours=-5))
        before = CLOSED - timedelta(seconds=1)
        self.assertFalse(offer.closed("batalla", before))
        self.assertTrue(offer.closed("batalla", CLOSED))
        self.assertTrue(offer.closed("batalla", CLOSED + timedelta(days=400)))
        # The instant decides, whatever zone the caller observed it in.
        self.assertFalse(offer.closed("batalla", datetime(2027, 2, 3, 4, 59, 59, tzinfo=timezone.utc)))
        self.assertTrue(offer.closed("batalla", datetime(2027, 2, 3, 5, tzinfo=timezone.utc)))
        text = offer.invitation("batalla", FIRST)
        self.assertEqual(offer.violations("batalla", text, before), [])
        self.assertEqual(offer.violations("batalla", text, CLOSED), ["convocatoria_cerrada"])
        self.assertEqual(offer.violations("batalla", text.replace(" — TDF Records", ""), CLOSED),
                         ["convocatoria_cerrada", "cierre"])
        for segment in EARLIER_BODIES:
            self.assertFalse(offer.closed(segment, CLOSED + timedelta(days=400)), segment)
            self.assertEqual(offer.violations(segment, offer.invitation(segment, FIRST), CLOSED), [])

    def test_everything_tu_escena_conectada_sent_before_is_unchanged(self):
        self.assertEqual(offer.SEGMENTS, tuple(EARLIER_BODIES) + ("batalla",))
        self.assertEqual(offer.CAMPAIGN, "tu_escena_conectada_piloto")
        found = {label: address for name, label, address in every_link() if name != "batalla"}
        self.assertEqual(found, {label: "https://www.tdfrecords.net" + start + EARLIER_LABELS + label
                                 for label, start in EARLIER_LINKS.items()})
        self.assertEqual({s: digest(body) for s, body in offer.BODIES.items() if s != "batalla"}, EARLIER_BODIES)
        self.assertEqual({s: digest(offer.help_reply(s)) for s in EARLIER_HELP}, EARLIER_HELP)
        self.assertEqual(digest(offer.MOBILE_REPLY), EARLIER_MOBILE)
        self.assertEqual({name: offer.link_segment(offer.link(name)) for name in offer.LINKS if name != "batalla"},
                         {"artista": "artista", "fan": "fan", "dj_productor": "dj_productor", "musico": "musico",
                          "aliado": "aliado", "historial_cuenta": "musico", "historial_app": "historial"})


class OutreachTest(unittest.TestCase):
    def setUp(self):
        self.db = outreach.ledger(":memory:")
        self.addCleanup(self.db.close)

    def refused(self, reason, step, *args):
        with self.assertRaises(outreach.Refused) as raised:
            step(self.db, *args)
        self.assertEqual(str(raised.exception), reason)

    def test_a_contest_invitation_is_refused_once_applications_close(self):
        last = CLOSED - timedelta(hours=1, minutes=1)  # 22:59 on the last day
        outreach.reserve(self.db, "ultima", "o", "batalla", last)
        # One second before the end the day's hours are over, as for every segment.
        self.refused("fuera_de_horario", outreach.reserve, "tarde", "o", "batalla", CLOSED - timedelta(seconds=1))
        for at in (CLOSED, CLOSED + timedelta(hours=12), CLOSED + timedelta(days=30, hours=12)):
            self.refused("convocatoria_cerrada", outreach.reserve, "tarde", "o", "batalla", at)
        self.assertEqual(sorted(outreach.entries(self.db)), ["ultima"])
        self.assertEqual(self.db.execute("SELECT count(*) FROM history").fetchone()[0], 1)
        # The other segments go on, and a contest invitation already reserved is still reported.
        outreach.reserve(self.db, "tarde", "o", "artista", CLOSED + timedelta(hours=12))
        outreach.lose(self.db, "ultima", last)
        outreach.reconcile(self.db, "ultima", "visible", CLOSED + timedelta(hours=12))
        self.assertEqual(outreach.entries(self.db)["ultima"][0], "sent")

    def test_a_contest_invitation_takes_a_place_of_the_same_day_and_the_same_hours(self):
        self.refused("fuera_de_horario", outreach.reserve, "a", "o", "batalla", LAST_DAY.replace(hour=7, minute=59))
        self.refused("fuera_de_horario", outreach.reserve, "a", "o", "batalla", LAST_DAY.replace(hour=23))
        for i in range(offer.DAILY_LIMIT):
            outreach.reserve(self.db, "p%d" % i, "o", "batalla" if i % 2 else "artista", LAST_DAY)
            outreach.confirm(self.db, "p%d" % i, LAST_DAY)
        self.assertEqual(outreach.summary(self.db, LAST_DAY)["usados"], offer.DAILY_LIMIT)
        for segment in ("batalla", "artista"):
            self.refused("cupo_completo", outreach.reserve, "otra", "o", segment, LAST_DAY)

    def test_a_profile_already_invited_is_not_invited_to_the_contest(self):
        outreach.load(self.db, [("vieja", "sent", None), ("baja", "optout", None)], "carga", NOON)
        outreach.reserve(self.db, "artista", "o", "artista", NOON)
        outreach.confirm(self.db, "artista", NOON)
        outreach.reserve(self.db, "rechazo", "o", "fan", NOON)
        outreach.refuse(self.db, "rechazo", NOON)
        outreach.reserve(self.db, "incierta", "o", "musico", NOON)
        outreach.lose(self.db, "incierta", NOON)
        outreach.reserve(self.db, "banda", "o", "batalla", NOON)
        outreach.confirm(self.db, "banda", NOON)
        for name, reason in (("vieja", "ya_invitado"), ("baja", "excluido"), ("artista", "ya_invitado"),
                             ("rechazo", "excluido"), ("incierta", "por_conciliar"), ("banda", "ya_invitado")):
            self.refused(reason, outreach.reserve, name, "o", "batalla", LAST_DAY)
        # Nor does the contest invitation open the way to a second one of the campaign.
        self.refused("ya_invitado", outreach.reserve, "banda", "o", "artista", LAST_DAY)
        self.assertEqual(self.db.execute("SELECT segment FROM invitations WHERE profile='banda'").fetchone()[0],
                         "batalla")
        self.assertEqual(outreach.describe(self.db, [("banda", {"template": "batalla"})], "o", NOON),
                         {"actualizados": 1})

    def test_past_invitations_are_loaded_once_and_then_refuse_a_new_invitation(self):
        today = offer.local_day(NOON)
        loose = "%d-%d-%d" % tuple(int(part) for part in today.split("-"))
        rows = [("@Vieja", "sent", None), ("baja", "optout", None), ("hoy", "sent", loose)]
        self.assertEqual(outreach.load(self.db, rows, "carga", NOON),
                         {"cargados": 3, "ya_registrados": 0, "fechados": 0})
        self.assertEqual(outreach.entries(self.db)["hoy"][1], today)
        self.assertEqual(outreach.summary(self.db, NOON)["usados"], 1)
        for name, reason in (("vieja", "ya_invitado"), ("baja", "excluido"), ("hoy", "ya_invitado")):
            self.refused(reason, outreach.reserve, name, "a", "artista", NOON)
        again = outreach.load(self.db, [("vieja", "optout", today), ("vieja", "sent", today),
                                        ("hoy", "optout", "2026-01-01"), ("nueva", "sent", None)], "carga", NOON)
        self.assertEqual(again, {"cargados": 1, "ya_registrados": 2, "fechados": 1})
        self.assertEqual(outreach.entries(self.db)["vieja"][:2], ("sent", today))
        self.assertEqual(outreach.entries(self.db)["hoy"][:2], ("sent", today))
        self.assertEqual(outreach.summary(self.db, NOON)["usados"], 2)
        self.refused("resultado_desconocido", outreach.load, [("x", "reserved", None)], "carga", NOON)
        self.assertRaises(ValueError, outreach.load, self.db, [("y", "sent", "ayer")], "carga", NOON)
        self.assertNotIn("y", outreach.entries(self.db))

    def test_a_date_supplied_later_never_touches_a_profile_the_operators_recorded(self):
        outreach.reserve(self.db, "propia", "a", "artista", NOON)
        outreach.refuse(self.db, "propia", NOON)
        result = outreach.load(self.db, [("propia", "sent", offer.local_day(NOON))], "carga", NOON)
        self.assertEqual(result, {"cargados": 0, "ya_registrados": 1, "fechados": 0})
        self.assertEqual(outreach.entries(self.db)["propia"][:2], ("refused", None))

    def test_loading_twenty_of_today_closes_the_day(self):
        today = offer.local_day(NOON)
        outreach.load(self.db, [("p%d" % i, "sent", None) for i in range(offer.DAILY_LIMIT)], "carga", NOON)
        outreach.load(self.db, [("p%d" % i, "sent", today) for i in range(offer.DAILY_LIMIT)], "carga", NOON)
        self.refused("cupo_completo", outreach.reserve, "otra", "a", "artista", NOON)

    def test_crm_contacts_created_today_count_today(self):
        import tu_escena_followup as followup
        today = offer.local_day(NOON)
        lines = [json.dumps(row) for row in (["nueva", "Tu Escena Conectada", today],
                                             ["antigua", "Tu Escena Conectada", "2026-10-02"],
                                             ["cerrada", "Tu Escena Conectada. No contactar", "2026-10-02"])]
        with unittest.mock.patch.object(followup, "sql", return_value="\n".join(lines)):
            rows = outreach.crm_rows(NOON)
        self.assertEqual(rows, [("antigua", "sent", None), ("cerrada", "optout", None), ("nueva", "sent", today)])

    def test_twenty_profiles_a_day_across_operators(self):
        for i in range(20):
            outreach.reserve(self.db, "@Banda%d" % i, "a" if i % 2 else "b", "artista", NOON)
            outreach.confirm(self.db, "banda%d" % i, NOON)
        self.refused("cupo_completo", outreach.reserve, "otra", "c", "artista", NOON)
        self.refused("ya_invitado", outreach.reserve, "BANDA3", "c", "artista", NOON + timedelta(days=1))
        outreach.reserve(self.db, "otra", "c", "artista", NOON + timedelta(days=1))
        self.assertEqual(outreach.summary(self.db, NOON)["usados"], 20)

    def test_refusal_frees_the_place_and_excludes_for_good(self):
        outreach.reserve(self.db, "a", "o", "artista", NOON)
        outreach.refuse(self.db, "a", NOON)
        self.assertEqual(outreach.summary(self.db, NOON)["usados"], 0)
        self.refused("excluido", outreach.reserve, "a", "o", "aliado", NOON + timedelta(days=30))
        outreach.reserve(self.db, "b", "o", "artista", NOON)
        outreach.confirm(self.db, "b", NOON)
        outreach.exclude(self.db, "b", "optout", NOON)
        self.assertEqual(outreach.summary(self.db, NOON)["usados"], 1)
        self.refused("excluido", outreach.reserve, "b", "o", "artista", NOON + timedelta(days=30))

    def test_unknown_outcome_is_reconciled_before_anything_else(self):
        outreach.reserve(self.db, "a", "o", "artista", NOON)
        outreach.lose(self.db, "a", NOON)
        self.refused("por_conciliar", outreach.reserve, "a", "o", "artista", NOON)
        outreach.reconcile(self.db, "a", "absent", NOON)
        outreach.reserve(self.db, "a", "o", "artista", NOON)
        tomorrow = NOON + timedelta(days=1)
        self.refused("por_conciliar", outreach.reserve, "a", "o", "artista", tomorrow)
        self.refused("paso_no_permitido", outreach.confirm, "zz", tomorrow)
        self.assertEqual(outreach.summary(self.db, tomorrow)["por_conciliar"], ["a"])
        outreach.reconcile(self.db, "a", "visible", tomorrow)
        self.refused("ya_invitado", outreach.reserve, "a", "o", "artista", tomorrow)
        self.refused("paso_no_permitido", outreach.reconcile, "a", "visible", tomorrow)

    def test_hours_segment_and_profile_are_checked(self):
        self.refused("fuera_de_horario", outreach.reserve, "a", "o", "artista", NOON.replace(hour=23))
        self.refused("segmento_desconocido", outreach.reserve, "a", "o", "prensa", NOON)
        self.refused("perfil_invalido", outreach.reserve, " ", "o", "artista", NOON)
        self.assertEqual(self.db.execute("SELECT count(*) FROM invitations").fetchone()[0], 0)

    def test_two_operators_cannot_both_take_the_last_place(self):
        with tempfile.TemporaryDirectory() as folder:
            path = os.path.join(folder, "ledger.sqlite3")
            outreach.ledger(path).close()
            results = []

            def operator(name):
                db = outreach.ledger(path)
                try:
                    outreach.reserve(db, name, name, "artista", NOON, limit=1)
                    results.append("ok")
                except outreach.Refused as reason:
                    results.append(str(reason))
                finally:
                    db.close()
            for _ in range(20):
                results.clear()
                db = outreach.ledger(path)
                db.execute("DELETE FROM invitations")
                db.close()
                threads = [threading.Thread(target=operator, args=("p%d" % i,)) for i in range(4)]
                for t in threads:
                    t.start()
                for t in threads:
                    t.join()
                self.assertEqual(sorted(results), ["cupo_completo"] * 3 + ["ok"])

    def test_details_are_validated_kept_apart_and_counted_by_country(self):
        outreach.reserve(self.db, "ana", "o", "artista", NOON)
        self.assertEqual(outreach.describe(self.db, [("@Ana", {"country": "co", "city": " Bogotá ",
                                                               "kind": "Banda", "thread": "123"})], "o", NOON),
                         {"actualizados": 1})
        row = self.db.execute("SELECT * FROM details WHERE profile='ana'").fetchone()
        self.assertEqual((row["country"], row["city"], row["kind"], row["thread"]), ("CO", "Bogotá", "banda", "123"))
        self.assertEqual(outreach.summary(self.db, NOON)["por_pais"], {"CO": 1})
        for given, reason in (({"country": "COL"}, "pais_invalido"), ({"kind": "pintor"}, "kind_desconocido"),
                              ({"thread": "t1"}, "hilo_invalido"), ({"color": "rojo"}, "campo_desconocido")):
            self.refused(reason, outreach.describe, [("ana", given)], "o", NOON)
        # A backfill fills only what is empty; an empty value clears a field.
        outreach.describe(self.db, [("ana", {"country": "PE", "source": "cartel"})], "carga", NOON, fill=True)
        outreach.describe(self.db, [("ana", {"thread": ""})], "o", NOON)
        row = self.db.execute("SELECT * FROM details WHERE profile='ana'").fetchone()
        self.assertEqual((row["country"], row["source"], row["thread"]), ("CO", "cartel", None))
        # Reconciling an attempt as absent drops the invitation but keeps what is known.
        outreach.lose(self.db, "ana", NOON)
        outreach.reconcile(self.db, "ana", "absent", NOON)
        self.assertNotIn("ana", outreach.entries(self.db))
        self.assertIsNotNone(self.db.execute("SELECT 1 FROM details WHERE profile='ana'").fetchone())

    def test_report_counts_sent_refusals_and_accounts(self):
        outreach.load(self.db, [("a", "sent", None), ("b", "sent", None), ("c", "refused", None)], "carga", NOON)
        outreach.describe(self.db, [("a", {"country": "EC", "city": "Quito", "account_id": "7"}),
                                    ("c", {"country": "PE"})], "carga", NOON)
        found = outreach.report(self.db)
        self.assertEqual(found["country"]["EC"], {"enviadas": 1, "rechazos": 0, "cuentas": 1})
        self.assertEqual(found["country"]["PE"], {"enviadas": 0, "rechazos": 1, "cuentas": 0})
        self.assertEqual(found["country"]["?"]["enviadas"], 1)
        self.assertEqual(found["city"]["Quito, EC"]["cuentas"], 1)

    def test_report_keeps_a_delivered_invitation_as_sent_after_a_later_refusal(self):
        outreach.load(self.db, [("a", "sent", None), ("b", "sent", None), ("c", "optout", None)], "carga", NOON)
        for profile in ("d", "e"):
            outreach.reserve(self.db, profile, "o", "artista", NOON)
        outreach.confirm(self.db, "d", NOON)
        outreach.refuse(self.db, "e", NOON)
        outreach.describe(self.db, [(p, {"country": "EC"}) for p in "abcde"]
                          + [("a", {"account_id": "7"})], "carga", NOON)
        before = outreach.report(self.db)["country"]["EC"]
        self.assertEqual(before, {"enviadas": 4, "rechazos": 2, "cuentas": 1})
        # Declining, or a refusal Instagram reports later, follows a delivery.
        outreach.exclude(self.db, "a", "optout", NOON)
        outreach.exclude(self.db, "b", "refused", NOON)
        outreach.exclude(self.db, "d", "refused", NOON)
        after = outreach.report(self.db)["country"]["EC"]
        self.assertEqual(after, {"enviadas": 4, "rechazos": 5, "cuentas": 1})

    def test_command_line_checks_a_draft_and_keeps_the_ledger(self):
        with tempfile.TemporaryDirectory() as folder:
            draft = os.path.join(folder, "draft.txt")
            with open(draft, "w", encoding="utf-8") as handle:
                handle.write(offer.invitation("artista", FIRST))
            base = ["--ledger", os.path.join(folder, "l.sqlite3"), "--operator", "o"]
            self.assertEqual(outreach.main(base + ["check", "artista", draft]), 0)
            self.assertEqual(outreach.main(base + ["check", "fan", draft]), 1)
            self.assertEqual(outreach.main(base + ["status"]), 0)
            self.assertEqual(outreach.main(base + ["describe", "ana", "--country", "pe", "--city", "Lima"]), 0)
            self.assertEqual(outreach.main(base + ["describe", "ana", "--country", "Perú"]), 1)
            self.assertEqual(outreach.main(base + ["report"]), 0)
            self.assertEqual(outreach.main(["--ledger", base[1], "--operator", "", "confirm", "a"]), 1)
            # A contest draft is checked against the time the command observes.
            with open(draft, "w", encoding="utf-8") as handle:
                handle.write(offer.invitation("batalla", FIRST))
            for at, code in ((CLOSED - timedelta(seconds=1), 0), (CLOSED, 1)):
                clock = unittest.mock.Mock(now=lambda zone, at=at: at.astimezone(zone))
                with unittest.mock.patch.object(outreach, "datetime", clock):
                    self.assertEqual(outreach.main(base + ["check", "batalla", draft]), code)
                    self.assertEqual(outreach.main(base + ["check", "artista", draft]), 1)


if __name__ == "__main__":
    unittest.main()
