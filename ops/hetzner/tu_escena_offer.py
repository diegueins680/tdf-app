"""What Tu Escena Conectada and the Batalla de Bandas call offer, as data and pure rules.

Specification: formal/system/tu-escena-conectada-offer.md. Nothing here reads a
clock, a database or the network; the callers pass what they observed.
"""
import re
from datetime import datetime, timedelta
from urllib.parse import parse_qsl, urlencode, urlsplit
from zoneinfo import ZoneInfo

CAMPAIGN = "tu_escena_conectada_piloto"
CONTEST_CAMPAIGN = "batalla_de_bandas_2027"
CONTEST_PAGE = "/concursos/batalla-de-bandas-2027"
HOST = "www.tdfrecords.net"
CLOSING = "— TDF Records"
QUITO = ZoneInfo("America/Guayaquil")
DAILY_LIMIT = 20
OPEN_HOUR, CLOSE_HOUR = 8, 23
REPLY_WINDOW = timedelta(hours=24)

SIGNUP = (("signup", "1"),)
# segment -> (path, parameters before the UTM labels, allowed utm_content labels)
LINKS = {
    "artista": ("/login", SIGNUP + (("intent", "artist_profile"), ("roles", "Artista"),
                                    ("redirect", "/mi-artista")), ("artista_a", "artista_b")),
    "fan": ("/login", SIGNUP + (("intent", "follow_artists"), ("roles", "Fan"),
                                ("redirect", "/fans")), ("fan_a", "fan_b")),
    "dj_productor": ("/login", SIGNUP + (("intent", "professional_tools"), ("roles", "DJ"),
                                         ("redirect", "/fans")), ("dj_productor_a", "dj_productor_b")),
    "musico": ("/login", SIGNUP + (("redirect", "/fans"),), ("musico_a", "musico_b")),
    "aliado": ("/login", SIGNUP + (("redirect", "/mis-clasificados"),), ("aliado_a", "aliado_b")),
    "historial_cuenta": ("/login", SIGNUP + (("redirect", "/fans"),), ("historial_cuenta",)),
    "historial_app": ("/app", (), ("historial_app",)),
    "batalla": (CONTEST_PAGE, (), ("batalla_a", "batalla_b")),
}
# link -> its utm_campaign label, where it is not CAMPAIGN
CAMPAIGNS = {"batalla": CONTEST_CAMPAIGN}
# segment -> the links one invitation carries, in order
INVITATION_LINKS = {
    "artista": ("artista",), "fan": ("fan",), "dj_productor": ("dj_productor",),
    "musico": ("musico",), "aliado": ("aliado",),
    "historial": ("historial_cuenta", "historial_app"),
    "batalla": ("batalla",),
}
SEGMENTS = tuple(INVITATION_LINKS)
# Where each address takes a person who has just created an account.
LANDING = {"artista": "/artista/crear", "fan": "/fans", "dj_productor": "/fans", "musico": "/fans",
           "aliado": "/mis-clasificados", "historial_cuenta": "/fans", "historial_app": "/app",
           "batalla": CONTEST_PAGE}
# segment -> the moment its invitations end: the call takes applications until then
CLOSES = {"batalla": datetime(2027, 2, 3, tzinfo=QUITO)}

# What an invitation says after the personal first line. {link} is replaced.
BODIES = {
    "artista": ("Tu escena necesita un espacio propio para que las canciones sigan circulando "
                "después del concierto.\n"
                "En TDF puedes empezar tu perfil de artista con tus enlaces y explorar otros "
                "proyectos. Crear la cuenta y el perfil es gratis. Te invitamos a sumarte:\n"
                "{artista} " + CLOSING),
    "fan": ("Tu escena necesita un espacio propio, también para quienes la sostienen escuchando "
            "y estando presentes.\n"
            "En TDF puedes descubrir perfiles y guardar tus artistas favoritos al seguirlos con "
            "tu cuenta, que es gratis. Puedes empezar como fan aquí:\n"
            "{fan} " + CLOSING),
    "dj_productor": ("Tu escena necesita un espacio propio: queremos que las conexiones de la "
                     "pista también tengan continuidad fuera de ella.\n"
                     "En TDF puedes explorar perfiles y seguir artistas para volver a su música; "
                     "la cuenta es gratis. Puedes empezar aquí:\n"
                     "{dj_productor} " + CLOSING),
    "musico": ("Tu escena necesita un espacio propio para que la música siga encontrando gente.\n"
               "Te invitamos a explorar perfiles y lanzamientos en TDF y seguir un primer "
               "proyecto; la cuenta es gratis:\n"
               "{musico} " + CLOSING),
    "aliado": ("Tu escena necesita un espacio propio; nos interesa escuchar a quienes ya "
               "sostienen sus encuentros.\n"
               "En TDF pueden crear gratis el perfil de su espacio, colectivo o medio para "
               "conectar con artistas y público, y explorar los perfiles y lanzamientos de la "
               "escena:\n"
               "{aliado} " + CLOSING),
    "historial": ("Estamos abriendo la plataforma de TDF para la escena: perfiles de artistas, "
                  "lanzamientos y nuestra app móvil, que publicaremos pronto.\n"
                  "¿Nos ayudas a probarla? Abre tu cuenta gratis aquí: {historial_cuenta}\n"
                  "Y súmate a la prueba de la app en Android o iPhone aquí: {historial_app}\n"
                  "Cualquier comentario nos sirve muchísimo. " + CLOSING),
    "batalla": ("Soy Diego de TDF Records. Abrimos Batalla de Bandas 2027: una convocatoria "
                "gratuita para proyectos con música original, de cualquier género. La banda "
                "ganadora graba una sesión en vivo en nuestro estudio en Quito (hasta 5 temas, "
                "audio y video, mezcla y masterización).\n"
                "Se postula con una canción hasta el 2 de febrero:\n"
                "{batalla} " + CLOSING),
}

RETIRED_CLOSING = re.compile(r"si no (?:te|les|le) interesa|no vol(?:vemos|veremos) a escribir", re.I)
# The app is in testing: an invitation asks for help testing it and never offers a download.
APP_DOWNLOAD = re.compile(r"\b(?:descarg\w+|instal\w+|download|install)\b[^.\n]*\bapp\b", re.I)
URL = re.compile(r"https?://[^\s<>]+")
# The first line greets the person by name and says what TDF saw of their work.
GREETING = re.compile(r"(?:Hola|Hi),? \S")


def link(name, variant=None):
    """The one address a segment's invitation may carry."""
    path, params, contents = LINKS[name]
    content = variant or contents[0]
    if content not in contents:
        raise ValueError("Etiqueta de segmento desconocida")
    utm = (("utm_source", "instagram"), ("utm_medium", "dm"),
           ("utm_campaign", CAMPAIGNS.get(name, CAMPAIGN)), ("utm_content", content))
    return "https://" + HOST + path + "?" + urlencode(params + utm)


def link_name(address):
    """The entry of LINKS an address is exactly, or None."""
    url = urlsplit(address)
    if url.scheme != "https" or url.netloc != HOST or url.fragment:
        return None
    pairs = tuple(parse_qsl(url.query, keep_blank_values=True))
    for name, (path, params, contents) in LINKS.items():
        if url.path == path and any(address == link(name, c) for c in contents) \
                and pairs[:len(params)] == params:
            return name
    return None


def link_segment(address):
    """The segment a campaign address was sent to, read leniently.

    Invitations sent before the labels were fixed carry other utm_content values,
    so the answer comes from the path and the sign-up parameters alone. The contest
    address is not one of them: the follow-up service has no help for it.
    """
    url = urlsplit(address)
    if url.hostname != HOST or url.path not in ("/login", "/app"):
        return None
    query = dict(parse_qsl(url.query))
    if query.get("utm_campaign") != CAMPAIGN:
        return None
    if url.path == "/app":
        return "historial"
    if query.get("intent") == "artist_profile":
        return "artista"
    if query.get("intent") == "follow_artists":
        return "fan"
    if query.get("intent") == "professional_tools":
        return "dj_productor"
    if query.get("redirect") == "/mis-clasificados":
        return "aliado"
    return "musico"


def invitation(segment, first_line, variants=None):
    """The invitation for a segment: the personal first line, then the fixed body."""
    names = INVITATION_LINKS[segment]
    variants = variants or {}
    body = BODIES[segment].format(**{n: link(n, variants.get(n)) for n in names})
    return first_line.strip() + "\n" + body


def closed(segment, at):
    """Whether a segment's invitations have ended at an aware datetime."""
    return segment in CLOSES and at >= CLOSES[segment]


def violations(segment, text, at=None):
    """Why a drafted invitation must not be sent; empty when it may.

    With the time the caller observed, a segment whose invitations have ended is refused.
    """
    found = []
    if segment not in INVITATION_LINKS:
        return ["segmento_desconocido"]
    if at is not None and closed(segment, at):
        found.append("convocatoria_cerrada")
    addresses = [u.rstrip(".,);") for u in URL.findall(text)]
    names = tuple(link_name(u) for u in addresses)
    if None in names:
        found.append("enlace_no_canonico")
    elif names != INVITATION_LINKS[segment]:
        found.append("enlaces_de_otro_segmento")
    if not text.rstrip().endswith(CLOSING):
        found.append("cierre")
    if RETIRED_CLOSING.search(text):
        found.append("cierre_retirado")
    if APP_DOWNLOAD.search(text):
        found.append("promete_descarga")
    first = text.strip().split("\n", 1)[0]
    if not GREETING.match(first) or URL.search(first):
        found.append("primera_linea")
    return found


def help_reply(segment):
    """The answer to an explicit question about how to register."""
    if segment == "artista":
        return ("Para crear tu perfil de artista, abre este enlace y elige «Crear cuenta». "
                "Después entra en «Mi perfil de artista» para añadir tu nombre artístico, "
                "una bio y los enlaces de tu música. Es gratis. Si algún paso se traba, "
                "cuéntanos cuál.\n" + link("artista") + "\n" + CLOSING)
    if segment == "aliado":
        return ("Para crear el perfil de su espacio, colectivo o medio, abran este enlace y "
                "elijan «Crear cuenta». Después, en «Mis clasificados», elijan el tipo de "
                "perfil, complétenlo y publíquenlo. Es gratis. Si algún paso se traba, "
                "cuéntennos cuál.\n" + link("aliado") + "\n" + CLOSING)
    name = segment if segment in ("fan", "dj_productor", "musico") else "historial_cuenta"
    return ("Para crear tu cuenta, abre este enlace y elige «Crear cuenta». Con ella puedes "
            "seguir a los artistas y proyectos que te interesan. Es gratis. Si algún paso se "
            "traba, cuéntanos cuál.\n" + link(name) + "\n" + CLOSING)


MOBILE_REPLY = ("La app móvil de TDF se publicará pronto y la estamos probando. ¡Ayúdanos a "
                "probarla! En esta guía están los pasos para sumarte a la prueba en Android "
                "o iPhone.\n" + link("historial_app") + "\n" + CLOSING)


def published_links():
    """Every address of the offer with its landing page, for the web application's tests."""
    return {"campaign": CAMPAIGN,
            "links": [{"name": name, "label": label, "address": link(name, label), "landing": LANDING[name]}
                      for name, (_, _, labels) in LINKS.items() for label in labels]}


def in_hours(at):
    """Whether an aware datetime falls inside the sending hours in Quito."""
    return OPEN_HOUR <= at.astimezone(QUITO).hour < CLOSE_HOUR


def local_day(at):
    return at.astimezone(QUITO).date().isoformat()


def decide(entries, profile, day, hours_open, limit=DAILY_LIMIT):
    """Whether an invitation to a profile may start now, whoever the operator is.

    entries maps a profile to (status, day it was reached or None, operator).
    Returns "ok" or the reason it is refused. A reservation left from an earlier
    day has an unknown outcome and reads as uncertain.
    """
    status = entries.get(profile, ("new", None, None))[0]
    if status == "reserved" and entries[profile][1] != day:
        status = "uncertain"
    if not hours_open:
        return "fuera_de_horario"
    if status in ("reserved", "sent"):
        return "ya_invitado"
    if status == "uncertain":
        return "por_conciliar"
    if status in ("refused", "optout"):
        return "excluido"
    if sum(1 for _, reached, _ in entries.values() if reached == day) >= limit:
        return "cupo_completo"
    return "ok"
