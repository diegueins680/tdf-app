"""Inbound-only Tu Escena Conectada follow-up for the production TDF CRM."""
import argparse
import fcntl
import hashlib
import json
import os
import re
import sqlite3
import subprocess
import sys
import unicodedata
from collections import Counter
from datetime import datetime, timedelta, timezone
from pathlib import Path
from urllib.error import HTTPError
from urllib.parse import quote, urlencode, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener

import tu_escena_offer as offer

ACCOUNT = "tdf.records.label"
GRAPH = "https://graph.facebook.com/v24.0"
QUITO = offer.QUITO
CAMPAIGN = offer.CAMPAIGN
# Wording and addresses come from the specified offer (tu_escena_offer.py).
SIGNUP = offer.link("artista")
HELP = offer.help_reply("artista")
MOBILE = offer.MOBILE_REPLY
EXPIRY = offer.REPLY_WINDOW
WINDOW_MARGIN = timedelta(minutes=1)
MAX_PAGES = 20  # of 50 messages; a longer thread is left to the team


def now():
    return datetime.now(timezone.utc)


def timestamp(value):
    if not isinstance(value, str):
        return None
    try:
        parsed = datetime.fromisoformat(value.replace("Z", "+00:00"))
        return parsed.astimezone(timezone.utc) if parsed.tzinfo else None
    except ValueError:
        return None


in_hours = offer.in_hours


def folded(text):
    flat = unicodedata.normalize("NFKD", text.casefold())
    return " ".join(re.findall(r"[a-z0-9]+", "".join(c for c in flat if not unicodedata.combining(c))))


def handle(value):
    return (value or "").strip().lstrip("@").lower()


def campaign_link(text):
    """The segment of the first campaign address in a message, or None."""
    for found in re.findall(r'https?://[^\s<>]+', text or ""):
        segment = offer.link_segment(found.rstrip(".,);"))
        if segment:
            return segment
    return None


def invites(text):
    """Whether a message carries a sign-up address, as every invitation does.

    The answer about the app carries only the guide's address, so it is not one.
    """
    return any(urlsplit(found).path == "/login" and offer.link_segment(found.rstrip(".,);"))
               for found in re.findall(r'https?://[^\s<>]+', text or ""))


class IncompleteHistory(Exception):
    """The conversation is longer than the service reads, so consent cannot be established."""


STOP = re.compile(r"\b(no me interesa|no nos interesa|no gracias|no (?:me |nos )?(?:escriban|escribas|contacten|contactes)(?: mas)?|dejen de escribirme|darse de baja|denme de baja|darme de baja|cancelar suscripcion|unsubscribe|stop|opt out)\b")
REGISTER = re.compile(r"(?:(?:hola |buenas |gracias )*(?:(?:como|donde) (?:puedo |podemos )?(?:(?:me |nos )?(?:registro|registramos|inscribo|inscribimos)|registrar(?:me|nos)|(?:crear|creo|creamos|abrir|abro|abrimos) (?:mi |el |la |una? |nuestr[oa] )?(?:cuenta|perfil)(?: de (?:artista|la banda))?)(?: en tdf)?|(?:me |nos )?(?:pasan|pasas|envian|mandan) el (?:link|enlace) (?:de registro|para (?:registrarme|registrarnos|crear (?:mi |la )?cuenta))))(?: por favor| gracias)?")
APP = re.compile(r"(?:hola |buenas |gracias )*(?:como|donde) (?:puedo |podemos )?(?:descargar|instalar|descargo|descargamos|instalo|instalamos|usar|uso) (?:la )?app(?: (?:de tdf|en (?:android|iphone|mi celular)))?(?: por favor| gracias)?")
ACK = {"gracias", "muchas gracias", "gracias por la info", "gracias por la informacion", "ok", "listo", "perfecto", "genial"}


def classify(bodies, segment="artista"):
    words = [folded(s) for s in bodies]
    if any(STOP.search(s) for s in words):
        return "closed", ""
    # Only answer an unambiguous registration question. Other subjects go to staff.
    content = [w for w in words if w not in ACK and w not in {"hola", "buenas"}]
    if content and all(REGISTER.fullmatch(w) for w in content):
        return "send", offer.help_reply(segment)
    if content and all(APP.fullmatch(w) for w in content):
        return "send", MOBILE
    return ("review", "") if content else ("ack", "")


class RefuseRedirect(HTTPRedirectHandler):
    def redirect_request(self, *args):
        return None


class ProviderError(Exception):
    pass


class Meta:
    def __init__(self, account, token):
        if not re.fullmatch(r"[0-9]+", account or "") or not token:
            raise RuntimeError("Configuración de mensajería incompleta")
        self.account, self.token = account, token
        self.http = build_opener(RefuseRedirect())

    def request(self, path, params=None, body=None):
        url = GRAPH + "/" + path
        if params:
            url += "?" + urlencode(params)
        data = None if body is None else json.dumps(body).encode()
        request = Request(url, data=data, headers={"Authorization": "Bearer " + self.token,
                                                   "Content-Type": "application/json"})
        try:
            with self.http.open(request, timeout=15) as resp:
                return json.load(resp)
        except HTTPError as exc:
            try:
                err = json.load(exc).get("error", {})
            except (ValueError, AttributeError):
                err = {}
            raise ProviderError(f"Meta HTTP {exc.code}, code {err.get('code')}, subcode {err.get('error_subcode')}") from None

    def verify_account(self):
        account = self.request(self.account, {"fields": "id,username"})
        if account.get("id") != self.account or handle(account.get("username")) != ACCOUNT:
            raise RuntimeError("La cuenta de Meta no coincide con la cuenta de campaña")

    def conversations(self, since):
        params = {"platform": "instagram", "fields": "id,updated_time,participants", "limit": 50}
        seen = set()
        while True:
            page = self.request(self.account + "/conversations", params)
            rows = page["data"]
            for row in rows:
                updated = timestamp(row.get("updated_time"))
                if updated is None:
                    raise RuntimeError("Meta no devolvió la fecha de actividad de una conversación")
                if updated >= since:
                    yield row
            paging = page.get("paging", {})
            if not paging.get("next") or not rows:
                return
            # The conversations edge is ordered by most recent activity.
            if all(timestamp(r.get("updated_time")) and timestamp(r["updated_time"]) < since for r in rows):
                return
            after = paging.get("cursors", {}).get("after")
            if not after or after in seen:
                raise RuntimeError("Paginación de conversaciones incompleta")
            seen.add(after)
            params["after"] = after

    def messages(self, cid):
        # The whole thread: an older request to stop or the invitation may be past the first page.
        params = {"fields": "id,from,to,message,created_time", "limit": 50}
        rows, seen = [], set()
        for _ in range(MAX_PAGES):
            page = self.request(quote(cid, safe="") + "/messages", params)
            rows.extend(page["data"])
            paging = page.get("paging", {})
            if not paging.get("next") or not page["data"]:
                return rows
            after = paging.get("cursors", {}).get("after")
            if not after or after in seen:
                raise IncompleteHistory()
            seen.add(after)
            params = dict(params, after=after)
        raise IncompleteHistory()

    def send(self, peer, text):
        result = self.request(self.account + "/messages", body={"recipient": {"id": peer}, "message": {"text": text}})
        if result.get("recipient_id") != peer or not result.get("message_id"):
            raise ProviderError("Meta no confirmó identificador y destinatario")
        return result["message_id"]


def peer_of(row, account):
    members = row.get("participants", {}).get("data", [])
    if len(members) != 2 or not any(p.get("id") == account and handle(p.get("username")) == ACCOUNT for p in members):
        return None
    peer = next((p for p in members if p.get("id") != account), {})
    if not re.fullmatch(r"[0-9]+", peer.get("id", "")) or not peer.get("username"):
        return None
    return peer["id"], handle(peer["username"])


def incoming(messages, account, peer, at):
    # Meta's newest first ordering also decides ties at one-second precision.
    if not messages or any(timestamp(m.get("created_time")) is None for m in messages):
        return None
    times = [timestamp(m["created_time"]) for m in messages]
    if times != sorted(times, reverse=True) or not at - EXPIRY < times[0] <= at:
        return None
    incoming_bodies = []
    anchor = guide = None
    prior_stop = False
    collecting = True
    for m in messages:
        sender = m.get("from", {}).get("id")
        rcpts = [p.get("id") for p in m.get("to", {}).get("data", [])]
        if sender == account and rcpts == [peer]:
            collecting = False
            # Newest first, so the last one kept is the oldest: the invitation decides which
            # help applies, and the service's own later answers never replace it.
            if invites(m.get("message", "")):
                anchor = campaign_link(m.get("message", ""))
            else:
                guide = campaign_link(m.get("message", "")) or guide
        elif sender == peer and rcpts == [account]:
            if not collecting and STOP.search(folded(m.get("message") or "")):
                prior_stop = True
            if collecting:
                incoming_bodies.append(m.get("message") or "[archivo o contenido compartido]")
        else:
            return None
    if not messages[0].get("id") or not incoming_bodies:
        return None
    return messages[0]["id"], times[0], incoming_bodies, anchor or guide, prior_stop


def sql(statement, **variables):
    args = ["docker", "exec", "-i", "tdf-production-db-1", "psql", "-XqAt",
            "-v", "ON_ERROR_STOP=1", "-U", "postgres", "-d", "tdf_hq"]
    for name, value in variables.items():
        args.extend(["-v", name + "=" + str(value)])
    res = subprocess.run(args, input=statement, text=True, capture_output=True, timeout=25)
    if res.returncode:
        raise RuntimeError("Fallo en la consulta del CRM")
    return res.stdout.strip()


def contacts():
    rows = sql("""SELECT json_build_array(id,instagram,coalesce(notes,'')) FROM party
                WHERE instagram IS NOT NULL AND notes ~* 'tu[ _]+escena[, _]+conectada';""")
    grouped = {}
    for line in rows.splitlines():
        pid, name, notes = json.loads(line)
        key = handle(name)
        grouped[key] = None if key in grouped else (pid, notes)
    return grouped


def blocked(notes):
    if re.search(r"^\[TEC-IG:(closed|uncertain):", notes, re.M):
        return True
    return bool(re.search(r"\b(no contactar|no volver a (?:contactar|escribir)|seguimiento cerrado|rechazo permanente|excluid[oa] permanentemente)\b", folded(notes)))


def event_key(account, participant, mid):
    return hashlib.sha256(f"{account}/{participant}/{mid}".encode()).hexdigest()


def ledger(path):
    db = sqlite3.connect(path)
    db.row_factory = sqlite3.Row
    db.execute("""CREATE TABLE IF NOT EXISTS events (
        key TEXT PRIMARY KEY, party INTEGER NOT NULL, handle TEXT NOT NULL, peer TEXT NOT NULL,
        status TEXT NOT NULL, observed TEXT NOT NULL, incoming TEXT NOT NULL, answer TEXT NOT NULL,
        receipt TEXT, logged INTEGER NOT NULL DEFAULT 0)""")
    return db


LABELS = {"sent": "Respuesta de ayuda aceptada por Meta", "review": "Pendiente de respuesta del equipo",
          "closed": "Solicitud de baja. Seguimiento cerrado", "ack": "Agradecimiento recibido",
          "uncertain": "Resultado de envío por conciliar. Revisar antes de responder",
          "verify": "Pendiente del equipo: verificar la invitación previa en esta conversación"}


def flush_notes(db):
    for e in db.execute("SELECT * FROM events WHERE logged=0 AND status != 'sending'").fetchall():
        tag = f"[TEC-IG:{e['status']}:{e['key']}]"
        note = (f"{tag} Tu Escena Conectada · {e['observed']} Quito · {LABELS[e['status']]}."
                f"\nMensaje recibido: {e['incoming']}")
        if e["status"] == "sent":
            note += f"\nRespuesta: {e['answer']}\nID de mensaje de Meta: {e['receipt']}"
        saved = sql("""UPDATE party SET notes = CASE WHEN position(:'tag' in coalesce(notes,'')) > 0 THEN notes
                         ELSE concat_ws(E'\\n\\n',nullif(notes,''),:'note') END
                        WHERE id=:'pid'::bigint AND lower(ltrim(trim(instagram),'@'))=:'handle'
                        RETURNING id;""", pid=e["party"], handle=e["handle"], tag=tag, note=note)
        if saved != str(e["party"]):
            raise RuntimeError("El contacto del CRM requiere conciliación")
        with db:
            db.execute("UPDATE events SET logged=1 WHERE key=?", (e["key"],))


def process(meta, db, row, contact, peer, username, dry):
    account = meta.account
    try:
        data = incoming(meta.messages(row["id"]), account, peer, now())
    except IncompleteHistory:
        return "historial_incompleto"
    if not data:
        return "sin_respuesta_pendiente"
    mid, when, texts, anchor, prior_stop = data
    key = event_key(account, peer, mid)
    pid, notes = contact
    if db.execute("SELECT 1 FROM events WHERE key=?", (key,)).fetchone() or f":{key}]" in notes:
        return "ya_registrado"
    known_pair = db.execute("SELECT 1 FROM events WHERE party=? AND peer=? AND status NOT IN ('verify','closed') LIMIT 1", (pid, peer)).fetchone()
    action, answer = classify(texts, anchor or "artista")
    if not anchor and not known_pair and action != "closed":
        action, answer = "verify", ""
    if prior_stop:
        action, answer = "closed", ""
    if action == "send" and now() - when >= EXPIRY - WINDOW_MARGIN:
        action, answer = "review", ""
    if dry:
        return "previsto_" + action
    if action == "send":
        # Re-read both authorities immediately before reserving the one permitted POST.
        fresh = contacts().get(username)
        if not fresh or fresh[0] != pid or blocked(fresh[1]) or f":{key}]" in fresh[1]:
            return "contacto_cambio"
        try:
            fresh_data = incoming(meta.messages(row["id"]), account, peer, now())
        except IncompleteHistory:
            return "historial_incompleto"
        if fresh_data != data or not in_hours(now()) or now() - when >= EXPIRY - WINDOW_MARGIN:
            return "conversacion_cambio"
    summary = " / ".join(" ".join(t.split()).replace("[TEC-IG:", "(TEC-IG:") for t in reversed(texts))[:1500]
    with db:
        reserved = db.execute("INSERT OR IGNORE INTO events(key,party,handle,peer,status,observed,incoming,answer) VALUES(?,?,?,?,?,?,?,?)",
                              (key, pid, username, peer, "sending" if action == "send" else action,
                               when.astimezone(QUITO).strftime("%Y-%m-%d %H:%M"), summary, answer)).rowcount
    if not reserved:
        return "ya_registrado"
    if action == "send":
        try:
            receipt = meta.send(peer, answer)
        except Exception:
            with db:
                db.execute("UPDATE events SET status='uncertain' WHERE key=?", (key,))
            flush_notes(db)
            raise
        with db:
            db.execute("UPDATE events SET status='sent',receipt=? WHERE key=?", (receipt, key))
        action = "sent"
    flush_notes(db)
    return action


def run(meta, db, dry):
    meta.verify_account()
    if not dry:
        with db:
            db.execute("UPDATE events SET status='uncertain' WHERE status='sending'")
        flush_notes(db)
    result = Counter()
    people = contacts()
    for row in meta.conversations(now() - EXPIRY):
        peer = peer_of(row, meta.account)
        if not peer or not people.get(peer[1]):
            continue
        contact = people[peer[1]]
        if blocked(contact[1]) or db.execute(
            "SELECT 1 FROM events WHERE (party=? OR peer=?) AND status IN ('closed','uncertain')",
            (contact[0], peer[0])).fetchone():
            result["cerrado_o_por_conciliar"] += 1
            continue
        result[process(meta, db, row, contact, *peer, dry)] += 1
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--deliver", action="store_true", help="registrar y responder en la ventana de Quito")
    args = parser.parse_args()
    if args.deliver and not in_hours(now()):
        print("Fuera del horario de seguimiento")
        return
    root = Path(os.environ.get("STATE_DIRECTORY", "/var/lib/tdf-tu-escena"))
    root.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (root / "worker.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        cmd = ["docker", "exec", "tdf-production-api-1", "sh", "-c",
               'printf "%s\\n" "$INSTAGRAM_MESSAGING_ACCOUNT_ID" "$INSTAGRAM_MESSAGING_TOKEN" "$SOCIAL_AUTO_REPLY_ENABLED"']
        account, token, general = subprocess.check_output(cmd, text=True, timeout=15).splitlines()
        if general.strip().lower() in {"true", "1", "yes", "on"}:
            raise RuntimeError("Hay otro respondedor automático de Instagram activo")
        db = ledger(root / "followup.sqlite3")
        stats = run(Meta(account, token), db, not args.deliver)
        print(json.dumps({"modo": "activo" if args.deliver else "simulacion", "resultados": stats}, ensure_ascii=False))


if __name__ == "__main__":
    try:
        main()
    except Exception as err:
        # Never log provider payloads, bearer tokens, SQL arguments or DM contents.
        print(str(err) if isinstance(err, (RuntimeError, ProviderError)) else type(err).__name__, file=sys.stderr)
        sys.exit(1)
