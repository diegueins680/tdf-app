"""The ledger every operator consults before sending a Tu Escena Conectada invitation.

Model: formal/campaign/OutreachAdmission.tla. The decision and the write are one
SQLite transaction, so two operators cannot both take the last place of a day or
the same profile. The ledger records what operators report; it sends nothing.
Invitations to the Batalla de Bandas call are one more segment of the same ledger:
the same profiles, the same day's places and the same hours.
"""
import argparse
import json
import os
import sqlite3
import sys
from datetime import datetime, timezone
from pathlib import Path

import tu_escena_offer as offer

OUTCOMES = {"visible": "sent", "failed": "refused", "absent": "new"}
# What is known about a profile, kept apart from the invitation so that the admission rules
# (formal/campaign/OutreachAdmission.tla) stay as they are and a reconciled attempt keeps it.
KINDS = ("artista", "banda", "dj", "productor", "musico", "espacio", "colectivo", "medio",
         "festival", "sello", "estudio", "otro")
SOURCES = ("cartel", "seguidores", "etiqueta", "busqueda", "recomendacion", "crm", "otro")
TEMPLATES = ("estandar", "historial", "batalla")
DETAILS = ("country", "city", "kind", "source", "template", "thread", "crm_id",
           "account_id", "account_day")
PAST = "anterior"  # the segment recorded for an invitation loaded from before the ledger


class Refused(Exception):
    """The ledger does not allow this step; the message is the reason."""


def handle(value):
    name = (value or "").strip().lstrip("@").lower()
    if not name or any(c.isspace() for c in name):
        raise Refused("perfil_invalido")
    return name


def ledger(path):
    db = sqlite3.connect(path, isolation_level=None, timeout=20)
    db.row_factory = sqlite3.Row
    db.execute("""CREATE TABLE IF NOT EXISTS invitations (
        profile TEXT PRIMARY KEY,
        status TEXT NOT NULL CHECK (status IN ('reserved','sent','uncertain','refused','optout')),
        day TEXT, operator TEXT NOT NULL, segment TEXT NOT NULL, updated TEXT NOT NULL)""")
    db.execute("""CREATE TABLE IF NOT EXISTS history (
        id INTEGER PRIMARY KEY, profile TEXT NOT NULL, step TEXT NOT NULL,
        status TEXT NOT NULL, operator TEXT NOT NULL, at TEXT NOT NULL)""")
    db.execute("""CREATE TABLE IF NOT EXISTS details (
        profile TEXT PRIMARY KEY,
        country TEXT CHECK (country IS NULL OR (length(country) = 2 AND country = upper(country))),
        city TEXT, kind TEXT, source TEXT, template TEXT, thread TEXT,
        crm_id INTEGER, account_id INTEGER, account_day TEXT, updated TEXT NOT NULL)""")
    return db


def entries(db):
    return {r["profile"]: (r["status"], r["day"], r["operator"])
            for r in db.execute("SELECT profile,status,day,operator FROM invitations")}


def _write(db, profile, step, status, day, operator, segment, at):
    stamp = at.astimezone(timezone.utc).isoformat(timespec="seconds")
    if status == "new":
        db.execute("DELETE FROM invitations WHERE profile=?", (profile,))
    else:
        db.execute("""INSERT INTO invitations(profile,status,day,operator,segment,updated)
                      VALUES(?,?,?,?,?,?) ON CONFLICT(profile) DO UPDATE SET
                      status=excluded.status, day=excluded.day, operator=excluded.operator,
                      segment=excluded.segment, updated=excluded.updated""",
                   (profile, status, day, operator, segment, stamp))
    db.execute("INSERT INTO history(profile,step,status,operator,at) VALUES(?,?,?,?,?)",
               (profile, step, status, operator, stamp))


def _transaction(db, work):
    db.execute("BEGIN IMMEDIATE")
    try:
        result = work()
    except BaseException:
        db.execute("ROLLBACK")
        raise
    db.execute("COMMIT")
    return result


def reserve(db, profile, operator, segment, at, limit=offer.DAILY_LIMIT):
    """Take a place for one invitation, or raise Refused with the reason."""
    profile = handle(profile)
    if segment not in offer.SEGMENTS:
        raise Refused("segmento_desconocido")
    if offer.closed(segment, at):
        raise Refused("convocatoria_cerrada")
    day = offer.local_day(at)

    def work():
        reason = offer.decide(entries(db), profile, day, offer.in_hours(at), limit)
        if reason != "ok":
            raise Refused(reason)
        _write(db, profile, "reserve", "reserved", day, operator, segment, at)
    _transaction(db, work)


def _move(db, profile, step, allowed, target, at, keep_day=True):
    profile = handle(profile)

    def work():
        row = db.execute("SELECT * FROM invitations WHERE profile=?", (profile,)).fetchone()
        if not row or row["status"] not in allowed:
            raise Refused("paso_no_permitido")
        _write(db, profile, step, target, row["day"] if keep_day else None,
               row["operator"], row["segment"], at)
    _transaction(db, work)


def confirm(db, profile, at):
    """The invitation is visible in the thread."""
    _move(db, profile, "confirm", ("reserved",), "sent", at)


def refuse(db, profile, at):
    """Instagram showed at once that the account does not accept the message."""
    _move(db, profile, "refuse", ("reserved",), "refused", at, keep_day=False)


def lose(db, profile, at):
    """The outcome of the attempt is unknown."""
    _move(db, profile, "lose", ("reserved",), "uncertain", at)


def reconcile(db, profile, seen, at):
    """Record what the thread shows for an attempt with an unknown outcome."""
    if seen not in OUTCOMES:
        raise Refused("resultado_desconocido")
    profile = handle(profile)
    today = offer.local_day(at)

    def work():
        row = db.execute("SELECT * FROM invitations WHERE profile=?", (profile,)).fetchone()
        # A reservation left from an earlier day has an unknown outcome too.
        stale = row and row["status"] == "reserved" and row["day"] != today
        if not row or not (row["status"] == "uncertain" or stale):
            raise Refused("paso_no_permitido")
        _write(db, profile, "reconcile:" + seen, OUTCOMES[seen],
               row["day"] if seen == "visible" else None, row["operator"], row["segment"], at)
    _transaction(db, work)


def exclude(db, profile, how, at):
    """The person declined, or Instagram reported the refusal later."""
    if how not in ("optout", "refused"):
        raise Refused("resultado_desconocido")
    _move(db, profile, "exclude", ("sent",), how, at)


def load(db, rows, operator, at):
    """Record invitations sent before the ledger existed.

    Each row is (profile, status, day): status is sent, optout or refused; day is the
    Quito date of the invitation when known, so that day's count stays right, or None.
    A profile the ledger already holds is never changed, except that a loaded profile
    without a date receives the date once it is known.
    """
    added = kept = dated = 0

    def work():
        nonlocal added, kept, dated
        known = {r["profile"]: r for r in db.execute("SELECT * FROM invitations")}
        seen = set()
        for profile, status, day in rows:
            profile = handle(profile)
            if status not in ("sent", "optout", "refused"):
                raise Refused("resultado_desconocido")
            # The canonical form is what the daily count compares.
            day = datetime.strptime(day, "%Y-%m-%d").date().isoformat() if day else None
            row = known.get(profile)
            if row and day and not row["day"] and row["segment"] == PAST and profile not in seen:
                _write(db, profile, "load:day", row["status"], day, row["operator"], PAST, at)
                dated += 1
            elif row or profile in seen:
                kept += 1
            else:
                _write(db, profile, "load", status, day, operator, PAST, at)
                added += 1
            seen.add(profile)
    _transaction(db, work)
    return {"cargados": added, "ya_registrados": kept, "fechados": dated}


def past_row(line):
    """profile[,status[,day]] as a row for load."""
    profile, status, day = ([part.strip() for part in line.split(",")] + ["", ""])[:3]
    return profile, status or "sent", day or None


def crm_rows(at):
    """Every campaign contact of the CRM as an invitation already sent; closed ones as opted out.

    A contact created today counts toward today's limit. The CRM does not record the day of
    the invitation of an older contact: supply today's other invitations with their date.
    """
    import tu_escena_followup as followup
    rows = followup.sql("""SELECT json_build_array(lower(ltrim(trim(instagram),'@')),coalesce(notes,''),
                             to_char((created_at AT TIME ZONE 'UTC') AT TIME ZONE 'America/Guayaquil','YYYY-MM-DD'))
                           FROM party WHERE instagram IS NOT NULL AND trim(instagram) <> ''
                           AND notes ~* 'tu[ _]+escena[, _]+conectada';""")
    today, found = offer.local_day(at), {}
    for line in rows.splitlines():
        name, notes, created = json.loads(line)
        if name and not any(c.isspace() for c in name):
            closed = followup.blocked(notes) or found.get(name, ("",))[0] == "optout"
            found[name] = ("optout" if closed else "sent", today if created == today else None)
    return [(name, status, day) for name, (status, day) in sorted(found.items())]


def _detail(field, value):
    """The canonical form of one detail, None to clear it, or Refused."""
    value = None if value is None else str(value).strip()
    if not value:
        return None
    if field == "country":
        if len(value) != 2 or not value.isalpha():
            raise Refused("pais_invalido")
        return value.upper()
    if field == "city":
        return " ".join(value.split())
    choices = {"kind": KINDS, "source": SOURCES, "template": TEMPLATES}.get(field)
    if choices:
        if value.lower() not in choices:
            raise Refused(field + "_desconocido")
        return value.lower()
    if field == "thread":
        if not value.isdigit():
            raise Refused("hilo_invalido")
        return value
    if field in ("crm_id", "account_id"):
        if not value.isdigit():
            raise Refused(field + "_invalido")
        return int(value)
    if field == "account_day":
        return datetime.strptime(value, "%Y-%m-%d").date().isoformat()
    raise Refused("campo_desconocido")


def describe(db, rows, operator, at, fill=False):
    """Record what is known about profiles: rows of (profile, {field: value}).

    A field left out stays as it is; an empty value clears it. With fill, only empty
    fields are written, so a backfill never replaces what an operator recorded.
    """
    stamp = at.astimezone(timezone.utc).isoformat(timespec="seconds")
    changed = 0

    def work():
        nonlocal changed
        for profile, given in rows:
            profile = handle(profile)
            unknown = set(given) - set(DETAILS)
            if unknown:
                raise Refused("campo_desconocido")
            values = {field: _detail(field, value) for field, value in given.items()}
            row = db.execute("SELECT * FROM details WHERE profile=?", (profile,)).fetchone()
            if fill and row:
                values = {f: v for f, v in values.items() if row[f] is None and v is not None}
            if not values:
                continue
            fields = sorted(values)
            db.execute("INSERT OR IGNORE INTO details(profile,updated) VALUES(?,?)", (profile, stamp))
            db.execute("UPDATE details SET %s, updated=? WHERE profile=?"
                       % ", ".join(f + "=?" for f in fields),
                       [values[f] for f in fields] + [stamp, profile])
            state = db.execute("SELECT status FROM invitations WHERE profile=?", (profile,)).fetchone()
            db.execute("INSERT INTO history(profile,step,status,operator,at) VALUES(?,?,?,?,?)",
                       (profile, "describe:" + ",".join(fields),
                        state["status"] if state else "sin_invitacion", operator, stamp))
            changed += 1
    _transaction(db, work)
    return {"actualizados": changed}


def report(db):
    """Invitations sent and accounts traced, by country, city, kind, source and template.

    An invitation that arrived stays in the sent total when the person declines afterwards
    or Instagram reports the refusal later. Only a refusal with no delivery on record,
    the kind Instagram shows at once, was never sent.
    """
    rows = db.execute("""SELECT i.status, d.*, EXISTS (SELECT 1 FROM history h
                         WHERE h.profile = i.profile AND h.status = 'sent') AS delivered
                         FROM invitations i LEFT JOIN details d
                         ON d.profile = i.profile WHERE i.status IN ('sent','refused','optout')""")
    out = {}
    for r in rows:
        for field in ("country", "city", "kind", "source", "template"):
            key = r[field] or "?"
            if field == "city" and r["country"]:
                key = "%s, %s" % (key, r["country"])
            cell = out.setdefault(field, {}).setdefault(key, {"enviadas": 0, "rechazos": 0, "cuentas": 0})
            if r["status"] != "refused" or r["delivered"]:
                cell["enviadas"] += 1
            if r["status"] != "sent":
                cell["rechazos"] += 1
            if r["account_id"] is not None:
                cell["cuentas"] += 1
    return {field: dict(sorted(cells.items(), key=lambda kv: -kv[1]["enviadas"]))
            for field, cells in out.items()}


def summary(db, at):
    day = offer.local_day(at)
    used = sum(1 for _, reached, _ in entries(db).values() if reached == day)
    pending = sorted(p for p, (status, reached, _) in entries(db).items()
                     if status == "uncertain" or status == "reserved" and reached != day)
    countries = {}
    for (country,) in db.execute("""SELECT coalesce(d.country,'?') FROM invitations i
                                   LEFT JOIN details d ON d.profile = i.profile WHERE i.day = ?""", (day,)):
        countries[country] = countries.get(country, 0) + 1
    return {"dia": day, "usados": used, "limite": offer.DAILY_LIMIT,
            "en_horario": offer.in_hours(at), "por_conciliar": pending,
            "por_pais": dict(sorted(countries.items()))}


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ledger", default=os.environ.get("TU_ESCENA_OUTREACH_LEDGER",
                                                           "/var/lib/tdf-tu-escena/outreach.sqlite3"))
    parser.add_argument("--operator", default=os.environ.get("TU_ESCENA_OPERATOR", ""))
    sub = parser.add_subparsers(dest="step", required=True)
    sub.add_parser("status")
    check = sub.add_parser("check", help="revisar un borrador sin reservar")
    check.add_argument("segment")
    check.add_argument("text_file")
    start = sub.add_parser("reserve")
    start.add_argument("profile")
    start.add_argument("segment")
    for name in ("confirm", "refuse", "lose"):
        sub.add_parser(name).add_argument("profile")
    seen = sub.add_parser("reconcile")
    seen.add_argument("profile")
    seen.add_argument("seen", choices=sorted(OUTCOMES))
    out = sub.add_parser("exclude")
    out.add_argument("profile")
    out.add_argument("how", choices=("optout", "refused"))
    past = sub.add_parser("load", help="cargar invitaciones anteriores: perfil[,estado[,fecha]] por línea")
    past.add_argument("--crm", action="store_true", help="tomar los contactos de campaña del CRM")
    known = sub.add_parser("describe", help="datos del perfil; un campo vacío lo borra")
    known.add_argument("profile", nargs="?", help="sin perfil: un objeto JSON por línea con «profile»")
    for field in DETAILS:
        known.add_argument("--" + field.replace("_", "-"), dest=field)
    known.add_argument("--fill", action="store_true", help="escribir solo los campos vacíos")
    sub.add_parser("report", help="enviadas, rechazos y cuentas por país, ciudad, tipo, fuente y plantilla")
    args = parser.parse_args(argv)
    at = datetime.now(timezone.utc)
    if args.step == "check":
        found = offer.violations(args.segment, Path(args.text_file).read_text(encoding="utf-8"), at)
        print(json.dumps({"permitido": not found, "motivos": found}, ensure_ascii=False))
        return 1 if found else 0
    Path(args.ledger).parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    db = ledger(args.ledger)
    if args.step == "report":
        try:
            print(json.dumps(report(db), ensure_ascii=False, indent=1))
        finally:
            db.close()
        return 0
    try:
        if args.step == "status":
            pass
        elif not args.operator:
            raise Refused("falta_operador")
        elif args.step == "load":
            rows = crm_rows(at) if args.crm else [past_row(line) for line in sys.stdin if line.strip()]
            print(json.dumps(load(db, rows, args.operator, at)))
        elif args.step == "describe":
            if args.profile:
                rows = [(args.profile, {f: getattr(args, f) for f in DETAILS
                                        if getattr(args, f) is not None})]
            else:
                rows = []
                for line in sys.stdin:
                    if line.strip():
                        item = json.loads(line)
                        rows.append((item.pop("profile", ""), item))
            print(json.dumps(describe(db, rows, args.operator, at, fill=args.fill)))
        elif args.step == "reserve":
            reserve(db, args.profile, args.operator, args.segment, at)
        elif args.step == "reconcile":
            reconcile(db, args.profile, args.seen, at)
        elif args.step == "exclude":
            exclude(db, args.profile, args.how, at)
        else:
            {"confirm": confirm, "refuse": refuse, "lose": lose}[args.step](db, args.profile, at)
    except Refused as reason:
        print(json.dumps({"permitido": False, "motivo": str(reason), **summary(db, at)},
                         ensure_ascii=False))
        return 1
    print(json.dumps({"permitido": True, **summary(db, at)}, ensure_ascii=False))
    return 0


if __name__ == "__main__":
    sys.exit(main())
