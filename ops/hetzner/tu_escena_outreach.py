"""The ledger every operator consults before sending a Tu Escena Conectada invitation.

Model: formal/campaign/OutreachAdmission.tla. The decision and the write are one
SQLite transaction, so two operators cannot both take the last place of a day or
the same profile. The ledger records what operators report; it sends nothing.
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


def summary(db, at):
    day = offer.local_day(at)
    used = sum(1 for _, reached, _ in entries(db).values() if reached == day)
    pending = sorted(p for p, (status, reached, _) in entries(db).items()
                     if status == "uncertain" or status == "reserved" and reached != day)
    return {"dia": day, "usados": used, "limite": offer.DAILY_LIMIT,
            "en_horario": offer.in_hours(at), "por_conciliar": pending}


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
    args = parser.parse_args(argv)
    at = datetime.now(timezone.utc)
    if args.step == "check":
        found = offer.violations(args.segment, Path(args.text_file).read_text(encoding="utf-8"))
        print(json.dumps({"permitido": not found, "motivos": found}, ensure_ascii=False))
        return 1 if found else 0
    Path(args.ledger).parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    db = ledger(args.ledger)
    try:
        if args.step == "status":
            pass
        elif not args.operator:
            raise Refused("falta_operador")
        elif args.step == "load":
            rows = crm_rows(at) if args.crm else [past_row(line) for line in sys.stdin if line.strip()]
            print(json.dumps(load(db, rows, args.operator, at)))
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
