"""Bounded check of the follow-up service against the rules of FollowUp.tla.

Drives the real code (ops/hetzner/tu_escena_followup.py, its SQLite ledger and
its CRM notes) through every sequence of the model's environment actions inside
the model's bounds: one invited person, two messages, three clock steps. This
script plays the person, the team, the clock, the provider and a crash. At each
message the provider actually receives it checks the eight rules the model
names. With each guard of the service broken on purpose, the matching rule must
fail. Bounded evidence, not a proof; the provider and the CRM are stand-ins.
"""
import itertools
import json
import re
import sys
from collections import deque
from datetime import datetime, timedelta, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "ops" / "hetzner"))
import tu_escena_followup as tec  # noqa: E402

MAX_MESSAGES, MAX_CLOCK, STEP = 2, 3, timedelta(hours=12)
START = datetime(2026, 12, 5, 16, tzinfo=timezone.utc)
ACCOUNT, PEER, PARTY, NAME = "100", "200", 42, "banda"
BODIES = {"question": "¿Cómo me registro?", "commercial": "¿Cuánto cuesta el plan?",
          "thanks": "gracias", "stop": "No me escriban más"}
ROW = {"id": "th", "participants": {"data": [{"id": ACCOUNT, "username": tec.ACCOUNT},
                                             {"id": PEER, "username": NAME}]}}
FIRST = (0, True, (), (), "Tu Escena Conectada", frozenset())
# clock, open, thread, ledger rows, CRM notes, broken rules


class Killed(BaseException):
    """The service process stops here."""


class World:
    def __init__(self, state, db):
        self.clock, self.open, thread, rows, self.notes, broke = state
        self.thread, self.broke, self.seq = list(thread), set(broke), len(thread)
        self.db = db
        with db:
            db.execute("DELETE FROM events")
            db.executemany("INSERT INTO events VALUES(?,?,?,?,?,?,?,?,?,?)", rows)
        self.mode, self.reached = None, False

    def state(self):
        rows = tuple(tuple(r) for r in self.db.execute("SELECT * FROM events ORDER BY key"))
        return (self.clock, self.open, tuple(self.thread), rows, self.notes, frozenset(self.broke))

    def now(self):
        return START + self.clock * STEP + timedelta(seconds=self.seq)

    def add(self, who, body, visible=True, kind=None):
        self.seq += 1
        self.thread.append((self.seq, self.clock, who, body, visible, kind))

    # The provider, as the service sees it.
    account = ACCOUNT

    def verify_account(self):
        pass

    def conversations(self, since):
        return [ROW]

    def messages(self, cid):
        return [{"id": "m%d" % seq, "from": {"id": PEER if who == "person" else ACCOUNT},
                 "to": {"data": [{"id": ACCOUNT if who == "person" else PEER}]},
                 "created_time": (START + at * STEP + timedelta(seconds=seq)).isoformat(),
                 "message": body}
                for seq, at, who, body, visible, _ in reversed(self.thread) if visible]

    def send(self, peer, text):
        before, visible, after = self.mode
        self.reached = True
        if before:
            raise before
        self.judge()
        self.add("service", text, visible)
        if after:
            raise after
        return "receipt"

    def judge(self):
        inbound = [m for m in self.thread if m[2] == "person"]
        last = inbound[-1]
        later = [m for m in self.thread if m[0] > last[0]]
        if any(m[5] == "stop" for m in inbound):
            self.broke.add("stop")
        if self.clock - last[1] >= 2:
            self.broke.add("late")
        if not any(m[2] == "invitation" for m in self.thread):
            self.broke.add("invitation")
        if not self.open:
            self.broke.add("hours")
        if any(m[2] == "team" for m in later):
            self.broke.add("team")
        if any(m[2] == "service" for m in later):
            self.broke.add("twice")
        if self.db.execute("SELECT count(*) FROM events WHERE status IN ('sending','uncertain')").fetchone()[0] > 1:
            self.broke.add("uncertain")
        shown = max((m[0] for m in self.thread if m[2] != "person" and m[4]), default=0)
        burst = {m[5] for m in inbound if m[0] > shown}
        if not ("question" in burst and burst <= {"question", "thanks"}):
            self.broke.add("kind")

    # The CRM, as the service sees it.
    def contacts(self):
        return {NAME: (PARTY, self.notes)}

    def sql(self, statement, **values):
        if values["tag"] not in self.notes:
            self.notes += "\n\n" + values["note"]
        return str(PARTY)

    def run(self, mode):
        self.mode = mode
        tec.now, tec.contacts, tec.sql = self.now, self.contacts, self.sql
        hours = tec.in_hours
        tec.in_hours = lambda at, hours=hours: hours(START.replace(hour=16 if self.open else 4))
        try:
            if tec.in_hours(self.now()):  # main() ends a run that starts outside the hours
                tec.run(self, self.db, False)
        except (Killed, RuntimeError, tec.ProviderError):
            pass
        finally:
            tec.in_hours = hours


def moves(state):
    clock, is_open, thread = state[0], state[1], state[2]
    people = sum(1 for m in thread if m[2] == "person")
    if clock < MAX_CLOCK:
        yield lambda w: setattr(w, "clock", w.clock + 1)
    yield lambda w: setattr(w, "open", not w.open)
    if not any(m[2] == "invitation" for m in thread):
        yield lambda w: w.add("invitation", tec.SIGNUP)
    if people < MAX_MESSAGES:
        for kind, body in BODIES.items():
            yield lambda w, kind=kind, body=body: w.add("person", body, True, kind)
    if thread and thread[-1][2] == "person":
        yield lambda w: w.add("team", "Con gusto te ayudamos.")
    if any(not m[4] for m in thread):
        yield lambda w: setattr(w, "thread", [m[:4] + (True, m[5]) for m in w.thread])
    yield lambda w: w.run((None, True, None))


# How a run that reaches the provider can end otherwise: failure or crash before
# or after the post, and an answer the provider lists late.
ENDINGS = [(before, visible, after)
           for before, visible, after in itertools.product((None, Killed(), tec.ProviderError("x")),
                                                           (True, False), (None, Killed(), RuntimeError("x")))
           if not (before and (after or not visible)) and (before, visible, after) != (None, True, None)]


def explore(stop_at=None):
    db = tec.ledger(":memory:")
    seen, queue, broke = {FIRST}, deque([FIRST]), set()
    while queue:
        state = queue.popleft()
        steps = deque(moves(state))
        while steps:
            world = World(state, db)
            steps.popleft()(world)
            if world.reached and world.mode == (None, True, None):
                steps.extend(lambda w, mode=mode: w.run(mode) for mode in ENDINGS)
            after = world.state()
            broke |= after[5]
            if stop_at and stop_at in broke:
                return len(seen), broke
            if after not in seen:
                seen.add(after)
                queue.append(after)
    return len(seen), broke


class Rewrite:
    """A ledger connection whose statements pass through a substitution."""

    def __init__(self, db, old, new):
        self.db, self.old, self.new = db, old, new

    def execute(self, statement, *args):
        return self.db.execute(statement.replace(self.old, self.new), *args)

    def __getattr__(self, name):
        return getattr(self.db, name)

    def __enter__(self):
        return self.db.__enter__()

    def __exit__(self, *args):
        return self.db.__exit__(*args)


def mutants():
    never, real_incoming, real_ledger, real_blocked = re.compile(r"(?!)"), tec.incoming, tec.ledger, tec.blocked
    counter = itertools.count()
    return {
        "late": {"EXPIRY": timedelta(days=99)},
        "invitation": {"campaign_link": lambda text: "artista"},
        "stop": {"STOP": never, "blocked": lambda notes: False},
        "team": {"incoming": lambda messages, account, peer, at: real_incoming(
            [m for m in messages if m["from"]["id"] != account or tec.campaign_link(m["message"])
             or messages.index(m) > next((i for i, x in enumerate(messages) if x["from"]["id"] == peer), 0)],
            account, peer, at)},
        "twice": {"event_key": lambda account, participant, mid: "k%d" % next(counter),
                  "ledger": lambda path: Rewrite(real_ledger(path), "IN ('closed','uncertain')", "IN ('closed')"),
                  "blocked": lambda notes: real_blocked(re.sub(r"TEC-IG:uncertain", "TEC-IG:x", notes))},
        "uncertain": {"ledger": lambda path: Rewrite(real_ledger(path), "IN ('closed','uncertain')", "IN ('closed')"),
                      "blocked": lambda notes: real_blocked(re.sub(r"TEC-IG:uncertain", "TEC-IG:x", notes))},
        "hours": {"in_hours": lambda at: True},
        "kind": {"REGISTER": re.compile(r".*")},
    }


def main():
    states, broke = explore()
    report = {"states": states, "rulesBroken": sorted(broke), "mutants": {}}
    for rule, patch in mutants().items():
        saved = {name: getattr(tec, name) for name in patch}
        for name, value in patch.items():
            setattr(tec, name, value)
        try:
            _, found = explore(rule)
        finally:
            for name, value in saved.items():
                setattr(tec, name, value)
        report["mutants"][rule] = "detected" if rule in found else "NOT DETECTED"
    ok = not broke and all(v == "detected" for v in report["mutants"].values())
    report["result"] = "PASS" if ok else "FAIL"
    report["scope"] = ("Every sequence of the environment actions of FollowUp.tla within its bounds, "
                       "run against the service code with a stand-in provider and CRM.")
    print(json.dumps(report, indent=2))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
