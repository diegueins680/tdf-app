"""Bounded check of the paid-plan code against the rules of PlanGrant.tla.

Drives the real code (services/campaign-platform: plans.py and the quota in
domain.py, on SQLite) through every sequence of the model's actions inside the
model's bounds: a buyer and an administrator, two requests, three periods. At
each decision and each stored file it checks the rules the model names. Then it
removes one guard at a time from the source and requires the matching rule to
fail. Bounded evidence, not a proof; the bank transfer itself is not modelled.
"""
import collections
import json
import shutil
import sys
import tempfile
import types
from pathlib import Path

SERVICE = Path(__file__).resolve().parents[2] / "services" / "campaign-platform"
sys.path.insert(0, str(SERVICE))
BUYER = {"id": 1, "name": "Banda", "admin": False}
ADMIN = {"id": 2, "name": "Admin", "admin": True}
PEOPLE = (BUYER, ADMIN)
SALE = {"PLAN_PAYMENT_INSTRUCTIONS": "Banco, cuenta, titular"}
MAX_REQUESTS, MAX_CLOCK, START = 2, 3, 1_800_000_000.0
FILES = (5_000_000_000, 20_000_000_000)  # the free allowance, then what only a paid plan holds
DISK = collections.namedtuple("disk", "total used free")(10 ** 13, 0, 10 ** 13)

MUTANTS = {
    "admin": ("plans.py", " if not actor.get('admin'):raise Denied('Solicitud no encontrada.',404)\n approve=",
              " approve="),
    "self": ("plans.py", "if r['owner']==actor['id']:raise", "if False:raise"),
    "unpaid": ("plans.py", "if approve and r['state']!='payment_claimed':raise", "if False:raise"),
    "final": ("plans.py", "if r['state'] not in OPEN:raise Denied('La solicitud ya fue resuelta.',409)", "pass"),
    "expired": ("domain.py", "starts_at<=? AND ends_at>?',(owner,now,now)", "starts_at<=? AND ?>0',(owner,now,now)"),
}


def load(mutant=None):
    """The service modules, with one guard removed from the source when asked."""
    modules = {}
    for name in ("domain", "plans"):
        source = (SERVICE / (name + ".py")).read_text()
        if mutant and MUTANTS[mutant][0] == name + ".py":
            _, old, new = MUTANTS[mutant]
            if source.count(old) != 1:
                raise SystemExit("Mutation target not found exactly once: " + mutant)
            source = source.replace(old, new)
        module = types.ModuleType(name)
        module.__file__ = str(SERVICE / (name + ".py"))
        sys.modules[name] = module
        exec(compile(source, module.__file__, "exec"), module.__dict__)
        modules[name] = module
    return modules["domain"], modules["plans"]


class World:
    def __init__(self, domain, plans, folder):
        self.domain, self.plans, self.path = domain, plans, Path(folder) / "db.sqlite"
        self.clock = 0
        domain.time.time = plans.clock = lambda: START + self.clock * plans.PERIOD
        domain.shutil.disk_usage = lambda path: DISK
        self.store = domain.Store(self.path)
        for person in PEOPLE:
            self.store.user(person)
        self.campaign = {p["id"]: self.store.create(p, {"name": "N", "objective": "O"}) for p in PEOPLE}
        self.first = self.snapshot()

    def snapshot(self):
        with self.store.db() as d:
            d.execute("PRAGMA wal_checkpoint(TRUNCATE)")
        return self.path.read_bytes()

    def restore(self, data, clock):
        for suffix in ("-wal", "-shm"):
            Path(str(self.path) + suffix).unlink(missing_ok=True)
        self.path.write_bytes(data)
        self.clock = clock

    def view(self):
        with self.store.db() as d:
            requests = tuple((r["owner"], r["state"]) for r in d.execute(
                "SELECT owner,state FROM plan_requests ORDER BY requested_at,rowid"))
            ids = [r["id"] for r in d.execute("SELECT id FROM plan_requests ORDER BY requested_at,rowid")]
            grants = tuple(sorted((ids.index(r["request"]), round((r["starts_at"] - START) / self.plans.PERIOD),
                                   round((r["ends_at"] - START) / self.plans.PERIOD))
                                  for r in d.execute("SELECT * FROM plan_grants")))
            stored = tuple(d.execute("SELECT count(*) FROM assets WHERE owner=?", (p["id"],)).fetchone()[0]
                           for p in PEOPLE)
        return requests, ids, grants, stored

    def running(self, owner, requests, grants):
        return any(requests[i][0] == owner and start <= self.clock < end for i, start, end in grants)


def moves(world, requests, ids, grants, stored):
    """Each action of the model as (call on the real code, rules it would break if it succeeded)."""
    plans = world.plans
    if world.clock < MAX_CLOCK:
        yield (lambda: setattr(world, "clock", world.clock + 1)), set()
    for person in PEOPLE:
        if len(requests) < MAX_REQUESTS:
            yield (lambda p=person: plans.request(world.store, p, {"plan": "artist", "months": 1}, SALE)), set()
        owned = stored[PEOPLE.index(person)]
        if owned < len(FILES):
            wrong = set() if owned == 0 or world.running(person["id"], requests, grants) else {"expired"}
            yield (lambda p=person, n=owned: world.store.reserve_asset(p, world.campaign[p["id"]], "f", FILES[n])), wrong
    for index, (owner, state) in enumerate(requests):
        person = PEOPLE[owner - 1]
        yield (lambda p=person, i=index: plans.claim(world.store, p, ids[i], {"reference": "TRX 1"})), set()
        yield (lambda p=person, i=index: plans.cancel(world.store, p, ids[i])), set()
        for actor in PEOPLE:
            for approve in (True, False):
                wrong = {rule for rule, hit in (("admin", not actor["admin"]), ("self", actor["id"] == owner),
                                                ("unpaid", approve and state != "payment_claimed"),
                                                ("final", state not in plans.OPEN)) if hit}
                yield (lambda a=actor, i=index, ok=approve: plans.decide(
                    world.store, a, ids[i], {"approve": ok, "note": "motivo"})), wrong


def explore(mutant=None):
    domain, plans = load(mutant)
    folder = tempfile.mkdtemp(prefix="tdf-plan-conformance.")
    try:
        world = World(domain, plans, folder)
        start = (world.first, 0)
        seen, queue, broke = {(world.view()[0], world.view()[2], world.view()[3], 0)}, collections.deque([start]), set()
        while queue:
            data, clock = queue.popleft()
            world.restore(data, clock)
            requests, ids, grants, stored = world.view()
            for step, wrong in list(moves(world, requests, ids, grants, stored)):
                world.restore(data, clock)
                try:
                    step()
                except (domain.Denied, domain.sqlite3.IntegrityError):
                    continue
                broke |= wrong
                after, _, after_grants, after_stored = world.view()
                if any(after[i][1] != "approved" for i, _, _ in after_grants) or \
                        len({i for i, _, _ in after_grants}) != len(after_grants):
                    broke.add("final")
                if mutant in broke:
                    return len(seen), broke
                key = (after, after_grants, after_stored, world.clock)
                if key not in seen:
                    seen.add(key)
                    queue.append((world.snapshot(), world.clock))
        return len(seen), broke
    finally:
        shutil.rmtree(folder, ignore_errors=True)


def main():
    states, broke = explore()
    report = {"states": states, "rulesBroken": sorted(broke), "mutants": {}}
    for rule in MUTANTS:
        _, found = explore(rule)
        report["mutants"][rule] = "detected" if rule in found else "NOT DETECTED"
    load()
    ok = not broke and all(v == "detected" for v in report["mutants"].values())
    report["result"] = "PASS" if ok else "FAIL"
    report["scope"] = ("Every sequence of the actions of PlanGrant.tla within its bounds, run against "
                       "the plan and quota code; one source guard removed per mutant.")
    print(json.dumps(report, indent=2))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
