"""Bounded correspondence between the invitation ledger and OutreachAdmission.tla.

Reads the state graph TLC dumped for OutreachAdmission.cfg, drives the real
ledger code (ops/hetzner/tu_escena_outreach.py on SQLite) through every action
of the model from every reachable state, and requires the two graphs to have
the same states and the same transitions. Instagram and the clock are played by
this script exactly as the model plays them. With --mutant the ledger rule is
broken on purpose and the graphs must differ.

Bounded evidence: three profiles, two operators, two days, a limit of two.
"""
import argparse
import json
import re
import sys
from collections import deque
from datetime import datetime, timedelta
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "ops" / "hetzner"))
import tu_escena_offer as offer  # noqa: E402
import tu_escena_outreach as outreach  # noqa: E402

PROFILES, OPERATORS, MAX_DAY, LIMIT = ("p1", "p2", "p3"), ("o1", "o2"), 1, 2
NODE = re.compile(r'^(-?\d+) \[label="(.*?)"(?:,style = filled)?\];?$')
EDGE = re.compile(r"^(-?\d+) -> (-?\d+) ")
PAIR = re.compile(r'(\w+) :> (\\"\w+\\"|-?\w+)')


def value(text):
    text = text.strip()
    if text.startswith("("):
        return tuple(sorted((k, value(v)) for k, v in PAIR.findall(text)))
    if text in ("TRUE", "FALSE"):
        return text == "TRUE"
    if re.fullmatch(r"-?\d+", text):
        return int(text)
    return text.replace('\\"', "")


def model_graph(path):
    nodes, edges = {}, set()
    for line in Path(path).read_text().splitlines():
        found = NODE.match(line)
        if found:
            fields = dict(part.split(" = ", 1) for part in found.group(2).replace("/\\\\ ", "").split("\\n"))
            nodes[found.group(1)] = tuple(sorted((k, value(v)) for k, v in fields.items()))
            continue
        found = EDGE.match(line)
        if found:
            edges.add(found.groups())
    return set(nodes.values()), {(nodes[a], nodes[b]) for a, b in edges if nodes[a] != nodes[b]}


def clock(day, is_open):
    base = datetime(2026, 1, 5, tzinfo=offer.QUITO) + timedelta(days=day)
    return base.replace(hour=12 if is_open else 23, minute=30)


DAYS = {offer.local_day(clock(d, True)): d for d in range(MAX_DAY + 1)}


def freeze(state):
    return tuple(sorted((k, tuple(sorted(v.items())) if isinstance(v, dict) else v)
                        for k, v in state.items()))


def thaw(frozen):
    return {k: dict(v) if isinstance(v, tuple) else v for k, v in frozen}


def load(db, state):
    db.execute("DELETE FROM invitations")
    for p in PROFILES:
        if state["status"][p] != "new":
            day = state["dayOf"][p]
            db.execute("INSERT INTO invitations VALUES(?,?,?,?,?,?)",
                       (p, state["status"][p], None if day < 0 else offer.local_day(clock(day, True)),
                        state["by"][p], "artista", ""))


def read(db, state):
    rows = outreach.entries(db)
    for p in PROFILES:
        status, day, operator = rows.get(p, ("new", None, "none"))
        state["status"][p], state["by"][p] = status, operator
        state["dayOf"][p] = -1 if day is None else DAYS[day]
        if status in ("refused", "optout"):
            state["excluded"][p] = True


def land(state, p):
    state["delivered"][p] = min(2, state["delivered"][p] + 1)
    if state["landedOn"][p] == -1:
        state["landedOn"][p] = state["day"]
    state["excludedHit"] = state["excludedHit"] or state["excluded"][p]


def successors(db, frozen):
    """Every state one action of the environment or of an operator leads to."""
    start = thaw(frozen)
    at = clock(start["day"], start["open"])
    idle = all(s != "reserved" for s in start["status"].values())
    if idle and start["open"]:
        yield freeze({**thaw(frozen), "open": False})
    if idle and not start["open"] and start["day"] < MAX_DAY:
        yield freeze({**thaw(frozen), "open": True, "day": start["day"] + 1})

    def attempt(step, after=()):
        load(db, start)
        try:
            step()
        except outreach.Refused:
            return
        for ghost in after or (lambda s: None,):
            state = thaw(frozen)
            ghost(state)
            read(db, state)
            yield freeze(state)

    for p in PROFILES:
        for o in OPERATORS:
            yield from attempt(lambda: outreach.reserve(db, p, o, "artista", at, LIMIT),
                               (lambda s: s.update(offHours=s["offHours"] or not s["open"]),))
        yield from attempt(lambda: outreach.confirm(db, p, at), (lambda s: land(s, p),))
        yield from attempt(lambda: outreach.refuse(db, p, at))
        yield from attempt(lambda: outreach.lose(db, p, at),
                           (lambda s: (land(s, p), s["limbo"].update({p: "landed"})),
                            lambda s: s["limbo"].update({p: "lost"})))
        truth = {"landed": ("visible",), "lost": ("failed", "absent")}.get(
            start["limbo"][p], tuple(outreach.OUTCOMES))
        for seen in truth:
            yield from attempt(lambda: outreach.reconcile(db, p, seen, at),
                               (lambda s: s["limbo"].update({p: "none"}),))
        for how in ("optout", "refused"):
            yield from attempt(lambda: outreach.exclude(db, p, how, at))


def ledger_graph(known_edges=None):
    db = outreach.ledger(":memory:")
    every = lambda v: {p: v for p in PROFILES}  # noqa: E731
    first = freeze({"day": 0, "open": True, "status": every("new"), "dayOf": every(-1),
                    "by": every("none"), "limbo": every("none"), "delivered": every(0),
                    "landedOn": every(-1), "excluded": every(False), "excludedHit": False,
                    "offHours": False, "pending": {o: "none" for o in OPERATORS}})
    seen, edges, queue = {first}, set(), deque([first])
    while queue:
        state = queue.popleft()
        for after in successors(db, state):
            if after == state:
                continue
            edges.add((state, after))
            if known_edges is not None and (state, after) not in known_edges:
                return seen | {after}, edges
            if after not in seen:
                seen.add(after)
                queue.append(after)
    return seen, edges


MUTANTS = {
    "no_quota": lambda decide: lambda e, p, d, h, limit=0: decide(e, p, d, h, 10 ** 6),
    "ignore_hours": lambda decide: lambda e, p, d, h, limit=0: decide(e, p, d, True, limit),
    "retry_uncertain": lambda decide: lambda e, p, d, h, limit=0: decide(
        {k: v for k, v in e.items() if k != p or v[0] != "uncertain"}, p, d, h, limit),
    "ignore_exclusion": lambda decide: lambda e, p, d, h, limit=0: decide(
        {k: v for k, v in e.items() if k != p or v[0] not in ("refused", "optout")}, p, d, h, limit),
    "repeat_invitation": lambda decide: lambda e, p, d, h, limit=0: decide(
        {k: v for k, v in e.items() if k != p or v[0] != "sent"}, p, d, h, limit),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--dot", required=True, help="TLC -dump dot output for OutreachAdmission.cfg")
    args = parser.parse_args()
    states, edges = model_graph(args.dot)
    seen, walked = ledger_graph()
    report = {"model": {"states": len(states), "transitions": len(edges)},
              "ledger": {"states": len(seen), "transitions": len(walked)},
              "statesOnlyInModel": len(states - seen), "statesOnlyInLedger": len(seen - states),
              "transitionsOnlyInModel": len(edges - walked),
              "transitionsOnlyInLedger": len(walked - edges), "mutants": {}}
    same = states == seen and edges == walked
    decide = offer.decide
    for name, broken in MUTANTS.items():
        offer.decide = broken(decide)
        try:
            _, mutant_edges = ledger_graph(edges)
        finally:
            offer.decide = decide
        report["mutants"][name] = "detected" if mutant_edges - edges else "NOT DETECTED"
    report["result"] = "PASS" if same and all(v == "detected" for v in report["mutants"].values()) else "FAIL"
    report["scope"] = ("Equal reachable states and transitions under the bounds of OutreachAdmission.cfg; "
                       "Instagram, the clock and operator honesty are played by the checker.")
    print(json.dumps(report, indent=2))
    return 0 if report["result"] == "PASS" else 1


if __name__ == "__main__":
    sys.exit(main())
