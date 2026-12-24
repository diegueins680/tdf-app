"""Finite specification of one sponsorship. No database or application imports."""
from itertools import product
from collections import deque
from typing import NamedTuple

class State(NamedTuple):
    signed: bool
    credits: tuple

class Action(NamedTuple):
    finance: bool
    verb: str
    reference: str
    amount: int

LIMIT = 2
INITIAL = State(False, ())
ACTIONS = [Action(role, 'sign', '', 0) for role in (False, True)] + [
    Action(role, 'credit', ref, amount)
    for role, ref, amount in product((False, True), ('A', 'B'), (1, 2))]

def step(state, action):
    if not action.finance:
        return None
    if action.verb == 'sign':
        return State(True, state.credits)
    if not state.signed:
        return None
    ledger = dict(state.credits)
    if action.reference in ledger:
        return state if ledger[action.reference] == action.amount else None
    if sum(ledger.values()) + action.amount > LIMIT:
        return None
    ledger[action.reference] = action.amount
    return State(True, tuple(sorted(ledger.items())))

def graph():
    traces = {INITIAL: ()}
    queue = deque([INITIAL])
    while queue:
        prior = queue.popleft()
        for action in ACTIONS:
            after = step(prior, action)
            if after is None:
                continue
            assert sum(dict(after.credits).values()) <= LIMIT
            assert not after.credits or after.signed
            if after not in traces:
                traces[after] = traces[prior] + (action,)
                queue.append(after)
    return traces

if __name__ == '__main__':
    states = graph()
    edges = [(s, a, step(s, a)) for s in states for a in ACTIONS]
    assert any(t is None for _, _, t in edges)
    assert any(s == t and a.verb == 'credit' for s, a, t in edges)
    print(f'{len(states)} reachable states, {len(edges)} transitions; '
          f'{sum(t is None for _, _, t in edges)} rejected.')
