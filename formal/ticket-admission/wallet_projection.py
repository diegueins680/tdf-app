"""Bounded executable specification for purchase history and holder credentials."""
from collections import deque
from itertools import product

# Two orders (one containing two tickets), three parties, and up to two
# transfers per ticket. The initial buyers can coincide or differ.
PARTIES = range(3)
ORDER = (0, 0, 1)


def visible_rows(viewer, buyers, state, mode):
    purchases = {o for o, buyer in enumerate(buyers) if buyer == viewer}
    held = {i for i, (holder, revision) in enumerate(state) if holder == viewer}
    exposed_orders = purchases.copy()
    if mode == "purchase-only":
        held = {i for i in held if ORDER[i] in purchases}
    elif mode == "include-whole-order":
        exposed_orders.update(ORDER[i] for i in held)
        held = {i for i, order in enumerate(ORDER) if order in exposed_orders}
    return exposed_orders, {(i, state[i][1]) for i in held}


def violations(viewer, buyers, state, rows):
    purchases, credentials = rows
    failures = set()
    for order, buyer in enumerate(buyers):
        if (order in purchases) != (buyer == viewer):
            failures.add("purchase privacy or completeness")
    for i, (holder, version) in enumerate(state):
        if holder == viewer and (i, version) not in credentials:
            failures.add("missing current credential")
    if any(state[i] != (viewer, version) for i, version in credentials):
        failures.add("credential outside current holding")
    return failures


def reachable(buyers):
    initial = tuple((buyers[o], 0) for o in ORDER)
    queue = deque([initial])
    seen = {initial}
    while queue:
        state = queue.popleft()
        yield state
        for i, (holder, version) in enumerate(state):
            if version == 2:
                continue
            for recipient in PARTIES:
                if recipient == holder:
                    continue
                successor = state[:i] + ((recipient, version + 1),) + state[i + 1:]
                if successor not in seen:
                    seen.add(successor)
                    queue.append(successor)


def main():
    controls = {"purchase-only": set(), "include-whole-order": set()}
    states = 0
    for buyers in product(PARTIES, repeat=2):
        for state in reachable(buyers):
            states += 1
            for viewer in PARTIES:
                for mode in ("holder-and-buyer", *controls):
                    errors = violations(viewer, buyers, state, visible_rows(viewer, buyers, state, mode))
                    if mode in controls:
                        controls[mode].update(errors)
                    elif errors:
                        raise ValueError((buyers, state, viewer, errors))
    # For each ticket, revision 0 admits its buyer, revision 1 either other
    # party, and revision 2 any of the three parties. Transfers are independent.
    expected_states = len(PARTIES) ** 2 * (1 + 2 + 3) ** len(ORDER)
    if states != expected_states:
        raise ValueError(f"expected {expected_states} reachable states, visited {states}")
    expected = {
        "purchase-only": {"missing current credential"},
        "include-whole-order": {"purchase privacy or completeness", "credential outside current holding"},
    }
    if controls != expected:
        raise ValueError(controls)
    print(f"{states} reachable states, {states * len(PARTIES)} viewer projections")
    for mode, errors in controls.items():
        print(f"{mode}: {', '.join(sorted(errors))}")


if __name__ == "__main__":
    main()
