"""Inductive arithmetic model of serialized reservations and tier-size edits."""
from z3 import And, Bool, Implies, Ints, Not, Solver, sat, unsat

sold, total, elsewhere, capacity, quantity, new_total = Ints(
    "sold total elsewhere capacity quantity new_total"
)
capped = Bool("capped")


def valid(stock, limit):
    return And(0 <= stock, stock <= limit, elsewhere >= 0,
               Implies(capped, stock + elsewhere <= capacity))


def check(name, expected, *constraints):
    solver = Solver()
    solver.add(*constraints)
    result = solver.check()
    if result != expected:
        raise AssertionError(f"{name}: expected {expected}, got {result}")
    print(f"{name}: {result}")


def main():
    before = valid(sold, total)
    size_ok = And(quantity >= 1, quantity <= 100)
    tier_ok = sold <= total - quantity
    event_ok = Implies(capped, sold + elsewhere + quantity <= capacity)
    reserved = valid(sold + quantity, total)
    edit_ok = sold <= new_total

    check("empty inventory", unsat, elsewhere == 0, total >= 0,
          Implies(capped, capacity >= 0), Not(valid(0, total)))
    check("reservation preserves bounds", unsat, before, size_ok, tier_ok,
          event_ok, Not(reserved))
    check("tier edit preserves bounds", unsat, before, edit_ok, Not(valid(sold, new_total)))
    check("both limits may be reached exactly", sat, before, size_ok, tier_ok,
          event_ok, capped, elsewhere > 0, sold + quantity == total,
          sold + elsewhere + quantity == capacity)
    check("uncapped event admits stock up to the tier limit", sat, before, size_ok,
          tier_ok, event_ok, Not(capped), sold + quantity == total,
          sold + elsewhere + quantity > capacity)

    check("omitting the tier check permits overselling", sat, before, size_ok,
          event_ok, Not(tier_ok), Not(reserved))
    check("omitting the event check permits overselling", sat, before, size_ok,
          tier_ok, Not(event_ok), Not(reserved))
    check("editing below current sales breaks tier bounds", sat, before,
          new_total >= 0, Not(edit_ok), Not(valid(sold, new_total)))

    # Two different empty tiers, each with room for its own request. Both read
    # the same event sum before either increments; together they can exceed it.
    second_quantity, second_total = Ints("second_quantity second_total")
    check("stale cross-tier event reads permit overselling", sat, before,
          capped, sold == 0, elsewhere == 0, size_ok, tier_ok, event_ok,
          second_quantity >= 1, second_quantity <= 100,
          second_quantity <= second_total, second_quantity <= capacity,
          quantity + second_quantity > capacity)


if __name__ == "__main__":
    main()
