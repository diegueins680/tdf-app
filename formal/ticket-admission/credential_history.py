"""Check credential retirement under issuance and committed rotation (Z3 4.13.3)."""
from z3 import Array, BoolSort, BoolVal, Consts, DeclareSort, K, Not, Select, Solver, Store, sat, unsat

Code = DeclareSort("Code")
old, new, probe = Consts("old new probe", Code)
live = Array("live", Code, BoolSort())
retired = Array("retired", Code, BoolSort())
empty = K(Code, BoolVal(False))


def check(label, expected, *constraints):
    solver = Solver()
    solver.add(*constraints)
    result = solver.check()
    if result != expected:
        raise AssertionError(f"{label}: expected {expected}, got {result}")
    print(f"{label}: {result}")


def overlaps(active, past):
    return Select(active, probe) & Select(past, probe)


def issue(active, replacement):
    return Store(active, replacement, True)


def rotate(active, past, original, replacement):
    return issue(Store(active, original, False), replacement), Store(past, original, True)


def main():
    # 'probe' is arbitrary. These symbolic steps therefore cover every code.
    fresh = [Not(Select(live, new)), Not(Select(retired, new))]
    before = Not(overlaps(live, retired))
    after_live, after_retired = rotate(live, retired, old, new)
    can_rotate = [*fresh, Select(live, old)]

    check("base: empty retirement history", unsat, overlaps(live, empty))
    check("issuance preserves disjointness", unsat, before, *fresh,
          overlaps(issue(live, new), retired))
    check("rotation preserves disjointness", unsat, before, *can_rotate,
          overlaps(after_live, after_retired))
    check("retirement persists at rotation", unsat, Select(retired, probe),
          Not(Select(after_retired, probe)))
    check("rotation retires the previous code", unsat, *can_rotate,
          Not(Select(after_retired, old)))
    check("rotation installs the replacement", unsat, *can_rotate,
          Not(Select(after_live, new)))
    check("legal rotation is reachable", sat, old != new, live == issue(empty, old),
          retired == empty, *can_rotate)

    # Starting with one issued credential, retire it in a legal rotation.
    # Weaken only historical freshness for the next issuance or rotation.
    first_live, first_retired = rotate(issue(empty, old), empty, old, new)
    current_only = [old != new, Not(Select(first_live, old)), probe == old]
    check("current-only issuance permits revival", sat, *current_only,
          overlaps(issue(first_live, old), first_retired))
    again_live, again_retired = rotate(first_live, first_retired, new, old)
    check("current-only rotation permits revival", sat, *current_only,
          Select(first_live, new), overlaps(again_live, again_retired))


if __name__ == "__main__":
    main()
