#!/usr/bin/env python3
"""Source-derived contract of evidenceUnits and interactionCap and replyWeight in TDF.Social.DiscoverAffinity.

The cap and the reply weight are read from their own definitions. The counts
range over every signed 64-bit value with wrapping arithmetic; the claims about
the sum assume counts between minus and plus one thousand million. An
unrecognized shape fails closed. How reactions and replies are counted, the
window and how units order candidates are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/discover-evidence-units-function.json'
SCRIPT = 'scripts/verify-discover-evidence-units.py'
SOURCE = 'tdf-hq/src/TDF/Social/DiscoverAffinity.hs'
MUTATIONS = (
    ('uncapped',
     '  min interactionCap (max 0 reactions + replyWeight * max 0 replies)',
     '  max 0 reactions + replyWeight * max 0 replies', 'unit-bounds'),
    ('replies-unweighted',
     '  min interactionCap (max 0 reactions + replyWeight * max 0 replies)',
     '  min interactionCap (max 0 reactions + max 0 replies)', 'capped-weighted-sum'),
    ('negative-reactions-subtract',
     '  min interactionCap (max 0 reactions + replyWeight * max 0 replies)',
     '  min interactionCap (reactions + replyWeight * max 0 replies)', 'unit-bounds'),
    ('cap-of-thirty',
     'interactionCap = 20',
     'interactionCap = 30', 'cap-and-weight'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('interactionCap', 'replyWeight')
    reactions, replies = m.variable('reactions', 'Int'), m.variable('replies', 'Int')
    units = m.call('evidenceUnits', reactions, replies).term
    cap, weight = m.call('interactionCap').term, m.call('replyWeight').term
    x, y = reactions.term, replies.term
    counted = z3.And(x >= -10**9, x <= 10**9, y >= -10**9, y <= 10**9)
    total = z3.If(x >= 0, x, 0) + 2 * z3.If(y >= 0, y, 0)
    claims = {
        'cap-and-weight': z3.Or(cap != 20, weight != 2),
        'capped-weighted-sum': z3.And(counted, units != z3.If(total <= 20, total, 20)),
        'unit-bounds': z3.And(counted, z3.Not(z3.And(units >= 0, units <= 20))),
    }
    witnesses = {
        'capped': z3.And(x == 50, y == 0, units == 20),
        'reply-counts-twice': z3.And(x == 1, y == 2, units == 5),
        'negative-counts-ignored': z3.And(x == -5, y == -1, units == 0),
        'huge-reply-count-wraps': z3.And(x == 0, y == 2**62, units < 0),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
