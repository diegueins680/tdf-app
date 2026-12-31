#!/usr/bin/env python3
"""Source-derived contract of classifiedClosesOffers in TDF.Directory.Policy.

The status ranges over the nine constructors of ClassifiedStatus, read from the
source with the written-out list of closing states. An unrecognized shape fails
closed. The reason recorded on a closed offer and the statements that close the
offers are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/classified-closes-offers-function.json'
SCRIPT = 'scripts/verify-classified-closes-offers.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
MUTATIONS = (
    ('pausing-closes',
     '  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected]',
     '  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected, Paused]', 'open-states-keep-offers'),
    ('expired-keeps',
     '  status `elem` [Filled, Expired, Withdrawn, Moderated, Rejected]',
     '  status `elem` [Filled, Withdrawn, Moderated, Rejected]', 'closing-states'),
    ('tenth-state',
     '  | Withdrawn | Rejected | Moderated\n',
     '  | Withdrawn | Rejected | Moderated | Archived\n', 'every-state-decided'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    status = m.variable('status', 'ClassifiedStatus')
    closes, s = m.call('classifiedClosesOffers', status).term, status.term
    closing = z3.Or(*[s == m.constructor(name) for name in ('Filled', 'Expired', 'Withdrawn', 'Moderated', 'Rejected')])
    keeping = z3.Or(*[s == m.constructor(name) for name in ('Draft', 'PendingModeration', 'Published', 'Paused')])
    claims = {
        'closing-states': closes != closing,
        'open-states-keep-offers': z3.And(keeping, closes),
        'every-state-decided': z3.Not(z3.Or(closing, keeping)),
    }
    witnesses = {
        'filled-closes': z3.And(s == m.constructor('Filled'), closes),
        'paused-keeps': z3.And(s == m.constructor('Paused'), z3.Not(closes)),
        'published-keeps': z3.And(s == m.constructor('Published'), z3.Not(closes)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
