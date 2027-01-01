#!/usr/bin/env python3
"""Source-derived contract of actionCode in TDF.Server.EventIncentive.

The value ranges over the 3 constructors of IncentiveAction, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/incentive-action-code-function.json'
SCRIPT = 'scripts/verify-incentive-action-code.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventIncentive.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     'actionCode AccountAction = "account"',
     'actionCode AccountAction = "follow"', 'distinct-values'),
    ('text-changed',
     'actionCode MomentAction = "moment"',
     'actionCode MomentAction = "moment_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'IncentiveAction'), m.variable('other', 'IncentiveAction')
    text, other_text = m.call('actionCode', value).term, m.call('actionCode', other).term
    table = (('AccountAction', 'account'), ('FollowAction', 'follow'), ('MomentAction', 'moment'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'account-action-written': z3.And(value.term == m.constructor('AccountAction'), text == z3.StringVal('account')),
        'moment-action-written': z3.And(value.term == m.constructor('MomentAction'), text == z3.StringVal('moment')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
