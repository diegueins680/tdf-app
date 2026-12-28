#!/usr/bin/env python3
"""Source-derived contract of raciRoleText in TDF.EventOperations.Types.

The value ranges over the 4 constructors of EventRaciRole, read from the
source; the texts are compared as strings. An unrecognized shape fails closed.
The columns, constraints and clients that use the texts, and any parser of the
same texts are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/operations-raci-role-text-function.json'
SCRIPT = 'scripts/verify-operations-raci-role-text.py'
SOURCE = 'tdf-hq/src/TDF/EventOperations/Types.hs'
MUTATIONS = (
    ('two-values-share-a-text',
     '  RaciResponsible -> "responsible"',
     '  RaciResponsible -> "accountable"', 'distinct-values'),
    ('text-changed',
     '  RaciInformed -> "informed"',
     '  RaciInformed -> "informed_x"', 'wire-values'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value, other = m.variable('value', 'EventRaciRole'), m.variable('other', 'EventRaciRole')
    text, other_text = m.call('raciRoleText', value).term, m.call('raciRoleText', other).term
    table = (('RaciResponsible', 'responsible'), ('RaciAccountable', 'accountable'), ('RaciConsulted', 'consulted'), ('RaciInformed', 'informed'))
    claims = {
        'wire-values': z3.Or(*[z3.And(value.term == m.constructor(name), text != z3.StringVal(wire))
                               for name, wire in table]),
        'distinct-values': z3.And(value.term != other.term, text == other_text),
    }
    witnesses = {
        'raci-responsible-written': z3.And(value.term == m.constructor('RaciResponsible'), text == z3.StringVal('responsible')),
        'raci-informed-written': z3.And(value.term == m.constructor('RaciInformed'), text == z3.StringVal('informed')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
