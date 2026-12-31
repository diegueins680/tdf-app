#!/usr/bin/env python3
"""Source-derived contract of provinceValid in TDF.Invoice.BuyerIdentity.

The province code ranges over every signed 64-bit value. An unrecognized shape
fails closed. How the code is taken from an identification number and the check
digit are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/invoice-province-function.json'
SCRIPT = 'scripts/verify-invoice-province.py'
SOURCE = 'tdf-hq/src/TDF/Invoice/BuyerIdentity.hs'
MUTATIONS = (
    ('twenty-five-accepted',
     'provinceValid province = (province >= 1 && province <= 24) || province == 30',
     'provinceValid province = (province >= 1 && province <= 25) || province == 30', 'gap-refused'),
    ('abroad-refused',
     'provinceValid province = (province >= 1 && province <= 24) || province == 30',
     'provinceValid province = (province >= 1 && province <= 24)', 'province-codes'),
    ('zero-accepted',
     'provinceValid province = (province >= 1 && province <= 24) || province == 30',
     'provinceValid province = (province >= 0 && province <= 24) || province == 30', 'province-codes'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    province = m.variable('province', 'Int')
    valid, p = m.call('provinceValid', province).term, province.term
    claims = {
        'province-codes': valid != z3.Or(z3.And(p >= 1, p <= 24), p == 30),
        'gap-refused': z3.And(p >= 25, p <= 29, valid),
    }
    witnesses = {
        'first-province': z3.And(p == 1, valid),
        'last-province': z3.And(p == 24, valid),
        'issued-abroad': z3.And(p == 30, valid),
        'zero-refused': z3.And(p == 0, z3.Not(valid)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
