#!/usr/bin/env python3
"""Source-derived contract of runsAffinityStatement in TDF.Social.DiscoverAffinity.

Both flags take both truth values. An unrecognized shape fails closed. How the
gate and the installation are detected, and the opt-out of the actor are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/discover-affinity-gate-function.json'
SCRIPT = 'scripts/verify-discover-affinity-gate.py'
SOURCE = 'tdf-hq/src/TDF/Social/DiscoverAffinity.hs'
MUTATIONS = (
    ('gate-ignored',
     'runsAffinityStatement gateOn installed = gateOn && installed',
     'runsAffinityStatement gateOn installed = installed', 'gate-off-never-runs'),
    ('installation-ignored',
     'runsAffinityStatement gateOn installed = gateOn && installed',
     'runsAffinityStatement gateOn installed = gateOn', 'gate-and-installation'),
    ('either-is-enough',
     'runsAffinityStatement gateOn installed = gateOn && installed',
     'runsAffinityStatement gateOn installed = gateOn || installed', 'gate-off-never-runs'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    gate, installed = m.variable('gateOn', 'Bool'), m.variable('installed', 'Bool')
    runs = m.call('runsAffinityStatement', gate, installed).term
    gate, installed = gate.term, installed.term
    claims = {
        'gate-and-installation': runs != z3.And(gate, installed),
        'gate-off-never-runs': z3.And(z3.Not(gate), runs),
    }
    witnesses = {
        'gate-on-and-installed': z3.And(gate, installed, runs),
        'not-installed': z3.And(gate, z3.Not(installed), z3.Not(runs)),
        'gate-off': z3.And(z3.Not(gate), installed, z3.Not(runs)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
