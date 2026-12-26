#!/usr/bin/env python3
"""Source-derived contract of deliveryEligible in TDF.Social.AccountOwnership.

The three flags take every combination of truth values. An unrecognized shape
fails closed. How the flags are read from the stored account and whether the
token is still valid are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/social-delivery-eligible-function.json'
SCRIPT = 'scripts/verify-social-delivery-eligible.py'
SOURCE = 'tdf-hq/src/TDF/Social/AccountOwnership.hs'
MUTATIONS = (
    ('designation-not-needed',
     'deliveryEligible designated connected hasToken = designated && connected && hasToken',
     'deliveryEligible designated connected hasToken = connected && hasToken', 'undesignated-never-delivers'),
    ('token-not-needed',
     'deliveryEligible designated connected hasToken = designated && connected && hasToken',
     'deliveryEligible designated connected hasToken = designated && connected', 'all-three-conditions'),
    ('connected-or-token',
     'deliveryEligible designated connected hasToken = designated && connected && hasToken',
     'deliveryEligible designated connected hasToken = designated && (connected || hasToken)', 'all-three-conditions'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    flags = [m.variable(name, 'Bool') for name in ('designated', 'connected', 'hasToken')]
    eligible = m.call('deliveryEligible', *flags).term
    designated, connected, token = (flag.term for flag in flags)
    claims = {
        'all-three-conditions': eligible != z3.And(designated, connected, token),
        'undesignated-never-delivers': z3.And(z3.Not(designated), eligible),
    }
    witnesses = {
        'designated-connected-with-token': z3.And(designated, connected, token, eligible),
        'disconnected': z3.And(designated, z3.Not(connected), token, z3.Not(eligible)),
        'no-token': z3.And(designated, connected, z3.Not(token), z3.Not(eligible)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
