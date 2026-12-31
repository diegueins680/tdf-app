#!/usr/bin/env python3
"""Source-derived contract of activationReady in TDF.Commerce.ProviderCapabilities.

The activation ranges over every value of its three Boolean gates. Its
provider, merchant reference, environment and the lists of verified methods and
capabilities are fields the function does not read; a body that read one of the
lists would be refused. An unrecognized shape fails closed. The environment
match, the verified methods and capabilities, the stored activation rows and
the routing that uses the verdict are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/provider-activation-ready-function.json'
SCRIPT = 'scripts/verify-provider-activation-ready.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('contract-not-required',
     '    && paContractApproved activation\n',
     '', 'never-ready-without-an-approved-contract'),
    ('credentials-not-required',
     '    && paCredentialsValidated activation\n',
     '', 'never-ready-without-validated-credentials'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    activation = m.variable('activation', 'ProviderActivation')
    ready = m.call('activationReady', activation).term
    fields = activation.term
    feature, credentials, contract = (fields[name].term for name in
                                      ('paFeatureEnabled', 'paCredentialsValidated', 'paContractApproved'))
    claims = {
        'ready': z3.Xor(ready, z3.And(feature, credentials, contract)),
        'never-ready-with-the-feature-off': z3.And(ready, z3.Not(feature)),
        'never-ready-without-validated-credentials': z3.And(ready, z3.Not(credentials)),
        'never-ready-without-an-approved-contract': z3.And(ready, z3.Not(contract)),
    }
    witnesses = {
        'all-three-gates': z3.And(feature, credentials, contract, ready),
        'contract-pending': z3.And(feature, credentials, z3.Not(contract), z3.Not(ready)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
