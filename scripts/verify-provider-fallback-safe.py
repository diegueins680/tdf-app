#!/usr/bin/env python3
"""Source-derived contract of safeToFallback in TDF.Commerce.ProviderCapabilities.

The outcome ranges over the five constructors of ProviderOutcomeCertainty, read
from the source; the case expression is read alternative by alternative. An
unrecognized shape fails closed. How provider answers are classified and what
the caller does after a refusal are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/provider-fallback-safe-function.json'
SCRIPT = 'scripts/verify-provider-fallback-safe.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('ambiguous-retried',
     '  ProviderAmbiguous -> False',
     '  ProviderAmbiguous -> True', 'possible-charge-never-retried'),
    ('confirmed-no-charge-blocked',
     '  ProviderConfirmedNoCharge -> True',
     '  ProviderConfirmedNoCharge -> False', 'safe-outcomes'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    outcome = m.variable('outcome', 'ProviderOutcomeCertainty')
    safe, o = m.call('safeToFallback', outcome).term, outcome.term
    among = lambda names: z3.Or(*[o == m.constructor('Provider' + name) for name in names])
    claims = {
        'safe-outcomes': safe != among(('NotContacted', 'RejectedBeforeCreation', 'ConfirmedNoCharge')),
        'possible-charge-never-retried': z3.And(among(('Ambiguous', 'Succeeded')), safe),
    }
    witnesses = {
        'not-contacted-safe': z3.And(o == m.constructor('ProviderNotContacted'), safe),
        'ambiguous-not-safe': z3.And(o == m.constructor('ProviderAmbiguous'), z3.Not(safe)),
        'succeeded-not-safe': z3.And(o == m.constructor('ProviderSucceeded'), z3.Not(safe)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
