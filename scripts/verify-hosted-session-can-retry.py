#!/usr/bin/env python3
"""Source-derived contract of hostedSessionCanRetry and safeToFallback in TDF.Commerce.ProviderCapabilities.

The state ranges over all texts, compared as strings with the written literals,
and the certainty over the five constructors of ProviderOutcomeCertainty;
safeToFallback is read from the same module. An unrecognized shape fails
closed. How the certainty of an earlier attempt is established, the checkout
lock and the creation of the fresh intent are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/hosted-session-can-retry-function.json'
SCRIPT = 'scripts/verify-hosted-session-can-retry.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderCapabilities.hs'
MUTATIONS = (
    ('ambiguous-retried',
     '  ProviderAmbiguous -> False',
     '  ProviderAmbiguous -> True', 'no-retry-while-the-outcome-is-ambiguous'),
    ('succeeded-retried',
     '  ProviderSucceeded -> False',
     '  ProviderSucceeded -> True', 'no-retry-after-success'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('safeToFallback')
    state, certainty = m.variable('state', 'Text'), m.variable('certainty', 'ProviderOutcomeCertainty')
    holds = m.call('hostedSessionCanRetry', state, certainty).term
    text, s, c = z3.StringVal, state.term, certainty.term
    safe = z3.Or(*[c == m.constructor(name) for name in
                   ('ProviderNotContacted', 'ProviderRejectedBeforeCreation', 'ProviderConfirmedNoCharge')])
    claims = {
        'retry': z3.Xor(holds, z3.And(z3.Or(s == text('failed'), s == text('confirmed_no_charge')), safe)),
        'no-retry-while-the-outcome-is-ambiguous': z3.And(holds, c == m.constructor('ProviderAmbiguous')),
        'no-retry-after-success': z3.And(holds, c == m.constructor('ProviderSucceeded')),
    }
    witnesses = {
        'failed-session-not-charged': z3.And(s == text('failed'), c == m.constructor('ProviderConfirmedNoCharge'), holds),
        'ambiguous-outcome': z3.And(s == text('failed'), c == m.constructor('ProviderAmbiguous'), z3.Not(holds)),
        'pending-session': z3.And(s == text('pending'), c == m.constructor('ProviderNotContacted'), z3.Not(holds)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
