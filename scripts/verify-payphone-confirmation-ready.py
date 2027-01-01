#!/usr/bin/env python3
"""Source-derived contract of payPhoneButtonConfirmationReady in TDF.Server.PaymentAvailability.

The four flags take every combination of truth values. An unrecognized shape
fails closed. How each flag is determined and what the checkout does with the
result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/payphone-confirmation-ready-function.json'
SCRIPT = 'scripts/verify-payphone-confirmation-ready.py'
SOURCE = 'tdf-hq/src/TDF/Server/PaymentAvailability.hs'
MUTATIONS = (
    ('worker-not-needed',
     '  queryWorker && queryPermitted && notificationIntake && inboxKey',
     '  queryPermitted && notificationIntake && inboxKey', 'all-four-parts'),
    ('key-not-needed',
     '  queryWorker && queryPermitted && notificationIntake && inboxKey',
     '  queryWorker && queryPermitted && notificationIntake', 'any-missing-part-blocks'),
    ('either-intake-part',
     '  queryWorker && queryPermitted && notificationIntake && inboxKey',
     '  queryWorker && queryPermitted && (notificationIntake || inboxKey)', 'any-missing-part-blocks'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    flags = [m.variable(name, 'Bool') for name in ('queryWorker', 'queryPermitted', 'notificationIntake', 'inboxKey')]
    ready = m.call('payPhoneButtonConfirmationReady', *flags).term
    worker, permitted, intake, key = (flag.term for flag in flags)
    claims = {
        'all-four-parts': ready != z3.And(worker, permitted, intake, key),
        'any-missing-part-blocks': z3.And(z3.Or(z3.Not(worker), z3.Not(permitted), z3.Not(intake), z3.Not(key)), ready),
    }
    witnesses = {
        'everything-available': z3.And(worker, permitted, intake, key, ready),
        'worker-missing': z3.And(z3.Not(worker), permitted, intake, key, z3.Not(ready)),
        'key-missing': z3.And(worker, permitted, intake, z3.Not(key), z3.Not(ready)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'LIA', problems))
