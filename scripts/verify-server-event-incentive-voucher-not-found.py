#!/usr/bin/env python3
"""Source-derived contract of voucherNotFound and refusal in TDF.Server.EventIncentive.

The input is any text. The claims hold for every text. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). refusal is read from the same module. An unrecognized shape fails
closed. When callers raise the error are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-event-incentive-voucher-not-found-function.json'
SCRIPT = 'scripts/verify-server-event-incentive-voucher-not-found.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventIncentive.hs'
MUTATIONS = (
    ('err422-for-err404',
     'voucherNotFound = refusal err404 "incentive_voucher_unknown" "No voucher of this event has that code"',
     'voucherNotFound = refusal err422 "incentive_voucher_unknown" "No voucher of this event has that code"', 'outcome-1'),
    ('err400-for-err404',
     'voucherNotFound = refusal err404 "incentive_voucher_unknown" "No voucher of this event has that code"',
     'voucherNotFound = refusal err400 "incentive_voucher_unknown" "No voucher of this event has that code"', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('refusal')
    found = m.call('voucherNotFound')
    status, body = found.term
    accepted = z3.BoolVal(False)
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.BoolVal(True), z3.Not(refusal(404, [lit('incentive_voucher_unknown: No voucher of this event has that code')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.BoolVal(True), refusal(404, [lit('incentive_voucher_unknown: No voucher of this event has that code')])),
        'the-status': z3.And(z3.Not(accepted), status == 404),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
