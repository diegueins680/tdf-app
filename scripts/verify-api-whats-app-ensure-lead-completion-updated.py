#!/usr/bin/env python3
"""Source-derived contract of ensureLeadCompletionUpdated in TDF.API.WhatsApp.

The input is a 64-bit integer. The second parameter is the name of the field:
any text. The claims hold for every such name. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-whats-app-ensure-lead-completion-updated-function.json'
SCRIPT = 'scripts/verify-api-whats-app-ensure-lead-completion-updated.py'
SOURCE = 'tdf-hq/src/TDF/API/WhatsApp.hs'
MUTATIONS = (
    ('2-for-1',
     'ensureLeadCompletionUpdated updatedRows\n  | updatedRows == 1 =\n      Right ()\n  | otherwise =\n      Left err409 { errBody = "Lead completion could not be applied" }',
     'ensureLeadCompletionUpdated updatedRows\n  | updatedRows == 2 =\n      Right ()\n  | otherwise =\n      Left err409 { errBody = "Lead completion could not be applied" }', 'outcome-1'),
    ('err422-for-err409',
     'ensureLeadCompletionUpdated updatedRows\n  | updatedRows == 1 =\n      Right ()\n  | otherwise =\n      Left err409 { errBody = "Lead completion could not be applied" }',
     'ensureLeadCompletionUpdated updatedRows\n  | updatedRows == 1 =\n      Right ()\n  | otherwise =\n      Left err422 { errBody = "Lead completion could not be applied" }', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Int64')
    found = m.call('ensureLeadCompletionUpdated', value)
    given, number = z3.BoolVal(True), value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(given, z3.Or(number <= 0, number >= 2)), z3.Not(refusal(409, [lit('Lead completion could not be applied')]))),
        'outcome-2': z3.And(z3.And(given, number == 1), z3.Not(accepted)),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 2, refusal(409, [lit('Lead completion could not be applied')])),
        'outcome-2': z3.And(given, number == 1, accepted),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
