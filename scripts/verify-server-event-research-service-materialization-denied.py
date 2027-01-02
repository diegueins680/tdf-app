#!/usr/bin/env python3
"""Source-derived contract of serviceMaterializationDenied in TDF.Server.EventResearch.

The input is any text. The claims hold for every text. A refusal is an error of
Servant: its status is the number in the name of the error, and its message is
the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. When callers raise the error
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-event-research-service-materialization-denied-function.json'
SCRIPT = 'scripts/verify-server-event-research-service-materialization-denied.py'
SOURCE = 'tdf-hq/src/TDF/Server/EventResearch.hs'
MUTATIONS = (
    ('err422-for-err403',
     'serviceMaterializationDenied =\n    err403{errBody = "Service materialization target requires operator review"}',
     'serviceMaterializationDenied =\n    err422{errBody = "Service materialization target requires operator review"}', 'outcome-1'),
    ('err400-for-err403',
     'serviceMaterializationDenied =\n    err403{errBody = "Service materialization target requires operator review"}',
     'serviceMaterializationDenied =\n    err400{errBody = "Service materialization target requires operator review"}', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    found = m.call('serviceMaterializationDenied')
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
        'outcome-1': z3.And(z3.BoolVal(True), z3.Not(refusal(403, [lit('Service materialization target requires operator review')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.BoolVal(True), refusal(403, [lit('Service materialization target requires operator review')])),
        'the-status': z3.And(z3.Not(accepted), status == 403),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
