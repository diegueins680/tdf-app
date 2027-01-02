#!/usr/bin/env python3
"""Source-derived contract of validateCatalogApproval in TDF.Server.Catalog.

The inputs are, in order: a Boolean; a Boolean; a Boolean. A refusal is an
error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-catalog-validate-catalog-approval-function.json'
SCRIPT = 'scripts/verify-server-catalog-validate-catalog-approval.py'
SOURCE = 'tdf-hq/src/TDF/Server/Catalog.hs'
MUTATIONS = (
    ('or-for-and',
     'validateCatalogApproval sensitive sameActor emergencyOverride\n  | sameActor =\n      Left err403 { errBody = "The author of a catalog change cannot approve it" }\n  | emergencyOverride && not sensitive =\n      Left err400 { errBody = "Emergency override is valid only for sensitive catalogs" }\n  | otherwise = Right ()',
     'validateCatalogApproval sensitive sameActor emergencyOverride\n  | sameActor =\n      Left err403 { errBody = "The author of a catalog change cannot approve it" }\n  | emergencyOverride || not sensitive =\n      Left err400 { errBody = "Emergency override is valid only for sensitive catalogs" }\n  | otherwise = Right ()', 'outcome-2'),
    ('err422-for-err403',
     'validateCatalogApproval sensitive sameActor emergencyOverride\n  | sameActor =\n      Left err403 { errBody = "The author of a catalog change cannot approve it" }\n  | emergencyOverride && not sensitive =\n      Left err400 { errBody = "Emergency override is valid only for sensitive catalogs" }\n  | otherwise = Right ()',
     'validateCatalogApproval sensitive sameActor emergencyOverride\n  | sameActor =\n      Left err422 { errBody = "The author of a catalog change cannot approve it" }\n  | emergencyOverride && not sensitive =\n      Left err400 { errBody = "Emergency override is valid only for sensitive catalogs" }\n  | otherwise = Right ()', 'outcome-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    p1 = m.variable('p1', 'Bool')
    p2 = m.variable('p2', 'Bool')
    p3 = m.variable('p3', 'Bool')
    found = m.call('validateCatalogApproval', p1, p2, p3)
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.And(p2.term), z3.Not(refusal(403, [lit('The author of a catalog change cannot approve it')]))),
        'outcome-2': z3.And(z3.Or(z3.And(z3.Not(p1.term), z3.Not(p2.term), z3.Not(p3.term)), z3.And(p1.term, z3.Not(p2.term))), z3.Not(accepted)),
        'outcome-3': z3.And(z3.And(z3.Not(p1.term), z3.Not(p2.term), p3.term), z3.Not(refusal(400, [lit('Emergency override is valid only for sensitive catalogs')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.And(p1.term, p2.term, p3.term), refusal(403, [lit('The author of a catalog change cannot approve it')])),
        'outcome-2': z3.And(z3.And(p1.term, z3.Not(p2.term), p3.term), accepted),
        'outcome-3': z3.And(z3.And(z3.Not(p1.term), z3.Not(p2.term), p3.term), refusal(400, [lit('Emergency override is valid only for sensitive catalogs')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
