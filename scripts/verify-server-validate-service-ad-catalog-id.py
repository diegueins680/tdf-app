#!/usr/bin/env python3
"""Source-derived contract of validateServiceAdCatalogId and validatePositiveIdField in TDF.Server.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). validatePositiveIdField is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-validate-service-ad-catalog-id-function.json'
SCRIPT = 'scripts/verify-server-validate-service-ad-catalog-id.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('err422-for-err400',
     'validateServiceAdCatalogId Nothing =\n  Left err400 { errBody = "serviceCatalogId is required" }\nvalidateServiceAdCatalogId (Just rawCatalogId) =\n  validatePositiveIdField "serviceCatalogId" rawCatalogId',
     'validateServiceAdCatalogId Nothing =\n  Left err422 { errBody = "serviceCatalogId is required" }\nvalidateServiceAdCatalogId (Just rawCatalogId) =\n  validatePositiveIdField "serviceCatalogId" rawCatalogId', 'outcome-1'),
    ('changed-message-8806',
     'validateServiceAdCatalogId Nothing =\n  Left err400 { errBody = "serviceCatalogId is required" }\nvalidateServiceAdCatalogId (Just rawCatalogId) =\n  validatePositiveIdField "serviceCatalogId" rawCatalogId',
     'validateServiceAdCatalogId Nothing =\n  Left err400 { errBody = "serviceCatalogId is required" }\nvalidateServiceAdCatalogId (Just rawCatalogId) =\n  validatePositiveIdField "serviceCatalogIdx" rawCatalogId', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('validatePositiveIdField')
    value = m.variable('value', 'Maybe Int64')
    found = m.call('validateServiceAdCatalogId', value)
    given, number = value.term
    accepted, payload, status, body = found.term
    lit = fc.hs.text_literal
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.identical(fc.hs.Value(term, 'Text'), built)
    refusal = lambda code, pieces: z3.And(z3.Not(accepted), status == code, same_runs(body, pieces))
    claims = {
        'outcome-1': z3.And(z3.Not(given), z3.Not(refusal(400, [lit('serviceCatalogId is required')]))),
        'outcome-2': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('serviceCatalogId must be a positive integer')]))),
        'outcome-3': z3.And(z3.And(given, number >= 1), z3.Not(z3.And(accepted, payload == number))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), refusal(400, [lit('serviceCatalogId is required')])),
        'outcome-2': z3.And(given, number == 0, refusal(400, [lit('serviceCatalogId must be a positive integer')])),
        'outcome-3': z3.And(given, number == 1, z3.And(accepted, payload == number)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
