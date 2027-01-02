#!/usr/bin/env python3
"""Source-derived contract of validateOptionalSignupClaimArtistId in TDF.ServerAuth.

The input is an optional number, a 64-bit integer. The second parameter is the
name of the field: any text. The claims hold for every such name. A refusal is
an error of Servant: its status is the number in the name of the error, and its
message is the body, read as text (a literal body is ASCII, so its bytes are
its characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-auth-validate-optional-signup-claim-artist-id-function.json'
SCRIPT = 'scripts/verify-server-auth-validate-optional-signup-claim-artist-id.py'
SOURCE = 'tdf-hq/src/TDF/ServerAuth.hs'
MUTATIONS = (
    ('1-for-0',
     'validateOptionalSignupClaimArtistId Nothing = Right Nothing\nvalidateOptionalSignupClaimArtistId (Just rawArtistId)\n  | rawArtistId <= 0 = Left err400 { errBody = "claimArtistId must be a positive integer" }\n  | otherwise = Left err403\n      { errBody = "Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim." }',
     'validateOptionalSignupClaimArtistId Nothing = Right Nothing\nvalidateOptionalSignupClaimArtistId (Just rawArtistId)\n  | rawArtistId <= 1 = Left err400 { errBody = "claimArtistId must be a positive integer" }\n  | otherwise = Left err403\n      { errBody = "Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim." }', 'outcome-3'),
    ('below-for-at-most',
     'validateOptionalSignupClaimArtistId Nothing = Right Nothing\nvalidateOptionalSignupClaimArtistId (Just rawArtistId)\n  | rawArtistId <= 0 = Left err400 { errBody = "claimArtistId must be a positive integer" }\n  | otherwise = Left err403\n      { errBody = "Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim." }',
     'validateOptionalSignupClaimArtistId Nothing = Right Nothing\nvalidateOptionalSignupClaimArtistId (Just rawArtistId)\n  | rawArtistId < 0 = Left err400 { errBody = "claimArtistId must be a positive integer" }\n  | otherwise = Left err403\n      { errBody = "Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim." }', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'Maybe Int64')
    found = m.call('validateOptionalSignupClaimArtistId', value)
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
        'outcome-1': z3.And(z3.Not(given), z3.Not(z3.And(accepted, z3.Not(payload[0])))),
        'outcome-2': z3.And(z3.And(given, number <= 0), z3.Not(refusal(400, [lit('claimArtistId must be a positive integer')]))),
        'outcome-3': z3.And(z3.And(given, number >= 1), z3.Not(refusal(403, [lit('Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim.')]))),
    }
    witnesses = {
        'outcome-1': z3.And(z3.Not(given), z3.And(accepted, z3.Not(payload[0]))),
        'outcome-2': z3.And(given, number == 0, refusal(400, [lit('claimArtistId must be a positive integer')])),
        'outcome-3': z3.And(given, number == 1, refusal(403, [lit('Signup cannot claim an existing artist. Create your own account and submit a reviewed profile claim.')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
