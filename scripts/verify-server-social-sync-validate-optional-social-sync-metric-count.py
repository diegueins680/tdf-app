#!/usr/bin/env python3
"""Source-derived contract of validateOptionalSocialSyncMetricCount in TDF.Server.SocialSync.

The input is an optional number, a 64-bit integer. The first parameter is the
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

CONTRACT = 'formal/system/server-social-sync-validate-optional-social-sync-metric-count-function.json'
SCRIPT = 'scripts/verify-server-social-sync-validate-optional-social-sync-metric-count.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialSync.hs'
MUTATIONS = (
    ('1-for-0',
     'validateOptionalSocialSyncMetricCount _ Nothing = Right ()\nvalidateOptionalSocialSyncMetricCount fieldName (Just metricCount)\n  | metricCount >= 0 = Right ()\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be greater than or equal to 0"))\n        }',
     'validateOptionalSocialSyncMetricCount _ Nothing = Right ()\nvalidateOptionalSocialSyncMetricCount fieldName (Just metricCount)\n  | metricCount >= 1 = Right ()\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be greater than or equal to 0"))\n        }', 'outcome-1'),
    ('err422-for-err400',
     'validateOptionalSocialSyncMetricCount _ Nothing = Right ()\nvalidateOptionalSocialSyncMetricCount fieldName (Just metricCount)\n  | metricCount >= 0 = Right ()\n  | otherwise =\n      Left err400\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be greater than or equal to 0"))\n        }',
     'validateOptionalSocialSyncMetricCount _ Nothing = Right ()\nvalidateOptionalSocialSyncMetricCount fieldName (Just metricCount)\n  | metricCount >= 0 = Right ()\n  | otherwise =\n      Left err422\n        { errBody =\n            BL.fromStrict\n              (TE.encodeUtf8 (fieldName <> " must be greater than or equal to 0"))\n        }', 'outcome-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    label = m.text_input('label')
    value = m.variable('value', 'Maybe Int')
    found = m.call('validateOptionalSocialSyncMetricCount', label, value)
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
        'outcome-1': z3.And(z3.Or(z3.Not(given), z3.And(given, number >= 0)), z3.Not(accepted)),
        'outcome-2': z3.And(z3.And(given, number <= -1), z3.Not(refusal(400, [label, lit(' must be greater than or equal to 0')]))),
    }
    witnesses = {
        'outcome-1': z3.And(given, number == 1, accepted),
        'outcome-2': z3.And(given, number == -1, refusal(400, [label, lit(' must be greater than or equal to 0')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
