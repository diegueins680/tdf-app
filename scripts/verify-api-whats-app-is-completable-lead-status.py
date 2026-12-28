#!/usr/bin/env python3
"""Source-derived contract of isCompletableLeadStatus in TDF.API.WhatsApp.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the verdict and any
normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/api-whats-app-is-completable-lead-status-function.json'
SCRIPT = 'scripts/verify-api-whats-app-is-completable-lead-status.py'
SOURCE = 'tdf-hq/src/TDF/API/WhatsApp.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isCompletableLeadStatus rawStatus =\n  let statusValue = T.strip rawStatus\n  in rawStatus == statusValue && statusValue `elem` ["NEW", "LINK_SENT"]',
     'isCompletableLeadStatus rawStatus = (\n  let statusValue = T.strip rawStatus\n  in rawStatus == statusValue && statusValue `elem` ["NEW", "LINK_SENT"]\n  ) && rawStatus /= "NEW"', 'accepted-texts'),
    ('other-text-accepted',
     'isCompletableLeadStatus rawStatus =\n  let statusValue = T.strip rawStatus\n  in rawStatus == statusValue && statusValue `elem` ["NEW", "LINK_SENT"]',
     'isCompletableLeadStatus rawStatus = (\n  let statusValue = T.strip rawStatus\n  in rawStatus == statusValue && statusValue `elem` ["NEW", "LINK_SENT"]\n  ) || rawStatus == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isCompletableLeadStatus', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    accepted = z3.Or(fc.hs.same_text(value, lit('LINK_SENT')), fc.hs.same_text(value, lit('NEW')))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 3, text.length <= 9))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('NEW'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('a'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
