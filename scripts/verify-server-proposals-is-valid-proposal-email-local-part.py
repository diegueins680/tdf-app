#!/usr/bin/env python3
"""Source-derived contract of isValidProposalEmailLocalPart and isValidProposalEmailLocalChar and maxProposalEmailLocalPartLength in TDF.ServerProposals.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point.
isValidProposalEmailLocalChar, maxProposalEmailLocalPartLength are read from
the same module. An unrecognized shape fails closed. What callers do with the
verdict and any normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-proposals-is-valid-proposal-email-local-part-function.json'
SCRIPT = 'scripts/verify-server-proposals-is-valid-proposal-email-local-part.py'
SOURCE = 'tdf-hq/src/TDF/ServerProposals.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     'isValidProposalEmailLocalPart localPart =\n  not (T.null localPart)\n    && T.length localPart <= maxProposalEmailLocalPartLength\n    && not (T.isPrefixOf "." localPart)\n    && not (T.isSuffixOf "." localPart)\n    && not (".." `T.isInfixOf` localPart)\n    && T.all isValidProposalEmailLocalChar localPart',
     'isValidProposalEmailLocalPart localPart = (\n  not (T.null localPart)\n    && T.length localPart <= maxProposalEmailLocalPartLength\n    && not (T.isPrefixOf "." localPart)\n    && not (T.isSuffixOf "." localPart)\n    && not (".." `T.isInfixOf` localPart)\n    && T.all isValidProposalEmailLocalChar localPart\n  ) && localPart /= "a"', 'accepted-texts'),
    ('other-text-accepted',
     'isValidProposalEmailLocalPart localPart =\n  not (T.null localPart)\n    && T.length localPart <= maxProposalEmailLocalPartLength\n    && not (T.isPrefixOf "." localPart)\n    && not (T.isSuffixOf "." localPart)\n    && not (".." `T.isInfixOf` localPart)\n    && T.all isValidProposalEmailLocalChar localPart',
     'isValidProposalEmailLocalPart localPart = (\n  not (T.null localPart)\n    && T.length localPart <= maxProposalEmailLocalPartLength\n    && not (T.isPrefixOf "." localPart)\n    && not (T.isSuffixOf "." localPart)\n    && not (".." `T.isInfixOf` localPart)\n    && T.all isValidProposalEmailLocalChar localPart\n  ) || localPart == ""', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('isValidProposalEmailLocalChar')
    m.use('maxProposalEmailLocalPartLength')
    value = m.text_input('value')
    holds, text = m.call('isValidProposalEmailLocalPart', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((33, 33), (35, 39), (42, 43), (45, 57), (61, 61), (63, 63), (94, 126))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 64), every(text, allowed), z3.Not(fc.hs.starts(text, lit('.'))), z3.Not(fc.hs.ends(text, lit('.'))), z3.Not(m.texts.contains(text, lit('..'))))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 64))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
