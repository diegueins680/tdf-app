#!/usr/bin/env python3
"""Source-derived contract of hasAmbiguousInstagramUsernameDots in TDF.ServerInstagramOAuth.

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

CONTRACT = 'formal/system/server-instagram-o-auth-has-ambiguous-instagram-username-dots-function.json'
SCRIPT = 'scripts/verify-server-instagram-o-auth-has-ambiguous-instagram-username-dots.py'
SOURCE = 'tdf-hq/src/TDF/ServerInstagramOAuth.hs'
MUTATIONS = (
    ('other-text-accepted',
     'hasAmbiguousInstagramUsernameDots username =\n  "." `T.isPrefixOf` username\n    || "." `T.isSuffixOf` username\n    || ".." `T.isInfixOf` username',
     'hasAmbiguousInstagramUsernameDots username = (\n  "." `T.isPrefixOf` username\n    || "." `T.isSuffixOf` username\n    || ".." `T.isInfixOf` username\n  ) || username == ""', 'fixed-part'),
    ('second-text-accepted',
     'hasAmbiguousInstagramUsernameDots username =\n  "." `T.isPrefixOf` username\n    || "." `T.isSuffixOf` username\n    || ".." `T.isInfixOf` username',
     'hasAmbiguousInstagramUsernameDots username = (\n  "." `T.isPrefixOf` username\n    || "." `T.isSuffixOf` username\n    || ".." `T.isInfixOf` username\n  ) || username == "a"', 'fixed-part'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('hasAmbiguousInstagramUsernameDots', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    claims = {
        'fixed-part': z3.And(holds, z3.Not(m.texts.contains(text, lit('.')))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('.'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('b'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
