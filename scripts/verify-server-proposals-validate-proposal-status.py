#!/usr/bin/env python3
"""Source-derived contract of validateProposalStatus and normalizeProposalStatus in TDF.ServerProposals.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). normalizeProposalStatus is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-proposals-validate-proposal-status-function.json'
SCRIPT = 'scripts/verify-server-proposals-validate-proposal-status.py'
SOURCE = 'tdf-hq/src/TDF/ServerProposals.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateProposalStatus Nothing = Right "draft"\nvalidateProposalStatus (Just rawStatus) =\n  case normalizeProposalStatus rawStatus of\n    Just statusVal -> Right statusVal\n    Nothing ->\n      Left err400 { errBody = "status must be one of: draft, sent" }',
     'validateProposalStatus Nothing = Right "draftx"\nvalidateProposalStatus (Just rawStatus) =\n  case normalizeProposalStatus rawStatus of\n    Just statusVal -> Right statusVal\n    Nothing ->\n      Left err400 { errBody = "status must be one of: draft, sent" }', 'no-text'),
    ('changed-literal-2',
     'validateProposalStatus Nothing = Right "draft"\nvalidateProposalStatus (Just rawStatus) =\n  case normalizeProposalStatus rawStatus of\n    Just statusVal -> Right statusVal\n    Nothing ->\n      Left err400 { errBody = "status must be one of: draft, sent" }',
     'validateProposalStatus Nothing = Right "draft"\nvalidateProposalStatus (Just rawStatus) =\n  case normalizeProposalStatus rawStatus of\n    Just statusVal -> Right statusVal\n    Nothing ->\n      Left err400 { errBody = "status must be one of: draft, sentx" }', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('normalizeProposalStatus')
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validateProposalStatus', optional)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(ok, same(payload, 'draft')))),
        'case-1': z3.And(given, z3.And(is_('draft'), z3.Not(z3.And(ok, same(payload, 'draft'))))),
        'case-2': z3.And(given, z3.And(z3.Not(is_('draft')), is_('sent'), z3.Not(z3.And(ok, same(payload, 'sent'))))),
        'other-texts': z3.And(given, z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'status must be one of: draft, sent'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('draft')), z3.And(ok, same(payload, 'draft'))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('sent')), z3.And(ok, same(payload, 'sent'))),
        'text-3': z3.And(given, fc.hs.same_text(value, lit('a')), z3.And(z3.Not(ok), status == 400, same(body, 'status must be one of: draft, sent'))),
        'no-text': z3.And(z3.Not(given), z3.And(ok, same(payload, 'draft'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
