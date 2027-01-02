#!/usr/bin/env python3
"""Source-derived contract of parseManualReviewAction in TDF.Server.TicketManualPayments.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is a text,
its message; the translator writes -1 where an error would have its status. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-ticket-manual-payments-parse-manual-review-action-function.json'
SCRIPT = 'scripts/verify-server-ticket-manual-payments-parse-manual-review-action.py'
SOURCE = 'tdf-hq/src/TDF/Server/TicketManualPayments.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseManualReviewAction raw = case T.toLower (T.strip raw) of\n  "approve" -> Right ManualApprove\n  "reject" -> Right ManualReject\n  _ -> Left "Review action must be approve or reject"',
     'parseManualReviewAction raw = case T.toLower (T.strip raw) of\n  "approvex" -> Right ManualApprove\n  "reject" -> Right ManualReject\n  _ -> Left "Review action must be approve or reject"', 'case-1'),
    ('changed-literal-2',
     'parseManualReviewAction raw = case T.toLower (T.strip raw) of\n  "approve" -> Right ManualApprove\n  "reject" -> Right ManualReject\n  _ -> Left "Review action must be approve or reject"',
     'parseManualReviewAction raw = case T.toLower (T.strip raw) of\n  "pprove" -> Right ManualApprove\n  "reject" -> Right ManualReject\n  _ -> Left "Review action must be approve or reject"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseManualReviewAction', value)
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
        'case-1': z3.And(is_('approve'), z3.Not(z3.And(ok, payload == m.constructor('ManualApprove')))),
        'case-2': z3.And(z3.Not(is_('approve')), is_('reject'), z3.Not(z3.And(ok, payload == m.constructor('ManualReject')))),
        'other-texts': z3.And(z3.Not(is_('approve')), z3.Not(is_('reject')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Review action must be approve or reject')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('approve')), z3.And(ok, payload == m.constructor('ManualApprove'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('reject')), z3.And(ok, payload == m.constructor('ManualReject'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('')), z3.And(z3.Not(ok), status == -1, same(body, 'Review action must be approve or reject'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
