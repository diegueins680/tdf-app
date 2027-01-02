#!/usr/bin/env python3
"""Source-derived contract of parseDomoQuoteState in TDF.Commerce.DomoQuotes.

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

CONTRACT = 'formal/system/commerce-domo-quotes-parse-domo-quote-state-function.json'
SCRIPT = 'scripts/verify-commerce-domo-quotes-parse-domo-quote-state.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/DomoQuotes.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseDomoQuoteState raw = case T.toLower (T.strip raw) of\n  "draft" -> Right DomoDraft\n  "sent" -> Right DomoSent\n  "viewed" -> Right DomoViewed\n  "accepted" -> Right DomoAccepted\n  "deposit_due" -> Right DomoDepositDue\n  "deposit_paid" -> Right DomoDepositPaid\n  "in_progress" -> Right DomoInProgress\n  "balance_due" -> Right DomoBalanceDue\n  "completed" -> Right DomoCompleted\n  "cancelled" -> Right DomoCancelled\n  "expired" -> Right DomoExpired\n  _ -> Left "Unknown Domo quote state"',
     'parseDomoQuoteState raw = case T.toLower (T.strip raw) of\n  "draftx" -> Right DomoDraft\n  "sent" -> Right DomoSent\n  "viewed" -> Right DomoViewed\n  "accepted" -> Right DomoAccepted\n  "deposit_due" -> Right DomoDepositDue\n  "deposit_paid" -> Right DomoDepositPaid\n  "in_progress" -> Right DomoInProgress\n  "balance_due" -> Right DomoBalanceDue\n  "completed" -> Right DomoCompleted\n  "cancelled" -> Right DomoCancelled\n  "expired" -> Right DomoExpired\n  _ -> Left "Unknown Domo quote state"', 'case-1'),
    ('changed-literal-2',
     'parseDomoQuoteState raw = case T.toLower (T.strip raw) of\n  "draft" -> Right DomoDraft\n  "sent" -> Right DomoSent\n  "viewed" -> Right DomoViewed\n  "accepted" -> Right DomoAccepted\n  "deposit_due" -> Right DomoDepositDue\n  "deposit_paid" -> Right DomoDepositPaid\n  "in_progress" -> Right DomoInProgress\n  "balance_due" -> Right DomoBalanceDue\n  "completed" -> Right DomoCompleted\n  "cancelled" -> Right DomoCancelled\n  "expired" -> Right DomoExpired\n  _ -> Left "Unknown Domo quote state"',
     'parseDomoQuoteState raw = case T.toLower (T.strip raw) of\n  "raft" -> Right DomoDraft\n  "sent" -> Right DomoSent\n  "viewed" -> Right DomoViewed\n  "accepted" -> Right DomoAccepted\n  "deposit_due" -> Right DomoDepositDue\n  "deposit_paid" -> Right DomoDepositPaid\n  "in_progress" -> Right DomoInProgress\n  "balance_due" -> Right DomoBalanceDue\n  "completed" -> Right DomoCompleted\n  "cancelled" -> Right DomoCancelled\n  "expired" -> Right DomoExpired\n  _ -> Left "Unknown Domo quote state"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseDomoQuoteState', value)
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
        'case-1': z3.And(is_('draft'), z3.Not(z3.And(ok, payload == m.constructor('DomoDraft')))),
        'case-2': z3.And(z3.Not(is_('draft')), is_('sent'), z3.Not(z3.And(ok, payload == m.constructor('DomoSent')))),
        'case-3': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), is_('viewed'), z3.Not(z3.And(ok, payload == m.constructor('DomoViewed')))),
        'case-4': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), is_('accepted'), z3.Not(z3.And(ok, payload == m.constructor('DomoAccepted')))),
        'case-5': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), is_('deposit_due'), z3.Not(z3.And(ok, payload == m.constructor('DomoDepositDue')))),
        'case-6': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), is_('deposit_paid'), z3.Not(z3.And(ok, payload == m.constructor('DomoDepositPaid')))),
        'case-7': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), is_('in_progress'), z3.Not(z3.And(ok, payload == m.constructor('DomoInProgress')))),
        'case-8': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), z3.Not(is_('in_progress')), is_('balance_due'), z3.Not(z3.And(ok, payload == m.constructor('DomoBalanceDue')))),
        'case-9': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), is_('completed'), z3.Not(z3.And(ok, payload == m.constructor('DomoCompleted')))),
        'case-10': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), is_('cancelled'), z3.Not(z3.And(ok, payload == m.constructor('DomoCancelled')))),
        'case-11': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('cancelled')), is_('expired'), z3.Not(z3.And(ok, payload == m.constructor('DomoExpired')))),
        'other-texts': z3.And(z3.Not(is_('draft')), z3.Not(is_('sent')), z3.Not(is_('viewed')), z3.Not(is_('accepted')), z3.Not(is_('deposit_due')), z3.Not(is_('deposit_paid')), z3.Not(is_('in_progress')), z3.Not(is_('balance_due')), z3.Not(is_('completed')), z3.Not(is_('cancelled')), z3.Not(is_('expired')), z3.Not(z3.And(z3.Not(ok), status == -1, same(body, 'Unknown Domo quote state')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('draft')), z3.And(ok, payload == m.constructor('DomoDraft'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('sent')), z3.And(ok, payload == m.constructor('DomoSent'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('viewed')), z3.And(ok, payload == m.constructor('DomoViewed'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
