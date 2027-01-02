#!/usr/bin/env python3
"""Source-derived contract of validateStoredTicketOrderStatus and parseTicketOrderStatus in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). parseTicketOrderStatus is read from the same module. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-stored-ticket-order-status-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-stored-ticket-order-status.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateStoredTicketOrderStatus Nothing =\n    Left err500{errBody = "Ticket order could not be loaded"}\nvalidateStoredTicketOrderStatus (Just rawStatus) =\n    case parseTicketOrderStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket order status is invalid"}',
     'validateStoredTicketOrderStatus Nothing =\n    Left err500{errBody = "Ticket order could not be loadedx"}\nvalidateStoredTicketOrderStatus (Just rawStatus) =\n    case parseTicketOrderStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket order status is invalid"}', 'no-text'),
    ('changed-literal-2',
     'validateStoredTicketOrderStatus Nothing =\n    Left err500{errBody = "Ticket order could not be loaded"}\nvalidateStoredTicketOrderStatus (Just rawStatus) =\n    case parseTicketOrderStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket order status is invalid"}',
     'validateStoredTicketOrderStatus Nothing =\n    Left err500{errBody = "Ticket order could not be loaded"}\nvalidateStoredTicketOrderStatus (Just rawStatus) =\n    case parseTicketOrderStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket order status is invalidx"}', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('parseTicketOrderStatus')
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validateStoredTicketOrderStatus', optional)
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
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(z3.Not(ok), status == 500, same(body, 'Ticket order could not be loaded')))),
        'case-1': z3.And(given, z3.And(is_('pending'), z3.Not(z3.And(ok, same(payload, 'pending'))))),
        'case-2': z3.And(given, z3.And(z3.Not(is_('pending')), is_('paid'), z3.Not(z3.And(ok, same(payload, 'paid'))))),
        'case-3': z3.And(given, z3.And(z3.Not(is_('pending')), z3.Not(is_('paid')), z3.Or(is_('canceled'), is_('cancelled')), z3.Not(z3.And(ok, same(payload, 'cancelled'))))),
        'case-4': z3.And(given, z3.And(z3.Not(is_('pending')), z3.Not(is_('paid')), z3.Not(z3.Or(is_('canceled'), is_('cancelled'))), is_('refunded'), z3.Not(z3.And(ok, same(payload, 'refunded'))))),
        'other-texts': z3.And(given, z3.And(z3.Not(is_('pending')), z3.Not(is_('paid')), z3.Not(z3.Or(is_('canceled'), is_('cancelled'))), z3.Not(is_('refunded')), z3.Not(z3.And(z3.Not(ok), status == 500, same(body, 'Stored ticket order status is invalid'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('pending')), z3.And(ok, same(payload, 'pending'))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('paid')), z3.And(ok, same(payload, 'paid'))),
        'text-3': z3.And(given, fc.hs.same_text(value, lit('canceled')), z3.And(ok, same(payload, 'cancelled'))),
        'no-text': z3.And(z3.Not(given), z3.And(z3.Not(ok), status == 500, same(body, 'Ticket order could not be loaded'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
