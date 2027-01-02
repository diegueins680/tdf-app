#!/usr/bin/env python3
"""Source-derived contract of validateTicketCheckInTicketStatus and parseTicketStatus in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). parseTicketStatus is read from the same module. An unrecognized
shape fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-ticket-check-in-ticket-status-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-ticket-check-in-ticket-status.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateTicketCheckInTicketStatus rawStatus =\n    case parseTicketStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket status is invalid"}',
     'validateTicketCheckInTicketStatus rawStatus =\n    case parseTicketStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket status is invalidx"}', 'other-texts'),
    ('changed-source-2',
     'validateTicketCheckInTicketStatus rawStatus =\n    case parseTicketStatus rawStatus of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket status is invalid"}',
     'validateTicketCheckInTicketStatus rawStatus =\n    case parseTicketStatus (T.drop 1 rawStatus) of\n        Just statusVal -> Right statusVal\n        Nothing -> Left err500{errBody = "Stored ticket status is invalid"}', 'case-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    m.use('parseTicketStatus')
    value = m.text_input('value')
    text = value.term
    found = m.call('validateTicketCheckInTicketStatus', value)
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
        'case-1': z3.And(is_('issued'), z3.Not(z3.And(ok, same(payload, 'issued')))),
        'case-2': z3.And(z3.Not(is_('issued')), z3.Or(is_('checked_in'), is_('checkedin')), z3.Not(z3.And(ok, same(payload, 'checked_in')))),
        'case-3': z3.And(z3.Not(is_('issued')), z3.Not(z3.Or(is_('checked_in'), is_('checkedin'))), z3.Or(is_('canceled'), is_('cancelled')), z3.Not(z3.And(ok, same(payload, 'cancelled')))),
        'case-4': z3.And(z3.Not(is_('issued')), z3.Not(z3.Or(is_('checked_in'), is_('checkedin'))), z3.Not(z3.Or(is_('canceled'), is_('cancelled'))), is_('refunded'), z3.Not(z3.And(ok, same(payload, 'refunded')))),
        'case-5': z3.And(z3.Not(is_('issued')), z3.Not(z3.Or(is_('checked_in'), is_('checkedin'))), z3.Not(z3.Or(is_('canceled'), is_('cancelled'))), z3.Not(is_('refunded')), is_('refund_pending'), z3.Not(z3.And(ok, same(payload, 'refund_pending')))),
        'other-texts': z3.And(z3.Not(is_('issued')), z3.Not(z3.Or(is_('checked_in'), is_('checkedin'))), z3.Not(z3.Or(is_('canceled'), is_('cancelled'))), z3.Not(is_('refunded')), z3.Not(is_('refund_pending')), z3.Not(z3.And(z3.Not(ok), status == 500, same(body, 'Stored ticket status is invalid')))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('issued')), z3.And(ok, same(payload, 'issued'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('checkedin')), z3.And(ok, same(payload, 'checked_in'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('canceled')), z3.And(ok, same(payload, 'cancelled'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
