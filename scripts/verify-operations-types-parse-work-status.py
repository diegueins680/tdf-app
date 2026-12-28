#!/usr/bin/env python3
"""Source-derived contract of parseWorkStatus in TDF.Operations.Types.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. An unrecognized shape
fails closed. What callers do with the outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/operations-types-parse-work-status-function.json'
SCRIPT = 'scripts/verify-operations-types-parse-work-status.py'
SOURCE = 'tdf-hq/src/TDF/Operations/Types.hs'
MUTATIONS = (
    ('changed-literal-1',
     'parseWorkStatus raw = case T.toLower (T.strip raw) of\n  "new" -> Just WorkNew\n  "seen" -> Just WorkSeen\n  "assigned" -> Just WorkAssigned\n  "in_progress" -> Just WorkInProgress\n  "waiting" -> Just WorkWaiting\n  "resolved" -> Just WorkResolved\n  "archived" -> Just WorkArchived\n  _ -> Nothing',
     'parseWorkStatus raw = case T.toLower (T.strip raw) of\n  "newx" -> Just WorkNew\n  "seen" -> Just WorkSeen\n  "assigned" -> Just WorkAssigned\n  "in_progress" -> Just WorkInProgress\n  "waiting" -> Just WorkWaiting\n  "resolved" -> Just WorkResolved\n  "archived" -> Just WorkArchived\n  _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'parseWorkStatus raw = case T.toLower (T.strip raw) of\n  "new" -> Just WorkNew\n  "seen" -> Just WorkSeen\n  "assigned" -> Just WorkAssigned\n  "in_progress" -> Just WorkInProgress\n  "waiting" -> Just WorkWaiting\n  "resolved" -> Just WorkResolved\n  "archived" -> Just WorkArchived\n  _ -> Nothing',
     'parseWorkStatus raw = case T.toLower (T.strip raw) of\n  "ew" -> Just WorkNew\n  "seen" -> Just WorkSeen\n  "assigned" -> Just WorkAssigned\n  "in_progress" -> Just WorkInProgress\n  "waiting" -> Just WorkWaiting\n  "resolved" -> Just WorkResolved\n  "archived" -> Just WorkArchived\n  _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('parseWorkStatus', value)
    has, payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toLower (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    claims = {
        'case-1': z3.And(is_('new'), z3.Not(z3.And(has, payload == m.constructor('WorkNew')))),
        'case-2': z3.And(z3.Not(is_('new')), is_('seen'), z3.Not(z3.And(has, payload == m.constructor('WorkSeen')))),
        'case-3': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), is_('assigned'), z3.Not(z3.And(has, payload == m.constructor('WorkAssigned')))),
        'case-4': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), z3.Not(is_('assigned')), is_('in_progress'), z3.Not(z3.And(has, payload == m.constructor('WorkInProgress')))),
        'case-5': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), z3.Not(is_('assigned')), z3.Not(is_('in_progress')), is_('waiting'), z3.Not(z3.And(has, payload == m.constructor('WorkWaiting')))),
        'case-6': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), z3.Not(is_('assigned')), z3.Not(is_('in_progress')), z3.Not(is_('waiting')), is_('resolved'), z3.Not(z3.And(has, payload == m.constructor('WorkResolved')))),
        'case-7': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), z3.Not(is_('assigned')), z3.Not(is_('in_progress')), z3.Not(is_('waiting')), z3.Not(is_('resolved')), is_('archived'), z3.Not(z3.And(has, payload == m.constructor('WorkArchived')))),
        'other-texts': z3.And(z3.Not(is_('new')), z3.Not(is_('seen')), z3.Not(is_('assigned')), z3.Not(is_('in_progress')), z3.Not(is_('waiting')), z3.Not(is_('resolved')), z3.Not(is_('archived')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('new')), z3.And(has, payload == m.constructor('WorkNew'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('seen')), z3.And(has, payload == m.constructor('WorkSeen'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('assigned')), z3.And(has, payload == m.constructor('WorkAssigned'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
