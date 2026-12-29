#!/usr/bin/env python3
"""Source-derived contract of validateEventListScope in TDF.Server.SocialEventsHandlers.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
case conversions are read from the tables of text-2.1.3. A refusal is an error
of Servant: its status is the number in the name of the error, and its message
is the body, read as text (a literal body is ASCII, so its bytes are its
characters). An unrecognized shape fails closed. What callers do with the
outcome are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-social-events-handlers-validate-event-list-scope-function.json'
SCRIPT = 'scripts/verify-server-social-events-handlers-validate-event-list-scope.py'
SOURCE = 'tdf-hq/src/TDF/Server/SocialEventsHandlers.hs'
MUTATIONS = (
    ('changed-literal-1',
     'validateEventListScope Nothing = Right "all"\nvalidateEventListScope (Just rawScope) =\n    case T.toCaseFold (T.strip rawScope) of\n        "" -> Right "all"\n        "all" -> Right "all"\n        "subscribed" -> Right "subscribed"\n        "for_you" -> Right "for_you"\n        _ -> Left err400{errBody = "scope must be one of: all, subscribed, for_you"}',
     'validateEventListScope Nothing = Right "allx"\nvalidateEventListScope (Just rawScope) =\n    case T.toCaseFold (T.strip rawScope) of\n        "" -> Right "all"\n        "all" -> Right "all"\n        "subscribed" -> Right "subscribed"\n        "for_you" -> Right "for_you"\n        _ -> Left err400{errBody = "scope must be one of: all, subscribed, for_you"}', 'no-text'),
    ('changed-literal-2',
     'validateEventListScope Nothing = Right "all"\nvalidateEventListScope (Just rawScope) =\n    case T.toCaseFold (T.strip rawScope) of\n        "" -> Right "all"\n        "all" -> Right "all"\n        "subscribed" -> Right "subscribed"\n        "for_you" -> Right "for_you"\n        _ -> Left err400{errBody = "scope must be one of: all, subscribed, for_you"}',
     'validateEventListScope Nothing = Right "all"\nvalidateEventListScope (Just rawScope) =\n    case T.toCaseFold (T.strip rawScope) of\n        "x" -> Right "all"\n        "all" -> Right "all"\n        "subscribed" -> Right "subscribed"\n        "for_you" -> Right "for_you"\n        _ -> Left err400{errBody = "scope must be one of: all, subscribed, for_you"}', 'case-1'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    optional = m.optional_text_input('value')
    given, text = optional.term
    value = fc.hs.Value(text, 'Text')
    found = m.call('validateEventListScope', optional)
    ok, payload, status, body = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('T.toCaseFold (T.strip t)', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'no-text': z3.And(z3.Not(given), z3.Not(z3.And(ok, same(payload, 'all')))),
        'case-1': z3.And(given, z3.And(z3.Or(is_(''), is_('all')), z3.Not(z3.And(ok, same(payload, 'all'))))),
        'case-2': z3.And(given, z3.And(z3.Not(z3.Or(is_(''), is_('all'))), is_('subscribed'), z3.Not(z3.And(ok, same(payload, 'subscribed'))))),
        'case-3': z3.And(given, z3.And(z3.Not(z3.Or(is_(''), is_('all'))), z3.Not(is_('subscribed')), is_('for_you'), z3.Not(z3.And(ok, same(payload, 'for_you'))))),
        'other-texts': z3.And(given, z3.And(z3.Not(z3.Or(is_(''), is_('all'))), z3.Not(is_('subscribed')), z3.Not(is_('for_you')), z3.Not(z3.And(z3.Not(ok), status == 400, same(body, 'scope must be one of: all, subscribed, for_you'))))),
    }
    witnesses = {
        'text-1': z3.And(given, fc.hs.same_text(value, lit('')), z3.And(ok, same(payload, 'all'))),
        'text-2': z3.And(given, fc.hs.same_text(value, lit('subscribed')), z3.And(ok, same(payload, 'subscribed'))),
        'text-3': z3.And(given, fc.hs.same_text(value, lit('fOR_YoU')), z3.And(ok, same(payload, 'for_you'))),
        'no-text': z3.And(z3.Not(given), z3.And(ok, same(payload, 'all'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
