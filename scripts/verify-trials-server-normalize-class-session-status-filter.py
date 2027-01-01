#!/usr/bin/env python3
"""Source-derived contract of normalizeClassSessionStatusFilter in TDF.Trials.Server.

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

CONTRACT = 'formal/system/trials-server-normalize-class-session-status-filter-function.json'
SCRIPT = 'scripts/verify-trials-server-normalize-class-session-status-filter.py'
SOURCE = 'tdf-hq/src/TDF/Trials/Server.hs'
MUTATIONS = (
    ('changed-literal-1',
     'normalizeClassSessionStatusFilter rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "programada" -> Just "programada"\n    "por-confirmar" -> Just "por-confirmar"\n    "realizada" -> Just "realizada"\n    "cancelada" -> Just "cancelada"\n    _ -> Nothing',
     'normalizeClassSessionStatusFilter rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "programadax" -> Just "programada"\n    "por-confirmar" -> Just "por-confirmar"\n    "realizada" -> Just "realizada"\n    "cancelada" -> Just "cancelada"\n    _ -> Nothing', 'case-1'),
    ('changed-literal-2',
     'normalizeClassSessionStatusFilter rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "programada" -> Just "programada"\n    "por-confirmar" -> Just "por-confirmar"\n    "realizada" -> Just "realizada"\n    "cancelada" -> Just "cancelada"\n    _ -> Nothing',
     'normalizeClassSessionStatusFilter rawStatus =\n  case T.toLower (T.strip rawStatus) of\n    "rogramada" -> Just "programada"\n    "por-confirmar" -> Just "por-confirmar"\n    "realizada" -> Just "realizada"\n    "cancelada" -> Just "cancelada"\n    _ -> Nothing', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('normalizeClassSessionStatusFilter', value)
    has, payload = found.term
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
        'case-1': z3.And(is_('programada'), z3.Not(z3.And(has, same(payload, 'programada')))),
        'case-2': z3.And(z3.Not(is_('programada')), is_('por-confirmar'), z3.Not(z3.And(has, same(payload, 'por-confirmar')))),
        'case-3': z3.And(z3.Not(is_('programada')), z3.Not(is_('por-confirmar')), is_('realizada'), z3.Not(z3.And(has, same(payload, 'realizada')))),
        'case-4': z3.And(z3.Not(is_('programada')), z3.Not(is_('por-confirmar')), z3.Not(is_('realizada')), is_('cancelada'), z3.Not(z3.And(has, same(payload, 'cancelada')))),
        'other-texts': z3.And(z3.Not(is_('programada')), z3.Not(is_('por-confirmar')), z3.Not(is_('realizada')), z3.Not(is_('cancelada')), z3.Not(z3.Not(has))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('programada')), z3.And(has, same(payload, 'programada'))),
        'text-2': z3.And(fc.hs.same_text(value, lit('POr-CoNfIrMaR')), z3.And(has, same(payload, 'por-confirmar'))),
        'text-3': z3.And(fc.hs.same_text(value, lit('realizada')), z3.And(has, same(payload, 'realizada'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
