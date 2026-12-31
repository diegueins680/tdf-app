#!/usr/bin/env python3
"""Source-derived contract of facetCounts in TDF.ServerRadio.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-radio-facet-counts-function.json'
SCRIPT = 'scripts/verify-server-radio-facet-counts.py'
SOURCE = 'tdf-hq/src/TDF/ServerRadio.hs'
MUTATIONS = (
    ('changed-literal-1',
     'facetCounts query =\n  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM ("\n  <> query <> ") facet),\'[]\'::jsonb)"',
     'facetCounts query =\n  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM (x"\n  <> query <> ") facet),\'[]\'::jsonb)"', 'every-text'),
    ('changed-literal-2',
     'facetCounts query =\n  "coalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM ("\n  <> query <> ") facet),\'[]\'::jsonb)"',
     'facetCounts query =\n  "oalesce((SELECT jsonb_agg(jsonb_build_object(\'id\',id,\'count\',total) ORDER BY total DESC,id) FROM ("\n  <> query <> ") facet),\'[]\'::jsonb)"', 'every-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('facetCounts', value)
    payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('t', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'every-text': z3.Not(same_runs(payload, [lit("coalesce((SELECT jsonb_agg(jsonb_build_object('id',id,'count',total) ORDER BY total DESC,id) FROM ("), value, lit(") facet),'[]'::jsonb)")])),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('')), same(payload, "coalesce((SELECT jsonb_agg(jsonb_build_object('id',id,'count',total) ORDER BY total DESC,id) FROM () facet),'[]'::jsonb)")),
        'text-2': z3.And(fc.hs.same_text(value, lit(' ')), same_runs(payload, [lit("coalesce((SELECT jsonb_agg(jsonb_build_object('id',id,'count',total) ORDER BY total DESC,id) FROM ("), value, lit(") facet),'[]'::jsonb)")])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
