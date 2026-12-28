#!/usr/bin/env python3
"""Source-derived contract of safeStoredProfileUrlSql in TDF.Server.Directory.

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

CONTRACT = 'formal/system/server-directory-safe-stored-profile-url-sql-function.json'
SCRIPT = 'scripts/verify-server-directory-safe-stored-profile-url-sql.py'
SOURCE = 'tdf-hq/src/TDF/Server/Directory.hs'
MUTATIONS = (
    ('changed-literal-1',
     'safeStoredProfileUrlSql expression =\n  "(strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
     'safeStoredProfileUrlSql expression =\n  "(strpos(x" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"', 'every-text'),
    ('changed-literal-2',
     'safeStoredProfileUrlSql expression =\n  "(strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"',
     'safeStoredProfileUrlSql expression =\n  "strpos(" <> expression <> ",chr(92))=0 AND ((" <> expression <> " ~* \'^https{0,1}://[^[:space:][:cntrl:]]+$\' AND split_part(" <> expression <> ",\'/\',3) NOT LIKE \'%@%\') OR "\n    <> expression <> " ~ \'^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$\'))"', 'every-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('safeStoredProfileUrlSql', value)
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
        'every-text': z3.Not(same_runs(payload, [lit('(strpos('), value, lit(',chr(92))=0 AND (('), value, lit(" ~* '^https{0,1}://[^[:space:][:cntrl:]]+$' AND split_part("), value, lit(",'/',3) NOT LIKE '%@%') OR "), value, lit(" ~ '^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$'))")])),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('')), same(payload, "(strpos(,chr(92))=0 AND (( ~* '^https{0,1}://[^[:space:][:cntrl:]]+$' AND split_part(,'/',3) NOT LIKE '%@%') OR  ~ '^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$'))")),
        'text-2': z3.And(fc.hs.same_text(value, lit('a')), same_runs(payload, [lit('(strpos('), value, lit(',chr(92))=0 AND (('), value, lit(" ~* '^https{0,1}://[^[:space:][:cntrl:]]+$' AND split_part("), value, lit(",'/',3) NOT LIKE '%@%') OR "), value, lit(" ~ '^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$'))")])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
