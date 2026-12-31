#!/usr/bin/env python3
"""Source-derived contract of activeOfferSql in TDF.Server.Directory.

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

CONTRACT = 'formal/system/server-directory-active-offer-sql-function.json'
SCRIPT = 'scripts/verify-server-directory-active-offer-sql.py'
SOURCE = 'tdf-hq/src/TDF/Server/Directory.hs'
MUTATIONS = (
    ('changed-literal-1',
     'activeOfferSql alias =\n  alias <> ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"',
     'activeOfferSql alias =\n  alias <> ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (x" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"', 'every-text'),
    ('changed-literal-2',
     'activeOfferSql alias =\n  alias <> ".status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"',
     'activeOfferSql alias =\n  alias <> "status IN (\'submitted\',\'viewed\',\'shortlisted\',\'countered_by_author\',\'countered_by_applicant\') AND (" <> alias <> ".offer_expires_at IS NULL OR " <> alias <> ".offer_expires_at>now())"', 'every-text'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('activeOfferSql', value)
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
        'every-text': z3.Not(same_runs(payload, [value, lit(".status IN ('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') AND ("), value, lit('.offer_expires_at IS NULL OR '), value, lit('.offer_expires_at>now())')])),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('')), same(payload, ".status IN ('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') AND (.offer_expires_at IS NULL OR .offer_expires_at>now())")),
        'text-2': z3.And(fc.hs.same_text(value, lit('a')), same_runs(payload, [value, lit(".status IN ('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') AND ("), value, lit('.offer_expires_at IS NULL OR '), value, lit('.offer_expires_at>now())')])),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
