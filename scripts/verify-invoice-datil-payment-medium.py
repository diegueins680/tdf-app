#!/usr/bin/env python3
"""Source-derived contract of paymentMedium in TDF.Invoice.Datil.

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

CONTRACT = 'formal/system/invoice-datil-payment-medium-function.json'
SCRIPT = 'scripts/verify-invoice-datil-payment-medium.py'
SOURCE = 'tdf-hq/src/TDF/Invoice/Datil.hs'
MUTATIONS = (
    ('changed-literal-1',
     'paymentMedium "bank_transfer" = "transferencia"\npaymentMedium "datafast" = "tarjeta_credito"\npaymentMedium _ = "otros"',
     'paymentMedium "bank_transferx" = "transferencia"\npaymentMedium "datafast" = "tarjeta_credito"\npaymentMedium _ = "otros"', 'case-1'),
    ('changed-literal-2',
     'paymentMedium "bank_transfer" = "transferencia"\npaymentMedium "datafast" = "tarjeta_credito"\npaymentMedium _ = "otros"',
     'paymentMedium "ank_transfer" = "transferencia"\npaymentMedium "datafast" = "tarjeta_credito"\npaymentMedium _ = "otros"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('paymentMedium', value)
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
        'case-1': z3.And(is_('bank_transfer'), z3.Not(same(payload, 'transferencia'))),
        'case-2': z3.And(z3.Not(is_('bank_transfer')), is_('datafast'), z3.Not(same(payload, 'tarjeta_credito'))),
        'other-texts': z3.And(z3.Not(is_('bank_transfer')), z3.Not(is_('datafast')), z3.Not(same(payload, 'otros'))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('bank_transfer')), same(payload, 'transferencia')),
        'text-2': z3.And(fc.hs.same_text(value, lit('datafast')), same(payload, 'tarjeta_credito')),
        'text-3': z3.And(fc.hs.same_text(value, lit('')), same(payload, 'otros')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
