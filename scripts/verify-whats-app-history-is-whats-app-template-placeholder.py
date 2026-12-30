#!/usr/bin/env python3
"""Source-derived contract of isWhatsAppTemplatePlaceholder in TDF.WhatsApp.History.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the verdict and any
normalization before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/whats-app-history-is-whats-app-template-placeholder-function.json'
SCRIPT = 'scripts/verify-whats-app-history-is-whats-app-template-placeholder.py'
SOURCE = 'tdf-hq/src/TDF/WhatsApp/History.hs'
MUTATIONS = (
    ('other-text-accepted',
     'isWhatsAppTemplatePlaceholder rawBody =\n  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n  where\n    body = T.strip rawBody',
     'isWhatsAppTemplatePlaceholder rawBody = (\n  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n  ) || rawBody == "}[template "\n  where\n    body = T.strip rawBody', 'fixed-part'),
    ('second-text-accepted',
     'isWhatsAppTemplatePlaceholder rawBody =\n  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n  where\n    body = T.strip rawBody',
     'isWhatsAppTemplatePlaceholder rawBody = (\n  "[template " `T.isPrefixOf` body && "]" `T.isSuffixOf` body && not (T.any (== \'\\n\') body)\n  ) || rawBody == "[template "\n  where\n    body = T.strip rawBody', 'fixed-part'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isWhatsAppTemplatePlaceholder', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    claims = {
        'fixed-part': z3.And(holds, z3.Not(z3.Not(fc.hs.ends(text, lit('[template '))))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('[template ]'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit(''))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
