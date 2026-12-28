#!/usr/bin/env python3
"""Source-derived contract of isSitemapDocument in TDF.Services.EventDiscoveryLinkedData.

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

CONTRACT = 'formal/system/services-event-discovery-linked-data-is-sitemap-document-function.json'
SCRIPT = 'scripts/verify-services-event-discovery-linked-data-is-sitemap-document.py'
SOURCE = 'tdf-hq/src/TDF/Services/EventDiscoveryLinkedData.hs'
MUTATIONS = (
    ('other-text-accepted',
     'isSitemapDocument document =\n  let prefix = T.take 2000 document\n   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix',
     'isSitemapDocument document = (\n  let prefix = T.take 2000 document\n   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix\n  ) || document == ""', 'length-range'),
    ('second-text-accepted',
     'isSitemapDocument document =\n  let prefix = T.take 2000 document\n   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix',
     'isSitemapDocument document = (\n  let prefix = T.take 2000 document\n   in "<urlset" `T.isInfixOf` prefix || "<sitemapindex" `T.isInfixOf` prefix\n  ) || document == "a"', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isSitemapDocument', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    claims = {
        'length-range': z3.And(holds, z3.Not(text.length >= 7)),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('<urlset0'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('0'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
