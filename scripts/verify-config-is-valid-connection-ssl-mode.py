#!/usr/bin/env python3
"""Source-derived contract of isValidConnectionSslMode in TDF.Config.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
tests of Data.Char are read from the tables of base-4.20.2.0. An unrecognized
shape fails closed. What callers do with the verdict and any normalization
before the call are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/config-is-valid-connection-ssl-mode-function.json'
SCRIPT = 'scripts/verify-config-is-valid-connection-ssl-mode.py'
SOURCE = 'tdf-hq/src/TDF/Config.hs'
MUTATIONS = (
    ('other-text-accepted',
     'isValidConnectionSslMode rawMode =\n  T.toLower (T.strip rawMode)\n    `elem` [ "disable"\n           , "allow"\n           , "prefer"\n           , "require"\n           , "verify-ca"\n           , "verify-full"\n           ]',
     'isValidConnectionSslMode rawMode = (\n  T.toLower (T.strip rawMode)\n    `elem` [ "disable"\n           , "allow"\n           , "prefer"\n           , "require"\n           , "verify-ca"\n           , "verify-full"\n           ]\n  ) || rawMode == ""', 'length-range'),
    ('other-text-accepted-2',
     'isValidConnectionSslMode rawMode =\n  T.toLower (T.strip rawMode)\n    `elem` [ "disable"\n           , "allow"\n           , "prefer"\n           , "require"\n           , "verify-ca"\n           , "verify-full"\n           ]',
     'isValidConnectionSslMode rawMode = (\n  T.toLower (T.strip rawMode)\n    `elem` [ "disable"\n           , "allow"\n           , "prefer"\n           , "require"\n           , "verify-ca"\n           , "verify-full"\n           ]\n  ) || rawMode == " "', 'required-character'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isValidConnectionSslMode', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    tables = fc.hs.unicode_tables()
    needed_1 = lambda c: z3.Not(z3.Or(fc.hs.within(c, tables['predicates']['isSpace'])))
    claims = {
        'length-range': z3.And(holds, z3.Not(text.length >= 5)),
        'required-character': z3.And(holds, z3.Not(some(text, needed_1))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('allow'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('z'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
