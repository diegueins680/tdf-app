#!/usr/bin/env python3
"""Source-derived contract of stripOuterAsciiSpaces in TDF.ServerAuth.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. The
result is read as a part of the input: where it starts and how long it is. An
unrecognized shape fails closed. What callers do with the result are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-auth-strip-outer-ascii-spaces-function.json'
SCRIPT = 'scripts/verify-server-auth-strip-outer-ascii-spaces.py'
SOURCE = 'tdf-hq/src/TDF/ServerAuth.hs'
MUTATIONS = (
    ('drop-while-for-drop-around',
     "stripOuterAsciiSpaces =\n  T.dropAround (== ' ')",
     "stripOuterAsciiSpaces =\n  T.dropWhile (== ' ')", 'result-text'),
    ('drop-while-end-for-drop-around',
     "stripOuterAsciiSpaces =\n  T.dropAround (== ' ')",
     "stripOuterAsciiSpaces =\n  T.dropWhileEnd (== ' ')", 'only-such-part'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('stripOuterAsciiSpaces', value)
    present, result = z3.BoolVal(True), found.term
    whole = result
    before = result.offset - text.offset
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    same = lambda run, characters: fc.hs.same_text(fc.hs.Value(run, 'Text'), lit(characters))
    other_before, other_length = z3.Int('other_before'), z3.Int('other_length')
    other = fc.hs.Slice(text.base, text.offset + other_before, other_length)
    dropped_before = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    dropped_after = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)])
    result_first_character = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)]))
    result_last_character = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((32, 32),)]))
    claims = {
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'dropped-characters': z3.And(present, z3.Not(z3.And(every(text, dropped_before, last=before), every(text, dropped_after, first=before + result.length)))),
        'result-text': z3.And(present, z3.Not(z3.And(z3.Implies(result.length >= 1, result_first_character(result.at(0))), z3.Implies(result.length >= 1, result_last_character(result.at(result.length - 1)))))),
        'only-such-part': z3.And(present, z3.And(other_before >= 0, other_length >= 0, other_before + other_length <= text.length, z3.And(every(text, dropped_before, last=other_before), every(text, dropped_after, first=other_before + other_length)), z3.Implies(other.length >= 1, result_first_character(other.at(0))), z3.Implies(other.length >= 1, result_last_character(other.at(other.length - 1)))), z3.Not(z3.And(other_length == result.length, z3.Or(other_length == 0, other_before == before)))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'a '), same(whole, 'a')),
        'another-result': z3.And(present, same(text, '0'), same(whole, '0')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
