#!/usr/bin/env python3
"""Source-derived contract of absoluteUrlPath in TDF.Server.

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

CONTRACT = 'formal/system/server-absolute-url-path-function.json'
SCRIPT = 'scripts/verify-server-absolute-url-path.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('take-while-for-drop-while',
     'absoluteUrlPath uri\n  | "https://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 8 uri)\n  | "http://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 7 uri)\n  | otherwise = Nothing\n  where\n    lowerUri = T.toLower uri\n    pathFromRemainder remainder =\n      let suffix = T.dropWhile (/= \'/\') remainder\n      in if T.null suffix\n           then Nothing\n           else Just (T.takeWhile (\\ch -> ch /= \'?\' && ch /= \'#\') suffix)',
     'absoluteUrlPath uri\n  | "https://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 8 uri)\n  | "http://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 7 uri)\n  | otherwise = Nothing\n  where\n    lowerUri = T.toLower uri\n    pathFromRemainder remainder =\n      let suffix = T.takeWhile (/= \'/\') remainder\n      in if T.null suffix\n           then Nothing\n           else Just (T.takeWhile (\\ch -> ch /= \'?\' && ch /= \'#\') suffix)', 'result-text'),
    ('take-for-drop',
     'absoluteUrlPath uri\n  | "https://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 8 uri)\n  | "http://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 7 uri)\n  | otherwise = Nothing\n  where\n    lowerUri = T.toLower uri\n    pathFromRemainder remainder =\n      let suffix = T.dropWhile (/= \'/\') remainder\n      in if T.null suffix\n           then Nothing\n           else Just (T.takeWhile (\\ch -> ch /= \'?\' && ch /= \'#\') suffix)',
     'absoluteUrlPath uri\n  | "https://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.drop 8 uri)\n  | "http://" `T.isPrefixOf` lowerUri = pathFromRemainder (T.take 7 uri)\n  | otherwise = Nothing\n  where\n    lowerUri = T.toLower uri\n    pathFromRemainder remainder =\n      let suffix = T.dropWhile (/= \'/\') remainder\n      in if T.null suffix\n           then Nothing\n           else Just (T.takeWhile (\\ch -> ch /= \'?\' && ch /= \'#\') suffix)', 'present-only-when'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('absoluteUrlPath', value)
    present, result = found.term
    whole = result
    before = result.offset - text.offset
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    same = lambda run, characters: fc.hs.same_text(fc.hs.Value(run, 'Text'), lit(characters))
    given_needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47),)])
    given_first_character = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((35, 35), (47, 47), (63, 63))]))
    result_allowed = lambda c: z3.Not(z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((35, 35), (63, 63))]))
    result_first_character = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((47, 47),)])
    claims = {
        'present-only-when': z3.And(present, z3.Not(z3.And(text.length >= 8, some(text, given_needed_1), z3.Implies(text.length >= 1, given_first_character(text.at(0)))))),
        'part-of-the-text': z3.And(present, z3.Not(fc.hs.part_of(result, text))),
        'result-text': z3.And(present, z3.Not(z3.And(result.length >= 1, every(result, result_allowed), z3.Implies(result.length >= 1, result_first_character(result.at(0)))))),
    }
    witnesses = {
        'a-result': z3.And(present, same(text, 'HtTp:///'), same(whole, '/')),
        'another-result': z3.And(present, same(text, 'httP:///'), same(whole, '/')),
        'no-result': z3.And(z3.Not(present), same(text, '')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
