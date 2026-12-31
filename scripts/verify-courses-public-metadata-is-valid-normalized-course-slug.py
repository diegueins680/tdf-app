#!/usr/bin/env python3
"""Source-derived contract of isValidNormalizedCourseSlug in TDF.Courses.PublicMetadata.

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

CONTRACT = 'formal/system/courses-public-metadata-is-valid-normalized-course-slug-function.json'
SCRIPT = 'scripts/verify-courses-public-metadata-is-valid-normalized-course-slug.py'
SOURCE = 'tdf-hq/src/TDF/Courses/PublicMetadata.hs'
MUTATIONS = (
    ('accepted-text-rejected',
     "isValidNormalizedCourseSlug slug =\n  not (T.null slug) && T.length slug <= 96\n    && T.all isSlugChar slug && T.any isSlugAtom slug\n  where\n    isSlugAtom ch = isAsciiLower ch || isDigit ch\n    isSlugChar ch = isSlugAtom ch || ch == '-'",
     'isValidNormalizedCourseSlug slug = (\n  not (T.null slug) && T.length slug <= 96\n    && T.all isSlugChar slug && T.any isSlugAtom slug\n  ) && slug /= "a"\n  where\n    isSlugAtom ch = isAsciiLower ch || isDigit ch\n    isSlugChar ch = isSlugAtom ch || ch == \'-\'', 'accepted-texts'),
    ('other-text-accepted',
     "isValidNormalizedCourseSlug slug =\n  not (T.null slug) && T.length slug <= 96\n    && T.all isSlugChar slug && T.any isSlugAtom slug\n  where\n    isSlugAtom ch = isAsciiLower ch || isDigit ch\n    isSlugChar ch = isSlugAtom ch || ch == '-'",
     'isValidNormalizedCourseSlug slug = (\n  not (T.null slug) && T.length slug <= 96\n    && T.all isSlugChar slug && T.any isSlugAtom slug\n  ) || slug == ""\n  where\n    isSlugAtom ch = isAsciiLower ch || isDigit ch\n    isSlugChar ch = isSlugAtom ch || ch == \'-\'', 'length-range'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    holds, text = m.call('isValidNormalizedCourseSlug', value).term, value.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    allowed = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((45, 45), (48, 57), (97, 122))])
    needed_1 = lambda c: z3.Or(*[z3.And(c >= low, c <= high) for low, high in ((48, 57), (97, 122))])
    accepted = z3.And(z3.And(text.length >= 1, text.length <= 96), every(text, allowed), some(text, needed_1))
    claims = {
        'accepted-texts': holds != accepted,
        'length-range': z3.And(holds, z3.Not(z3.And(text.length >= 1, text.length <= 96))),
    }
    witnesses = {
        'accepted-text': z3.And(holds, fc.hs.same_text(value, lit('a'))),
        'rejected-text': z3.And(z3.Not(holds), fc.hs.same_text(value, lit('aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'))),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
