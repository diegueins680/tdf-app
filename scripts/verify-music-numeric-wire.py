#!/usr/bin/env python3
"""Source-derived contract of the numeric branch of TDF.MusicRelease.Money.musicMinorUnitsJSON.

The guard of the encoder and the bound it names are read from the pinned
Haskell source, and the BETWEEN bounds from the pinned SQL function; an
unrecognized shape fails closed. Amounts are signed 64-bit values and binary64
is IEEE 754 double precision with round-to-nearest-even conversion.
"""
import argparse
from pathlib import Path
import re
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/music-numeric-wire.json'
SCRIPT = 'scripts/verify-music-numeric-wire.py'
HASKELL = 'tdf-hq/src/TDF/MusicRelease/Money.hs'
SQL = 'tdf-hq/sql/2026-10-15_music_exact_minor_units.sql'
MAX = 2**63 - 1


def normalize(text):
    return ' '.join(text.split())


def haskell_guard(source):
    """(guard text, bound) of the complete recognized encoder."""
    bounds = re.findall(r'(?m)^maxNumericMinor :: Int64\nmaxNumericMinor = ([0-9]+)\n', source)
    if len(bounds) != 1 or len(re.findall(r'(?m)^maxNumericMinor\b', source)) != 2:
        raise ValueError('Unsupported money bound declaration')
    parts = source.split('musicMinorUnitsJSON :: Int64 -> Value\n')
    if len(parts) != 2 or '\nparseMusicMinorUnits ::' not in parts[1]:
        raise ValueError('Unsupported Haskell money encoder')
    body = normalize(parts[1].split('\nparseMusicMinorUnits ::', 1)[0])
    match = re.fullmatch(r'musicMinorUnitsJSON amount \| (.+?) = Number \(fromIntegral amount\) '
                         r'\| otherwise = String \(T\.pack \(show amount\)\)', body)
    if not match:
        raise ValueError('Unsupported Haskell money encoding shape')
    bound = int(bounds[0])
    if not 0 < bound <= MAX:
        raise ValueError('Unsupported signed Int64 money bound')
    return match[1], bound


def lower_guard(text, bound, amount):
    """Conjunction of comparisons of amount with the bound or its Int64 negation."""
    import z3
    limit = z3.BitVecVal(bound, 64)
    clauses = []
    for clause in text.split('&&'):
        match = re.fullmatch(r'\s*amount (<=|<|>=|>) (negate )?maxNumericMinor\s*', clause)
        if not match:
            raise ValueError('Unsupported guard clause: ' + clause)
        value = -limit if match[2] else limit  # Int64 negation, as in the source.
        clauses.append({'<': amount < value, '<=': amount <= value,
                        '>': amount > value, '>=': amount >= value}[match[1]])
    return z3.And(*clauses)


def sql_guard(sql, amount):
    import z3
    text = normalize('\n'.join(line.split('--', 1)[0] for line in sql.splitlines())).lower()
    match = re.fullmatch(r'create or replace function public\.music_minor_units_json\(amount bigint\) '
                         r'returns jsonb language sql immutable strict parallel safe as \$\$ '
                         r'select case when amount between (-?[0-9]+) and (-?[0-9]+) '
                         r'then to_jsonb\(amount\) else to_jsonb\(amount::text\) end \$\$;', text)
    if not match:
        raise ValueError('Unsupported SQL money encoding shape')
    low, high = int(match[1]), int(match[2])
    if not -MAX - 1 <= low <= MAX or not -MAX - 1 <= high <= MAX:
        raise ValueError('Unsupported SQL bigint bound')
    return z3.And(amount >= z3.BitVecVal(low, 64), amount <= z3.BitVecVal(high, 64))


def problems(sources):
    import z3
    amount = z3.BitVec('amount_minor', 64)
    binary64 = z3.fpSignedToFP(z3.RNE(), amount, z3.Float64())
    # Normative statement, independent of the source: the nearest binary64 value is the amount itself.
    exact = z3.fpToSBV(z3.RTZ(), binary64, z3.BitVecSort(64)) == amount

    def claims(haskell, sql):
        text, bound = haskell_guard(haskell)
        numeric = lower_guard(text, bound, amount)
        return numeric, bound, {'numeric-exact': z3.And(numeric, z3.Not(exact)),
                                'sql-agreement': z3.Xor(numeric, sql_guard(sql, amount))}
    haskell, sql = sources[HASKELL], sources[SQL]
    numeric, bound, obligations = claims(haskell, sql)
    for name, formula in obligations.items():
        yield name, formula, 'unsat'
    yield 'witness-upper-bound', z3.And(amount == bound, numeric, exact), 'sat'
    yield 'witness-lower-bound', z3.And(amount == -bound, numeric, exact), 'sat'
    yield 'witness-text-branch', z3.And(z3.Not(numeric), z3.Not(exact)), 'sat'
    wider = str(2**53 + 1)
    mutations = (
        ('wider-bound', haskell.replace('maxNumericMinor = ' + str(bound), 'maxNumericMinor = ' + wider), sql, 'numeric-exact'),
        ('no-lower-guard', haskell.replace('amount >= negate maxNumericMinor && amount <= maxNumericMinor =',
                                           'amount <= maxNumericMinor ='), sql, 'numeric-exact'),
        ('database-bound', haskell, sql.replace(str(bound), wider), 'sql-agreement'),
    )
    for name, changed, changed_sql, claim in mutations:
        if (changed, changed_sql) == (haskell, sql):
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, claims(changed, changed_sql)[2][claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'QF_BVFP', problems))
