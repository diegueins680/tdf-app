"""Shared producer for small source-derived SMT suites admitted by verification-report.py.

A suite supplies its contract path, its own script path and a generator of
(identity, formula, expected) problems built from the pinned source bytes.
Unknown, timeout, changed sources and failed replay never yield PROVEN.
"""
from datetime import datetime, timezone
import hashlib
import json
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent.parent
COMMON = ('scripts/lib/smt_suite.py', 'scripts/lib/haskell_expr.py', 'scripts/lib/function_contract.py', 'scripts/lib/unicode_tables.json',
          'scripts/lib/case_tables.json', 'tdf-hq/stack.yaml', 'scripts/test-function-suites.py',
          'formal/system/function-contracts.md', 'formal/system/requirements-verification.txt',
          'formal/system/requirements.json')


def sha(data):
    return hashlib.sha256(data).hexdigest()


def run(out, contract_path, script_path, logic, problems, root=ROOT):
    out.mkdir()
    record = {'schemaVersion': 1, 'executionPassed': False, 'artifacts': [], 'obligations': [],
              'supportingLemmas': [], 'startedAt': datetime.now(timezone.utc).isoformat(), 'error': None}
    claims = []
    try:
        contract_bytes = (root/contract_path).read_bytes()
        contract = json.loads(contract_bytes)
        claims = [claim['id'] for claim in contract['obligations']]
        paths = set(contract['reviewedSources']) | {contract_path, script_path, *COMMON}
        snapshot = {p: (contract_bytes if p == contract_path else (root/p).read_bytes())
                    for p in sorted(paths)}
        before = {p: sha(data) for p, data in snapshot.items()}
        record['provenance'] = {
            'revision': subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=root, text=True).strip(),
            'worktreeDirty': bool(subprocess.check_output(['git', 'status', '--porcelain'], cwd=root, text=True).strip()),
            'files': before, 'digest': sha(json.dumps(before, sort_keys=True).encode())}
        for p, value in contract['reviewedSources'].items():
            if before[p] != value:
                raise ValueError('Unreviewed source snapshot: ' + p + ' (after reviewing the change, '
                                 'scripts/repin-function-contracts.py updates the pins that still pass)')
        import z3
        if z3.get_version_string() != '4.13.3':
            raise ValueError('Expected z3-solver 4.13.3.0')
        record['toolchain'] = {'python': sys.version, 'z3': z3.get_full_version()}
        passed = True
        sources = {p: snapshot[p].decode('utf-8') for p in contract['reviewedSources']}
        for name, formula, expected in problems(sources):
            solver = z3.Solver()
            solver.set(timeout=30_000)
            solver.add(formula)
            text = '(set-option :timeout 30000)\n(set-logic ' + logic + ')\n' + solver.sexpr() + '\n(check-sat)\n'
            (out/(name + '.smt2')).write_text(text)
            actual = solver.check()
            replay = z3.Solver()
            replay.set(timeout=30_000)
            replay.from_string(text)
            repeated = str(replay.check())
            record['artifacts'].append({'id': name, 'file': name + '.smt2', 'sha256': sha(text.encode()),
                                        'expected': expected, 'actual': str(actual), 'replay': repeated,
                                        'model': str(solver.model()) if actual == z3.sat else None})
            passed = passed and str(actual) == expected and repeated == expected
        if {p: sha((root/p).read_bytes()) for p in before} != before:
            raise ValueError('Source changed during verification')
        record['executionPassed'] = passed
        for claim in contract['obligations']:
            artifact = next(a for a in record['artifacts'] if a['id'] == claim['id'])
            record['obligations'].append({**claim, 'status': 'PROVEN' if passed else
                                          ('REFUTED' if artifact['actual'] == 'sat' else 'UNPROVEN'),
                                          'artifact': artifact['file']})
        if not passed:
            record['error'] = 'Proof/witness/control/replay failed; inspect retained inputs and valuations'
    except Exception as error:
        record['error'] = str(error)
        record['obligations'] = [{'id': name, 'status': 'UNPROVEN'} for name in claims]
    record['finishedAt'] = datetime.now(timezone.utc).isoformat()
    (out/'result.json').write_text(json.dumps(record, indent=2) + '\n')
    print(json.dumps({'output': str(out), 'executionPassed': record['executionPassed'], 'error': record['error'],
                      'obligations': {o['id']: o['status'] for o in record['obligations']}}))
    return 0 if record['executionPassed'] else 1
