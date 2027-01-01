#!/usr/bin/env python3
"""Update the source pins of function contracts after a pinned file changed.

Only the suites built on scripts/lib/function_contract.py are handled, because
their module context is checked mechanically on every run. For each such suite
whose pinned file changed, the producer is run on the current text: every claim
must still be unsatisfiable and every witness and mutation control satisfiable,
exactly as the assurance report expects. Only then is the pin rewritten. A suite
that no longer passes is reported and left alone: the changed function needs a
person to look at the contract.

  scripts/repin-function-contracts.py          rewrite the stale pins that still pass
  scripts/repin-function-contracts.py --check  list stale pins, change nothing (exit 1 if any)
"""
import argparse
import hashlib
import importlib.util
import json
from pathlib import Path
import subprocess
import sys

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parent.parent


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, ROOT/path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def passes(module, suite, source):
    import z3
    seen = {}
    for name, formula, expected in module.problems({module.SOURCE: source}):
        solver = z3.Solver()
        solver.set(timeout=30_000)
        solver.add(formula)
        seen[name] = str(solver.check())
    return seen == suite['expectations']


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--check', action='store_true')
    options = parser.parse_args()
    report = load('report', 'scripts/verification-report.py')
    stale, failed = [], []
    for name in report.GENERIC_FUNCTION_SUITES:
        suite = report.SUITES[name]
        contract = json.loads((ROOT/suite['contract']).read_text())
        (path, pinned), = contract['reviewedSources'].items()
        data = (ROOT/path).read_bytes()
        digest = hashlib.sha256(data).hexdigest()
        if digest == pinned:
            continue
        stale.append(name)
        if options.check:
            print('stale pin: ' + name + ' (' + path + ')')
            continue
        try:
            good = passes(load('producer_' + name, suite['script']), suite, data.decode('utf-8'))
        except Exception as error:
            good = False
            print(name + ': ' + str(error))
        if not good:
            failed.append(name)
            print('NOT repinned: ' + name + ' no longer passes on ' + path + '; review the contract')
            continue
        revision = subprocess.check_output(['git', 'log', '--format=%h', '-1', '--', path], cwd=ROOT, text=True).strip()
        contract['reviewedSources'][path] = digest
        for review in contract['sourceContextReviews']:
            if review['source'] == path:
                review.update(currentSha256=digest, reviewedAgainst=revision or 'working tree')
        (ROOT/suite['contract']).write_text(json.dumps(contract, indent=2, ensure_ascii=False) + '\n')
        print('repinned: ' + name + ' (' + path + ')')
    if not stale:
        print('all function contract pins are current')
    return 1 if failed or (options.check and stale) else 0


if __name__ == '__main__':
    sys.exit(main())
