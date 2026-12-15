#!/usr/bin/env python3
"""Serialize admission to protected main; never approve, merge, or waive CI.

Run by the single GitHub Actions concurrency group. Dry-run is the default.
Only GitHub metadata is read: no PR code, names, or bodies are executed.
"""
import argparse
from datetime import datetime, timezone
import json
import os
import re
import subprocess
import time

CONTEXT = 'main-integration-admission'
PASSING = {'SUCCESS', 'NEUTRAL', 'SKIPPED'}
ATTEMPTS = 3
STALE_MERGE_STATES = {'BEHIND', 'DIRTY'}
POLICY = """
query($owner: String!, $repo: String!) {
  repository(owner: $owner, name: $repo) {
    ref(qualifiedName: "refs/heads/main") {
      target { oid }
      refUpdateRule { requiredStatusCheckContexts }
    }
  }
}
"""
READINESS = """
query($owner: String!, $repo: String!, $pr: Int!, $cursor: String) {
  repository(owner: $owner, name: $repo) {
    pullRequest(number: $pr) {
      headRefOid state isDraft baseRefName mergeable mergeStateStatus reviewDecision
      commits(last: 1) {
        nodes { commit { oid statusCheckRollup {
          contexts(first: 100, after: $cursor) {
            pageInfo { hasNextPage endCursor }
            nodes {
              __typename
              ... on CheckRun {
                id name status conclusion startedAt isRequired(pullRequestNumber: $pr)
                checkSuite { app { databaseId } workflowRun { event workflow { id } } }
              }
              ... on StatusContext {
                id context state createdAt isRequired(pullRequestNumber: $pr)
                creator { login }
              }
            }
          }
        } } }
      }
    }
  }
}
"""
THREADS = """
query($owner: String!, $repo: String!, $pr: Int!, $cursor: String) {
  repository(owner: $owner, name: $repo) {
    pullRequest(number: $pr) {
      headRefOid
      reviewThreads(first: 100, after: $cursor) {
        pageInfo { hasNextPage endCursor }
        nodes { isResolved }
      }
    }
  }
}
"""


class ObservationChanged(RuntimeError):
    """The repository moved while it was observed; a fresh run may succeed."""


def collect_required(latest, node, expected_names):
    if not node['isRequired']:
        return True
    kind = node['__typename']
    if kind == 'StatusContext':
        name, source = node['context'], None
        creator = node['creator']
        identity = creator['login'].casefold() if creator else node['id']
        group = (kind, name, identity)
        timestamp = node['createdAt']
        passed = node['state'] == 'SUCCESS'
    elif kind == 'CheckRun':
        name = node['name']
        suite = node['checkSuite']
        app = suite.get('app')
        source = app.get('databaseId') if app else None
        workflow = suite.get('workflowRun')
        # Keep independent workflows and events separate. Without a known
        # workflow lineage, never use a different run to discard a failure.
        if workflow and workflow.get('workflow') and source is not None:
            group = (kind, name, source, workflow['workflow']['id'], workflow['event'])
        else:
            group = (kind, name, source, node['id'])
        timestamp = node['startedAt']
        passed = node['status'] == 'COMPLETED' and node['conclusion'] in PASSING
    else:
        return False
    if name == CONTEXT:
        return True
    if name not in expected_names:
        return False
    # A queued check may not have started. It must not be hidden by an
    # earlier success. Equal timestamps cannot safely erase a failure.
    order = datetime.fromisoformat(timestamp) if timestamp else datetime.max.replace(tzinfo=timezone.utc)
    if not timestamp:
        passed = False
    prior = latest.get(group)
    if prior is None or order > prior[0]:
        latest[group] = (order, name, source, passed)
    elif order == prior[0] and not passed:
        latest[group] = (order, name, source, False)
    return True


class GitHub:
    def __init__(self, repo):
        if not re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+', repo):
            raise ValueError('Invalid repository')
        self.repo = repo

    def api(self, endpoint, *args):
        run = subprocess.run(['gh', 'api', f'repos/{self.repo}/{endpoint}', *args],
                             capture_output=True, text=True, timeout=60)
        if run.returncode:
            raise RuntimeError('GitHub metadata/status request failed; admission withheld')
        return json.loads(run.stdout)

    def snapshot(self):
        main = self.api('branches/main')['commit']['sha']
        pages = self.api('pulls?state=open&base=main&per_page=100', '--paginate', '--slurp')
        pulls = [{'number': p['number'], 'head': p['head']['sha'],
                  'draft': p['draft']} for page in pages for p in page
                 if p['state'] == 'open' and p['base']['ref'] == 'main']
        if not re.fullmatch(r'[a-f0-9]{40}', main) or any(
                not re.fullmatch(r'[a-f0-9]{40}', p['head']) for p in pulls):
            raise ValueError('Incomplete source identity')
        # A merge during pagination invalidates the snapshot, not the checks.
        if self.api('branches/main')['commit']['sha'] != main:
            raise ObservationChanged('Main changed during observation; retry admission')
        return {'main': main, 'pulls': sorted(pulls, key=lambda p: p['number'])}

    def graphql(self, query, *args):
        owner, repo = self.repo.split('/')
        command = ['gh', 'api', 'graphql', '-f', f'query={query}',
                   '-f', f'owner={owner}', '-f', f'repo={repo}', *args]
        run = subprocess.run(command, capture_output=True, text=True, timeout=60)
        if run.returncode:
            raise RuntimeError('GitHub GraphQL metadata request failed; admission withheld')
        payload = json.loads(run.stdout)
        if payload.get('errors'):
            raise RuntimeError('Incomplete GitHub GraphQL metadata; admission withheld')
        return payload['data']['repository']

    def required_checks(self, expected_base):
        ref = self.graphql(POLICY)['ref']
        if not ref or not ref['target'] or ref['target']['oid'] != expected_base:
            raise RuntimeError('Main moved while reading protection; admission withheld')
        classic = ref['refUpdateRule']
        names = classic.get('requiredStatusCheckContexts') if classic else None
        if not isinstance(names, list) or not all(isinstance(n, str) and n for n in names):
            raise RuntimeError('Main protection metadata unavailable; admission withheld')
        checks = {(name, None) for name in names}
        pages = self.api('rules/branches/main?per_page=100', '--paginate', '--slurp')
        if not isinstance(pages, list) or not pages or not all(isinstance(p, list) for p in pages):
            raise RuntimeError('Effective ruleset metadata unavailable; admission withheld')
        for rule in (rule for page in pages for rule in page):
            if rule['type'] != 'required_status_checks':
                continue
            for check in rule['parameters']['required_status_checks']:
                name, source = check['context'], check.get('integration_id')
                if (not isinstance(name, str) or not name
                        or (source is not None and (type(source) is not int or source <= 0))):
                    raise RuntimeError('Unrecognized required check rule; admission withheld')
                checks.add((name, source))
        if not any(name == CONTEXT for name, _ in checks):
            raise RuntimeError('Main admission is not confirmed as required; admission withheld')
        required = frozenset((name, source) for name, source in checks if name != CONTEXT)
        if not required:
            raise RuntimeError('No independent required checks confirmed; admission withheld')
        return required

    def ready(self, pull, required):
        latest = {}
        expected_names = {name for name, _ in required}
        cursors = set()
        cursor = None
        while True:
            extra = ['-f', f'cursor={cursor}'] if cursor else []
            pr = self.graphql(READINESS, '-F', f'pr={pull["number"]}', *extra)['pullRequest']
            if (not pr or pr['headRefOid'] != pull['head'] or pr['state'] != 'OPEN'
                    or pr['isDraft'] or pr['baseRefName'] != 'main'
                    or pr['mergeable'] != 'MERGEABLE' or pr['reviewDecision'] != 'APPROVED'
                    # Strict protection refuses a head that is behind main, so it
                    # must not hold the slot until its branch is updated.
                    or pr['mergeStateStatus'] in STALE_MERGE_STATES):
                return False
            commits = pr['commits']['nodes']
            if len(commits) != 1 or commits[0]['commit']['oid'] != pull['head']:
                return False
            rollup = commits[0]['commit']['statusCheckRollup']
            if not rollup:
                return False
            contexts = rollup['contexts']
            for node in contexts['nodes']:
                if not collect_required(latest, node, expected_names):
                    return False
            page = contexts['pageInfo']
            if not page['hasNextPage']:
                seen = set()
                for _, name, source, passed in latest.values():
                    if not passed:
                        return False
                    seen.add((name, None))
                    if source is not None:
                        seen.add((name, source))
                return required <= seen and self.conversations_resolved(pull)
            cursor = page['endCursor']
            if not cursor or cursor in cursors:
                raise RuntimeError('Incomplete GitHub readiness pagination; admission withheld')
            cursors.add(cursor)

    def conversations_resolved(self, pull):
        """Protected main requires resolved conversations; an open one blocks the merge.

        A candidate GitHub would refuse must not hold the slot ahead of others.
        """
        cursors = set()
        cursor = None
        while True:
            extra = ['-f', f'cursor={cursor}'] if cursor else []
            pr = self.graphql(THREADS, '-F', f'pr={pull["number"]}', *extra)['pullRequest']
            if not pr or pr['headRefOid'] != pull['head']:
                return False
            threads = pr['reviewThreads']
            if any(not thread['isResolved'] for thread in threads['nodes']):
                return False
            page = threads['pageInfo']
            if not page['hasNextPage']:
                return True
            cursor = page['endCursor']
            if not cursor or cursor in cursors:
                raise RuntimeError('Incomplete GitHub review thread pagination; admission withheld')
            cursors.add(cursor)

    def status(self, sha, state, description, target):
        current = self.api(f'commits/{sha}/status?per_page=100')
        statuses = current['statuses']
        if current.get('total_count', len(statuses)) > len(statuses):
            raise RuntimeError('Incomplete status inventory; admission withheld')
        previous = next((s for s in statuses if s['context'] == CONTEXT), None)
        if previous and (previous['state'], previous['description']) == (state, description):
            return  # Avoid exhausting GitHub's per-SHA/context status limit.
        self.api(f'statuses/{sha}', '--method', 'POST', '-f', f'state={state}',
                 '-f', f'context={CONTEXT}', '-f', f'description={description}',
                 '-f', f'target_url={target}')


def reconcile(github, *, apply=False, target):
    before = github.snapshot()
    candidates = [p for p in before['pulls'] if not p['draft']]
    # Shared commit heads can represent different PRs. A SHA-level status cannot
    # select between those PRs, so do not pretend that it grants one exclusive slot.
    heads = [p['head'] for p in before['pulls']]
    duplicate_heads = {h for h in heads if heads.count(h) > 1}
    required = github.required_checks(before['main']) if candidates else frozenset()

    def select():
        return next((p for p in candidates
                     if p['head'] not in duplicate_heads and github.ready(p, required)), None)

    selected = select()
    number = selected['number'] if selected else None
    report = {'context': CONTEXT, 'base': before['main'], 'admittedPR': number,
              'admittedHead': selected['head'] if selected else None,
              'waitingPRs': [p['number'] for p in before['pulls'] if p != selected],
              'duplicateHeads': sorted(duplicate_heads), 'applied': False}
    if not apply:
        return report
    # Revoke every other slot before granting one. A write error fails closed.
    for p in before['pulls']:
        if p != selected:
            reason = (f'Waiting for PR #{number}' if number else 'No eligible integration candidate')
            if p['head'] in duplicate_heads:
                reason = 'Duplicate PR head; consolidate or close the duplicate PR'
            github.status(p['head'], 'pending', f'{reason}; base {before["main"]}', target)
    # A new PR, changed head, draft transition, close, retarget or main movement
    # requires a fresh run. Never attach an admission decision to an old snapshot.
    try:
        changed = (github.snapshot() != before
                   or (bool(candidates) and github.required_checks(before['main']) != required)
                   or select() != selected or github.snapshot() != before)
    except (RuntimeError, ValueError, KeyError, TypeError, subprocess.TimeoutExpired):
        if selected:
            github.status(selected['head'], 'pending', 'Unable to confirm readiness', target)
        raise
    if changed:
        if selected:
            github.status(selected['head'], 'pending', 'Repository changed; awaiting fresh admission', target)
        raise ObservationChanged('Repository changed during admission; retry')
    if selected:
        github.status(selected['head'], 'success',
                      f'Admitted PR #{number}; base {before["main"]}', target)
    report['applied'] = True
    return report


def reconcile_with_retry(github, *, apply=False, target, attempts=ATTEMPTS, pause=time.sleep):
    """Repeat a whole reconciliation when the repository moved underneath it.

    Each attempt starts from a fresh observation, and a failed attempt has
    already withheld its candidate. Other errors are never retried.
    """
    for attempt in range(1, attempts + 1):
        try:
            return reconcile(github, apply=apply, target=target)
        except ObservationChanged:
            if attempt == attempts:
                raise
            pause(5 * attempt)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--repo', default=os.environ.get('GITHUB_REPOSITORY', 'diegueins680/tdf-app'))
    parser.add_argument('--apply', action='store_true')
    args = parser.parse_args()
    target = f'https://github.com/{args.repo}/actions/workflows/merge-admission.yml'
    print(json.dumps(reconcile_with_retry(GitHub(args.repo), apply=args.apply, target=target), indent=2))
