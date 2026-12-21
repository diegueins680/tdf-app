#!/usr/bin/env python3
import copy
import importlib.util
import json
from pathlib import Path
import re
from types import SimpleNamespace
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location('admission', Path(__file__).with_name('merge-admission.py'))
admission = importlib.util.module_from_spec(spec)
spec.loader.exec_module(admission)
BASE = 'a' * 40


def pull(number, draft=False, head=None):
    return {'number': number, 'draft': draft, 'head': head or f'{number:040x}'}


class FakeGitHub:
    def __init__(self, pulls, changed=None, fail_revoke=False, readiness=None):
        self.before = {'main': BASE, 'pulls': pulls}
        self.changed = changed
        self.fail_revoke = fail_revoke
        self.reads = 0
        self.writes = []
        self.readiness = readiness or {}

    def snapshot(self):
        self.reads += 1
        return copy.deepcopy(self.changed if self.reads > 1 and self.changed else self.before)

    def required_checks(self, expected_base):
        return frozenset({('validate', None)})

    def ready(self, pull, required):
        value = self.readiness.get(pull['number'], True)
        return value(self.reads) if callable(value) else value

    def status(self, sha, state, description, target):
        if self.fail_revoke and state == 'pending':
            raise RuntimeError('simulated revocation failure')
        self.writes.append((sha, state, description))


class AdmissionTests(unittest.TestCase):
    def test_older_blocked_pr_leaves_slot_to_approved_ready_pr(self):
        gh = FakeGitHub([pull(893), pull(904), pull(908)], readiness={893: False})
        report = admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertEqual(report['admittedPR'], 904)
        self.assertEqual(gh.writes[-1][:2], (pull(904)['head'], 'success'))

    def test_readiness_change_withholds_and_revokes_selected_admission(self):
        gh = FakeGitHub([pull(893), pull(908)], readiness={893: lambda reads: reads == 1})
        with self.assertRaises(RuntimeError):
            admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertFalse(any(w[1] == 'success' for w in gh.writes))
        self.assertEqual(gh.writes[-1][:2], (pull(893)['head'], 'pending'))

    def test_when_no_pr_is_ready_no_slot_is_granted(self):
        gh = FakeGitHub([pull(893), pull(908)], readiness={893: False, 908: False})
        self.assertIsNone(admission.reconcile(gh, apply=True, target='test')['admittedPR'])
        self.assertTrue(all(w[1] == 'pending' for w in gh.writes))

    def test_github_readiness_ignores_own_pending_status_but_not_real_failure(self):
        own = {'__typename': 'StatusContext', 'context': admission.CONTEXT,
               'state': 'PENDING', 'isRequired': True, 'id': 'admission',
               'createdAt': '2026-12-10T10:00:00Z', 'creator': {'login': 'github-actions'}}
        check = {'__typename': 'CheckRun', 'name': 'validate', 'status': 'COMPLETED',
                 'conclusion': 'SUCCESS', 'isRequired': True, 'id': 'validate',
                 'startedAt': '2026-12-10T10:00:00Z', 'checkSuite': {}}
        ctx = {'pageInfo': {'hasNextPage': False}, 'nodes': [own, check]}
        sha = pull(893)['head']
        pr = {'headRefOid': sha, 'state': 'OPEN', 'isDraft': False, 'baseRefName': 'main',
              'mergeable': 'MERGEABLE', 'mergeStateStatus': 'BLOCKED', 'reviewDecision': 'APPROVED',
              'reviewThreads': {'pageInfo': {'hasNextPage': False}, 'nodes': [{'isResolved': True}]},
              'commits': {'nodes': [{'commit': {'oid': sha,
                           'statusCheckRollup': {'contexts': ctx}}}]}}
        payload = {'data': {'repository': {'pullRequest': pr}}}
        with patch.object(admission.subprocess, 'run', side_effect=lambda *a, **k:
                          SimpleNamespace(returncode=0, stdout=json.dumps(payload))):
            github = admission.GitHub('owner/repo')
            self.assertTrue(github.ready(pull(893), frozenset({('validate', None)})))
            self.assertFalse(github.ready(pull(893), frozenset({
                ('validate', None), ('api-contracts', None)})))
            check.update(checkSuite={'app': {'databaseId': 3}})
            self.assertFalse(github.ready(pull(893), frozenset({('validate', 9)})))
            self.assertTrue(github.ready(pull(893), frozenset({('validate', 3)})))
            check['conclusion'] = 'FAILURE'
            self.assertFalse(github.ready(pull(893), frozenset({('validate', None)})))
            check['isRequired'] = False
            self.assertFalse(github.ready(pull(893), frozenset({('validate', None)})))
            check.update(isRequired=True, conclusion='SUCCESS')
            pr['reviewDecision'] = 'CHANGES_REQUESTED'
            self.assertFalse(github.ready(pull(893), frozenset({('validate', None)})))

    def test_unresolved_conversation_keeps_a_passing_pr_out_of_the_slot(self):
        sha = pull(906)['head']
        pages = {None: {'pageInfo': {'hasNextPage': True, 'endCursor': 'next'}, 'nodes': [{'isResolved': True}]},
                 'next': {'pageInfo': {'hasNextPage': False}, 'nodes': [{'isResolved': False}]}}
        asked = []

        def graphql(query, *args):
            cursor = next((a.split('=', 1)[1] for a in args if a.startswith('cursor=')), None)
            asked.append(cursor)
            return {'pullRequest': {'headRefOid': sha, 'reviewThreads': pages[cursor]}}

        github = admission.GitHub('owner/repo')
        github.graphql = graphql
        self.assertFalse(github.conversations_resolved(pull(906)))
        self.assertEqual(asked, [None, 'next'])
        pages['next']['nodes'][0]['isResolved'] = True
        self.assertTrue(github.conversations_resolved(pull(906)))
        # A head that moved while threads were read is not the observed candidate.
        self.assertFalse(github.conversations_resolved(pull(906, head='c' * 40)))
        pages['next']['pageInfo'] = {'hasNextPage': True, 'endCursor': 'next'}
        with self.assertRaises(RuntimeError):
            github.conversations_resolved(pull(906))

    def test_readiness_requires_resolved_conversations_after_passing_checks(self):
        check = {'__typename': 'CheckRun', 'name': 'validate', 'status': 'COMPLETED',
                 'conclusion': 'SUCCESS', 'isRequired': True, 'id': 'validate',
                 'startedAt': '2026-12-10T10:00:00Z', 'checkSuite': {}}
        sha = pull(906)['head']
        threads = {'pageInfo': {'hasNextPage': False}, 'nodes': [{'isResolved': False}]}
        pr = {'headRefOid': sha, 'state': 'OPEN', 'isDraft': False, 'baseRefName': 'main',
              'mergeable': 'MERGEABLE', 'mergeStateStatus': 'BLOCKED', 'reviewDecision': 'APPROVED',
              'reviewThreads': threads,
              'commits': {'nodes': [{'commit': {'oid': sha, 'statusCheckRollup': {
                  'contexts': {'pageInfo': {'hasNextPage': False}, 'nodes': [check]}}}}]}}
        payload = {'data': {'repository': {'pullRequest': pr}}}
        with patch.object(admission.subprocess, 'run', side_effect=lambda *a, **k:
                          SimpleNamespace(returncode=0, stdout=json.dumps(payload))):
            github = admission.GitHub('owner/repo')
            self.assertFalse(github.ready(pull(906), frozenset({('validate', None)})))
            threads['nodes'][0]['isResolved'] = True
            self.assertTrue(github.ready(pull(906), frozenset({('validate', None)})))
            # A head behind main, or in conflict with it, cannot merge under strict protection.
            for state in ('BEHIND', 'DIRTY'):
                pr['mergeStateStatus'] = state
                self.assertFalse(github.ready(pull(906), frozenset({('validate', None)})))
            for state in ('BLOCKED', 'CLEAN', 'UNSTABLE', 'HAS_HOOKS', 'UNKNOWN'):
                pr['mergeStateStatus'] = state
                self.assertTrue(github.ready(pull(906), frozenset({('validate', None)})))

    def test_rerun_only_replaces_older_check_for_same_provider_workflow_and_event(self):
        def run(identifier, timestamp, conclusion, event='pull_request', workflow='workflow-a',
                source=3, status='COMPLETED'):
            return {'__typename': 'CheckRun', 'name': 'quality', 'id': identifier,
                    'isRequired': True, 'startedAt': timestamp, 'status': status,
                    'conclusion': conclusion, 'checkSuite': {'app': {'databaseId': source},
                        'workflowRun': {'event': event, 'workflow': {'id': workflow}}}}

        old = run('one', '2026-12-10T10:00:00Z', 'FAILURE')
        new = run('two', '2026-12-10T10:10:00Z', 'SUCCESS')
        independent = [
            run('three', '2026-12-10T10:00:00Z', 'FAILURE', workflow='workflow-b'),
            run('three', '2026-12-10T10:00:00Z', 'FAILURE', event='push'),
            run('three', '2026-12-10T10:00:00Z', 'FAILURE', source=4),
            run('three', None, None, status='QUEUED'),
            run('three', '2026-12-10T10:10:00Z', 'FAILURE'),
        ]
        for nodes in ([old, new], [new, old]):
            latest = {}
            for node in nodes:
                self.assertTrue(admission.collect_required(latest, node, {'quality'}))
            self.assertEqual(len(latest), 1)
            self.assertTrue(next(iter(latest.values()))[-1])
            for node in independent:
                with self.subTest(node=node):
                    other = latest.copy()
                    self.assertTrue(admission.collect_required(other, node, {'quality'}))
                    self.assertFalse(all(value[-1] for value in other.values()))

    def test_live_required_inventory_combines_classic_and_effective_rulesets(self):
        github = admission.GitHub('owner/repo')
        with patch.object(github, 'graphql', return_value={'ref': {
                'target': {'oid': BASE}, 'refUpdateRule': {
                    'requiredStatusCheckContexts': [admission.CONTEXT, 'quality']}}}), \
             patch.object(github, 'api', return_value=[[{'type': 'deletion'}], [{
                 'type': 'required_status_checks', 'parameters': {
                     'required_status_checks': [{'context': 'api-contracts', 'integration_id': 3}]}
             }]]):
            self.assertEqual(github.required_checks(BASE),
                             frozenset({('quality', None), ('api-contracts', 3)}))

    def test_unreadable_classic_protection_never_grants_a_slot(self):
        github = admission.GitHub('owner/repo')
        with patch.object(github, 'graphql', return_value={'ref': {
                'target': {'oid': BASE}, 'refUpdateRule': None}}):
            with self.assertRaisesRegex(RuntimeError, 'protection metadata unavailable'):
                github.required_checks(BASE)

    def test_policy_change_during_reconciliation_withholds_slot(self):
        gh = FakeGitHub([pull(893), pull(908)])
        original = frozenset({('quality', None)})
        updated = original | {('api-contracts', None)}
        with patch.object(gh, 'required_checks', side_effect=[original, updated]):
            with self.assertRaises(RuntimeError):
                admission.reconcile(gh, apply=True, target='test')
        self.assertFalse(any(row[1] == 'success' for row in gh.writes))

    def test_dry_run_has_no_status_writes(self):
        gh = FakeGitHub([pull(468), pull(478)])
        report = admission.reconcile(gh, target='https://example.test')
        self.assertEqual(report['admittedPR'], 468)
        self.assertFalse(report['applied'])
        self.assertEqual(gh.writes, [])

    def test_revoke_others_before_granting_oldest_ready_pr(self):
        gh = FakeGitHub([pull(467, True), pull(468), pull(478)])
        report = admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertEqual(report['admittedPR'], 468)
        self.assertEqual([w[1] for w in gh.writes], ['pending', 'pending', 'success'])
        self.assertIn(BASE, gh.writes[-1][2])

    def test_revocation_failure_never_grants_another_slot(self):
        gh = FakeGitHub([pull(468), pull(478)], fail_revoke=True)
        with self.assertRaises(RuntimeError):
            admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertFalse(any(w[1] == 'success' for w in gh.writes))

    def test_changed_observations_withhold_and_revoke_selected_admission(self):
        before = {'main': BASE, 'pulls': [pull(468), pull(478)]}
        changes = [
            {**before, 'main': 'b' * 40},
            {**before, 'pulls': [pull(468, head='c' * 40), pull(478)]},
            {**before, 'pulls': [pull(468, True), pull(478)]},
            {**before, 'pulls': [pull(478)]},
            {**before, 'pulls': [pull(467), pull(468), pull(478)]},
        ]
        for changed in changes:
            with self.subTest(changed=changed):
                gh = FakeGitHub(before['pulls'], changed=changed)
                with self.assertRaises(RuntimeError):
                    admission.reconcile(gh, apply=True, target='https://example.test')
                self.assertFalse(any(w[1] == 'success' for w in gh.writes))
                self.assertEqual(gh.writes[-1][0], pull(468)['head'])

    def test_drafts_do_not_occupy_the_slot(self):
        gh = FakeGitHub([pull(468, True)])
        report = admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertIsNone(report['admittedPR'])
        self.assertEqual(gh.writes[0][1], 'pending')

    def test_duplicate_head_cannot_receive_exclusive_pr_admission(self):
        gh = FakeGitHub([pull(468), pull(469, head=pull(468)['head']), pull(478)])
        report = admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertEqual(report['admittedPR'], 478)
        self.assertTrue(all(w[1] == 'pending' for w in gh.writes if w[0] == pull(468)['head']))

    def test_empty_queue_does_not_mutate_status(self):
        gh = FakeGitHub([])
        admission.reconcile(gh, apply=True, target='https://example.test')
        self.assertEqual(gh.writes, [])

    def test_unchanged_status_is_not_reposted(self):
        gh = admission.GitHub('owner/repo')
        calls = []
        def api(endpoint, *args):
            calls.append((endpoint, args))
            return {'total_count': 1, 'statuses': [{'context': admission.CONTEXT,
                    'state': 'success', 'description': 'same'}]}
        gh.api = api
        gh.status('a' * 40, 'success', 'same', 'https://example.test')
        self.assertEqual(len(calls), 1)

    def test_workflow_executes_only_main_and_serializes_controller(self):
        workflow = (Path(__file__).parent.parent / '.github/workflows/merge-admission.yml').read_text()
        self.assertIn('ref: main', workflow)
        self.assertIn('persist-credentials: false', workflow)
        self.assertIn('cancel-in-progress: false', workflow)
        self.assertIn("if: vars.TDF_INTEGRATION_BOOTSTRAP_ACTIVE != 'true'", workflow)
        self.assertNotIn('pull_request.head', workflow)
        # Only events that run this file from main may start the controller.
        triggers = workflow.split('concurrency:')[0]
        self.assertIsNone(re.search(r'^  pull_request', triggers, re.M))
        self.assertIsNotNone(re.search(r'^  workflow_run:$', triggers, re.M))
        self.assertNotIn('pull-requests: write', workflow)
        self.assertNotIn('contents: write', workflow)

    def test_workflow_listens_to_every_workflow_that_publishes_a_required_check(self):
        workflows = Path(__file__).parent.parent / '.github/workflows'
        triggers = (workflows / 'merge-admission.yml').read_text().split('concurrency:')[0]
        listened = set(re.findall(r"^      - (.+)$", triggers, re.M))
        names = {re.search(r'^name: (.+)$', f.read_text(), re.M).group(1)
                 for f in workflows.glob('*.yml') if re.search(r'^  pull_request:', f.read_text(), re.M)}
        self.assertTrue(listened)
        self.assertLessEqual(listened, names)
        for publisher in ('ci.yml', 'event-operations-formal.yml', 'social-verification.yml',
                          'interaction-verification.yml', 'catalog-list-audit.yml'):
            name = re.search(r'^name: (.+)$', (workflows / publisher).read_text(), re.M).group(1)
            self.assertIn(name, listened)

    def test_changed_repository_is_reconciled_again_from_a_fresh_observation(self):
        pulls = [pull(468), pull(478)]
        moved = FakeGitHub(pulls, changed={'main': 'b' * 40, 'pulls': pulls})
        settled = FakeGitHub(pulls)
        attempts = iter([moved, settled])
        pauses = []

        def reconcile(github, *, apply, target):
            return admission_reconcile(next(attempts), apply=apply, target=target)

        admission_reconcile = admission.reconcile
        with patch.object(admission, 'reconcile', reconcile):
            report = admission.reconcile_with_retry(None, apply=True, target='https://example.test',
                                                    pause=pauses.append)
        self.assertEqual(report['admittedPR'], 468)
        self.assertEqual(pauses, [5])
        self.assertFalse(any(w[1] == 'success' for w in moved.writes))
        self.assertEqual(settled.writes[-1][:2], (pull(468)['head'], 'success'))

    def test_retry_is_bounded_and_other_failures_are_not_retried(self):
        pulls = [pull(468)]
        calls = []

        def always_moving(github, *, apply, target):
            calls.append('moved')
            raise admission.ObservationChanged('moved')

        with patch.object(admission, 'reconcile', always_moving):
            with self.assertRaises(admission.ObservationChanged):
                admission.reconcile_with_retry(None, apply=True, target='t', pause=lambda _: None)
        self.assertEqual(len(calls), admission.ATTEMPTS)
        gh = FakeGitHub(pulls, fail_revoke=True)
        gh.before['pulls'] = [pull(468), pull(478)]
        pauses = []
        with self.assertRaises(RuntimeError) as raised:
            admission.reconcile_with_retry(gh, apply=True, target='t', pause=pauses.append)
        self.assertNotIsInstance(raised.exception, admission.ObservationChanged)
        self.assertEqual(pauses, [])


if __name__ == '__main__':
    unittest.main()
