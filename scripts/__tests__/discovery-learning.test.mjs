import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';

import {
  applyOutcome,
  armKey,
  createLearningPolicy,
  createSeededRandom,
  defaultLearningState,
  expectedValue,
  normalizeLearningState,
  readLearningState,
  sampleBeta,
  settleProposal,
  trackProposal,
  writeLearningState,
} from '../lib/discovery-learning.mjs';
import { chooseDiscoveryLane, discoverImprovementIdea, verifyDiscoveryPolicyModel } from '../lib/discovery.mjs';

const execFileAsync = promisify(execFile);
const PARSE_ARM = 'logical:unprotected-json-parse';
const PROMISE_ARM = 'logical:unhandled-promise';

test('each outcome moves the expected value of its arm the right way', () => {
  const start = defaultLearningState();
  const prior = expectedValue(start, PARSE_ARM);
  assert.equal(prior, 0.5);

  const declined = applyOutcome(start, PARSE_ARM, 'no-change');
  const failed = applyOutcome(start, PARSE_ARM, 'failed');
  const proposed = applyOutcome(start, PARSE_ARM, 'proposed');
  const merged = applyOutcome(proposed, PARSE_ARM, 'merged');
  const rejected = applyOutcome(proposed, PARSE_ARM, 'rejected');

  assert.ok(expectedValue(declined, PARSE_ARM) < expectedValue(failed, PARSE_ARM));
  assert.ok(expectedValue(failed, PARSE_ARM) < prior);
  assert.ok(expectedValue(proposed, PARSE_ARM) > prior);
  assert.ok(expectedValue(merged, PARSE_ARM) > expectedValue(proposed, PARSE_ARM));
  assert.ok(expectedValue(rejected, PARSE_ARM) < prior);

  // Only the iteration's own outcomes count as attempts; a merge or a close settles one.
  assert.equal(merged.arms[PARSE_ARM].attempts, 1);
  assert.equal(applyOutcome(start, PARSE_ARM, 'something-else').arms[PARSE_ARM], undefined);
  assert.equal(start.arms[PARSE_ARM], undefined);
});

test('older evidence fades, so a repaired rule can earn its place back', () => {
  let state = defaultLearningState();
  for (let round = 0; round < 10; round += 1) state = applyOutcome(state, PARSE_ARM, 'no-change');
  const afterNoise = expectedValue(state, PARSE_ARM);
  assert.ok(state.arms[PARSE_ARM].failures < 10);

  for (let round = 0; round < 12; round += 1) {
    state = applyOutcome(applyOutcome(state, PARSE_ARM, 'proposed'), PARSE_ARM, 'merged');
  }
  assert.ok(afterNoise < 0.15);
  assert.ok(expectedValue(state, PARSE_ARM) > 0.6);
});

test('a proposal is settled once, when its pull request is merged or closed', () => {
  const branch = 'continuous-improvement-loop/example';
  const proposed = trackProposal(applyOutcome(defaultLearningState(), PARSE_ARM, 'proposed'), branch, PARSE_ARM);
  assert.equal(proposed.pending[branch].arm, PARSE_ARM);

  const merged = settleProposal(proposed, branch, 'merged');
  assert.equal(merged.pending[branch], undefined);
  assert.equal(merged.arms[PARSE_ARM].lastOutcome, 'merged');
  assert.ok(expectedValue(merged, PARSE_ARM) > expectedValue(proposed, PARSE_ARM));

  const again = settleProposal(merged, branch, 'merged');
  assert.equal(again.arms[PARSE_ARM].successes, merged.arms[PARSE_ARM].successes);
});

test('sampling is reproducible and follows the belief', () => {
  const first = createSeededRandom(7);
  const second = createSeededRandom(7);
  assert.equal(first(), second());

  const random = createSeededRandom(11);
  let strong = 0;
  let weak = 0;
  const rounds = 2000;
  for (let round = 0; round < rounds; round += 1) {
    strong += sampleBeta(9, 2, random);
    weak += sampleBeta(2, 9, random);
  }
  assert.ok(Math.abs(strong / rounds - 9 / 11) < 0.03);
  assert.ok(Math.abs(weak / rounds - 2 / 11) < 0.03);
});

test('the policy learns to prefer the kind of idea that pays and still tries the rest', () => {
  // A simulated loop: ideas of the first kind end as a merged change 60% of the time,
  // the second 5%, the third never.
  const world = createSeededRandom(2026);
  const mergeRate = { 'logical:pays': 0.6, 'logical:rarely': 0.05, 'ux:never': 0 };
  const picks = { 'logical:pays': 0, 'logical:rarely': 0, 'ux:never': 0 };
  const latePicks = { ...picks };
  let state = defaultLearningState();
  const rounds = 300;

  for (let round = 0; round < rounds; round += 1) {
    const policy = createLearningPolicy(state);
    let chosen = '';
    let best = -1;
    for (const arm of Object.keys(mergeRate)) {
      const [lane, rule] = arm.split(':');
      const value = policy.value(lane, rule);
      assert.equal(policy.value(lane, rule), value);
      if (value > best) {
        best = value;
        chosen = arm;
      }
    }
    picks[chosen] += 1;
    if (round >= rounds - 100) latePicks[chosen] += 1;
    state = { ...state, draws: state.draws + 1 };
    if (world() < mergeRate[chosen]) {
      state = applyOutcome(applyOutcome(state, chosen, 'proposed'), chosen, 'merged');
    } else {
      state = applyOutcome(state, chosen, 'no-change');
    }
  }

  assert.ok(latePicks['logical:pays'] >= 75, `late picks: ${JSON.stringify(latePicks)}`);
  assert.ok(picks['logical:rarely'] > 0 && picks['ux:never'] > 0);
  assert.ok(expectedValue(state, 'logical:pays') > expectedValue(state, 'logical:rarely'));
});

test('a learned value ranks lanes inside a tier and never displaces a critical finding', () => {
  const real = (value) => ({ priority: 1, importance: 0, value, idea: {} });
  assert.equal(chooseDiscoveryLane({ logical: real(0.2), ux: real(0.7), backend: real(0.4) }), 'ux');
  assert.equal(
    chooseDiscoveryLane({ logical: { priority: 0, importance: 0, value: 0.01, idea: {} }, ux: real(0.99) }),
    'logical',
  );
  assert.equal(chooseDiscoveryLane({ logical: real(0.1), ux: { priority: 2, importance: 0, value: 0.9, idea: {} } }), 'logical');

  const report = verifyDiscoveryPolicyModel();
  assert.deepEqual(report.findings, []);
});

test('the state file survives damage and unknown content', async () => {
  const tempRoot = await fs.mkdtemp(path.join(os.tmpdir(), 'discovery-learning-state-test-'));
  const statePath = path.join(tempRoot, 'state', 'learning-state.json');
  try {
    assert.deepEqual(await readLearningState(statePath), defaultLearningState());
    await writeLearningState(statePath, applyOutcome(defaultLearningState(), PARSE_ARM, 'no-change'));
    assert.equal((await readLearningState(statePath)).arms[PARSE_ARM].failures, 1);

    await fs.writeFile(statePath, '{ not json', 'utf8');
    assert.deepEqual(await readLearningState(statePath), defaultLearningState());

    const odd = normalizeLearningState({ draws: -3, arms: { x: { successes: 'many', failures: -1 } }, pending: { b: {} } });
    assert.equal(odd.draws, 0);
    assert.equal(odd.arms.x.successes + odd.arms.x.failures, 0);
    assert.deepEqual(odd.pending, {});
    assert.equal(armKey('logical', ''), '');
  } finally {
    await fs.rm(tempRoot, { recursive: true, force: true });
  }
});

test('discovery proposes the kind of finding that has paid and names it in the idea', async () => {
  const tempRoot = await fs.mkdtemp(path.join(os.tmpdir(), 'discovery-learning-idea-test-'));
  const repoDir = path.join(tempRoot, 'repo');
  const statePath = path.join(tempRoot, 'discovery-state.json');
  const learningStatePath = path.join(tempRoot, 'learning-state.json');
  await fs.mkdir(path.join(repoDir, 'src'), { recursive: true });

  try {
    await execFileAsync('git', ['init'], { cwd: repoDir });
    await fs.writeFile(path.join(repoDir, 'src', 'a-parse.js'), 'export const read = (text) => JSON.parse(text);\n', 'utf8');
    await fs.writeFile(
      path.join(repoDir, 'src', 'b-promise.js'),
      'export function start(job) {\n  new Promise((resolve) => job(resolve));\n}\n',
      'utf8',
    );
    await execFileAsync('git', ['add', 'src'], { cwd: repoDir });

    // Without a learning state the first error in file order is proposed, as before.
    const plain = await discoverImprovementIdea(repoDir, { statePath, persistState: false });
    assert.match(plain.markdown, /a-parse\.js/);

    // Six declined parse ideas and three merged promise ideas later, the promise kind wins.
    let state = defaultLearningState();
    for (let round = 0; round < 6; round += 1) state = applyOutcome(state, PARSE_ARM, 'no-change');
    for (let round = 0; round < 3; round += 1) {
      state = applyOutcome(applyOutcome(state, PROMISE_ARM, 'proposed'), PROMISE_ARM, 'merged');
    }
    await writeLearningState(learningStatePath, state);

    const idea = await discoverImprovementIdea(repoDir, { statePath, learningStatePath, random: createSeededRandom(5) });
    assert.equal(idea.arm, PROMISE_ARM);
    assert.match(idea.markdown, /b-promise\.js/);
    assert.match(idea.markdown, /^Lane: logical\nRule: unhandled-promise$/m);
    assert.equal((await readLearningState(learningStatePath)).draws, 1);
  } finally {
    await fs.rm(tempRoot, { recursive: true, force: true });
  }
});

test('a learned value also decides between a TODO and an audit finding in the same lane', async () => {
  const tempRoot = await fs.mkdtemp(path.join(os.tmpdir(), 'discovery-learning-todo-test-'));
  const repoDir = path.join(tempRoot, 'repo');
  const statePath = path.join(tempRoot, 'discovery-state.json');
  const learningStatePath = path.join(tempRoot, 'learning-state.json');
  const sourceDir = path.join(repoDir, 'tdf-hq-ui', 'src');
  await fs.mkdir(sourceDir, { recursive: true });

  try {
    await execFileAsync('git', ['init'], { cwd: repoDir });
    await fs.writeFile(path.join(sourceDir, 'Form.tsx'), 'export const Form = () => <TextField />;\n', 'utf8');
    await fs.writeFile(path.join(sourceDir, 'notes.ts'), '// TODO: show the saved filter\nexport const notes = 1;\n', 'utf8');
    await execFileAsync('git', ['add', 'tdf-hq-ui'], { cwd: repoDir });

    const plain = await discoverImprovementIdea(repoDir, { statePath, persistState: false });
    assert.match(plain.markdown, /^Lane: ui\nRule: text-field-label$/m);

    let state = defaultLearningState();
    for (let round = 0; round < 8; round += 1) state = applyOutcome(state, 'ui:text-field-label', 'no-change');
    for (let round = 0; round < 4; round += 1) {
      state = applyOutcome(applyOutcome(state, 'ui:todo', 'proposed'), 'ui:todo', 'merged');
    }
    await writeLearningState(learningStatePath, state);

    const idea = await discoverImprovementIdea(repoDir, { statePath, learningStatePath, random: createSeededRandom(5) });
    assert.equal(idea.arm, 'ui:todo');
    assert.match(idea.markdown, /notes\.ts/);

    // A backend TODO earlier in file order must not end the scan before the UI TODO is seen.
    await fs.mkdir(path.join(repoDir, 'scripts'), { recursive: true });
    await fs.writeFile(path.join(repoDir, 'scripts', 'first.mjs'), '// TODO: retry the upload\nexport const first = 1;\n', 'utf8');
    await execFileAsync('git', ['add', 'scripts'], { cwd: repoDir });
    for (let round = 0; round < 8; round += 1) state = applyOutcome(state, 'backend:todo', 'no-change');
    await writeLearningState(learningStatePath, state);
    const afterBackendTodo = await discoverImprovementIdea(repoDir, { statePath, learningStatePath, random: createSeededRandom(5) });
    assert.equal(afterBackendTodo.arm, 'ui:todo');
  } finally {
    await fs.rm(tempRoot, { recursive: true, force: true });
  }
});
