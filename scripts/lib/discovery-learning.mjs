// Learning policy for idea discovery: a multi-armed bandit solved with discounted
// Thompson sampling.
//
// An arm is one kind of idea, named "<lane>:<rule>" (for example
// "logical:unprotected-json-parse"). Each arm keeps a Beta(1 + successes, 1 + failures)
// belief about how often an idea of that kind ends as a change a person merges. Discovery
// draws one sample per arm and prefers the highest, so kinds that keep paying are picked
// more often, kinds that keep ending in nothing are picked less, and every kind is still
// tried now and then. Evidence decays, so a rule that was noise and is later repaired
// earns its place back.
//
// The policy only ranks ideas inside one priority tier. A critical finding is a safety
// gate and is never displaced by a learned value (see verifyDiscoveryPolicyModel).
import fs from 'node:fs/promises';
import path from 'node:path';

export const LEARNING_STATE_FILE_NAME = 'learning-state.json';
export const LEARNING_STATE_VERSION = 1;

// How much older evidence counts after each new outcome.
const EVIDENCE_DISCOUNT = 0.97;

// What each outcome says about an arm. A pull request that passes every local gate is
// half of the goal; the other half arrives when a person merges it. A person closing it
// outweighs that first half. A failed iteration counts for less than a declined idea,
// because the failure can come from the machine and not from the idea.
const OUTCOME_EVIDENCE = Object.freeze({
  merged: Object.freeze({ success: 1, failure: 0, attempt: false }),
  proposed: Object.freeze({ success: 0.5, failure: 0, attempt: true }),
  rejected: Object.freeze({ success: 0, failure: 1.5, attempt: false }),
  'no-change': Object.freeze({ success: 0, failure: 1, attempt: true }),
  failed: Object.freeze({ success: 0, failure: 0.5, attempt: true }),
});

// A finding's severity scales its sampled value, so that with no evidence the loop still
// works on the more harmful kind first.
const SEVERITY_WEIGHT = Object.freeze({ critical: 1, error: 1, warning: 0.7, info: 0.4 });

export function armKey(lane, rule) {
  const laneName = String(lane ?? '').trim();
  const ruleName = String(rule ?? '').trim();
  return laneName && ruleName ? `${laneName}:${ruleName}` : '';
}

export function severityWeight(severity) {
  return SEVERITY_WEIGHT[severity] ?? SEVERITY_WEIGHT.info;
}

export function isLearningOutcome(outcome) {
  return Object.hasOwn(OUTCOME_EVIDENCE, outcome);
}

function amount(value) {
  const number = Number(value);
  return Number.isFinite(number) && number > 0 ? number : 0;
}

export function defaultLearningState() {
  return { version: LEARNING_STATE_VERSION, draws: 0, arms: {}, pending: {} };
}

export function normalizeLearningState(value) {
  const state = defaultLearningState();
  if (!value || typeof value !== 'object') return state;
  state.draws = Math.floor(amount(value.draws));
  const arms = value.arms && typeof value.arms === 'object' ? value.arms : {};
  for (const [arm, entry] of Object.entries(arms)) {
    if (!arm || !entry || typeof entry !== 'object') continue;
    state.arms[arm] = {
      successes: amount(entry.successes),
      failures: amount(entry.failures),
      attempts: Math.floor(amount(entry.attempts)),
      lastOutcome: isLearningOutcome(entry.lastOutcome) ? entry.lastOutcome : '',
      at: typeof entry.at === 'string' ? entry.at : '',
    };
  }
  const pending = value.pending && typeof value.pending === 'object' ? value.pending : {};
  for (const [branch, entry] of Object.entries(pending)) {
    if (!branch || !entry?.arm) continue;
    state.pending[branch] = { arm: String(entry.arm), at: typeof entry.at === 'string' ? entry.at : '' };
  }
  return state;
}

// Mean of the arm's belief: the share of its ideas expected to end as a merged change.
export function expectedValue(state, arm) {
  const entry = state?.arms?.[arm];
  const successes = 1 + amount(entry?.successes);
  const failures = 1 + amount(entry?.failures);
  return successes / (successes + failures);
}

export function describeArm(state, arm) {
  const entry = state?.arms?.[arm];
  const attempts = Math.floor(amount(entry?.attempts));
  const share = Math.round(expectedValue(state, arm) * 100);
  return `${arm}: ${attempts} earlier attempt(s), ${share}% expected to end as a merged change`;
}

// Returns a new state with the outcome's evidence added to the arm.
export function applyOutcome(state, arm, outcome, at = new Date().toISOString()) {
  const next = normalizeLearningState(state);
  const evidence = OUTCOME_EVIDENCE[outcome];
  if (!arm || !evidence) return next;
  for (const entry of Object.values(next.arms)) {
    entry.successes *= EVIDENCE_DISCOUNT;
    entry.failures *= EVIDENCE_DISCOUNT;
  }
  const entry = next.arms[arm] ?? { successes: 0, failures: 0, attempts: 0, lastOutcome: '', at: '' };
  entry.successes += evidence.success;
  entry.failures += evidence.failure;
  entry.attempts += evidence.attempt ? 1 : 0;
  entry.lastOutcome = outcome;
  entry.at = at;
  next.arms[arm] = entry;
  return next;
}

// A proposal's second half of evidence arrives when its pull request is merged or closed.
export function trackProposal(state, branch, arm, at = new Date().toISOString()) {
  const next = normalizeLearningState(state);
  if (branch && arm) next.pending[branch] = { arm, at };
  return next;
}

export function settleProposal(state, branch, outcome, at = new Date().toISOString()) {
  const arm = state?.pending?.[branch]?.arm;
  const next = applyOutcome(state, arm, outcome, at);
  delete next.pending[branch];
  return next;
}

// ─── Sampling ───

// Small seeded generator (mulberry32): the same state always gives the same choice, so a
// decision can be reproduced from the state file.
export function createSeededRandom(seed) {
  let value = Math.floor(amount(seed)) >>> 0;
  return () => {
    value = (value + 0x6d2b79f5) >>> 0;
    let mixed = Math.imul(value ^ (value >>> 15), value | 1);
    mixed ^= mixed + Math.imul(mixed ^ (mixed >>> 7), mixed | 61);
    return ((mixed ^ (mixed >>> 14)) >>> 0) / 4294967296;
  };
}

function sampleNormal(random) {
  const first = Math.max(random(), Number.EPSILON);
  return Math.sqrt(-2 * Math.log(first)) * Math.cos(2 * Math.PI * random());
}

// Marsaglia and Tsang's method; every shape here is at least 1.
function sampleGamma(shape, random) {
  const d = shape - 1 / 3;
  const c = 1 / Math.sqrt(9 * d);
  for (let attempt = 0; attempt < 1000; attempt += 1) {
    const x = sampleNormal(random);
    const v = (1 + c * x) ** 3;
    if (v <= 0) continue;
    const u = Math.max(random(), Number.EPSILON);
    if (Math.log(u) < 0.5 * x * x + d - d * v + d * Math.log(v)) return d * v;
  }
  return shape; // the mean, should the rejection loop ever run out
}

export function sampleBeta(successes, failures, random) {
  const first = sampleGamma(Math.max(1, successes), random);
  const second = sampleGamma(Math.max(1, failures), random);
  return first / (first + second);
}

// One sampled value per arm for this discovery run. Asking twice for the same arm returns
// the same sample, so every finding of one kind is compared on equal terms.
export function createLearningPolicy(state, options = {}) {
  const normalized = normalizeLearningState(state);
  const random = options.random ?? createSeededRandom(normalized.draws + 1);
  const samples = new Map();
  return {
    value(lane, rule) {
      const arm = armKey(lane, rule);
      if (!arm) return 0;
      if (!samples.has(arm)) {
        const entry = normalized.arms[arm];
        samples.set(arm, sampleBeta(1 + amount(entry?.successes), 1 + amount(entry?.failures), random));
      }
      return samples.get(arm);
    },
  };
}

// ─── State file ───

export function resolveLearningStatePath(explicitPath, env = process.env) {
  if (explicitPath) return path.resolve(explicitPath);
  if (env.CONTINUOUS_LOOP_LEARNING_STATE_FILE) return path.resolve(env.CONTINUOUS_LOOP_LEARNING_STATE_FILE);
  if (env.CONTINUOUS_LOOP_SUPERVISOR_STATUS_FILE) {
    return path.join(path.dirname(env.CONTINUOUS_LOOP_SUPERVISOR_STATUS_FILE), LEARNING_STATE_FILE_NAME);
  }
  return '';
}

export async function readLearningState(statePath) {
  if (!statePath) return defaultLearningState();
  try {
    return normalizeLearningState(JSON.parse(await fs.readFile(statePath, 'utf8')));
  } catch (error) {
    if (error?.code === 'ENOENT' || error instanceof SyntaxError) return defaultLearningState();
    throw error;
  }
}

export async function writeLearningState(statePath, state) {
  if (!statePath) return;
  await fs.mkdir(path.dirname(statePath), { recursive: true });
  const temporary = `${statePath}.${process.pid}.tmp`;
  await fs.writeFile(temporary, `${JSON.stringify(normalizeLearningState(state), null, 2)}\n`, 'utf8');
  await fs.rename(temporary, statePath);
}

export async function updateLearningState(statePath, update) {
  if (!statePath) return defaultLearningState();
  const next = normalizeLearningState(update(await readLearningState(statePath)));
  await writeLearningState(statePath, next);
  return next;
}
