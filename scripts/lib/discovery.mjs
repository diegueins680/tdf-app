import fs from 'node:fs/promises';
import path from 'node:path';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { collectUiFindings } from './ui-static-audit.mjs';
import { collectLogicalFindings } from './logical-correctness-audit.mjs';
import { collectFormalFindings } from './formal-methods-audit.mjs';
import { collectUxFindings } from './ux-quality-audit.mjs';
import {
  armKey,
  createLearningPolicy,
  readLearningState,
  resolveLearningStatePath,
  severityWeight,
  writeLearningState,
} from './discovery-learning.mjs';

const execFileAsync = promisify(execFile);
const DISCOVERY_LANE_LOGICAL = 'logical';
const DISCOVERY_LANE_FORMAL = 'formal';
const DISCOVERY_LANE_UX = 'ux';
const DISCOVERY_LANE_UI = 'ui';
const DISCOVERY_LANE_BACKEND = 'backend';

const DISCOVERY_PRIORITY_CRITICAL = 0;
const DISCOVERY_PRIORITY_REAL = 1;
const DISCOVERY_PRIORITY_FALLBACK = 2;
const DISCOVERY_LANES = Object.freeze([
  DISCOVERY_LANE_LOGICAL,
  DISCOVERY_LANE_FORMAL,
  DISCOVERY_LANE_UX,
  DISCOVERY_LANE_UI,
  DISCOVERY_LANE_BACKEND,
]);
const DISCOVERY_TIE_BREAKS = Object.freeze({
  [DISCOVERY_PRIORITY_CRITICAL]: Object.freeze([
    DISCOVERY_LANE_LOGICAL,
    DISCOVERY_LANE_FORMAL,
    DISCOVERY_LANE_UX,
    DISCOVERY_LANE_UI,
    DISCOVERY_LANE_BACKEND,
  ]),
  [DISCOVERY_PRIORITY_REAL]: Object.freeze([
    DISCOVERY_LANE_LOGICAL,
    DISCOVERY_LANE_FORMAL,
    DISCOVERY_LANE_BACKEND,
    DISCOVERY_LANE_UI,
    DISCOVERY_LANE_UX,
  ]),
  [DISCOVERY_PRIORITY_FALLBACK]: Object.freeze([
    DISCOVERY_LANE_BACKEND,
    DISCOVERY_LANE_UI,
    DISCOVERY_LANE_UX,
    DISCOVERY_LANE_LOGICAL,
    DISCOVERY_LANE_FORMAL,
  ]),
});

const DISCOVERY_STATE_FILE = path.join('tmp', 'continuous-improvement-loop-discovery.json');
const SCANNED_EXTENSIONS = new Set([
  '.ts', '.tsx', '.js', '.jsx', '.mjs', '.cjs', '.json', '.md', '.hs', '.yml', '.yaml', '.sh', '.sql', '.txt',
]);
const TODO_PATTERN = /\b(TODO|FIXME|HACK|XXX)\b[^\r\n]*/;
const TEXT_TODO_EXTENSIONS = new Set(['.json', '.md', '.txt']);
const COMMENT_PATTERNS = [
  /(?:^|\s)\/\/\s*(?<text>.*)$/,
  /(?:^|\s)#\s*(?<text>.*)$/,
  /(?:^|\s)--\s*(?<text>.*)$/,
  /(?:^|\s)\/\*+\s*(?<text>.*)$/,
  /^\s*\*\s*(?<text>.*)$/,
  /(?:^|\s)<!--\s*(?<text>.*)$/,
];
const SKIPPED_SEGMENTS = [
  `${path.sep}node_modules${path.sep}`,
  `${path.sep}archives${path.sep}`,
  `${path.sep}dist${path.sep}`,
  `${path.sep}build${path.sep}`,
  `${path.sep}coverage${path.sep}`,
  `${path.sep}screencast${path.sep}meta-app-review${path.sep}output${path.sep}`,
];

async function listTrackedFiles(repoRoot) {
  const { stdout } = await execFileAsync('git', ['ls-files'], {
    cwd: repoRoot,
    maxBuffer: 10 * 1024 * 1024,
  });
  return stdout
    .split('\n')
    .map((value) => value.trim())
    .filter(Boolean)
    .map((relativePath) => path.join(repoRoot, relativePath));
}

function shouldScanFile(filePath) {
  if (SKIPPED_SEGMENTS.some((segment) => filePath.includes(segment))) {
    return false;
  }
  return SCANNED_EXTENSIONS.has(path.extname(filePath));
}

function normalizeTodoText(text) {
  return text.replace(/\s*(?:\*\/|-->)\s*$/, '').trim();
}

async function pathExists(filePath) {
  try {
    await fs.access(filePath);
    return true;
  } catch (error) {
    if (error?.code === 'ENOENT') {
      return false;
    }
    throw error;
  }
}

function matchTodoText(line, extension) {
  if (TEXT_TODO_EXTENSIONS.has(extension)) {
    const todoMatch = line.match(TODO_PATTERN);
    return todoMatch ? normalizeTodoText(todoMatch[0]) : null;
  }
  for (const pattern of COMMENT_PATTERNS) {
    const commentMatch = line.match(pattern);
    if (!commentMatch) continue;
    const commentText = commentMatch.groups?.text ?? '';
    const todoMatch = commentText.match(TODO_PATTERN);
    if (todoMatch) {
      return normalizeTodoText(todoMatch[0]);
    }
  }
  return null;
}

async function scanTodoMatches(repoRoot) {
  const files = await listTrackedFiles(repoRoot);
  const matches = [];
  for (const filePath of files) {
    if (!shouldScanFile(filePath)) continue;
    const stats = await fs.stat(filePath);
    if (stats.size > 300_000) continue;
    const source = await fs.readFile(filePath, 'utf8');
    const extension = path.extname(filePath);
    const lines = source.split(/\r?\n/);
    for (const [index, line] of lines.entries()) {
      const text = matchTodoText(line, extension);
      if (!text) continue;
      matches.push({ file: path.relative(repoRoot, filePath), line: index + 1, text });
      if (matches.length >= 50) return matches;
    }
  }
  return matches;
}

// ─── Idea Builders ───

function buildLogicalIdea(repoRoot, finding) {
  const relativeFile = path.relative(repoRoot, finding.file);
  return {
    source: 'builtin-logical-audit',
    lane: DISCOVERY_LANE_LOGICAL,
    title: `Fix ${finding.rule} in ${relativeFile}`,
    markdown: [
      '# Improvement Idea',
      '',
      `Source: builtin logical correctness audit`,
      `Lane: ${DISCOVERY_LANE_LOGICAL}`,
      `Target: ${relativeFile}:${finding.line}`,
      `Reason: ${finding.message}`,
      '',
      'Acceptance criteria:',
      '- The logical flaw is corrected with the smallest safe change.',
      '- No new warnings or type errors are introduced.',
      '- Add or update a test that would have caught the original flaw.',
      '',
      'Context snippet:',
      `- ${finding.snippet}`,
      '',
      'Implement the most defensible fix. Prefer explicit over clever.',
      '',
    ].join('\n'),
  };
}

function buildFormalIdea(repoRoot, finding) {
  const relativeFile = path.relative(repoRoot, finding.file);
  return {
    source: 'builtin-formal-audit',
    lane: DISCOVERY_LANE_FORMAL,
    title: `Strengthen ${finding.rule} in ${relativeFile}`,
    markdown: [
      '# Improvement Idea',
      '',
      `Source: builtin formal methods audit`,
      `Lane: ${DISCOVERY_LANE_FORMAL}`,
      `Target: ${relativeFile}:${finding.line}`,
      `Reason: ${finding.message}`,
      '',
      'Acceptance criteria:',
      '- Add an explicit invariant, precondition, or type contract.',
      '- The change should be verifiable by static analysis or tests.',
      '- Keep the change minimal and focused on the reported location.',
      '',
      'Context snippet:',
      `- ${finding.snippet}`,
      '',
      'Prefer total functions, explicit exports, and documented side-effects.',
      '',
    ].join('\n'),
  };
}

function buildUxIdea(repoRoot, finding) {
  const relativeFile = path.relative(repoRoot, finding.file);
  return {
    source: 'builtin-ux-audit',
    lane: DISCOVERY_LANE_UX,
    title: `Improve UX: ${finding.rule} in ${relativeFile}`,
    markdown: [
      '# Improvement Idea',
      '',
      `Source: builtin UX quality audit`,
      `Lane: ${DISCOVERY_LANE_UX}`,
      `Target: ${relativeFile}:${finding.line}`,
      `Reason: ${finding.message}`,
      '',
      'Acceptance criteria:',
      '- The UI becomes simpler, more minimal, or more intuitive.',
      '- First-time users can complete the task without confusion.',
      '- The change is defensible with a targeted test or visual snapshot.',
      '',
      'Context snippet:',
      `- ${finding.snippet}`,
      '',
      'Remove clutter, reduce click depth, and make affordances obvious.',
      '',
    ].join('\n'),
  };
}

function buildUiIdea(repoRoot, finding) {
  const relativeFile = path.relative(repoRoot, finding.file);
  return {
    source: 'builtin-ui-audit',
    lane: DISCOVERY_LANE_UI,
    title: `Address ${finding.rule} in ${relativeFile}`,
    markdown: [
      '# Improvement Idea',
      '',
      `Source: builtin static UI audit`,
      `Lane: ${DISCOVERY_LANE_UI}`,
      `Target: ${relativeFile}:${finding.line}`,
      `Reason: ${finding.message}`,
      '',
      'Acceptance criteria:',
      '- The affected control has a clear accessible name or alternative text.',
      '- The touched screen reads more clearly for keyboard and screen-reader users.',
      '- `npm run audit:ui:static` no longer reports this location.',
      '',
      'Context snippet:',
      `- ${finding.snippet}`,
      '',
      'Implement the smallest high-signal fix that removes the ambiguity without changing unrelated flows.',
      '',
    ].join('\n'),
  };
}

function buildTodoIdea(match, lane) {
  const scope = lane === DISCOVERY_LANE_BACKEND ? 'backend' : 'ui';
  return {
    source: 'builtin-todo-scan',
    lane,
    title: `Resolve TODO in ${match.file}`,
    markdown: [
      '# Improvement Idea',
      '',
      `Source: tracked ${scope} TODO/FIXME scan`,
      `Lane: ${lane}`,
      `Target: ${match.file}:${match.line}`,
      `Reason: ${match.text}`,
      '',
      'Acceptance criteria:',
      '- Replace the placeholder behavior with explicit logic or documentation.',
      '- Keep the change scoped to the referenced TODO.',
      '- Add or update verification so the new behavior is defended.',
      '',
    ].join('\n'),
  };
}

function buildBackendFallbackIdea() {
  return {
    source: 'builtin-backend-fallback',
    lane: DISCOVERY_LANE_BACKEND,
    title: 'Tighten one backend invariant',
    markdown: [
      '# Improvement Idea',
      '',
      'Source: backend fallback discovery',
      `Lane: ${DISCOVERY_LANE_BACKEND}`,
      '',
      'Review one production-facing backend path in `tdf-hq` and make one concrete improvement that:',
      '- tightens a validation, authorization, or data-shape invariant,',
      '- improves error handling or removes ambiguous behavior, and',
      '- can be defended with a targeted Haskell test, contract check, or explicit invariant.',
      '',
      'Keep the change scoped to the backend lane. Avoid UI-only edits for this iteration.',
      '',
    ].join('\n'),
  };
}

function buildUxFallbackIdea() {
  return {
    source: 'builtin-ux-fallback',
    lane: DISCOVERY_LANE_UX,
    title: 'Simplify and engage one user-facing screen',
    markdown: [
      '# Improvement Idea',
      '',
      'Source: ux fallback discovery',
      `Lane: ${DISCOVERY_LANE_UX}`,
      '',
      'Review one user-facing screen and make one concrete improvement that:',
      '- reduces visual clutter or duplicated actions,',
      '- makes the next step obvious for first-time users,',
      '- adds or improves a loading, empty, or error state,',
      '- can be defended with a targeted test or visual snapshot.',
      '',
      'Keep the change scoped to one screen or component. Avoid backend-only edits.',
      '',
    ].join('\n'),
  };
}

function buildUiFallbackIdea() {
  return {
    source: 'builtin-ui-fallback',
    lane: DISCOVERY_LANE_UI,
    title: 'Tighten one UI accessibility affordance',
    markdown: [
      '# Improvement Idea',
      '',
      'Source: ui fallback discovery',
      `Lane: ${DISCOVERY_LANE_UI}`,
      '',
      'Review one user-facing UI surface and make one concrete improvement that:',
      '- improves accessible names, labels, focus behavior, or alternative text,',
      '- keeps the existing visual design intact, and',
      '- can be defended with a targeted test or static UI audit.',
      '',
      'Keep the change scoped to one component or screen. Avoid backend-only edits.',
      '',
    ].join('\n'),
  };
}

// ─── Candidate Logic ───

function normalizeLane(value) {
  const valid = [DISCOVERY_LANE_LOGICAL, DISCOVERY_LANE_FORMAL, DISCOVERY_LANE_UX, DISCOVERY_LANE_UI, DISCOVERY_LANE_BACKEND];
  return valid.includes(value) ? value : '';
}

function classifyTodoLane(filePath) {
  if (filePath.startsWith('tdf-hq-ui/') || filePath.startsWith('tdf-mobile/')) {
    return DISCOVERY_LANE_UI;
  }
  if (filePath.startsWith('tdf-hq/')) {
    return DISCOVERY_LANE_BACKEND;
  }
  return DISCOVERY_LANE_BACKEND;
}

function createCandidate(lane, priority, idea, importance = 0, value = undefined) {
  return { lane, priority, idea, importance, value };
}

const RULE_TODO = 'todo';
const RULE_FALLBACK = 'fallback';

// Names the idea's kind, so the loop can credit its outcome to that kind.
function withRule(idea, rule) {
  if (!rule) return idea;
  return { ...idea, rule, markdown: idea.markdown.replace(/^Lane: .*$/m, (line) => `${line}\nRule: ${rule}`) };
}

function isGateFinding(finding) {
  return finding.severity === 'critical';
}

// The finding a lane proposes. A gate finding always comes first. Without a learning
// policy the next is the first error, then the first finding. With one, each kind of
// finding (its rule) gets a sampled value scaled by severity, and the best kind wins.
function pickFinding(findings, lane, policy, isGate = isGateFinding) {
  const gate = findings.find(isGate);
  if (gate || !policy) return gate || findings.find((f) => f.severity === 'error') || findings[0];
  let best;
  let bestScore = -1;
  const seenRules = new Set();
  for (const finding of findings) {
    if (seenRules.has(finding.rule)) continue;
    seenRules.add(finding.rule);
    const score = policy.value(lane, finding.rule) * severityWeight(finding.severity);
    if (score > bestScore) {
      best = finding;
      bestScore = score;
    }
  }
  return best;
}

function learnedValue(policy, lane, rule, severity) {
  return policy ? policy.value(lane, rule) * severityWeight(severity) : undefined;
}

function uiFindingImportance(finding) {
  if (finding.severity === 'critical') return 100;
  if (finding.severity === 'error') return 150;
  if (finding.severity === 'warning') return 20;
  return 5;
}

function uiFindingPriority(finding) {
  return finding.severity === 'critical' || finding.severity === 'error'
    ? DISCOVERY_PRIORITY_CRITICAL
    : DISCOVERY_PRIORITY_REAL;
}

function tieBreakOrderForPriority(priority) {
  return DISCOVERY_TIE_BREAKS[priority] ?? DISCOVERY_TIE_BREAKS[DISCOVERY_PRIORITY_REAL];
}

function setCandidate(candidates, candidate) {
  const current = candidates[candidate.lane];
  if (!current || candidate.priority < current.priority) {
    candidates[candidate.lane] = candidate;
    return;
  }
  if (candidate.priority !== current.priority) return;
  // Below the critical tier a learned value, when both candidates carry one, decides
  // which kind represents the lane; importance decides otherwise.
  const learned = candidate.priority !== DISCOVERY_PRIORITY_CRITICAL
    && Number.isFinite(candidate.value) && Number.isFinite(current.value) && candidate.value !== current.value;
  const better = learned ? candidate.value > current.value : candidate.importance > (current.importance ?? 0);
  if (better) candidates[candidate.lane] = candidate;
}

function normalizeExcludedFiles(excludedFiles) {
  return new Set([...(excludedFiles ?? [])].map((file) => String(file).trim().replace(/\\/g, '/')).filter(Boolean));
}

// Files that already have a pending proposal are skipped, so discovery moves on to the
// next finding instead of proposing the same fix again while the first one awaits review.
// Records of past work (reports, evidence, archives, reviews) are kept as they were
// written. A finding inside one is never something to fix, so it is not proposed.
const RECORD_DIRECTORY_PATTERN = /^(?:reports|evidence|archives|artifacts|review)\//;

function withoutExcludedFiles(repoRoot, findings, excludedFiles) {
  return findings.filter((finding) => {
    const file = String(finding?.file ?? '');
    const relativeFile = (path.isAbsolute(file) ? path.relative(repoRoot, file) : file).replace(/\\/g, '/');
    return !RECORD_DIRECTORY_PATTERN.test(relativeFile) && !excludedFiles.has(relativeFile);
  });
}

async function collectDiscoveryCandidates(repoRoot, options = {}) {
  const excludedFiles = normalizeExcludedFiles(options.excludedFiles);
  const policy = options.policy ?? null;
  const candidates = {
    [DISCOVERY_LANE_LOGICAL]: null,
    [DISCOVERY_LANE_FORMAL]: null,
    [DISCOVERY_LANE_UX]: null,
    [DISCOVERY_LANE_UI]: null,
    [DISCOVERY_LANE_BACKEND]: null,
  };

  // 1. Logical correctness audit (highest priority, whole codebase)
  const logicalFindings = withoutExcludedFiles(repoRoot, await collectLogicalFindings(repoRoot), excludedFiles);
  const firstLogical = pickFinding(logicalFindings, DISCOVERY_LANE_LOGICAL, policy);
  if (firstLogical) {
    const priority = isGateFinding(firstLogical) ? DISCOVERY_PRIORITY_CRITICAL : DISCOVERY_PRIORITY_REAL;
    setCandidate(
      candidates,
      createCandidate(
        DISCOVERY_LANE_LOGICAL,
        priority,
        withRule(buildLogicalIdea(repoRoot, firstLogical), firstLogical.rule),
        firstLogical.importance ?? 0,
        learnedValue(policy, DISCOVERY_LANE_LOGICAL, firstLogical.rule, firstLogical.severity),
      ),
    );
  }

  // 2. Formal methods audit (second highest)
  const formalFindings = withoutExcludedFiles(repoRoot, await collectFormalFindings(repoRoot), excludedFiles);
  const firstFormal = pickFinding(formalFindings, DISCOVERY_LANE_FORMAL, policy);
  if (firstFormal) {
    const priority = isGateFinding(firstFormal) ? DISCOVERY_PRIORITY_CRITICAL : DISCOVERY_PRIORITY_REAL;
    setCandidate(
      candidates,
      createCandidate(
        DISCOVERY_LANE_FORMAL,
        priority,
        withRule(buildFormalIdea(repoRoot, firstFormal), firstFormal.rule),
        firstFormal.importance ?? 0,
        learnedValue(policy, DISCOVERY_LANE_FORMAL, firstFormal.rule, firstFormal.severity),
      ),
    );
  }

  // 3. UX quality audit (third)
  const uxRoot = path.join(repoRoot, 'tdf-hq-ui', 'src');
  if (await pathExists(uxRoot)) {
    const uxFindings = withoutExcludedFiles(repoRoot, await collectUxFindings(uxRoot), excludedFiles);
    const firstUx = pickFinding(uxFindings, DISCOVERY_LANE_UX, policy);
    if (firstUx) {
      const priority = isGateFinding(firstUx) ? DISCOVERY_PRIORITY_CRITICAL : DISCOVERY_PRIORITY_REAL;
      setCandidate(
        candidates,
        createCandidate(
          DISCOVERY_LANE_UX,
          priority,
          withRule(buildUxIdea(repoRoot, firstUx), firstUx.rule),
          firstUx.importance ?? 0,
          learnedValue(policy, DISCOVERY_LANE_UX, firstUx.rule, firstUx.severity),
        ),
      );
    }
  }

  // 4. Legacy UI accessibility audit (fourth)
  const uiRoot = path.join(repoRoot, 'tdf-hq-ui', 'src');
  if (await pathExists(uiRoot)) {
    const uiFindings = withoutExcludedFiles(repoRoot, await collectUiFindings(uiRoot), excludedFiles);
    // An accessibility error is a gate in this lane, as its priority already says.
    const firstUi = pickFinding(
      uiFindings,
      DISCOVERY_LANE_UI,
      policy,
      (finding) => uiFindingPriority(finding) === DISCOVERY_PRIORITY_CRITICAL,
    );
    if (firstUi) {
      setCandidate(
        candidates,
        createCandidate(
          DISCOVERY_LANE_UI,
          uiFindingPriority(firstUi),
          withRule(buildUiIdea(repoRoot, firstUi), firstUi.rule),
          uiFindingImportance(firstUi),
          learnedValue(policy, DISCOVERY_LANE_UI, firstUi.rule, firstUi.severity),
        ),
      );
    }
  }

  // 5. TODO scan
  const todoMatches = withoutExcludedFiles(repoRoot, await scanTodoMatches(repoRoot), excludedFiles);
  const todoLanes = new Set();
  for (const match of todoMatches) {
    const lane = classifyTodoLane(match.file);
    setCandidate(
      candidates,
      createCandidate(lane, DISCOVERY_PRIORITY_REAL, withRule(buildTodoIdea(match, lane), RULE_TODO), 0, policy?.value(lane, RULE_TODO)),
    );
    // Every TODO of a lane is the same kind of idea, so the scan ends once each of the
    // two TODO lanes has had one considered, not once each lane merely has a candidate.
    todoLanes.add(lane);
    if (todoLanes.size === 2) break;
  }

  // 6. Fallbacks (lowest priority)
  if (!candidates[DISCOVERY_LANE_LOGICAL]) {
    // No logical fallback — this lane should only fire when there are real issues
  }
  if (!candidates[DISCOVERY_LANE_FORMAL]) {
    // No formal fallback — only real issues
  }
  if (!candidates[DISCOVERY_LANE_UX]) {
    setCandidate(candidates, createCandidate(DISCOVERY_LANE_UX, DISCOVERY_PRIORITY_FALLBACK, withRule(buildUxFallbackIdea(), RULE_FALLBACK), 0, policy?.value(DISCOVERY_LANE_UX, RULE_FALLBACK)));
  }
  if (!candidates[DISCOVERY_LANE_UI]) {
    setCandidate(candidates, createCandidate(DISCOVERY_LANE_UI, DISCOVERY_PRIORITY_FALLBACK, withRule(buildUiFallbackIdea(), RULE_FALLBACK), 0, policy?.value(DISCOVERY_LANE_UI, RULE_FALLBACK)));
  }

  const backendRoot = path.join(repoRoot, 'tdf-hq');
  if (!candidates[DISCOVERY_LANE_BACKEND] && (await pathExists(backendRoot))) {
    setCandidate(candidates, createCandidate(DISCOVERY_LANE_BACKEND, DISCOVERY_PRIORITY_FALLBACK, withRule(buildBackendFallbackIdea(), RULE_FALLBACK), 0, policy?.value(DISCOVERY_LANE_BACKEND, RULE_FALLBACK)));
  }

  return candidates;
}

// ─── Lane Selection ───

export function chooseDiscoveryLane(candidates, options = {}) {
  const lanes = DISCOVERY_LANES;
  const lastLane = normalizeLane(options.lastLane);

  // Contract: priority is primary, critical lane precedence is next, and
  // importance only ranks non-critical candidates inside the same priority.
  let bestPriority = Infinity;

  for (const lane of lanes) {
    const candidate = candidates?.[lane] ?? null;
    if (!candidate) continue;
    if (candidate.priority < bestPriority) {
      bestPriority = candidate.priority;
    }
  }

  if (bestPriority === Infinity) {
    return '';
  }

  const priorityLanes = tieBreakOrderForPriority(bestPriority).filter((lane) => {
    const candidate = candidates?.[lane] ?? null;
    return candidate && candidate.priority === bestPriority;
  });

  // Critical audit findings are safety gates. Rotation and importance cannot
  // displace logical > formal > UX > UI > backend precedence for this tier.
  if (bestPriority === DISCOVERY_PRIORITY_CRITICAL) {
    return priorityLanes[0] ?? '';
  }

  // With a learning policy every candidate carries a sampled value, and the highest wins
  // inside this tier. Without one, importance and rotation decide as before.
  if (priorityLanes.every((lane) => Number.isFinite(candidates[lane].value))) {
    return priorityLanes.reduce((best, lane) => (candidates[lane].value > candidates[best].value ? lane : best));
  }

  const bestImportance = priorityLanes.reduce((best, lane) => {
    const candidate = candidates?.[lane] ?? null;
    return Math.max(best, candidate?.importance ?? 0);
  }, -1);
  const tiedLanes = priorityLanes.filter((lane) => (candidates?.[lane]?.importance ?? 0) === bestImportance);

  if (tiedLanes.length > 1) {
    if (lastLane && tiedLanes.includes(lastLane)) {
      const nextIndex = (tiedLanes.indexOf(lastLane) + 1) % tiedLanes.length;
      return tiedLanes[nextIndex];
    }
    return tiedLanes[0];
  }

  return tiedLanes[0] ?? '';
}

// ─── State Management ───

function defaultDiscoveryState() {
  return {
    version: 2,
    lastLane: '',
    counts: {
      [DISCOVERY_LANE_LOGICAL]: 0,
      [DISCOVERY_LANE_FORMAL]: 0,
      [DISCOVERY_LANE_UX]: 0,
      [DISCOVERY_LANE_UI]: 0,
      [DISCOVERY_LANE_BACKEND]: 0,
    },
  };
}

function normalizeCount(value) {
  return Number.isFinite(Number(value)) && Number(value) >= 0 ? Number(value) : 0;
}

function normalizeDiscoveryState(value) {
  const state = defaultDiscoveryState();
  if (!value || typeof value !== 'object') {
    return state;
  }
  state.lastLane = normalizeLane(value.lastLane);
  const counts = value.counts && typeof value.counts === 'object' ? value.counts : {};
  for (const lane of Object.keys(state.counts)) {
    state.counts[lane] = normalizeCount(counts[lane]);
  }
  return state;
}

function resolveDiscoveryStatePath(repoRoot, customStatePath) {
  if (!customStatePath) {
    return path.join(repoRoot, DISCOVERY_STATE_FILE);
  }
  return path.isAbsolute(customStatePath) ? customStatePath : path.join(repoRoot, customStatePath);
}

async function readDiscoveryState(repoRoot, options = {}) {
  const statePath = resolveDiscoveryStatePath(repoRoot, options.statePath);
  try {
    const raw = await fs.readFile(statePath, 'utf8');
    return { statePath, state: normalizeDiscoveryState(JSON.parse(raw)) };
  } catch (error) {
    if (error?.code === 'ENOENT' || error instanceof SyntaxError) {
      return { statePath, state: defaultDiscoveryState() };
    }
    throw error;
  }
}

async function writeDiscoveryState(statePath, state) {
  await fs.mkdir(path.dirname(statePath), { recursive: true });
  await fs.writeFile(statePath, `${JSON.stringify(normalizeDiscoveryState(state), null, 2)}\n`, 'utf8');
}

function recordDiscoverySelection(state, lane) {
  const nextState = normalizeDiscoveryState(state);
  const normalizedLane = normalizeLane(lane);
  nextState.lastLane = normalizedLane;
  if (normalizedLane) {
    nextState.counts[normalizedLane] += 1;
  }
  return nextState;
}

// ─── Model Verification ───

export function verifyDiscoveryPolicyModel() {
  const findings = [];
  const priorities = [null, DISCOVERY_PRIORITY_CRITICAL, DISCOVERY_PRIORITY_REAL, DISCOVERY_PRIORITY_FALLBACK];
  const lanes = [DISCOVERY_LANE_LOGICAL, DISCOVERY_LANE_FORMAL, DISCOVERY_LANE_UX, DISCOVERY_LANE_UI, DISCOVERY_LANE_BACKEND];
  const lastLanes = ['', ...lanes];
  let casesChecked = 0;

  for (const lastLane of lastLanes) {
    for (const logicalPriority of priorities) {
      for (const formalPriority of priorities) {
        for (const uxPriority of priorities) {
          for (const uiPriority of priorities) {
            for (const backendPriority of priorities) {
              casesChecked += 1;
              const cands = {};
              const addCand = (lane, p) => {
                if (p != null) {
                  cands[lane] = { lane, priority: p, idea: { source: `test-${lane}` }, importance: 0 };
                }
              };
              addCand(DISCOVERY_LANE_LOGICAL, logicalPriority);
              addCand(DISCOVERY_LANE_FORMAL, formalPriority);
              addCand(DISCOVERY_LANE_UX, uxPriority);
              addCand(DISCOVERY_LANE_UI, uiPriority);
              addCand(DISCOVERY_LANE_BACKEND, backendPriority);

              const lane = chooseDiscoveryLane(cands, { lastLane });

              // A learned value never moves the choice out of the best priority tier and
              // never displaces a critical finding, whichever lanes it favours.
              for (const favoured of lanes) {
                const learned = {};
                for (const [candidateLane, candidate] of Object.entries(cands)) {
                  learned[candidateLane] = { ...candidate, value: candidateLane === favoured ? 1 : 0 };
                }
                const learnedLane = chooseDiscoveryLane(learned, { lastLane });
                const bestPriority = Math.min(...Object.values(cands).map((candidate) => candidate.priority));
                if (learnedLane && cands[learnedLane].priority !== bestPriority) {
                  findings.push('Learning policy moved the choice out of the best priority tier.');
                }
                if (bestPriority === DISCOVERY_PRIORITY_CRITICAL && learnedLane !== lane) {
                  findings.push('Learning policy displaced a critical finding.');
                }
                if (
                  bestPriority !== DISCOVERY_PRIORITY_CRITICAL &&
                  cands[favoured]?.priority === bestPriority &&
                  learnedLane !== favoured
                ) {
                  findings.push('Learning policy did not follow the highest learned value inside a tier.');
                }
              }

              const allNull = logicalPriority == null && formalPriority == null && uxPriority == null && uiPriority == null && backendPriority == null;
              if (allNull && lane !== '') {
                findings.push('Discovery policy selected a lane even though no candidates were available.');
              }

              // Critical should always win over real
              if (logicalPriority === DISCOVERY_PRIORITY_CRITICAL && lane !== DISCOVERY_LANE_LOGICAL) {
                findings.push('Discovery policy failed to prefer critical logical issue.');
              }
              if (formalPriority === DISCOVERY_PRIORITY_CRITICAL && logicalPriority !== DISCOVERY_PRIORITY_CRITICAL && lane !== DISCOVERY_LANE_FORMAL) {
                findings.push('Discovery policy failed to prefer critical formal issue.');
              }
              if (uxPriority === DISCOVERY_PRIORITY_CRITICAL && logicalPriority !== DISCOVERY_PRIORITY_CRITICAL && formalPriority !== DISCOVERY_PRIORITY_CRITICAL && lane !== DISCOVERY_LANE_UX) {
                findings.push('Discovery policy failed to prefer critical UX issue.');
              }
            }
          }
        }
      }
    }
  }

  const criticalPrecedenceCases = [
    {
      expected: DISCOVERY_LANE_LOGICAL,
      candidates: {
        [DISCOVERY_LANE_LOGICAL]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 1 },
        [DISCOVERY_LANE_FORMAL]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
        [DISCOVERY_LANE_UX]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
        [DISCOVERY_LANE_UI]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
      },
    },
    {
      expected: DISCOVERY_LANE_FORMAL,
      candidates: {
        [DISCOVERY_LANE_FORMAL]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 1 },
        [DISCOVERY_LANE_UX]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
        [DISCOVERY_LANE_UI]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
      },
    },
    {
      expected: DISCOVERY_LANE_UX,
      candidates: {
        [DISCOVERY_LANE_UX]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 1 },
        [DISCOVERY_LANE_UI]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
        [DISCOVERY_LANE_BACKEND]: { priority: DISCOVERY_PRIORITY_CRITICAL, importance: 999 },
      },
    },
  ];

  for (const lastLane of lastLanes) {
    for (const { expected, candidates: caseCandidates } of criticalPrecedenceCases) {
      casesChecked += 1;
      const cands = {};
      for (const [lane, candidate] of Object.entries(caseCandidates)) {
        cands[lane] = { lane, idea: { source: `test-${lane}` }, ...candidate };
      }
      const lane = chooseDiscoveryLane(cands, { lastLane });
      if (lane !== expected) {
        findings.push(`Discovery policy allowed importance or rotation to displace critical ${expected} issue.`);
      }
    }
  }

  return { ok: findings.length === 0, findings, casesChecked };
}

// ─── Public API ───

export async function buildDefaultIdea(repoRoot, options = {}) {
  const candidates = await collectDiscoveryCandidates(repoRoot, {
    counts: options.counts,
    excludedFiles: options.excludedFiles,
    policy: options.policy,
  });
  const lane = chooseDiscoveryLane(candidates, { lastLane: options.lastLane, counts: options.counts });
  const selectedCandidate = lane ? candidates[lane] : null;

  if (!selectedCandidate) {
    return buildUxFallbackIdea();
  }

  return {
    ...selectedCandidate.idea,
    lane: selectedCandidate.lane,
    priority: selectedCandidate.priority,
    arm: armKey(selectedCandidate.lane, selectedCandidate.idea.rule),
  };
}

export async function discoverImprovementIdea(repoRoot, options = {}) {
  const { statePath, state } = await readDiscoveryState(repoRoot, options);
  // The learning policy is on when the caller names the loop's learning state file.
  const learningStatePath = options.learningStatePath ? resolveLearningStatePath(options.learningStatePath) : '';
  const learningState = learningStatePath ? await readLearningState(learningStatePath) : null;
  const idea = await buildDefaultIdea(repoRoot, {
    lastLane: state.lastLane,
    counts: state.counts,
    excludedFiles: options.excludedFiles,
    policy: learningState ? createLearningPolicy(learningState, { random: options.random }) : null,
  });

  if (options.persistState === false) {
    return idea;
  }

  const nextState = recordDiscoverySelection(state, idea.lane);
  await writeDiscoveryState(statePath, nextState);
  if (learningState) {
    // A new draw number gives the next discovery run fresh samples.
    await writeLearningState(learningStatePath, { ...learningState, draws: learningState.draws + 1 });
  }
  return {
    ...idea,
    discoveryState: nextState,
    discoveryStatePath: statePath,
  };
}
