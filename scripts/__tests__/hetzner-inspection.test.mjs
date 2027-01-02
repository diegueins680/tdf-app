import assert from 'node:assert/strict';
import { mkdtempSync, mkdirSync, copyFileSync, writeFileSync, readFileSync, existsSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { spawnSync, execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import test from 'node:test';
const root = fileURLToPath(new URL('../../', import.meta.url));

test('retired release preflight and execution stop before any remote tool', t => {
  const dir = mkdtempSync(path.join(tmpdir(), 'tdf-retired-deploy-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const marker = path.join(dir, 'called');
  for (const tool of ['docker', 'ssh', 'git']) {
    writeFileSync(path.join(dir, tool), '#!/bin/sh\n: > "$MARKER"\nexit 97\n', { mode: 0o700 });
  }
  for (const mode of ['preflight', 'release']) {
    const result = spawnSync(process.execPath, [path.join(root, 'scripts/production-release.mjs'), mode,
      '--sha', 'a'.repeat(40), '--execute', '--confirm', 'a'.repeat(40)], {
      env: { PATH: `${dir}:${process.env.PATH}`, MARKER: marker }, encoding: 'utf8',
    });
    assert.equal(result.status, 1);
    assert.match(result.stderr, /The release CLI is retired/);
    assert.match(result.stderr, /Preparation does not deploy or authorize database changes/);
    assert.equal(existsSync(marker), false);
  }
});

test('identity reconciliation database commands stop before any tool or output file', t => {
  const dir = mkdtempSync(path.join(tmpdir(), 'tdf-retired-reconciliation-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const marker = path.join(dir, 'called');
  for (const tool of ['docker', 'ssh', 'psql']) {
    writeFileSync(path.join(dir, tool), '#!/bin/sh\n: > "$MARKER"\nexit 97\n', { mode: 0o700 });
  }
  const operation = '00000000-0000-4000-8000-000000000001';
  for (const command of [['list'], ['inventory'], ['rollback', '--operation', operation]]) {
    const output = path.join(dir, `${command[0]}.json`);
    const result = spawnSync(process.execPath, [path.join(root, 'scripts/identity-reconciliation.mjs'),
      '--command', ...command, '--db-app', 'retired-db', '--database', 'tdf_hq', '--output', output], {
      env: { PATH: `${dir}:${process.env.PATH}`, MARKER: marker }, encoding: 'utf8',
    });
    assert.equal(result.status, 1);
    assert.match(result.stderr, /Database commands are unavailable/);
    assert.equal(result.stdout, '');
    assert.equal(existsSync(output), false);
    assert.equal(existsSync(marker), false);
  }
});

test('PayPhone card preflight selects only the account columns its gates use', () => {
  const sql = readFileSync(path.join(root, 'ops/hetzner/payphone-card-trial-preflight.sql'), 'utf8');
  const account = sql.match(/\bWITH\s+account\s+AS\s*\(\s*SELECT\s+([\s\S]*?)\s+FROM\s+public\.commerce_provider_account\b/i);
  assert.ok(account, 'expected the provider account query');
  const required = 'id contract_status credential_status merchant_account_ref settlement_currency status enabled feature_flag_key';
  assert.deepEqual(new Set(account[1].split(/\s*,\s*/)), new Set(required.split(' ')));
});

test('inspector pins SSH target and suppresses raw failed-command output', t => {
  const dir = mkdtempSync(path.join(tmpdir(), 'tdf-hetzner-inspect-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const args = path.join(dir, 'args');
  const input = path.join(dir, 'input');
  const output = path.join(dir, 'receipt.json');
  const secret = 'SYNTHETIC_SECRET_MUST_NOT_LEAK';
  writeFileSync(path.join(dir, 'ssh'), '#!/bin/sh\nprintf "%s\\n" "$@" > "$ARGS"\ncat > "$INPUT"\nprintf "%s" "$SECRET" >&2\nexit 97\n', { mode: 0o700 });
  const result = spawnSync(process.execPath, [path.join(root, 'scripts/inspect-hetzner-production.mjs'),
    '--identity-file', path.join(dir, 'synthetic-key'), '--output', output], {
    encoding: 'utf8', env: { PATH: `${dir}:${process.env.PATH}`, ARGS: args, INPUT: input, SECRET: secret },
  });
  assert.equal(result.status, 1);
  assert.doesNotMatch(result.stdout + result.stderr, new RegExp(secret));
  assert.equal(existsSync(output), false);
  const actual = readFileSync(args, 'utf8').split('\n');
  for (const required of ['StrictHostKeyChecking=yes', 'IdentitiesOnly=yes', 'BatchMode=yes',
    '/dev/null', 'root@178.105.93.101', 'python3', '-']) assert.ok(actual.includes(required));
  assert.equal(readFileSync(input, 'utf8'), readFileSync(path.join(root, 'ops/hetzner/inspect-runtime.py'), 'utf8'));
});

test('inspection failure protocol admits only complete fixed codes and never creates a receipt', t => {
  const dir = mkdtempSync(path.join(tmpdir(), 'tdf-inspection-failure-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const output = path.join(dir, 'receipt.json');
  const secret = 'SYNTHETIC_SECRET_MUST_NOT_LEAK';
  writeFileSync(path.join(dir, 'ssh'), '#!/bin/sh\ncat >/dev/null\nprintf "%s" "$FAILURE" >&2\nprintf "%s" "$PARTIAL"\nexit "$STATUS"\n', { mode: 0o700 });
  const valid = 'TDF_INSPECTION_REJECTED container-api compose-files\n';
  const cases = [
    { failure: valid, status: '1', partial: '', diagnostic: true },
    { failure: 'TDF_INSPECTION_REJECTED container-api immutable-image\n', status: '1', partial: '', diagnostic: true },
    { failure: valid, status: '255', partial: '' },
    { failure: valid, status: '1', partial: secret },
    { failure: valid + secret, status: '1', partial: '' },
    { failure: 'TDF_INSPECTION_REJECTED ' + secret + ' compose-files\n', status: '1', partial: '' },
    { failure: 'TDF_INSPECTION_REJECTED container-api ' + secret + '\n', status: '1', partial: '' },
    { failure: 'TDF_INSPECTION_REJECTED container-api compose-files\n\n', status: '1', partial: '' },
    { failure: secret.repeat(20), status: '1', partial: '' },
  ];
  for (const value of cases) {
    const result = spawnSync(process.execPath, [path.join(root, 'scripts/inspect-hetzner-production.mjs'),
      '--identity-file', path.join(dir, 'synthetic-key'), '--output', output], {
      encoding: 'utf8', env: { PATH: `${dir}:${process.env.PATH}`, FAILURE: value.failure,
        PARTIAL: value.partial, STATUS: value.status },
    });
    assert.equal(result.status, 1);
    assert.equal(result.stdout, '');
    assert.equal(existsSync(output), false);
    assert.doesNotMatch(result.stderr, new RegExp(secret));
    assert.equal(result.stderr.includes('inspection rejected at'), Boolean(value.diagnostic), result.stderr);
  }
});

for (const changeDuringRead of [false, true]) {
  test(`inspection ${changeDuringRead ? 'rejects changing' : 'records stable'} source provenance`, t => {
    const dir = mkdtempSync(path.join(tmpdir(), 'tdf-inspection-provenance-'));
    t.after(() => rmSync(dir, { recursive: true, force: true }));
    for (const name of ['scripts', 'ops/hetzner', 'bin']) mkdirSync(path.join(dir, name), { recursive: true });
    const inspector = path.join(dir, 'ops/hetzner/inspect-runtime.py');
    const launcher = path.join(dir, 'scripts/inspect-hetzner-production.mjs');
    copyFileSync(path.join(root, 'scripts/inspect-hetzner-production.mjs'), launcher);
    copyFileSync(path.join(root, 'ops/hetzner/inspect-runtime.py'), inspector);
    writeFileSync(path.join(dir, 'bin/ssh'), '#!/bin/sh\ncat >/dev/null\nif [ "$CHANGE" = true ]; then printf "\\n# changed during remote read\\n" >> "$INSPECTOR"; fi\nprintf "%s" "$RESULT"\n', { mode: 0o700 });
    for (const args of [['init', '-q'], ['add', '.'], ['-c', 'user.name=Test', '-c', 'user.email=test@example.invalid', '-c', 'commit.gpgsign=false', 'commit', '-qm', 'fixture']]) {
      execFileSync('git', args, { cwd: dir, stdio: 'ignore' });
    }
    const output = path.join(dir, 'receipt.json');
    const result = spawnSync(process.execPath, [launcher, '--identity-file', path.join(dir, 'synthetic-key'), '--output', output], {
      encoding: 'utf8', env: { PATH: `${dir}/bin:${process.env.PATH}`, CHANGE: String(changeDuringRead),
        INSPECTOR: inspector, RESULT: JSON.stringify({ publicBackend: { commit: 'a'.repeat(40) }, database: { migrations: [] } }) },
    });
    assert.equal(result.status, changeDuringRead ? 1 : 0, result.stderr);
    assert.equal(existsSync(output), !changeDuringRead);
    if (!changeDuringRead) {
      const receipt = JSON.parse(readFileSync(output, 'utf8'));
      assert.equal(receipt.sourceWorktreeDirty, false);
      assert.equal(receipt.sourceRevision, execFileSync('git', ['rev-parse', 'HEAD'], { cwd: dir, encoding: 'utf8' }).trim());
      assert.match(receipt.inspectorSha256, /^[a-f0-9]{64}$/);
      assert.match(receipt.launcherSha256, /^[a-f0-9]{64}$/);
    }
  });
}
