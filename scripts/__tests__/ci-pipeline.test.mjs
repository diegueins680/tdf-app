import { parse as parseYaml } from 'yaml';
import { classifyChangedFiles } from '../ci-change-scope.mjs';
import assert from 'node:assert/strict';
import { readFile, readdir } from 'node:fs/promises';
import path from 'node:path';
import test from 'node:test';
import { spawnSync } from 'node:child_process';
import { fileURLToPath, pathToFileURL } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../..');

test('WebKit project capacity preserves the global browser test policy', async () => {
  const { default: config } = await import(pathToFileURL(path.join(root, 'playwright.config.mjs')));
  assert.equal(config.workers, process.env.CI ? 2 : 1);
  assert.equal(config.timeout, 30_000);
  assert.equal(config.expect.timeout, 8_000);
  assert.equal(config.retries, 0);
  assert.equal(config.fullyParallel, false);
  let webkitProjects = 0;
  for (const project of config.projects) {
    if ((project.use.browserName ?? project.use.defaultBrowserType) === 'webkit') {
      webkitProjects++;
      assert.equal(project.workers, 1, project.name);
    } else {
      assert.equal(project.workers, undefined, project.name);
    }
  }
  assert.equal(webkitProjects, 2);
  assert.equal(config.projects.find(project => project.name === 'webkit-iphone').grep.source, '@mobile-flow');
  assert.equal(config.projects.find(project => project.name === 'webkit-critical').grep.source, '@critical');
  assert.equal(config.use.trace, 'retain-on-failure');
  assert.equal(config.use.screenshot, 'only-on-failure');
});

test('PostgreSQL runner uses the CI service and deletes only its newly created test database', () => {
  const script = `
    . "$1"
    createdb() { test "$PGPASSWORD" = "$TDF_TEST_POSTGRES_PASSWORD"; echo "createdb $*"; return "$CREATE_RESULT"; }
    psql() { echo "psql $*"; }
    dropdb() { echo "dropdb $*"; }
    docker() { echo unexpected-docker; exit 97; }
    tdf_test_db_init tdf_owned_test
    tdf_test_db_cleanup
  `;
  const invoke = (createResult) => spawnSync('sh', ['-eu', '-c', script, 'runner', path.join(root, 'scripts/lib/postgres-test-database.sh')], {
    encoding: 'utf8',
    env: { PATH: process.env.PATH, GITHUB_ACTIONS: 'true', TDF_TEST_POSTGRES_HOST: 'postgres', TDF_TEST_POSTGRES_PASSWORD: 'synthetic-test-only', CREATE_RESULT: createResult },
  });
  const owned = invoke('0');
  assert.equal(owned.status, 0, owned.stderr);
  assert.match(owned.stdout, /createdb -h postgres -U postgres tdf_owned_test/);
  assert.equal((owned.stdout.match(/dropdb/g) ?? []).length, 1);
  assert.doesNotMatch(owned.stdout, /unexpected-docker/);
  const existing = invoke('17');
  assert.equal(existing.status, 17);
  assert.doesNotMatch(existing.stdout, /dropdb|unexpected-docker/);
});

async function source(relativePath) {
  return readFile(path.join(root, relativePath), 'utf8');
}

test('API drift gate inspects the pinned Mobile repository rather than a root pathspec', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const job = workflow.split('  api-contract-tests:')[1].split('\n  api-contracts:')[0];
  assert.match(job, /run: npm run generate:api/);
  assert.match(job, /run: node scripts\/check-generated-api\.mjs/);
  assert.doesNotMatch(job, /git diff[^\n]*tdf-mobile\//);
  assert.match(await source('scripts/quality-repo.sh'), /generated-api-conformance\.test\.mjs/);
});

test('UI quality keeps the lazy-validation regression and production artifact gate', async () => {
  const quality = await source('scripts/quality-ui.sh');
  assert.match(quality, /node --test "\$ROOT\/scripts\/__tests__\/ui-validation-bundle\.test\.mjs"/);
  assert.match(quality, /run_npm run build --workspace=tdf-hq-ui/);
  const ui = JSON.parse(await source('tdf-hq-ui/package.json'));
  assert.match(ui.scripts.build, /node scripts\/check-initial-bundle\.mjs/);
});

test('backend CI retains event operations HTTP and runner-safety checks', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const backendJob = workflow.split('  backend-quality:')[1].split('\n  quality:')[0];
  assert.match(backendJob, /run: sh scripts\/test-event-operations-http-ci\.sh/);
  assert.match(backendJob, /run: node --test scripts\/__tests__\/event-operations-http-runner\.test\.mjs/);
  assert.doesNotMatch(backendJob, /continue-on-error: true/);
});

test('CI splits component checks and preserves Stack build caches', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  // General config tests must not inherit the runtime fixture's libpq password.
  assert.doesNotMatch(workflow, /^      PGPASSWORD:/m);
  assert.match(workflow, /^      TDF_TEST_POSTGRES_PASSWORD: postgres$/m);
  for (const job of ['repo-quality:', 'ui-quality:', 'mobile-quality:', 'backend-quality:', 'quality:']) {
    assert.match(workflow, new RegExp(`^  ${job}`, 'm'));
  }
  assert.match(workflow, /uses: actions\/cache@v6/);
  assert.match(workflow, /tdf-hq\/\.stack-work/);
  assert.match(workflow, /stack-work-v1-ghc-9\.10\.3/);
  assert.doesNotMatch(workflow, /stack-work[^\n]*github\.sha/);
  assert.match(workflow, /BACKEND_BINARY_OUT:/);
  assert.match(workflow, /uses: actions\/upload-artifact@v7/);
  assert.match(workflow, /concurrency:[\s\S]*?cancel-in-progress: true/);
});

test('safe-install CI permits missing scripts without masking script failures', async () => {
  const workflow = await source('.github/workflows/ci-safe-install.yml');
  assert.match(workflow, /run: npm run -s --if-present build/);
  assert.match(workflow, /run: npm run -s --if-present test/);
  assert.doesNotMatch(workflow, /\|\||no (?:build|test) script; skipping/);
});

test('configured Datadog checks fail when tests or results are missing', async () => {
  const workflow = await source('.github/workflows/datadog-synthetics.yml');
  // Only the API health test: the web test asserts an outdated title and cannot be edited.
  assert.match(workflow, /public_ids: 'r2d-i82-3jy'/);
  assert.doesNotMatch(workflow, /test_search_query|rv2-x2n-epx'/);
  assert.match(workflow, /datadog_site: datadoghq\.com/);
  assert.match(workflow, /fail_on_critical_errors: true/);
  assert.match(workflow, /fail_on_missing_tests: true/);
  assert.match(workflow, /permissions:\n  contents: read/);
  assert.doesNotMatch(workflow, /runs-on: ubuntu-latest\n    env:/);
  assert.match(workflow, /api_key: \$\{\{ secrets\.DD_API_KEY \}\}/);
  assert.match(workflow, /app_key: \$\{\{ secrets\.DD_APP_KEY \}\}/);
  assert.match(workflow, /steps\.datadog-config\.outputs\.configured == 'true'/);
});

test('Datadog synthetic web test follows the Pages canonical redirect', async () => {
  const workflow = await source('.github/workflows/datadog-synthetics.yml');
  assert.match(workflow, /config_path: datadog-ci\.json/);
  const config = JSON.parse(await source('datadog-ci.json'));
  assert.deepEqual(config, { defaultTestOverrides: { followRedirects: true } });
});

test('migration CI runs the owning merch checkout expiry assertions without waiving failures', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const migrationJob = workflow.split('  migration-tests:')[1].split('\n  production-migrations:')[0];
  assert.match(migrationJob, /run: \.\/scripts\/test-artist-merch-storefronts-migration\.sh/);
  assert.doesNotMatch(migrationJob, /continue-on-error: true/);
  const runner = await source('scripts/test-artist-merch-storefronts-migration.sh');
  assert.match(runner, /apply_file "\$TDF_MERCH_DATABASE" "\$TDF_MERCH_ROOT\/tdf-hq\/test\/integration\/merch_checkout_expiry_assertions\.sql"/);
});

test('persona browser journeys are artifacted and gate aggregate quality', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const playwrightConfig = await source('playwright.config.mjs');
  assert.match(workflow, /^  persona-web-e2e:/m);
  const job = parseYaml(workflow).jobs['persona-web-e2e'];
  assert.match(job.container.image, /^mcr\.microsoft\.com\/playwright:v\d+\.\d+\.\d+-noble@sha256:[a-f0-9]{64}$/);
  assert.equal(job.container.options, '--init --ipc=host --user 1001');
  const commands = job.steps.map(step => step.run).filter(Boolean);
  assert.ok(commands.indexOf('node scripts/verify-playwright-image.mjs') < commands.indexOf('npm run test:e2e:web'));
  assert.ok(commands.includes('node scripts/verify-playwright-image.mjs'));
  assert.ok(!commands.some(command => /playwright install|apt-get/.test(command)));
  assert.ok(commands.includes('npx playwright test e2e/web/account-deletion-rollout.spec.mjs'));
  assert.ok(commands.includes('node node_modules/@playwright/test/cli.js test --config=playwright.discovery.config.mjs'));
  assert.match(workflow, /run: npm run test:e2e:web/);
  const torrentCommand = 'node node_modules/@playwright/test/cli.js test --config=playwright.torrent-audio.config.mjs';
  const torrentStep = job.steps.find(step => step.run === torrentCommand);
  assert.ok(torrentStep);
  assert.equal(torrentStep.if, undefined);
  assert.equal(torrentStep['continue-on-error'] ?? false, false);
  assert.equal(job['continue-on-error'] ?? false, false);
  const { default: torrentConfig } = await import(pathToFileURL(path.join(root, 'playwright.torrent-audio.config.mjs')));
  assert.deepEqual(torrentConfig.projects.map(project => project.name), ['chromium', 'firefox', 'webkit']);
  assert.equal(torrentConfig.retries, 0);
  const evidence = job.steps.find(step => step.name === 'Upload sanitized browser evidence');
  assert.equal(evidence.if, 'always()');
  assert.ok(evidence.with.path.split('\n').includes('artifacts/persona-playwright'));
  assert.ok(evidence.with.path.split('\n').includes('artifacts/storage-upload'));
  assert.equal(evidence.uses, 'actions/upload-artifact@v7');
  assert.equal(evidence.with['retention-days'], 14);
  assert.deepEqual(evidence.with.path.trim().split(/\r?\n/), ['artifacts/persona-playwright', 'artifacts/storage-upload', 'artifacts/torrent-audio-browser']);
  assert.ok(commands.indexOf('node node_modules/@playwright/test/cli.js test --config=playwright.storage-upload.config.mjs') < commands.indexOf('npm run test:e2e:web'));
  assert.match(workflow, /retention-days: 14/);
  assert.match(workflow, /quality:[\s\S]*?needs:[\s\S]*?- persona-web-e2e/);
  const admission = parseYaml(workflow).jobs.quality.steps.find(step => step.env?.CI_ADMISSION_NEEDS);
  assert.equal(admission.env.CI_ADMISSION_NEEDS, '${{ toJSON(needs) }}');
  assert.equal(admission.run, 'node scripts/ci-job-admission.mjs quality');
  assert.match(playwrightConfig, /npm run build:e2e --workspace=tdf-hq-ui && npm run preview:e2e --workspace=tdf-hq-ui/);
  assert.doesNotMatch(playwrightConfig, /npm run dev --workspace=tdf-hq-ui/);
});

test('social browser verification retains its checks and timeout with an independently selected pinned image', async () => {
  const workflow = parseYaml(await source('.github/workflows/social-verification.yml'));
  const job = workflow.jobs['social-client'];
  const persona = parseYaml(await source('.github/workflows/ci.yml')).jobs['persona-web-e2e'];
  assert.equal(job.container.image, persona.container.image);
  assert.equal(job.container.options, '--init --ipc=host --user 1001');
  assert.equal(job['timeout-minutes'], 15);
  assert.equal(job.env.NPM_CONFIG_IGNORE_SCRIPTS, true);
  assert.equal(job.env.PLAYWRIGHT_BROWSERS_PATH, '/ms-playwright');
  assert.equal(job.steps.find(step => step.uses === 'actions/setup-node@v7').with['node-version'], '24');
  const resolver = job.steps.find(step => step.name === "Install the lockfile's missing Linux resolver binding");
  assert.match(resolver.run, /resolver_dir=\$\(mktemp -d\)/);
  assert.match(resolver.run, /npm install --prefix "\$resolver_dir" --workspaces=false --no-save --package-lock=false --ignore-scripts @unrs\/resolver-binding-linux-x64-gnu@1\.11\.1/);
  assert.match(resolver.run, /cp -R "\$resolver_dir\/node_modules\/@unrs\/resolver-binding-linux-x64-gnu" node_modules\/@unrs\//);
  assert.match(resolver.run, /trap 'rm -rf "\$resolver_dir"' EXIT/);
  const commands = job.steps.map(step => step.run).filter(Boolean);
  assert.ok(!commands.some(command => /playwright install|apt-get/.test(command)));
  const preflight = 'node scripts/verify-playwright-image.mjs --workflow .github/workflows/social-verification.yml --job social-client';
  assert.ok(commands.includes(preflight));
  const journey = commands.find(command => command.includes('node scripts/social/verify-preview.mjs'));
  assert.ok(journey && commands.indexOf(preflight) < commands.indexOf(journey));
  assert.match(journey, /trap 'kill "\$preview_pid"' EXIT/);
  assert.match(journey, /curl --fail --retry 30 --retry-connrefused --retry-delay 1/);
  const focused = commands.find(command => command.includes('node_modules/.bin/jest'));
  for (const name of ['SocialWorkspace.test.tsx', 'socialV2.test.ts', 'social.test.ts',
    'ChatPage.privacy.test.tsx', 'chatReadState.test.ts', 'PartyRelationshipMigration.test.ts']) {
    assert.ok(focused?.includes(name), 'Retain critical social test: ' + name);
  }
  assert.ok(commands.some(command => command.includes('diff -u tdf-hq-ui/src/api/generated/social-v2.ts /tmp/social-v2.ts')));
  assert.ok(!job['continue-on-error'] && !job.steps.some(step => step['continue-on-error']));
  const artifact = job.steps.find(step => step.uses === 'actions/upload-artifact@v7');
  assert.equal(artifact.if, 'always()');
  assert.equal(artifact.with.name, 'social-client-browser');
  assert.match(artifact.with.path, /\/tmp\/social-browser-current\/\*/);
  assert.match(artifact.with.path, /\/tmp\/social-preview.txt/);
});

test('backend quality compiles, tests and exports the binary in one Stack pass', async () => {
  const script = await source('scripts/quality-backend.sh');
  assert.match(script, /build_args=\(--no-terminal test --force-dirty tdf-hq\)/);
  assert.equal((script.match(/stack "\$\{build_args\[@\]\}"/g) ?? []).length, 1);
  assert.doesNotMatch(script, /stack --no-terminal test/);
  assert.match(script, /python3 "\$ROOT\/scripts\/test-backend-version-rebuild\.py"/);
  const workflow = await source('.github/workflows/ci.yml');
  assert.match(workflow, /TDF_VERSION_REBUILD_OUTPUT: \$\{\{ github\.workspace \}\}\/tmp\/specification\/backend-version-rebuild/);
  const step = parseYaml(workflow).jobs['backend-quality'].steps.find(row => row.name === 'Retain synthetic backend version cache evidence');
  assert.equal(step.if, 'always()');
  assert.deepEqual(step.with.path.trim().split('\n'), [
    'tmp/specification/backend-version-rebuild/result.json',
    'tmp/specification/backend-version-rebuild/*/*.log',
    'tmp/specification/backend-version-rebuild/*/*.json',
  ]);
});

test('backend quality requires the canonical payment PostgreSQL regressions', async () => {
  const quality = await source('scripts/quality-backend.sh');
  const runner = await source('scripts/test-payment-audit-runtime.sh');
  assert.match(quality, /scripts\/test-payment-audit-runtime\.sh/);
  assert.match(runner, /TDF_PAYMENT_AUDIT_DATABASE_URL=/);
  assert.match(runner, /payment_audit_fixture\.sql/);
  assert.match(runner, /--fail-on=empty/);
  assert.match(runner, /test -x "\$test_binary"/);
});

test('backend quality requires real invitation and dependency PostgreSQL regressions', async () => {
  const quality = await source('scripts/quality-backend.sh');
  for (const runner of ['test-invitation-update-concurrency.sh', 'test-event-relations-runtime.sh']) {
    assert.ok(quality.includes(`scripts/${runner}`));
    const script = await source(`scripts/${runner}`);
    assert.match(script, /--fail-on=empty/);
    assert.match(script, /test -x "\$test_binary"/);
    assert.doesNotMatch(script, /stack test/);
  }
});

test('backend quality exercises public booking concurrency with its tested binary', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const integration = await source('scripts/test-public-booking-http-concurrency.sh');
  assert.match(
    workflow,
    /Exercise public booking HTTP idempotency and resource conflicts[\s\S]*TDF_PUBLIC_BOOKING_HTTP_DATABASE_URL: postgresql:\/\/postgres:postgres@postgres:5432\/tdf_hq_automatic_migration_test[\s\S]*TDF_PUBLIC_BOOKING_HTTP_SERVER_BIN: \$\{\{ env\.BACKEND_BINARY_OUT \}\}[\s\S]*run: bash scripts\/test-public-booking-http-concurrency\.sh/,
  );
  assert.match(integration, /env -i/);
  assert.match(integration, /Refusing to run the HTTP write test outside loopback or the CI postgres service/);
  assert.match(integration, /Refusing to write to database without a _test suffix/);
});

test('change detection includes deleted paths', async () => {
  const classifier = await source('scripts/ci-change-scope.mjs');
  assert.match(classifier, /--diff-filter=ACMRD/);
});

test('backend image packages the tested artifact instead of recompiling Haskell', async () => {
  const workflow = await source('.github/workflows/build.yml');
  assert.match(workflow, /uses: actions\/download-artifact@v8/);
  assert.match(workflow, /file: \.\/tdf-hq\/Dockerfile\.runtime/);
  assert.match(workflow, /cache-from: type=gha,scope=tdf-hq-backend/);
  assert.match(workflow, /group: build-image-/);
  assert.doesNotMatch(workflow, /npm --prefix tdf-mobile ci/);
  assert.doesNotMatch(workflow, /^\s+- 'package(?:-lock)?\.json'$/m);

  const runtimeDockerfile = await source('tdf-hq/Dockerfile.runtime');
  assert.match(runtimeDockerfile, /COPY tdf-hq\/\.release\/tdf-hq-exe/);
  assert.match(runtimeDockerfile, /production-migrations\.sql/);
  assert.match(runtimeDockerfile, /production-entrypoint\.sh/);
  assert.match(runtimeDockerfile, /ENV AUTO_APPLY_PRODUCTION_MIGRATIONS=true/);
  assert.match(runtimeDockerfile, /postgresql-client/);
  assert.doesNotMatch(runtimeDockerfile, /stack (?:--[^\n]+ )?build/);
});

test('image workflow grants the reusable native artifact job its required read permissions', async () => {
  const caller = await source('.github/workflows/build.yml');
  const callee = await source('.github/workflows/ci.yml');
  const callerJob = caller.match(/^  required-tests:\n([\s\S]*?)(?=^  \S)/m)?.[1];
  const nativeJob = callee.match(/^  native-android-e2e:\n([\s\S]*?)(?=^  \S)/m)?.[1];
  assert.ok(callerJob && nativeJob);
  for (const permission of ['contents', 'actions']) {
    const requiredRead = new RegExp(`^      ${permission}: read$`, 'm');
    assert.match(nativeJob, requiredRead);
    // GitHub validates called-job permissions even when that job is skipped.
    assert.match(callerJob, requiredRead);
  }
  assert.doesNotMatch(callerJob, /: write\b|write-all/);
});

test('automatic migration integration matches the persisted production locale', async () => {
  const integration = await source('scripts/test-automatic-migrations-production-schema.sh');
  assert.equal(integration.match(/DEFAULT_LOCALE=es/g)?.length, 1);
  assert.match(integration, /AUTO_APPLY_PRODUCTION_MIGRATIONS=true/);
  assert.match(integration, /production-entrypoint\.sh/);
});

test('backend image receives deterministic, non-empty release metadata', async () => {
  const workflow = await source('.github/workflows/build.yml');
  assert.match(workflow, /id: image-metadata/);
  assert.match(workflow, /git show -s --format=%ct "\$GITHUB_SHA"/);
  assert.match(workflow, /new Date\(Number\(process\.argv\[1\]\) \* 1000\)\.toISOString\(\)/);
  assert.match(workflow, /BUILD_TIME=\$\{\{ steps\.image-metadata\.outputs\.build_time \}\}/);
  assert.doesNotMatch(workflow, /github\.event\.head_commit\.timestamp|github\.run_started_at/);

  const runtimeDockerfile = await source('tdf-hq/Dockerfile.runtime');
  assert.match(runtimeDockerfile, /ARG SOURCE_COMMIT\nARG BUILD_TIME\n/);
  assert.match(runtimeDockerfile, /grep -Eq '\^\[0-9a-f\]\{40\}\$'/);
  assert.match(runtimeDockerfile, /grep -Eq '\^\[0-9\]\{4\}.*T.*Z\$'/);
  assert.doesNotMatch(runtimeDockerfile, /ARG SOURCE_COMMIT=(?:dev|unknown)|ARG BUILD_TIME=(?:dev|unknown)/);
});

test('source Dockerfile introduces changing release metadata after compilation', async () => {
  const dockerfile = await source('tdf-hq/Dockerfile');
  const builder = dockerfile.slice(0, dockerfile.indexOf('FROM debian:bookworm-slim'));
  assert.ok(builder.indexOf('build --copy-bins') < builder.indexOf('ARG SOURCE_COMMIT=dev'));
  assert.ok(builder.indexOf('build --copy-bins') < builder.indexOf('ARG BUILD_TIME=unknown'));
});

test('source Docker builder provides embedded event SQL before compilation', async () => {
  const dockerfile = await source('tdf-hq/Dockerfile');
  const handler = await source('tdf-hq/src/TDF/Server/SocialEventsHandlers.hs');
  const embeddedQueries = [...handler.matchAll(/embedFile "(sql\/queries\/[^"\n]+)"/gu)].map(match => match[1]);
  assert.ok(embeddedQueries.length > 0, 'exercise the actual compile-time SQL dependency');
  function copiedInputs(recipe) {
    const stages = recipe.split(/^FROM /mu).slice(1);
    const builder = stages.find(stage => /^.* AS builder$/mu.test(stage));
    assert.ok(builder, 'source build stage is present');
    const compile = builder.indexOf('build --copy-bins');
    assert.ok(compile > 0, 'binary compilation is present');
    return [...builder.slice(0, compile).matchAll(/^COPY (tdf-hq\/\S+) (\S+)$/gmu)]
      .map(([, from, to]) => ({ from, to: to.replace(/^\/app\//u, '') }));
  }
  const inputs = copiedInputs(dockerfile);
  for (const query of embeddedQueries) {
    const copy = inputs.find(({ to }) => query === to || query.startsWith(`${to}/`));
    assert.ok(copy, `${query} must be available in the builder, before compilation`);
    const relative = path.posix.relative(copy.to, query);
    assert.equal(await source(path.posix.join(copy.from, relative)), await source(`tdf-hq/${query}`));
    // The previous recipe still has the SQL in migration-bundle. Removing only
    // the builder copy must reproduce the missing compile-time dependency.
    const withoutBuilderCopy = dockerfile.replace(`COPY ${copy.from} ${copy.to}\n`, '');
    assert.ok(!copiedInputs(withoutBuilderCopy).some(({ to }) => query === to || query.startsWith(`${to}/`)));
  }
});

test('affected active workflow actions use Node 24 majors', async () => {
  const workflowDirectory = path.join(root, '.github', 'workflows');
  const workflowFiles = (await readdir(workflowDirectory))
    .filter((name) => /\.ya?ml$/u.test(name));
  const workflows = (await Promise.all(
    workflowFiles.map((name) => source(path.join('.github', 'workflows', name))),
  )).join('\n');
  const requiredPins = new Map([
    ['actions/checkout', 'v7'],
    ['actions/setup-node', 'v7'],
    ['actions/cache', 'v6'],
    ['actions/upload-artifact', 'v7'],
    ['actions/download-artifact', 'v8'],
    ['docker/login-action', 'v4'],
    ['docker/setup-buildx-action', 'v4'],
    ['docker/build-push-action', 'v7'],
  ]);

  for (const [action, expectedRef] of requiredPins) {
    const escapedAction = action.replace(/[.*+?^${}()|[\]\\]/gu, '\\$&');
    const references = [...workflows.matchAll(
      new RegExp(`uses:\\s*${escapedAction}@(\\S+)`, 'gu'),
    )].map((match) => match[1]);
    assert.ok(references.length > 0, `${action} must remain covered by the runtime pin guard`);
    assert.deepEqual(
      [...new Set(references)],
      [expectedRef],
      `${action} must use its Node 24 major`,
    );
  }
});

test('native artifact admission rejects application drift while allowing only Maestro fixture changes', async () => {
  const workflow = await source('.github/workflows/ci.yml');
  const match = workflow.match(/python3 - <<'PYVERIFY'\n([\s\S]*?)\n          PYVERIFY/);
  assert.ok(match, 'Native artifact admission must run before download');
  const admission = match[1].split('\n').map(line => line.slice(10)).join('\n');
  const harness = `
import json, os, sys
from unittest.mock import patch
expected='a'*40
run={'head_sha':'b'*40,'conclusion':sys.argv[3],'path':sys.argv[4]}
changed=json.loads(sys.argv[2])
def output(command, **kwargs):
    return expected if 'rev-parse' in command else '\\n'.join(changed)
os.environ['RUNNER_TEMP']='/synthetic'
with patch('pathlib.Path.read_text',return_value=json.dumps(run)), patch('subprocess.check_output',side_effect=output), patch('subprocess.run'):
    exec(compile(sys.argv[1], '<actual-workflow-admission>', 'exec'))
`;
  const invoke = (paths, conclusion = 'success', workflowPath = '.github/workflows/interaction-android.yml') => spawnSync('python3', ['-c', harness, admission, JSON.stringify(paths), conclusion, workflowPath], { encoding: 'utf8' });
  assert.equal(invoke(['e2e/interactions/create.yaml']).status, 0);
  for (const paths of [['src/features/interactions/DiscussionScreen.tsx'], ['android/app/build.gradle'], ['package-lock.json'], ['.github/workflows/interaction-android.yml'], ['scripts/android-release.py'], ['e2e/interactions/entry.js'], ['e2e/interactions/create.yaml', 'app.config.ts']]) {
    assert.notEqual(invoke(paths).status, 0, `Must rebuild after ${paths.join(', ')}`);
  }
  assert.notEqual(invoke(['e2e/interactions/create.yaml'], 'failure').status, 0);
  assert.notEqual(invoke(['e2e/interactions/create.yaml'], 'success', '.github/workflows/untrusted.yml').status, 0);
});

// The actual identity runner parses its contract, so backend CI needs the
// declared root parser and supported Node runtime before invoking it.
test('backend runtime checks install declared parser dependencies on Node 22', async () => {
  const job = (await source('.github/workflows/ci.yml')).split('  backend-quality:')[1].split('\n  quality:')[0];
  assert.match(job, /name: Setup backend verification Node[\s\S]*?node-version: 22/);
  assert.match(job, /name: Install backend verification dependencies\n        run: npm ci --ignore-scripts/);
  assert.ok(job.indexOf('Install backend verification dependencies') < job.indexOf('node scripts/__tests__/identity-http-runtime.mjs'));
  assert.match(JSON.parse(await source('package.json')).devDependencies.yaml, /^\d+\.\d+\.\d+$/);
});

test('native PostgreSQL opt-in owns only successfully created loopback databases', () => {
  const script = `
    . "$1"
    createdb() { echo "createdb $*"; return "$CREATE_RESULT"; }
    psql() { echo "psql $*"; }
    dropdb() { echo "dropdb $*"; }
    docker() { echo unexpected-docker; exit 97; }
    tdf_test_db_init tdf_owned_test
    tdf_test_db_cleanup
  `;
  const invoke = (createResult, extra = {}) => spawnSync('sh', ['-eu', '-c', script, 'runner', path.join(root, 'scripts/lib/postgres-test-database.sh')], {
    encoding: 'utf8', env: { PATH: process.env.PATH, TDF_TEST_NATIVE_POSTGRES: '1',
      TDF_TEST_NATIVE_POSTGRES_USER: 'synthetic', CREATE_RESULT: createResult, ...extra },
  });
  const owned = invoke('0');
  assert.equal(owned.status, 0, owned.stderr);
  assert.match(owned.stdout, /createdb -h 127\.0\.0\.1 -p 5432 -U synthetic tdf_owned_test/);
  assert.equal((owned.stdout.match(/dropdb/g) ?? []).length, 1);
  assert.doesNotMatch(owned.stdout, /unexpected-docker/);
  const existing = invoke('17');
  assert.equal(existing.status, 17);
  assert.doesNotMatch(existing.stdout, /dropdb|unexpected-docker/);
  for (const extra of [{ PGHOSTADDR: '192.0.2.1' }, { PGSERVICE: 'remote' },
    { TDF_TEST_NATIVE_POSTGRES_PORT: 'bad' }, { TDF_TEST_NATIVE_POSTGRES_USER: 'bad role' }]) {
    const rejected = invoke('0', extra);
    assert.notEqual(rejected.status, 0);
    assert.doesNotMatch(rejected.stdout, /createdb|dropdb|unexpected-docker/);
  }
});

test('every PR reaches specification admission, including previously omitted material roots', async () => {
  const workflow = parseYaml(await source('.github/workflows/ci.yml'));
  assert.ok(Object.hasOwn(workflow.on, 'pull_request'));
  assert.deepEqual(workflow.on.pull_request ?? {}, {},
    'Workflow-level filters can silently skip the specification admission gate');
  for (const file of ['ops/new-check.sh', 'functions/new.ts', 'streaming/new.py',
    'tidal-agent/new.ts', 'e2e/native/new.ts', 'test/contracts/new.json',
    '.github/new.yml', 'formal/system/requirements.json', '.gitmodules']) {
    assert.equal(classifyChangedFiles([file]).repo, true, file);
  }
});

test('repository lane checks actual API availability policy without a backend build', async () => {
  const quality = await source('scripts/quality-repo.sh');
  assert.match(quality, /node "\$ROOT\/scripts\/check-api-availability\.mjs"/);
});

test('repository image conformance installs and probes FFmpeg before running actual codecs', async () => {
  const job = parseYaml(await source('.github/workflows/ci.yml')).jobs['repo-quality'];
  const setup = job.steps.findIndex(step => step.name === 'Install image conformance tools');
  const checks = job.steps.findIndex(step => step.name === 'Run repository checks');
  assert.ok(setup >= 0 && setup < checks);
  assert.match(job.steps[setup].run, /apt-get install -y --no-install-recommends ffmpeg/);
  assert.match(job.steps[setup].run, /ffmpeg -version/);
  assert.match(job.steps[setup].run, /ffprobe -version/);
  assert.doesNotMatch(job.steps[setup].run, /allow-unauthenticated|trusted=yes|\|\| true/);
});

test('pinned Mobile main and release validation and configured synthetics fail closed', async () => {
  const validation = parseYaml(await source('tdf-mobile/.github/workflows/mobile-validate.yml'));
  for (const event of ['push', 'pull_request']) {
    assert.ok(validation.on[event].branches.includes('main'));
    assert.ok(validation.on[event].branches.includes('release/**'));
  }
  const steps = validation.jobs.validate.steps;
  for (const command of ['npm run release:check', 'npm test -- --watch=false', 'npm run doctor']) {
    assert.ok(steps.some((step) => step.run === command && !step['continue-on-error']));
  }
  assert.ok(steps.some((step) => step.run?.includes('unittest discover')));
  const workflow = parseYaml(await source('tdf-mobile/.github/workflows/datadog-synthetics.yml'));
  for (const event of ['push', 'pull_request']) {
    assert.ok(workflow.on[event].branches.includes('release/tdf-shipped-*'));
  }
  const job = workflow.jobs.synthetics;
  assert.match(job.if, /head\.repo\.fork/);
  const provider = job.steps.find((step) => step.uses?.startsWith('DataDog/'));
  assert.equal(provider.with['fail-on-critical-errors'], true);
  assert.equal(provider.with['fail-on-missing-tests'], true);
  assert.equal(provider['continue-on-error'], undefined);
  assert.equal(job['continue-on-error'], undefined);
  assert.match(provider.if, /DD_API_KEY != ''/);
  assert.match(provider.if, /DD_APP_KEY != ''/);
  assert.ok(job.steps.some((step) => step.run?.includes('Skipping Datadog synthetics')));
});

// Every file copied into the isolated worker image must select its runtime gate.
test('worker image inputs select the mandatory non-publishing final-image verification', async () => {
  const dockerfile = await source('tdf-hq/Dockerfile.music-worker');
  const copies = [...dockerfile.matchAll(/^COPY (scripts\/\S+) /gm)].map(match => match[1]);
  assert.ok(copies.includes('scripts/music-media-health.py'));
  for (const file of ['tdf-hq/Dockerfile.music-worker', ...copies]) {
    assert.equal(classifyChangedFiles([file]).backend, true, file);
  }
  const job = parseYaml(await source('.github/workflows/ci.yml')).jobs['repo-quality'];
  const step = job.steps.find(value => value.name === 'Build and verify the music worker runtime image without publication');
  assert.ok(step, 'Final image verification must remain in required repository quality');
  assert.equal(step.if, "needs.changes.outputs.backend == 'true'");
  assert.equal(step['continue-on-error'], undefined);
  assert.match(step.run, /docker build --file tdf-hq\/Dockerfile.music-worker/);
  assert.match(step.run, /node scripts\/test-music-worker-image.mjs/);
  assert.doesNotMatch(step.run, /docker (?:push|login)|--push/);
});
