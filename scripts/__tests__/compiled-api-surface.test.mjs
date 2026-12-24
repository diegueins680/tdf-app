import assert from 'node:assert/strict';
import test from 'node:test';
import { execFileSync, spawnSync } from 'node:child_process';
import { mkdtempSync, mkdirSync, copyFileSync, writeFileSync, readFileSync, realpathSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { createHash } from 'node:crypto';
import { compiledApiSurface, compareApiSurface, compiledApiDeclarationSnapshot, verifyCompiledApiDeclarationSnapshot, verifyApiAvailability, verifyApiResponseStatus } from '../lib/compiled-api-surface.mjs';

const node = (module, name, ...args) => ({ module, name, args });
const symbol = text => node('GHC.TypeLits', JSON.stringify(text));
const number = text => node('GHC.TypeLits', String(text));
const list = (...xs) => xs.length ? node('GHC.Types', "':", xs[0], list(...xs.slice(1))) : node('GHC.Types', "'[]");
const textType = node('Data.Text.Internal', 'Text');
const modifier = name => node('Servant.API.Modifiers', name);
const method = name => node('Network.HTTP.Types.Method', `'${name}`);
const verb = (name = 'GET', status = 200) => node('Servant.API.Verbs', 'Verb', method(name), number(status), list(node('Servant.API.ContentTypes', 'JSON')), textType);
const sub = (a, b) => node('Servant.API.Sub', ':>', a, b);
const alternative = (a, b) => node('Servant.API.Alternative', ':<|>', a, b);
const describe = api => compiledApiSurface({ schemaVersion: 1, api });

// Constructors and argument order verified with the selected Stack/GHC and
// actual servant/servant-multipart TypeRep, not names inferred from alias text.
test('compiled branches retain authentication scope, captures, modifiers and original order', () => {
  const api = alternative(sub(symbol('public'), verb()), sub(
    node('Servant.API.Experimental.Auth', 'AuthProtect', symbol('bearer-token')),
    sub(symbol('bookings'), sub(node('Servant.API.Capture', "Capture'", list(), symbol('id'), textType),
      sub(node('Servant.API.Header', "Header'", list(modifier('Required'), modifier('Strict')), symbol('Idempotency-Key'), textType),
        alternative(verb('PUT'), verb('DELETE', 204)))))));
  const rows = describe(api).operations;
  assert.deepEqual(rows.map(row => [row.ordinal, row.method, row.path, row.authCombinators]),
    [[0, 'GET', '/public', []], [1, 'PUT', '/bookings/{id}', ['bearer-token']], [2, 'DELETE', '/bookings/{id}', ['bearer-token']]]);
  assert.equal(rows[1].parameters[0].in, 'path');
  assert.equal(rows[1].parameters[1].modifiers[0].name, 'Required');
  assert.equal(rows[0].parameters.length, 0, 'Metadata cannot leak between alternative branches');
});

test('request bodies, query variants, multipart, remote host and NoContent survive reflection', () => {
  const api = sub(node('Servant.API.QueryParam', "QueryParam'", list(modifier('Optional')), symbol('q'), textType),
    sub(node('Servant.API.QueryParam', 'QueryParams', symbol('tag'), textType),
      sub(node('Servant.API.QueryParam', 'QueryFlag', symbol('verbose')),
        sub(node('Servant.API.RemoteHost', 'RemoteHost'),
          alternative(sub(node('Servant.API.ReqBody', "ReqBody'", list(modifier('Required')), list(node('Servant.API.ContentTypes', 'JSON')), textType), verb('POST', 201)),
            sub(node('Servant.Multipart.API', "MultipartForm'", list(), node('Servant.Multipart.API', 'Tmp'), textType),
              node('Servant.API.Verbs', 'NoContentVerb', method('DELETE'))))))));
  const rows = describe(api).operations;
  assert.equal(rows[0].bodies[0].modifiers[0].name, 'Required');
  assert.equal(rows[1].bodies[0].multipart, true);
  assert.equal(rows[1].successStatus, 204);
  assert.deepEqual(rows[0].parameters.map(x => x.name), ['q', 'tag', 'verbose']);
  assert.deepEqual(rows[0].internalInputs, ['remote-host']);
});

test('opaque Raw mounts and capture-all remain explicit rather than invented GET endpoints', () => {
  const surface = describe(alternative(verb(), sub(symbol('assets'),
    sub(node('Servant.API.Capture', 'CaptureAll', symbol('segments'), textType), node('Servant.API.Raw', 'Raw')))));
  assert.equal(surface.operations.length, 1);
  assert.equal(surface.rawMounts[0].path, '/assets/{segments*}');
  assert.equal(surface.rawMounts[0].parameters[0].repeated, true);
});

test('Dataweb network context is an internal input, without a browser field or authentication grant', () => {
  const surface = describe(sub(node('TDF.Commerce.DatafastClientIP', 'DatafastClientRequest'), verb('POST')));
  assert.deepEqual(surface.operations[0].internalInputs, ['datafast-client-request']);
  assert.deepEqual(surface.operations[0].parameters, []);
  assert.deepEqual(surface.operations[0].bodies, []);
  assert.deepEqual(surface.operations[0].authCombinators, []);
  assert.throws(() => describe(sub(node('TDF.Commerce.DatafastClientIP', 'DatafastClientRequest', textType), verb())));
});

test('all eight declared Dataweb creation routes carry transport context without a public IP field', () => {
  const snapshot = JSON.parse(readFileSync(new URL('../../formal/system/compiled-api-surface.json', import.meta.url), 'utf8'));
  const paths = [
    '/public/courses/{slug}/registrations/{registrationId}/datafast/checkout',
    '/public/domo/quotes/{quoteId}/datafast/checkout',
    '/public/events/{eventId}/ticket-orders/{orderId}/datafast/checkout',
    '/merch/orders/{orderId}/datafast/checkout',
    '/music/purchases/{purchaseId}/datafast/checkout',
    '/marketplace/cart/{cartId}/datafast/checkout',
    '/services/storefront/order/{orderId}/datafast/checkout',
    '/bookings/public/orders/{bookingId}/datafast/checkout',
  ];
  // The shared payment-session route reads the same transport context for the
  // PlaceToPay buyer address (PAY-HOSTED-SESSION-001); it is not a Dataweb route.
  const sessionPath = '/commerce/checkouts/{checkoutId}/payment-sessions';
  const carriers = snapshot.surface.operations.filter(operation => operation.internalInputs.includes('datafast-client-request'));
  const session = carriers.filter(operation => operation.path === sessionPath);
  assert.equal(session.length, 1);
  assert.equal(session[0].method, 'POST');
  assert.deepEqual(session[0].internalInputs, ['datafast-client-request', 'remote-host']);
  assert.ok(!session[0].parameters.some(parameter => /client.ip|forwarded/i.test(parameter.name)));
  const routes = carriers.filter(operation => operation.path !== sessionPath);
  assert.deepEqual(routes.map(operation => operation.path), paths);
  for (const route of routes) {
    assert.equal(route.method, 'POST');
    assert.deepEqual(route.internalInputs, ['datafast-client-request']);
    assert.ok(!route.parameters.some(parameter => /client.ip|forwarded/i.test(parameter.name)));
  }
});

test('unknown or corrupted compiled branches cannot disappear silently', () => {
  for (const broken of [
    alternative(verb(), node('Unknown', 'API')),
    sub(node('Unknown', 'Authorization'), verb()),
    sub(node('Servant.API.Header', "Header'", list()), verb()),
    node('Servant.API.Verbs', 'Verb', node('Unknown', "'GET"), number(200), list(), textType),
    verb('GET', 0),
    node('Servant.API.Empty', 'EmptyAPI'),
  ]) assert.throws(() => describe(broken));
});

test('correspondence detects removed/extra routes, changed success status and ambiguous route declarations', () => {
  const surface = describe(alternative(sub(symbol('new'), verb()),
    alternative(sub(symbol('known'), verb('POST', 201)), sub(symbol('known'), verb('POST', 202)))));
  const result = compareApiSurface(surface, [
    { id: 'POST /known', responses: ['201'] }, { id: 'GET /removed', responses: ['200'] },
  ]);
  assert.deepEqual(result.undocumented, ['GET /new']);
  assert.deepEqual(result.documentedWithoutTypedRoute, ['GET /removed']);
  assert.deepEqual(result.successStatusDifferences, [{ id: 'POST /known', compiled: 202, documented: ['201'] }]);
  assert.equal(result.competingCompiledRoutes[0].id, 'POST /known');
  assert.throws(() => compareApiSurface(surface, [{ id: 'GET /x/{a}', responses: [] }, { id: 'GET /x/{b}', responses: [] }]), /Competing/);
});

test('capture spelling is retained as metadata but does not create false routing drift', () => {
  const surface = describe(sub(symbol('x'), sub(node('Servant.API.Capture', "Capture'", list(), symbol('internalId'), textType), verb())));
  const result = compareApiSurface(surface, [{ id: 'GET /x/{publicId}', responses: ['200'] }]);
  assert.deepEqual(result.undocumented, []);
  assert.deepEqual(result.documentedWithoutTypedRoute, []);
});

test('capture-all cardinality cannot be normalized into a single-segment capture', () => {
  const surface = describe(sub(symbol('files'), sub(node('Servant.API.Capture', 'CaptureAll', symbol('parts'), textType), verb())));
  const result = compareApiSurface(surface, [{ id: 'GET /files/{id}', responses: ['200'] }]);
  assert.deepEqual(result.undocumented, ['GET /files/{*}']);
  assert.deepEqual(result.documentedWithoutTypedRoute, ['GET /files/{}']);
});

test('compiled declaration gate rejects route, auth, parameter, body, response and raw mount drift', () => {
  const original = describe(alternative(
    sub(symbol('secure'), sub(node('Servant.API.Experimental.Auth', 'AuthProtect', symbol('bearer-token')),
      sub(node('Servant.API.Header', "Header'", list(modifier('Required')), symbol('If-Match'), textType),
        sub(node('Servant.API.ReqBody', "ReqBody'", list(modifier('Required')), list(node('Servant.API.ContentTypes', 'JSON')), textType), verb('POST', 201))))),
    sub(symbol('assets'), node('Servant.API.Raw', 'Raw'))));
  const snapshot = compiledApiDeclarationSnapshot(structuredClone(original));
  assert.doesNotThrow(() => verifyCompiledApiDeclarationSnapshot(original, snapshot));
  for (const mutate of [
    value => value.operations.push(structuredClone(value.operations[0])),
    value => value.operations.pop(),
    value => { value.operations[0].authCombinators = []; },
    value => { value.operations[0].parameters[0].modifiers = []; },
    value => { value.operations[0].bodies = []; },
    value => { value.operations[0].responseType = null; },
    value => { value.operations[0].successStatus = 200; },
    value => { value.operations[0].method = 'PUT'; },
    value => { value.operations[0].ordinal = 99; },
    value => { value.rawMounts[0].path = '/public'; },
  ]) {
    const changed = structuredClone(original);
    mutate(changed);
    assert.throws(() => verifyCompiledApiDeclarationSnapshot(changed, snapshot), /declaration drift/);
  }
});


test('inspection binds captured snapshot bytes and rejects a baseline replacement during admission', t => {
  const root = realpathSync(mkdtempSync(path.join(tmpdir(), 'tdf-api-provenance-')));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  for (const dir of ['scripts/lib', 'formal/system', 'tdf-hq/docs/openapi']) mkdirSync(path.join(root, dir), { recursive: true });
  for (const file of ['scripts/check-api-availability.mjs', 'scripts/inspect-compiled-api.mjs', 'scripts/specification-conformance.py', 'scripts/lib/compiled-api-surface.mjs', 'scripts/lib/verification-evidence.mjs']) {
    copyFileSync(new URL(`../../${file}`, import.meta.url), path.join(root, file));
  }
  const description = { schemaVersion: 1, api: sub(symbol('new'), verb()) };
  const replacement = JSON.stringify(compiledApiDeclarationSnapshot(compiledApiSurface(description)));
  const baseline = path.join(root, 'formal/system/compiled-api-surface.json');
  writeFileSync(baseline, replacement);
  writeFileSync(path.join(root, 'formal/system/traceability.json'), JSON.stringify({ apiOperations: [] }));
  // The inspector derives documented operations from the OpenAPI source, never from the register.
  writeFileSync(path.join(root, 'tdf-hq/docs/openapi/api.yaml'), 'openapi: 3.0.3\npaths: {}\n');
  writeFileSync(path.join(root, 'formal/system/api-availability.json'), JSON.stringify({ schemaVersion: 1, authority: 'fixture', deferredOperations: [] }));
  writeFileSync(path.join(root, 'formal/system/api-response-status.json'), JSON.stringify({ schemaVersion: 1, authority: 'fixture', unavailableOperations: [] }));
  const binary = path.join(root, 'fixture.cjs');
  writeFileSync(binary, `#!${process.execPath}\nprocess.stdout.write(${JSON.stringify(JSON.stringify(description))});\n`, { mode: 0o700 });
  const git = (...args) => execFileSync('git', args, { cwd: root, stdio: 'pipe' });
  git('init', '-q'); git('add', '.');
  git('-c', 'user.name=Fixture', '-c', 'user.email=fixture@example.invalid', 'commit', '-qm', 'fixture');
  const run = (name, preload) => spawnSync(process.execPath,
    [...(preload ? ['--import', preload] : []), 'scripts/inspect-compiled-api.mjs', '--binary', binary, '--output', path.join(root, name)],
    { cwd: root, encoding: 'utf8' });
  const availabilityFile = path.join(root, 'formal/system/api-availability.json');
  const validPolicy = readFileSync(availabilityFile, 'utf8');
  const checkPolicy = () => spawnSync(process.execPath, ['scripts/check-api-availability.mjs'], { cwd: root, encoding: 'utf8' });
  assert.equal(checkPolicy().status, 0, 'Always-selected command must read the real fixture policy');
  writeFileSync(availabilityFile, JSON.stringify({ schemaVersion: 1, authority: 'fixture', deferredOperations: [{}] }));
  assert.notEqual(checkPolicy().status, 0, 'Actual malformed policy must fail without a backend build');
  writeFileSync(availabilityFile, JSON.stringify({ schemaVersion: 1, authority: 'fixture', deferredOperations: [
    { id: 'GET /new', requirement: 'MKT-REPUTATION-001', reason: 'fixture', sources: ['contract.md'] },
  ] }));
  writeFileSync(path.join(root, 'formal/system/traceability.json'), JSON.stringify({ apiOperations: [{ id: 'GET /new', responses: ['200'] }] }));
  assert.match(checkPolicy().stderr, /unexpectedly mounted/);
  writeFileSync(availabilityFile, validPolicy);
  writeFileSync(path.join(root, 'formal/system/traceability.json'), JSON.stringify({ apiOperations: [] }));
  const passing = run('positive');
  assert.equal(passing.status, 0, passing.stderr);
  const receipt = JSON.parse(readFileSync(path.join(root, 'positive/surface.json')));
  assert.equal(receipt.snapshotSha256, createHash('sha256').update(replacement).digest('hex'));
  // Keep the binary's new route, restore an older baseline, then replace that
  // baseline immediately after its second read. The old checker used that read
  // for source freshness and then admitted the replacement on a third read.
  writeFileSync(baseline, JSON.stringify(compiledApiDeclarationSnapshot(describe(sub(symbol('old'), verb())))));
  const preload = path.join(root, 'mutation.mjs');
  writeFileSync(preload, `import fs from 'node:fs';
import { syncBuiltinESMExports } from 'node:module';
const original = fs.readFileSync;
let reads = 0;
fs.readFileSync = function(file, ...args) {
  const result = original.call(this, file, ...args);
  if (String(file) === ${JSON.stringify(baseline)} && ++reads === 2)
    fs.writeFileSync(file, ${JSON.stringify(replacement)});
  return result;
};
syncBuiltinESMExports();
`);
  const rejected = run('negative', preload);
  assert.notEqual(rejected.status, 0);
  assert.match(rejected.stderr, /provenance changed during inspection/);

  // Regenerating a matching snapshot must not waive ambiguous route ownership.
  const duplicate = { schemaVersion: 1, api: alternative(description.api, description.api) };
  writeFileSync(binary, `#!${process.execPath}\nprocess.stdout.write(${JSON.stringify(JSON.stringify(duplicate))});\n`);
  writeFileSync(baseline, JSON.stringify(compiledApiDeclarationSnapshot(compiledApiSurface(duplicate))));
  const ambiguous = run('duplicate');
  assert.notEqual(ambiguous.status, 0);
  assert.match(ambiguous.stderr, /Competing compiled route declarations/);
});

test('availability gate admits explicit deferral and rejects missing, mounted, stale or malformed exceptions', () => {
  const surface = describe(sub(symbol('live'), verb()));
  const documented = [{ id: 'GET /live', responses: ['200'] }, { id: 'GET /deferred', responses: ['200'] }];
  const policy = { schemaVersion: 1, authority: 'reviewed', deferredOperations: [
    { id: 'GET /deferred', requirement: 'MKT-REPUTATION-001', reason: 'Local only', sources: ['contract.md'] },
  ] };
  assert.deepEqual(verifyApiAvailability(surface, documented, policy).deferredOperations, ['GET /deferred']);
  assert.throws(() => verifyApiAvailability(surface, documented, { ...policy, deferredOperations: [] }), /unexpectedly unmounted/);
  assert.throws(() => verifyApiAvailability(describe(alternative(sub(symbol('live'), verb()), sub(symbol('deferred'), verb()))), documented, policy), /unexpectedly mounted/);
  assert.throws(() => verifyApiAvailability(surface, documented.slice(0, 1), policy), /declaration disappeared/);
  assert.throws(() => verifyApiAvailability(surface, documented, { ...policy, deferredOperations: [...policy.deferredOperations, ...policy.deferredOperations] }), /Duplicate/);
  for (const field of ['id', 'requirement', 'reason', 'sources']) {
    const invalid = structuredClone(policy); delete invalid.deferredOperations[0][field];
    assert.throws(() => verifyApiAvailability(surface, documented, invalid), /Malformed/);
  }
});


test('response-status admission rejects stale, broadened, missing and invented unavailable contracts', () => {
  const surface = describe(alternative(sub(symbol('available'), verb()), sub(symbol('disabled'), verb('POST'))));
  const documented = [{ id: 'GET /available', responses: ['200', '401'] }, { id: 'POST /disabled', responses: ['503', '403'] }];
  const policy = { schemaVersion: 1, authority: 'fixture', unavailableOperations: [
    { id: 'POST /disabled', requirement: 'SYS-API-003', compiledStatus: 200, unavailableStatus: 503, reason: 'Deliberate guarded capability', sources: ['contract.md'] },
  ] };
  assert.deepEqual(verifyApiResponseStatus(surface, documented, policy).unexpectedStatusDifferences, []);
  for (const mutate of [
    value => { value.docs[0].responses = ['204']; },
    value => { value.docs[1].responses = ['501']; },
    value => { value.docs[1].responses.push('200'); },
    value => { value.docs[1].responses.push('201'); },
    value => { value.docs.pop(); },
    value => { value.surface.operations.pop(); },
    value => { value.policy.unavailableOperations = []; },
    value => { value.policy.unavailableOperations.push(value.policy.unavailableOperations[0]); },
    value => { value.policy.unavailableOperations[0].compiledStatus = 201; },
    value => { value.policy.unavailableOperations[0].unavailableStatus = 501; },
    value => { value.policy.unavailableOperations[0].reason = ''; },
    value => { value.policy.unavailableOperations[0].sources = []; },
  ]) {
    const value = structuredClone({ surface, docs: documented, policy });
    mutate(value);
    assert.throws(() => verifyApiResponseStatus(value.surface, value.docs, value.policy));
  }
});


test('actual unavailable policy rejects wildcard and default success declarations', () => {
  const read = name => JSON.parse(readFileSync(new URL(`../../formal/system/${name}.json`, import.meta.url), 'utf8'));
  const surface = read('compiled-api-surface').surface;
  const documented = read('traceability').apiOperations;
  const policy = read('api-response-status');
  assert.doesNotThrow(() => verifyApiResponseStatus(surface, documented, policy));
  for (const status of ['2XX', 'default']) {
    const changed = structuredClone(documented);
    changed.find(row => row.id === 'POST /ddex/exports').responses.push(status);
    assert.throws(() => verifyApiResponseStatus(surface, changed, policy), /Unavailable API status contract changed/);
  }
});
