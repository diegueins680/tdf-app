import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import test from 'node:test';
import { parse as parseYaml } from 'yaml';
import { promisify } from 'node:util';

import {
  albumLookupCanMatch,
  apiRequestTimeoutMs,
  explicitImageRequested,
  authorizedArtistImageSource,
  verifiedArtistBiography,
  automaticFieldFillAllowed,
  internalArtistMedia,
  automaticMatchAllowed,
  artistNameAliasCandidate,
  detectImageMime,
  isTdfManagedImageUrl,
  isPersistableResearchUrl,
  meaningfulSignals,
  normalizeName,
  parseArgs,
  prepareCheckpointForAttempt,
  probeImage,
  jitteredRetryDelayMs,
  optionalProviderResult,
  publicProviderSearchSources,
  reportableLinkUrl,
  RetriableExternalProviderError,
  retryAfterDelayMs,
  retryAfterOutlastsRun,
  SPOTIFY_ALBUMS_PAGE_SIZE,
  spotifyTokenNeedsRenewal,
  spotifyTokenSource,
  retryDelayMs,
  retryFetch,
  RetryFetchExhaustedError,
  runPipeline,
  runTimeBudgetExceeded,
  runTimeBudgetMs,

  secondaryLookupFailure,
  selectRunBatch,
  transcodeWithinBudget,
  uploadDriveFile,
  uploadTdfDriveFile,
} from '../artist-enrichment.mjs';

const execFileAsync = promisify(execFile);

test('normaliza capitalización, acentos y espacios para comparar sin alterar el nombre guardado', () => {
  assert.equal(normalizeName('  Diego   SAÁ '), 'diego saa');
  assert.equal(normalizeName('Jóssëfina'), 'jossefina');
});

test('exige dos señales independientes y rechaza homónimos', () => {
  assert.equal(automaticMatchAllowed(['country'], 1), false);
  assert.equal(automaticMatchAllowed(['country', 'discography_cross_provider'], 1), true);
  assert.equal(automaticMatchAllowed(['country', 'discography_cross_provider'], 2), false);
  assert.deepEqual(meaningfulSignals(['country', 'country', '', null]), ['country']);
});

test('bloquea variantes probables para revisión antes de crear otro perfil', () => {
  assert.equal(artistNameAliasCandidate('Skankafe', 'Skanka Fe'), true);
  assert.equal(artistNameAliasCandidate('E Quimika Soul', 'Quimika Soul'), true);
  assert.equal(artistNameAliasCandidate('Juano Ledesma (duplicado)', 'Juano Ledesma'), true);
  assert.equal(artistNameAliasCandidate('Lord Ethnic', 'Lord Invader'), false);
});

test('calcula backoff exponencial acotado', () => {
  assert.equal(retryDelayMs(0), 500);
  assert.equal(retryDelayMs(3), 4000);
  assert.equal(retryDelayMs(20), 30000);
});

test('aplica jitter determinista y respeta Retry-After con un límite estricto', () => {
  assert.equal(jitteredRetryDelayMs(0, { random: () => 0 }), 400);
  assert.equal(jitteredRetryDelayMs(0, { random: () => 1 }), 600);
  assert.equal(jitteredRetryDelayMs(20, { random: () => 1 }), 30000);
  assert.equal(retryAfterDelayMs('12'), 12000);
  assert.equal(retryAfterDelayMs('120'), 30000);
  assert.equal(
    retryAfterDelayMs('Sat, 12 Sep 2026 10:00:12 GMT', Date.parse('Sat, 12 Sep 2026 10:00:00 GMT')),
    12000,
  );
});

test('a provider suspension is not retried and the Spotify album page stays within its limit', () => {
  assert.equal(retryAfterOutlastsRun('85274'), true);
  assert.equal(retryAfterOutlastsRun('12'), false);
  assert.equal(retryAfterOutlastsRun(null), false);
  assert.equal(retryAfterOutlastsRun('301', 0, 300_000), true);
  assert.equal(retryAfterOutlastsRun('300', 0, 300_000), false);
  assert.equal(retryAfterDelayMs('85274'), 30000);
  assert.ok(SPOTIFY_ALBUMS_PAGE_SIZE <= 10);
});

test('Spotify albums are only requested when MusicBrainz has releases to compare them with', () => {
  assert.equal(albumLookupCanMatch('spotify-id', new Array(1).fill({ title: 'Debut' })), true);
  assert.equal(albumLookupCanMatch('spotify-id', new Array(0)), false);
  assert.equal(albumLookupCanMatch('spotify-id', undefined), false);
  assert.equal(albumLookupCanMatch(undefined, new Array(1).fill({ title: 'Debut' })), false);
});

test('reinicia el contador de errores al reanudar y conserva el historial', () => {
  const checkpoint = prepareCheckpointForAttempt({
    completedArtists: [7],
    completedInventory: ['audit artist'],
    previousErrors: [{ artistId: 1, message: 'older failure' }],
    errors: [
      { artistId: 2, message: 'provider timeout' },
      { artistId: 3, message: 'provider timeout' },
      { artistId: 4, message: 'provider timeout' },
    ],
  });
  assert.deepEqual(checkpoint.completedArtists, [7]);
  assert.deepEqual(checkpoint.completedInventory, ['audit artist']);
  assert.equal(checkpoint.previousErrors.length, 4);
  assert.deepEqual(checkpoint.errors, []);
});

test('rota lotes diarios para no dejar perfiles posteriores al límite sin procesar', () => {
  const profiles = Array.from({ length: 501 }, (_, index) => index + 1);
  const firstDay = selectRunBatch(profiles, 500, '2026-08-07', true);
  const secondDay = selectRunBatch(profiles, 500, '2026-08-08', true);
  assert.equal(firstDay.length, 500);
  assert.equal(secondDay.length, 500);
  assert.equal(new Set([...firstDay, ...secondDay]).size, 501);
  assert.deepEqual(selectRunBatch(profiles, 500, '2026-08-07', false), profiles.slice(0, 500));
  assert.equal(parseArgs(['--rotate-batches']).rotateBatches, true);
});

test('permite ampliar de forma segura el timeout de la API de TDF', () => {
  assert.equal(apiRequestTimeoutMs(), 180_000);
  assert.equal(apiRequestTimeoutMs('300000'), 300_000);
  assert.throws(() => apiRequestTimeoutMs('999'), /between 1000 and 900000/);
  assert.throws(() => apiRequestTimeoutMs('not-a-number'), /between 1000 and 900000/);
});

test('redacta imágenes inline de los reportes sin alterar enlaces externos', () => {
  assert.equal(reportableLinkUrl('data:image/png;base64,secret-bytes'), '[inline-data-url-redacted]');
  assert.equal(reportableLinkUrl('https://official.example/artist.webp'), 'https://official.example/artist.webp');
  assert.equal(isPersistableResearchUrl('https://official.example/artist.webp'), true);
  assert.equal(isPersistableResearchUrl('http://official.example/artist.webp'), true);
  assert.equal(isPersistableResearchUrl('[inline-data-url-redacted]'), false);
  assert.equal(isPersistableResearchUrl('data:image/png;base64,secret-bytes'), false);
});

test('bloquea ingestión de imágenes sin derechos y atribución explícitos', () => {
  assert.throws(
    () => parseArgs(['--artist', '7', '--image-source-url', 'https://official.example/artist.jpg']),
    /image-rights/,
  );
  const options = parseArgs([
    '--mode', 'production', '--scope', 'media', '--artist', '7',
    '--image-source-url', 'https://official.example/artist.jpg',
    '--image-rights', 'licensed', '--image-attribution', 'Official press kit',
  ]);
  assert.equal(options.imageRights, 'licensed');
  assert.equal(options.imageAttribution, 'Official press kit');
});

test('reintenta límites de proveedor y se recupera sin duplicar la solicitud exitosa', async () => {
  const previousFetch = globalThis.fetch;
  let calls = 0;
  globalThis.fetch = async () => {
    calls += 1;
    return calls === 1
      ? new Response('{}', { status: 429 })
      : new Response('{"ok":true}', { status: 200 });
  };
  try {
    const response = await retryFetch('https://provider.test/resource', {}, {
      attempts: 2,
      timeoutMs: 1000,
      sleep: async () => undefined,
      random: () => 0.5,
    });
    assert.equal(response.status, 200);
    assert.equal(calls, 2);
  } finally {
    globalThis.fetch = previousFetch;
  }
});

test('clasifica una caída transitoria de proveedor como evidencia degradada sin ocultar fallos permanentes', async () => {
  const degraded = await optionalProviderResult('musicbrainz', async () => {
    throw new RetriableExternalProviderError('musicbrainz', 'artist search', 503);
  });
  assert.deepEqual(degraded, {
    value: null,
    outage: { provider: 'musicbrainz', failureClass: 'http_503' },
  });

  await assert.rejects(
    optionalProviderResult('spotify', async () => {
      throw new Error('spotify artist search failed (401)');
    }),
    /401/,
  );
});

test('no atribuye resultados vacíos a proveedores que no estuvieron disponibles', () => {
  const types = (outages) => publicProviderSearchSources('Artist', null, null, outages).map(({ type }) => type);
  assert.deepEqual(types([]), ['musicbrainz_search_no_exact_match', 'discogs_search_no_exact_match']);
  assert.deepEqual(types([{ provider: 'musicbrainz', failureClass: 'http_503' }]), ['discogs_search_no_exact_match']);
  assert.deepEqual(types([{ provider: 'discogs', failureClass: 'network' }]), ['musicbrainz_search_no_exact_match']);
  assert.deepEqual(types([{ provider: 'musicbrainz' }, { provider: 'discogs' }]), []);
  assert.deepEqual(publicProviderSearchSources('Artist', { id: 'mb' }, { id: 1 }), []);
});

test('ambas rutas de investigación conservan la clasificación de indisponibilidad', async () => {
  const source = await readFile(new URL('../artist-enrichment.mjs', import.meta.url), 'utf8');
  assert.match(source, /publicProviderSearchSources\(artistName, musicBrainz, discogs, providerOutages\)/);
  assert.match(source, /publicProviderSearchSources\(profile\.apDisplayName, musicBrainz, discogs, providerOutages\)/);
});

test('conserva como error una caída de red después de agotar el reintento acotado', async () => {
  const previousFetch = globalThis.fetch;
  globalThis.fetch = async () => { throw new TypeError('network unavailable'); };
  try {
    await assert.rejects(
      retryFetch('https://provider.test/resource', {}, {
        attempts: 2,
        timeoutMs: 1000,
        sleep: async () => undefined,
        random: () => 0.5,
      }),
      (error) => error instanceof RetryFetchExhaustedError,
    );
  } finally {
    globalThis.fetch = previousFetch;
  }
});

test('propaga fallos del proxy de Google Drive sin incluir el token en el error', async () => {
  const previousFetch = globalThis.fetch;
  globalThis.fetch = async () => new Response('{"error":"drive unavailable"}', { status: 502 });
  try {
    await assert.rejects(
      uploadTdfDriveFile(
        'https://tdf.test',
        'secret-admin-token',
        'artist.webp',
        'image/webp',
        Buffer.from('image'),
        'a'.repeat(64),
      ),
      (error) => error instanceof Error
        && error.message.includes('502')
        && !error.message.includes('secret-admin-token'),
    );
  } finally {
    globalThis.fetch = previousFetch;
  }
});

test('no publica una URL de Drive cuando la política rechaza compartir el archivo', async () => {
  const previousFetch = globalThis.fetch;
  globalThis.fetch = async (rawUrl) => {
    const url = new URL(rawUrl);
    if (url.pathname.endsWith('/permissions')) {
      return new Response('{"error":"sharing disabled"}', { status: 403 });
    }
    return new Response('{"files":[{"id":"private-drive-file"}]}', {
      status: 200,
      headers: { 'content-type': 'application/json' },
    });
  };
  try {
    await assert.rejects(
      uploadDriveFile(
        'drive-token-never-logged',
        'artist-folder',
        'artist.webp',
        'image/webp',
        Buffer.from('image'),
      ),
      (error) => error instanceof Error
        && error.message.includes('403')
        && !error.message.includes('drive-token-never-logged'),
    );
  } finally {
    globalThis.fetch = previousFetch;
  }
});

test('valida la firma real de imágenes y no confunde cualquier contenedor ISO con AVIF', () => {
  assert.equal(detectImageMime(Buffer.from('ffd8ff00', 'hex')), 'image/jpeg');
  assert.equal(detectImageMime(Buffer.from('89504e470d0a1a0a', 'hex')), 'image/png');
  assert.equal(detectImageMime(Buffer.from('524946460000000057454250', 'hex')), 'image/webp');
  assert.equal(detectImageMime(Buffer.from('000000186674797061766966', 'hex')), 'image/avif');
  assert.equal(detectImageMime(Buffer.from('000000186674797069736f6d', 'hex')), null);
  assert.equal(detectImageMime(Buffer.from('<svg></svg>')), null);
});

test('rechaza una ejecución solapada con heartbeat reciente', async () => {
  const previousFetch = globalThis.fetch;
  const previousToken = process.env.ADMIN_TOKEN;
  const previousBase = process.env.TDF_API_BASE;
  globalThis.fetch = async () => new Response(JSON.stringify({
    aerId: 91,
    aerRunKey: 'operator:production:full:full:2026-08-05',
    aerStatus: 'running',
    aerPhase: 'external_research',
    aerHeartbeatAt: new Date().toISOString(),
  }), { status: 200 });
  try {
    process.env.ADMIN_TOKEN = 'overlap-test-token';
    process.env.TDF_API_BASE = 'https://tdf-api.test.invalid';
    await assert.rejects(
      runPipeline(parseArgs(['--mode', 'production', '--scope', 'full'])),
      /already active/,
    );
  } finally {
    if (previousToken == null) delete process.env.ADMIN_TOKEN;
    else process.env.ADMIN_TOKEN = previousToken;
    if (previousBase == null) delete process.env.TDF_API_BASE;
    else process.env.TDF_API_BASE = previousBase;
    globalThis.fetch = previousFetch;
  }
});

test('audita, persiste checkpoints y finaliza el run sin consultar proveedores externos', async () => {
  const requests = [];
  const previousFetch = globalThis.fetch;
  globalThis.fetch = async (rawUrl, options = {}) => {
    const url = new URL(rawUrl);
    const request = { method: options.method ?? 'GET', url: url.pathname + url.search, body: String(options.body ?? '') };
    requests.push(request);
    let payload;
    let status = 200;
    if (request.method === 'POST' && request.url === '/admin/artists/enrichment/runs') {
      payload = { aerId: 1, aerRunKey: 'test', aerStatus: 'completed' };
    } else if (request.method === 'PATCH' && request.url === '/admin/artists/enrichment/runs/1') {
      payload = { aerId: 1, aerRunKey: 'test', aerStatus: JSON.parse(request.body).aeruStatus };
    } else if (request.method === 'GET' && request.url === '/admin/artists/profiles') {
      payload = [{ apArtistId: 7, apDisplayName: 'Audit Artist', apHeroImageUrl: null }];
    } else if (request.method === 'GET' && request.url === '/admin/artists/enrichment/overview') {
      payload = {
        aeoProfiles: [{ apeArtistId: 7, apeArtistName: 'Audit Artist', apeReviewStatus: 'unverified', apeMissingFields: ['heroImageUrl'], apeBrokenFields: [] }],
        aeoInventory: [{ airId: 1 }],
        aeoSources: [],
        aeoSuggestions: [],
        aeoChanges: [],
        aeoRuns: [],
        aeoIdentityCandidates: [],
        aeoMedia: [],
      };
    } else {
      status = 404;
      payload = { error: 'not found' };
    }
    return new Response(JSON.stringify(payload), {
      status,
      headers: { 'content-type': 'application/json' },
    });
  };
  const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-enrichment-test-'));
  const previousToken = process.env.ADMIN_TOKEN;
  const previousBase = process.env.TDF_API_BASE;
  try {
    process.env.ADMIN_TOKEN = 'test-token-never-logged';
    process.env.TDF_API_BASE = 'https://tdf-api.test.invalid';
    const reportPath = path.join(tempDir, 'report.json');
    const report = await runPipeline({
      mode: 'dry_run',
      scope: 'audit',
      artistId: null,
      batchSize: 25,
      concurrency: 3,
      autoPublish: false,
      resume: false,
      checkpoint: path.join(tempDir, 'checkpoint.json'),
      report: reportPath,
    });
    assert.equal(report.artists.length, 1);
    assert.equal(report.artists[0].missingImage, true);
    assert.equal(report.errors.length, 0);
    assert.equal(JSON.parse(await readFile(reportPath, 'utf8')).runId, 1);
    assert.equal(requests.filter((item) => item.method === 'PATCH').length, 3);
    assert.equal(JSON.parse(requests.find((item) => item.method === 'PATCH').body).aeruPhase, 'external_research_claim');
    assert.equal(JSON.parse(requests.at(-1).body).aeruStatus, 'completed');
    assert.deepEqual(
      JSON.parse(JSON.parse(requests.at(-1).body).aeruErrorSummary),
      { artists: [], execution: null },
    );
    assert.ok(requests.every((item) => !item.body.includes('test-token-never-logged')));
  } finally {
    if (previousToken == null) delete process.env.ADMIN_TOKEN;
    else process.env.ADMIN_TOKEN = previousToken;
    if (previousBase == null) delete process.env.TDF_API_BASE;
    else process.env.TDF_API_BASE = previousBase;
    globalThis.fetch = previousFetch;
    await rm(tempDir, { recursive: true, force: true });
  }
});

test('genera WebP y AVIF decodificables dentro de dimensiones y presupuestos', async () => {
  const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-media-test-'));
  try {
    const input = path.join(tempDir, 'input.png');
    const square = path.join(tempDir, 'square.webp');
    const landscape = path.join(tempDir, 'landscape.avif');
    await execFileAsync('ffmpeg', [
      '-hide_banner', '-loglevel', 'error', '-f', 'lavfi',
      '-i', 'color=c=0x336699:s=1200x800', '-frames:v', '1', input,
    ]);
    const squareBytes = await transcodeWithinBudget(
      input,
      square,
      'webp',
      'scale=1024:1024:force_original_aspect_ratio=decrease,pad=1024:1024:(ow-iw)/2:(oh-ih)/2',
      400 * 1024,
    );
    const landscapeBytes = await transcodeWithinBudget(
      input,
      landscape,
      'avif',
      'scale=1600:900:force_original_aspect_ratio=decrease,pad=1600:900:(ow-iw)/2:(oh-ih)/2',
      500 * 1024,
    );
    assert.deepEqual(await probeImage(square), { width: 1024, height: 1024 });
    assert.deepEqual(await probeImage(landscape), { width: 1600, height: 900 });
    assert.ok(squareBytes <= 400 * 1024);
    assert.ok(landscapeBytes <= 500 * 1024);
  } finally {
    await rm(tempDir, { recursive: true, force: true });
  }
});

test('a single failed item below the stop threshold records failure and rejects the worker result', async () => {
  const requests = [];
  const previousFetch = globalThis.fetch;
  const names = ['ADMIN_TOKEN', 'TDF_API_BASE', 'API_BASE'];
  const previousEnv = Object.fromEntries(names.map(name => [name, process.env[name]]));
  const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-enrichment-failure-'));
  globalThis.fetch = async (rawUrl, options = {}) => {
    const url = new URL(rawUrl);
    assert.equal(url.origin, 'https://api.tdfrecords.net');
    const request = { method: options.method ?? 'GET', path: url.pathname, body: options.body ? JSON.parse(options.body) : null };
    requests.push(request);
    let payload, status = 200;
    if (request.method === 'POST' && request.path === '/admin/artists/enrichment/runs') {
      payload = { aerId: 1, aerRunKey: 'synthetic', aerStatus: 'completed' };
    } else if (request.method === 'PATCH' && request.path === '/admin/artists/enrichment/runs/1') {
      payload = { aerId: 1, aerRunKey: 'synthetic', aerStatus: request.body.aeruStatus };
    } else if (request.path === '/admin/artists/profiles') {
      payload = [{ apArtistId: 7, apDisplayName: 'Synthetic artist', apHeroImageUrl: 'https://example.invalid/rights-unconfirmed.jpg' }];
    } else if (request.path === '/admin/artists/enrichment/overview') {
      payload = { aeoProfiles: [], aeoInventory: [], aeoSources: [], aeoSuggestions: [], aeoChanges: [], aeoRuns: [], aeoIdentityCandidates: [], aeoMedia: [] };
    } else if (request.path === '/admin/artists/enrichment/sources') {
      status = 400; payload = { error: 'synthetic source persistence rejection' };
    } else { throw new Error('Unexpected synthetic request: ' + request.path); }
    return new Response(JSON.stringify(payload), { status, headers: { 'content-type': 'application/json' } });
  };
  try {
    process.env.ADMIN_TOKEN = 'synthetic-never-logged';
    delete process.env.TDF_API_BASE; delete process.env.API_BASE;
    await assert.rejects(runPipeline({
      mode: 'production', scope: 'audit', artistId: null, batchSize: 25,
      concurrency: 1, autoPublish: false, resume: false,
      checkpoint: path.join(tempDir, 'checkpoint.json'), report: path.join(tempDir, 'report.json'),
    }), /failed item/);
    const report = JSON.parse(await readFile(path.join(tempDir, 'report.json'), 'utf8'));
    assert.equal(report.errors.length, 1);
    assert.equal(report.haltedBySafetyThreshold, false);
    assert.equal(requests.at(-1).body.aeruStatus, 'failed');
    assert.equal(JSON.parse(requests.at(-1).body.aeruCounters).errors, 1);
  } finally {
    globalThis.fetch = previousFetch;
    for (const name of names) {
      if (previousEnv[name] == null) delete process.env[name]; else process.env[name] = previousEnv[name];
    }
    await rm(tempDir, { recursive: true, force: true });
  }
});


test('scheduled enrichment targets canonical production and retains publication opt-in', async () => {
  const workflow = parseYaml(await readFile(new URL('../../.github/workflows/artist-enrichment-daily.yml', import.meta.url), 'utf8'));
  assert.equal(workflow.jobs.enrich.env.TDF_API_BASE, 'https://api.tdfrecords.net');
  assert.equal(workflow.on.workflow_dispatch.inputs.mode.default, 'dry-run');
  assert.equal(workflow.on.workflow_dispatch.inputs.auto_publish.default, false);
  const scheduled = workflow.jobs.enrich.steps.find(step => step.if === "github.event_name == 'schedule'");
  assert.ok(scheduled);
  assert.doesNotMatch(scheduled.run, /--auto-publish|--image-source/);
  assert.equal(workflow.concurrency['cancel-in-progress'], false);
});

for (const imageStatus of [200, 404]) {
  test(`external image HTTP ${imageStatus} keeps network validation separate from media rights`, async () => {
    const savedFetch = globalThis.fetch;
    const savedToken = process.env.ADMIN_TOKEN;
    const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-image-audit-'));
    const sources = [];
    globalThis.fetch = async (rawUrl, options = {}) => {
      const url = new URL(rawUrl);
      if (url.origin === 'https://images.example.test') {
        assert.equal(options.method, 'HEAD');
        return new Response(null, { status: imageStatus });
      }
      assert.equal(url.origin, 'https://api.tdfrecords.net');
      let data = { aerId: 1, aerRunKey: 'synthetic-image-audit', aerStatus: 'completed' };
      if (url.pathname === '/admin/artists/profiles') data = [{ apArtistId: 7, apDisplayName: 'Synthetic artist', apHeroImageUrl: 'https://images.example.test/photo.jpg' }];
      else if (url.pathname === '/admin/artists/enrichment/overview') data = { aeoProfiles: [], aeoInventory: [], aeoSources: [], aeoSuggestions: [], aeoChanges: [], aeoRuns: [], aeoIdentityCandidates: [], aeoMedia: [] };
      else if (url.pathname === '/admin/artists/enrichment/sources') {
        sources.push(JSON.parse(options.body)); data = { arsId: sources.length };
      } else assert.match(url.pathname, /^\/admin\/artists\/enrichment\/runs(?:\/1)?$/);
      return new Response(JSON.stringify(data), { headers: { 'content-type': 'application/json' } });
    };
    try {
      process.env.ADMIN_TOKEN = 'synthetic-image-audit';
      await runPipeline({ mode: 'production', scope: 'audit', artistId: 7, batchSize: 1, concurrency: 1, autoPublish: false, resume: false, checkpoint: path.join(tempDir, 'checkpoint.json'), report: path.join(tempDir, 'report.json') });
      assert.equal(sources.length, 2);
      assert.equal(sources[0].arscSourceType, imageStatus === 200 ? 'link_validation_valid' : 'link_validation_broken');
      assert.equal(sources[1].arscSourceType, 'media_rights_review');
      assert.equal(JSON.parse(sources[1].arscAttribution).rightsStatus, 'unconfirmed');
      assert.equal(JSON.parse(sources[0].arscAttribution).httpStatus, imageStatus);
      assert.equal(isTdfManagedImageUrl('https://www.tdfrecords.net/assets/artist.webp'), true);
      assert.equal(isTdfManagedImageUrl('https://tdfrecords.net/assets/artist.webp'), true);
      assert.equal(isTdfManagedImageUrl('https://www.tdfrecords.net.evil.test/photo.jpg'), false);
    } finally {
      globalThis.fetch = savedFetch;
      if (savedToken == null) delete process.env.ADMIN_TOKEN; else process.env.ADMIN_TOKEN = savedToken;
      await rm(tempDir, { recursive: true, force: true });
    }
  });
}

test('manual enrichment uses the current API while retaining both explicit overrides', async () => {
  const savedFetch = globalThis.fetch;
  const keys = ['ADMIN_TOKEN', 'TDF_API_BASE', 'API_BASE'];
  const savedEnv = Object.fromEntries(keys.map(key => [key, process.env[key]]));
  try {
    process.env.ADMIN_TOKEN = 'audit-test-token';
    for (const [tdfBase, legacyBase, expected] of [
      [undefined, undefined, 'https://api.tdfrecords.net'],
      ['https://isolated.invalid', 'https://unused.invalid', 'https://isolated.invalid'],
      [undefined, 'https://legacy-test.invalid', 'https://legacy-test.invalid'],
    ]) {
      for (const [key, value] of [['TDF_API_BASE', tdfBase], ['API_BASE', legacyBase]]) {
        if (value === undefined) delete process.env[key]; else process.env[key] = value;
      }
      const requests = [];
      globalThis.fetch = async (url, options) => {
        requests.push({ url, options });
        return { ok: true, status: 200, text: async () => JSON.stringify({
          aerStatus: 'running', aerHeartbeatAt: new Date().toISOString(), aerRunKey: 'audit',
        }) };
      };
      await assert.rejects(runPipeline(parseArgs(['--mode', 'dry-run', '--scope', 'audit'])), /already active/);
      assert.equal(requests.length, 1);
      assert.equal(requests[0].url, expected + '/admin/artists/enrichment/runs');
      assert.equal(requests[0].options.headers.Authorization, 'Bearer audit-test-token');
    }
  } finally {
    globalThis.fetch = savedFetch;
    for (const key of keys) {
      if (savedEnv[key] === undefined) delete process.env[key]; else process.env[key] = savedEnv[key];
    }
  }
});

test('managed image recognition includes the canonical API without trusting lookalike hosts', () => {
  for (const url of [
    'https://api.tdfrecords.net/assets/serve/artist.jpg',
    'https://drive.google.com/file/d/reviewed-file',
  ]) assert.equal(isTdfManagedImageUrl(url), true, url);
  for (const url of [
    'https://api.tdfrecords.net.attacker.invalid/assets/serve/artist.jpg',
    'https://untrusted.example/artist.jpg',
    'https://retired-host.example/assets/serve/legacy.jpg',
    'not a URL',
  ]) assert.equal(isTdfManagedImageUrl(url), false, url);
});


test('fills empty fields while leaving artist content for human review', () => {
  assert.equal(automaticFieldFillAllowed('bio', null), true);
  assert.equal(automaticFieldFillAllowed('bio', 'My approved bio'), false);
  assert.equal(automaticFieldFillAllowed('heroImageUrl', '/artist-fallback.svg'), true);
  assert.equal(automaticFieldFillAllowed('heroImageUrl', 'https://artist.example/photo.jpg'), false);
  assert.equal(parseArgs(['--scope', 'profiles']).scope, 'profiles');
});

test('internal images require the exact artist, explicit rights and a managed public asset', () => {
  const profile = { apArtistId: 7, apHeroImageUrl: null };
  const asset = { amaId: 42, amaArtistId: 7, amaAssetKind: 'landscape',
    amaRightsStatus: 'authorized', amaSourceAttribution: 'Artist-approved press kit',
    amaSourceUrl: 'https://artist.example/press.jpg',
    amaPublicUrl: 'https://api.tdfrecords.net/assets/serve/press.webp' };
  assert.equal(internalArtistMedia(profile, [asset])[0].assetId, 42);
  for (const changed of [{ amaArtistId: 8 }, { amaRightsStatus: 'unconfirmed' },
    { amaPublicUrl: 'https://unknown.example/press.jpg' }, { amaSourceAttribution: '' }]) {
    assert.deepEqual(internalArtistMedia(profile, [{ ...asset, ...changed }]), []);
  }
  assert.deepEqual(internalArtistMedia({ ...profile, apHeroImageUrl: 'https://artist.example/current.jpg' }, [asset])
    .filter(item => item.field === 'heroImageUrl'), []);
  assert.deepEqual(internalArtistMedia(profile, [asset], [{ aesArtistId: 7, aesStatus: 'rejected',
    aesFieldName: 'heroImageUrl', aesProposedValue: asset.amaPublicUrl }])
    .filter(item => item.field === 'heroImageUrl'), []);
});

test('registered authorized images are reused before external providers and without uploads', async () => {
  const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-internal-media-'));
  const previousFetch = globalThis.fetch;
  const previousToken = process.env.ADMIN_TOKEN;
  process.env.ADMIN_TOKEN = 'synthetic-test-token';
  const writes = [];
  const media = { amaId: 42, amaArtistId: 7, amaAssetKind: 'landscape',
    amaRightsStatus: 'licensed', amaSourceAttribution: 'Reviewed artist press kit',
    amaSourceUrl: 'https://official.example/press.jpg',
    amaPublicUrl: 'https://api.tdfrecords.net/assets/serve/artist-7.webp' };
  globalThis.fetch = async (url, options = {}) => {
    const route = new URL(url).pathname;
    let result = {};
    if (options.method === 'POST' && route.endsWith('/runs')) result = { aerId: 1, aerRunKey: 'fixture', aerStatus: 'completed' };
    else if (route === '/admin/artists/profiles') result = [{ apArtistId: 7, apDisplayName: 'Fixture Artist' }];
    else if (route.endsWith('/overview')) result = { aeoProfiles: [], aeoInventory: [], aeoSuggestions: [], aeoIdentityCandidates: [], aeoMedia: [media] };
    else if (route.endsWith('/suggestions')) {
      const body = JSON.parse(options.body); writes.push(body);
      result = { aesId: writes.length, aesAutoPublish: body.aescAutoPublish, aesStatus: 'pending' };
    } else if (options.method === 'PATCH' && route.includes('/suggestions/')) result = { aesStatus: 'approved' };
    else if (!(options.method === 'PATCH' && route.includes('/runs/'))) throw new Error(`Unexpected provider or upload: ${url}`);
    return { ok: true, status: 200, text: async () => JSON.stringify(result) };
  };
  try {
    const report = await runPipeline(parseArgs(['--mode', 'production', '--scope', 'media', '--auto-publish',
      '--checkpoint', path.join(tempDir, 'checkpoint.json'), '--report', path.join(tempDir, 'report.json')]));
    assert.equal(report.artists[0].internalMedia[0].status, 'approved');
    assert.equal(writes[0].aescArtistId, 7);
    assert.equal(writes[0].aescAutoPublish, true);
    assert.equal(report.artists[0].media.length, 0);
  } finally {
    globalThis.fetch = previousFetch;
    if (previousToken == null) delete process.env.ADMIN_TOKEN; else process.env.ADMIN_TOKEN = previousToken;
    await rm(tempDir, { recursive: true, force: true });
  }
});


test('external rights are scoped to the exact artist and reviewed source bytes', () => {
  const source = { arsId: 1, arsArtistId: 7, arsSourceType: 'authorized_artist_image',
    arsSourceUrl: 'https://official.example/portrait.jpg', arsContentHash: 'a'.repeat(64),
    arsAttribution: JSON.stringify({ rights: 'licensed', attribution: 'Reviewed press kit permission' }) };
  assert.equal(authorizedArtistImageSource({ apArtistId: 7 }, [source]).contentHash, 'a'.repeat(64));
  assert.equal(authorizedArtistImageSource({ apArtistId: 8 }, [source]), null);
  assert.equal(authorizedArtistImageSource({ apArtistId: 7 }, [{ ...source, arsContentHash: null }]), null);
  assert.equal(authorizedArtistImageSource({ apArtistId: 7 }, [{ ...source, arsAttribution: '{}' }]), null);
  assert.equal(authorizedArtistImageSource({ apArtistId: 7, apHeroImageUrl: 'https://artist.example/current.jpg' }, [source]), null);
});

test('biography synthesis uses supplied verified facts without inventing achievements', () => {
  assert.equal(verifiedArtistBiography({ name: 'Roj(o)' }), null);
  assert.equal(verifiedArtistBiography({ name: 'Roj(o)', city: 'Quito', genres: ['Rock'], releases: [{ title: 'Ritual' }] }),
    'Roj(o) Ubicación: Quito. Géneros: Rock. Lanzamientos: Ritual.');
});


test('existing-profile batch enumerates first and never starts global discovery', async () => {
  const tempDir = await mkdtemp(path.join(os.tmpdir(), 'tdf-existing-only-'));
  const savedFetch = globalThis.fetch;
  const savedToken = process.env.ADMIN_TOKEN;
  process.env.ADMIN_TOKEN = 'fixture';
  const calls = [];
  globalThis.fetch = async (url, options = {}) => {
    calls.push([new URL(url).pathname, options.method]);
    assert.equal(options.method, 'GET');
    assert.equal(new URL(url).pathname, '/admin/artists/profiles');
    return new Response('[]', { status: 200 });
  };
  try {
    const report = await runPipeline(parseArgs(['--scope', 'profiles', '--mode', 'production',
      '--checkpoint', path.join(tempDir, 'checkpoint.json'), '--report', path.join(tempDir, 'report.json')]));
    assert.equal(calls.length, 1);
    assert.deepEqual(report.artists, []);
    assert.deepEqual(report.possibleDuplicates, []);
  } finally {
    globalThis.fetch = savedFetch;
    if (savedToken == null) delete process.env.ADMIN_TOKEN; else process.env.ADMIN_TOKEN = savedToken;
    await rm(tempDir, { recursive: true, force: true });
  }
});


test('internal derivatives cannot silently replace an artist-chosen portrait', () => {
  const profile = { apArtistId: 7, apHeroImageUrl: 'https://api.tdfrecords.net/assets/current.webp' };
  const oldSquare = { amaId: 2, amaArtistId: 7, amaAssetKind: 'square', amaRightsStatus: 'authorized',
    amaSourceAttribution: 'Reviewed', amaSourceContentHash: 'old-hash',
    amaPublicUrl: 'https://api.tdfrecords.net/assets/old-square.webp' };
  assert.deepEqual(internalArtistMedia(profile, [oldSquare]), []);
  const current = { ...oldSquare, amaId: 3, amaAssetKind: 'landscape', amaSourceContentHash: 'new-hash', amaPublicUrl: profile.apHeroImageUrl };
  const newSquare = { ...oldSquare, amaId: 4, amaSourceContentHash: 'new-hash', amaPublicUrl: 'https://api.tdfrecords.net/assets/current-square.webp' };
  const proposals = internalArtistMedia(profile, [oldSquare, current, newSquare]);
  assert.equal(proposals.find(item => item.field === 'heroSquareUrl').assetId, 4);
  assert.equal(proposals.some(item => item.proposed === oldSquare.amaPublicUrl), false);
});

test('an explicit image for the artist skips automatic internal media reuse', () => {
  const profile = { apArtistId: 7 };
  assert.equal(explicitImageRequested(profile, { imageSourceUrl: 'https://example.test/a.jpg', artistId: 7 }), true);
  assert.equal(explicitImageRequested(profile, { imageSourceUrl: null, artistId: 7 }), false);
  assert.equal(explicitImageRequested(profile, { imageSourceUrl: 'https://example.test/a.jpg', artistId: 8 }), false);
  assert.equal(explicitImageRequested(profile, {}), false);
});

test('the Spotify token is requested again before it expires during a long run', async () => {
  assert.equal(spotifyTokenNeedsRenewal(10_000_000, 10_000_000 - 120_001), false);
  assert.equal(spotifyTokenNeedsRenewal(10_000_000, 10_000_000 - 120_000), true);
  assert.equal(spotifyTokenNeedsRenewal(undefined, 0), true);

  let nowMs = 0;
  let requests = 0;
  const token = spotifyTokenSource({
    now: () => nowMs,
    request: async () => { requests += 1; return { token: `token-${requests}`, expiresInSeconds: 3600 }; },
  });
  const first = token();
  const concurrent = token();
  assert.equal(await first, 'token-1');
  assert.equal(await concurrent, 'token-1');
  assert.equal(requests, 1);
  nowMs = 3_479_000;
  assert.equal(await token(), 'token-1');
  nowMs = 3_480_000;
  assert.equal(await token(), 'token-2');
  assert.equal(requests, 2);

  const absent = spotifyTokenSource({ request: async () => null });
  assert.equal(await absent(), null);
});

test('a run stops starting new work once its time budget is spent', () => {
  assert.equal(runTimeBudgetMs(''), 90 * 60_000);
  assert.equal(runTimeBudgetMs('45'), 45 * 60_000);
  assert.throws(() => runTimeBudgetMs('0'), /between 1 and 600/);
  assert.throws(() => runTimeBudgetMs('soon'), /between 1 and 600/);
  assert.equal(runTimeBudgetExceeded(0, 90 * 60_000 - 1, 90 * 60_000), false);
  assert.equal(runTimeBudgetExceeded(0, 90 * 60_000, 90 * 60_000), true);
});

test('a failed follow-up lookup is reported with its status and the wait the provider asked for', () => {
  const limited = secondaryLookupFailure('spotify', 'artist albums', {
    status: 429,
    headers: new Headers({ 'retry-after': '3600' }),
  });
  assert.equal(limited.provider, 'spotify');
  assert.equal(limited.operation, 'artist albums');
  assert.equal(limited.failureClass, 'http_429');
  assert.equal(limited.retryAfter, '3600');
  assert.equal(secondaryLookupFailure('discogs', 'artist details', { status: 404, headers: new Headers() }).retryAfter, null);
});
