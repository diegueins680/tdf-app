import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import test, { afterEach } from 'node:test';
import { onRequest as middleware } from '../../functions/_middleware.js';
import { onRequestGet as artistRequest } from '../../functions/artista/[slugOrId].js';
import { onRequestGet as cityRequest } from '../../functions/conciertos/[city].js';
import { onRequestGet as directoryRequest } from '../../functions/directorio/[slug].js';
import { onRequestGet as venueRequest } from '../../functions/venues/[venueId].js';
import { onRequest as eventRequest } from '../../functions/eventos/[eventId].js';
import { onRequestGet as eventsIndexRequest } from '../../functions/eventos/index.js';
import { onRequestGet as concertsIndexRequest } from '../../functions/conciertos/index.js';
import { onRequestGet as sitemapRequest } from '../../functions/sitemap.xml.js';
import { onRequestGet as classifiedRequest } from '../../functions/clasificados/[slug].js';
import { citySlug } from '../../functions/_shared/city-events.mjs';
import { summarize } from '../../functions/_shared/page-preview.mjs';
import { artistPath } from '../../functions/_shared/public-records.mjs';
import { pathsInSitemap } from '../../functions/_shared/sitemap.mjs';
import { publicPage } from '../../functions/_shared/public-pages.mjs';

const shell = '<!doctype html><html lang="es"><head><title>TDF Records</title><script src="/app.js"></script></head><body><div id="root"></div></body></html>';
const html = () => new Response(shell, { headers: { 'Content-Type': 'text/html; charset=utf-8', ETag: '"shell"' } });
const realFetch = globalThis.fetch;
afterEach(() => { globalThis.fetch = realFetch; });

// Routes by path prefix; a value may be a status number or a JSON body.
function api(routes) {
  globalThis.fetch = async (input) => {
    const { pathname, search } = new URL(input);
    const key = Object.keys(routes).find((route) => `${pathname}${search}`.startsWith(route));
    const answer = key ? routes[key] : 404;
    return typeof answer === 'number' ? new Response('', { status: answer }) : Response.json(answer);
  };
}

const context = (path, params = {}, next = html) => ({
  params,
  env: { ASSETS: { fetch: async () => new Response(readFileSync(new URL('../../tdf-hq-ui/public/sitemap.xml', import.meta.url))) } },
  request: new Request(`https://www.tdfrecords.net${path}`),
  next: async () => next(),
});

const artist = {
  apArtistId: 590, apSlug: 'skanka', apDisplayName: 'Skanka <b>Fe</b>', apGenres: 'Punk', apCity: 'Quito',
  apBio: '</script><script>alert(1)</script>', apHeroImageUrl: 'https://cdn.example.test/skanka.jpg',
  apSpotifyUrl: 'https://open.spotify.com/artist/abc?si=tracking', apInstagramUrl: 'javascript:alert(1)',
};
const upcoming = [
  { publicUpcomingEventId: '2', publicUpcomingEventTitle: 'Segundo', publicUpcomingEventCity: 'Samborondón', publicUpcomingEventStart: '2030-02-01T01:00:00Z' },
  { publicUpcomingEventId: '1', publicUpcomingEventTitle: 'Primero', publicUpcomingEventCity: 'Samborondón', publicUpcomingEventStart: '2030-01-01T01:00:00Z' },
  { publicUpcomingEventId: '3', publicUpcomingEventTitle: 'Sin ciudad', publicUpcomingEventCity: null, publicUpcomingEventStart: '2030-01-01T01:00:00Z' },
];

test('an artist page names the artist, escapes what they wrote, and has one address', async () => {
  api({ '/artists/590/public': artist });
  const response = await artistRequest(context('/artista/590', { slugOrId: '590' }));
  const body = await response.text();
  assert.equal(response.status, 200);
  assert.equal(response.headers.get('Cache-Control'), 'no-store');
  assert.equal(response.headers.get('ETag'), null);
  assert.match(body, /<title>Skanka &lt;b&gt;Fe&lt;\/b&gt; · TDF Records<\/title>/);
  assert.match(body, /rel="canonical" href="https:\/\/www\.tdfrecords\.net\/artista\/skanka"/);
  assert.match(body, /property="og:image" content="https:\/\/cdn\.example\.test\/skanka\.jpg"/);
  assert.doesNotMatch(body, /alert\(1\)<\/script>|javascript:|si=tracking/);
  const data = JSON.parse(/ld\+json">([\s\S]*?)<\/script>/.exec(body)[1]);
  assert.equal(data['@type'], 'MusicGroup');
  assert.deepEqual(data.sameAs, ['https://open.spotify.com/artist/abc']);
  // The watchdog needs #root empty until the app renders.
  assert.match(body, /<div id="root"><\/div>/);
});

test('unknown, unavailable and reserved artist addresses keep the app and tell crawlers the truth', async () => {
  api({ '/artists/caido/public': 500 });
  for (const [reference, status] of [['nadie', 404], ['../x', 404], ['caido', 503]]) {
    const response = await artistRequest(context('/artista/x', { slugOrId: reference }));
    assert.equal(response.status, status);
    assert.match(response.headers.get('X-Robots-Tag'), /noindex/);
    assert.equal(await response.text(), shell);
  }
  const form = await artistRequest(context('/artista/crear', { slugOrId: 'crear' }));
  assert.equal(form.status, 200);
  assert.equal(form.headers.get('X-Robots-Tag'), null);
});

test('the studio is not called TDF Records twice', async () => {
  api({ '/directory/profiles/tdf': { slug: 'tdf', name: 'TDF Records', kind: 'studio', locations: [], services: [] } });
  const body = await (await directoryRequest(context('/directorio/tdf', { slug: 'tdf' }))).text();
  assert.match(body, /<title>TDF Records<\/title>/);
});

test('a revalidated page (304) passes through untouched', async () => {
  api({ '/artists/590/public': artist });
  const response = await artistRequest(context('/artista/590', { slugOrId: '590' }, () => new Response(null, { status: 304 })));
  assert.equal(response.status, 304);
});

test('a venue without a picture uses the TDF icon and a small card', async () => {
  api({ '/directory/venues/56': { id: 56, name: 'Apu Wasi', imageUrl: null, location: { city: 'Quito', countryCode: 'EC' } } });
  const body = await (await venueRequest(context('/venues/56', { venueId: '56' }))).text();
  assert.match(body, /<title>Apu Wasi, Quito · TDF Records<\/title>/);
  assert.match(body, /name="twitter:card" content="summary"/);
  assert.match(body, /tdf-app-icon-1024\.png/);
  const old = await venueRequest(context('/venues/domo-del-pululahua', { venueId: 'domo-del-pululahua' }));
  assert.equal(old.headers.get('Location'), 'https://www.tdfrecords.net/domo-del-pululahua');
});

test('a city page lists its events in date order; a city with nothing on is not indexed', async () => {
  const asked = [];
  api({ '/social-events/upcoming': upcoming });
  const answer = globalThis.fetch;
  globalThis.fetch = async (input) => { asked.push(new URL(input).searchParams.get('city')); return answer(input); };
  const body = await (await cityRequest(context('/conciertos/samborondon', { city: 'samborondon' }))).text();
  assert.match(body, /<title>Conciertos y eventos en Samborondón · TDF Records<\/title>/);
  const links = [...body.matchAll(/<a href="([^"]+)"/g)].map((match) => match[1]);
  assert.deepEqual(links, ['/eventos/1', '/eventos/2']);
  const empty = await (await cityRequest(context('/conciertos/loja', { city: 'loja' }))).text();
  assert.match(empty, /name="robots" content="noindex,follow"/);
  // The city is filtered by the API before its 200-event limit.
  assert.deepEqual(asked, ['samborondon', 'loja']);
});

test('the bare /eventos and /conciertos addresses lead to the public agenda', () => {
  for (const [request, path] of [[eventsIndexRequest, '/eventos'], [concertsIndexRequest, '/conciertos']]) {
    const response = request(context(path));
    assert.equal(response.status, 301);
    assert.equal(response.headers.get('Location'), 'https://www.tdfrecords.net/social/eventos');
  }
});

test('a listing derived from a long profile slug still has its page', async () => {
  const slug = `${'a'.repeat(120)}-perfil`;
  api({ [`/directory/classifieds/${slug}`]: { title: 'Banda disponible', description: 'Shows en vivo.' } });
  const response = await classifiedRequest(context(`/clasificados/${slug}`, { slug }));
  assert.equal(response.status, 200);
  assert.match(await response.text(), /<title>Banda disponible · TDF Records<\/title>/);
  assert.equal((await classifiedRequest(context('/clasificados/Mal_Slug', { slug: 'Mal_Slug' }))).status, 404);
});

test('the sitemap lists every public page once, at its canonical address', async () => {
  api({
    // Listings derived from a profile only appear when classifieds are asked for by name.
    '/directory/search?limit=50&entityType=classified': { items: [{ type: 'classified', slug: 'banda-perfil' }], nextCursor: null },
    '/directory/search?limit=50&cursor=next': { items: [{ type: 'venue', id: '56' }], nextCursor: null },
    '/directory/search': {
      items: [
        { type: 'profile', canonicalPath: '/artista/590' }, { type: 'profile', canonicalPath: '/artista/7' },
        { type: 'event', id: '1' }, { type: 'profile', canonicalPath: null }, { type: 'profile', canonicalPath: '//evil.test/x' },
        { type: 'classified', slug: 'se-busca-bajista', canonicalPath: null },
      ],
      sponsoredItems: [{ type: 'profile', canonicalPath: '/directorio/patrocinado' }],
      nextCursor: 'next',
    },
    // 8 has a directory profile, so search lists only that; 9 chose an app address as slug.
    '/fans/artists': [{ apArtistId: 590, apSlug: 'skanka' }, { apArtistId: 8, apSlug: 'con-perfil' }, { apArtistId: 9, apSlug: 'crear' }],
    '/social-events/upcoming': upcoming,
  });
  const response = await sitemapRequest(context('/sitemap.xml'));
  assert.equal(response.status, 200);
  const paths = pathsInSitemap(await response.text());
  assert.equal(new Set(paths).size, paths.length);
  for (const path of ['/inicio', '/jams', '/artista/skanka', '/artista/7', '/eventos/1', '/eventos/3', '/venues/56', '/conciertos/samborondon', '/clasificados/se-busca-bajista', '/directorio/patrocinado',
    '/clasificados/banda-perfil', '/artista/con-perfil', '/artista/9']) {
    assert.ok(paths.includes(path), path);
  }
  assert.ok(!paths.some((path) => path.includes('590') || path.includes('evil') || path === '/artista/crear'));
});

test('the sitemap reads the agenda past its 200-event pages', async () => {
  const asked = [];
  const event = (id, start, city = 'Quito') => ({ publicUpcomingEventId: String(id), publicUpcomingEventCity: city, publicUpcomingEventStart: start });
  // A long event (0) runs into the second page; Loja only appears after the first 200.
  const first = [event(0, '2030-01-01T00:00:00Z'), ...Array.from({ length: 199 }, (_, i) => event(i + 1, '2030-01-02T00:00:00Z'))];
  const second = [event(0, '2030-01-01T00:00:00Z'), event(199, '2030-01-02T00:00:00Z'), event(500, '2030-03-01T00:00:00Z', 'Loja')];
  globalThis.fetch = async (input) => {
    const url = new URL(input);
    if (url.pathname === '/social-events/upcoming') {
      asked.push(url.searchParams.get('startAfter'));
      return Response.json(asked.length === 1 ? first : second);
    }
    return Response.json(url.pathname === '/fans/artists' ? [] : { items: [], nextCursor: null });
  };
  const paths = pathsInSitemap(await (await sitemapRequest(context('/sitemap.xml'))).text());
  assert.ok(paths.includes('/conciertos/loja'));
  assert.ok(paths.includes('/eventos/500'));
  assert.equal(asked[1], '2030-01-02T00:00:00Z');
  assert.equal(paths.filter((path) => path === '/eventos/0').length, 1);
});

test('an artist whose slug is an app address keeps the numeric one', () => {
  assert.equal(artistPath(9, 'crear'), '/artista/9');
  assert.equal(artistPath(9, 'Crear'), '/artista/9');
  assert.equal(artistPath(9, 'crear-banda'), '/artista/crear-banda');
});

test('a page survives one failed read of the API, and asks no more than twice', async (t) => {
  t.mock.method(console, 'error', () => {});
  const pages = [
    ['artist', () => artistRequest(context('/artista/590', { slugOrId: '590' })), artist],
    ['event', () => eventRequest(context('/eventos/270', { eventId: '270' })), { id: 270, isPublic: true, title: 'Rhapsody', startTime: '2030-01-01T01:00:00Z' }],
  ];
  const broken = () => new ReadableStream({ start(controller) { controller.error(new TypeError('Network connection lost.')); } });
  const lost = [
    () => new Response('error code: 1016', { status: 530 }),
    () => { throw new TypeError('Network connection lost.'); },
    // A failed answer whose connection is already gone, so cancelling it throws.
    () => new Response(broken(), { status: 503 }),
  ];
  for (const [name, request, record] of pages) {
    for (const fail of lost) {
      let calls = 0;
      globalThis.fetch = async () => ((calls += 1) === 1 ? fail() : Response.json(record));
      assert.equal((await request()).status, 200, name);
      assert.equal(calls, 2);
      calls = 0;
      globalThis.fetch = async () => { calls += 1; return fail(); };
      assert.equal((await request()).status, 503, name);
      assert.equal(calls, 2);
    }
    // A clear answer is final.
    let calls = 0;
    globalThis.fetch = async () => { calls += 1; return new Response('', { status: 404 }); };
    assert.equal((await request()).status, 404, name);
    assert.equal(calls, 1);
  }
  // Headers arrive, then the body breaks off: the event is not gone, the API is.
  globalThis.fetch = async () => new Response(new ReadableStream({
    start(controller) { controller.enqueue(new TextEncoder().encode('{"id":270,')); controller.error(new DOMException('timed out', 'TimeoutError')); },
  }), { headers: { 'Content-Type': 'application/json' } });
  assert.equal((await eventRequest(context('/eventos/270', { eventId: '270' }))).status, 503);
});

test('a sitemap that cannot be complete is not published', async (t) => {
  t.mock.method(console, 'error', () => {});
  api({ '/directory/search': 500, '/social-events/upcoming': upcoming });
  assert.equal((await sitemapRequest(context('/sitemap.xml'))).status, 503);
  // More pages than one request may read: refuse rather than drop the rest.
  let page = 0;
  globalThis.fetch = async (input) => (new URL(input).pathname === '/directory/search'
    ? Response.json({ items: [{ type: 'event', id: String(page += 1) }], nextCursor: `c${page}` })
    : Response.json(new URL(input).pathname === '/fans/artists' ? [] : upcoming));
  assert.equal((await sitemapRequest(context('/sitemap.xml'))).status, 503);
});

test('fixed pages describe themselves, private pages stay out of search, others are untouched', async () => {
  const home = await (await middleware(context('/'))).text();
  assert.match(home, /rel="canonical" href="https:\/\/www\.tdfrecords\.net\/inicio"/);
  for (const path of ['/login?redirect=%2Fx', '/mis-entradas', '/eventos/1/orden/2', '/eventos/1/entrada', '/tienda/a/carrito']) {
    const response = await middleware(context(path));
    assert.match(response.headers.get('X-Robots-Tag'), /noindex/, path);
    assert.equal(await response.text(), shell);
  }
  const other = await middleware(context('/algo'));
  assert.equal(other.headers.get('X-Robots-Tag'), null);
  assert.equal(await other.text(), shell);
});

test('the terms, the privacy policy and the contact details are readable without JavaScript', async () => {
  const legal = { '/terminos-y-condiciones': 'Términos y Condiciones', '/politica-de-privacidad': 'Política de Privacidad', '/contacto': 'Contacto' };
  for (const path of ['/', '/marketplace', '/reservar']) {
    const html = await (await middleware(context(path))).text();
    for (const [href, label] of Object.entries(legal)) assert.ok(html.includes(`<a href="${href}">${label}</a>`), `${path} links ${href}`);
  }
  // Cloudflare Pages serves public/<name>.html at /<name>.
  for (const [href, label] of Object.entries(legal)) {
    const page = readFileSync(new URL(`../../tdf-hq-ui/public${href}.html`, import.meta.url), 'utf8');
    assert.match(page, new RegExp(`<h1>${label}</h1>`));
    assert.ok(page.includes(`<link rel="canonical" href="https://www.tdfrecords.net${href}" />`));
    assert.match(page, /info@tdfrecords\.net/);
    assert.match(page, /Félix Oralabal N45-55, Quito, Ecuador/);
    assert.doesNotMatch(page, /<script/i);
    for (const other of Object.keys(legal)) if (other !== href) assert.ok(page.includes(`href=".${other}.html"`), `${href} links ${other}`);
  }
});

test('every fixed sitemap page has its own title and description', () => {
  const paths = pathsInSitemap(readFileSync(new URL('../../tdf-hq-ui/public/sitemap.xml', import.meta.url), 'utf8'));
  const pages = paths.map(publicPage);
  assert.ok(pages.every((page) => page?.title && page.description.length <= 160 && page.description.length >= 40));
  assert.equal(new Set(pages.map((page) => page.title)).size, pages.length);
});

test('summaries end at a word; the browser twins use the same rules', () => {
  assert.equal(summarize('uno dos\ntres', 20), 'uno dos tres');
  assert.equal(summarize('palabra larguísima final', 20), 'palabra larguísima…');
  assert.equal(citySlug('  Santo Domingo de los Tsáchilas '), 'santo-domingo-de-los-tsachilas');
  assert.equal(artistPath(7, '123'), '/artista/7');
  const regexes = (source) => [...source.matchAll(/(?:replace|SAFE_SLUG = |test)\(?(\/.+?\/[gu]*)(?=[,;)])/g)].map((match) => match[1]);
  const read = (path) => readFileSync(new URL(`../../${path}`, import.meta.url), 'utf8');
  const bodyOf = (source, name) => source.slice(source.indexOf(`function ${name}`)).split('\n}\n')[0];
  assert.deepEqual(
    regexes(bodyOf(read('tdf-hq-ui/src/utils/cityEvents.ts'), 'citySlug')),
    regexes(bodyOf(read('functions/_shared/city-events.mjs'), 'citySlug')),
  );
  const slugRule = (source) => /SAFE_SLUG = (.+);/.exec(source)[1];
  assert.equal(slugRule(read('tdf-hq-ui/src/utils/artistProfilePath.ts')), slugRule(read('functions/_shared/public-records.mjs')));
});
