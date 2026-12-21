import assert from 'node:assert/strict';
import test from 'node:test';
import { injectCoursePreview, isSafeCourseSlug, renderCourseMetadata } from '../../functions/_shared/course-preview.mjs';
import { onRequest } from '../../functions/curso/[slug].js';

const SHELL = '<html><head><title>TDF Records</title></head><body><div id="root"></div></body></html>';
const shell = () => new Response(SHELL, { headers: { 'Content-Type': 'text/html' } });

const call = async (slug, api) => {
  const original = globalThis.fetch;
  let fetched = 0;
  globalThis.fetch = async () => {
    fetched += 1;
    if (api instanceof Error) throw api;
    return api;
  };
  try {
    const response = await onRequest({
      params: { slug },
      env: {},
      next: async () => shell(),
      request: new Request(`https://www.tdfrecords.net/curso/${slug}`),
    });
    return { response, fetched };
  } finally {
    globalThis.fetch = original;
  }
};

test('course preview escapes course text and points at the canonical course page', () => {
  const preview = renderCourseMetadata({ title: 'Beat <script>alert(1)</script>', subtitle: 'Ocho "sesiones"' }, 'beatmaking-101');
  assert.equal(preview.canonical, 'https://www.tdfrecords.net/curso/beatmaking-101');
  assert.doesNotMatch(preview.tags, /<script>/);
  assert.match(preview.tags, /Ocho &quot;sesiones&quot;/);
  const html = injectCoursePreview(SHELL, preview);
  assert.match(html, /<title>Beat &lt;script&gt;alert\(1\)&lt;\/script&gt; · TDF Records<\/title>/);
  assert.match(html, /property="og:image"/);
});

test('unsafe slugs are rejected without calling the API', async () => {
  assert.equal(isSafeCourseSlug('beatmaking-101'), true);
  for (const slug of ['', '../admin', 'a b', '-x', 'x'.repeat(90)]) assert.equal(isSafeCourseSlug(slug), false);
  const { response, fetched } = await call('..%2fadmin', new Response('unused'));
  assert.equal(fetched, 0);
  assert.equal(await response.text(), SHELL);
});

test('a published course gets share tags; any failure serves the untouched shell', async () => {
  const ok = await call('beatmaking-101', Response.json({ title: 'Beatmaking 101', subtitle: 'Aprende a producir' }));
  const html = await ok.response.text();
  assert.match(html, /property="og:title" content="Beatmaking 101"/);
  assert.match(html, /<div id="root">/);
  assert.equal(ok.response.headers.get('cache-control'), 'no-store');

  for (const api of [new Response('Not found', { status: 404 }), new Error('network down'), Response.json({ subtitle: 'sin título' }), new Response('not json')]) {
    const { response } = await call('beatmaking-101', api);
    assert.equal(response.status, 200);
    assert.equal(await response.text(), SHELL);
  }
});
