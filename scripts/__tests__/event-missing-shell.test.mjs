import assert from 'node:assert/strict';
import test from 'node:test';
const { onRequest } = await import("../../functions/eventos/[eventId].js");
const shell = () => new Response('<html><head><title>TDF Records</title></head><body><div id="root"></div></body></html>', { headers: { 'Content-Type': 'text/html', 'Cache-Control': 'public, max-age=3600' } });
const call = async (eventId, api) => {
  const original = globalThis.fetch;
  globalThis.fetch = async () => api;
  try { return await onRequest({ params: { eventId }, env: {}, next: async () => shell(), request: new Request(`https://www.tdfrecords.net/eventos/${eventId}`) }); }
  finally { globalThis.fetch = original; }
};
test('unknown, hidden, private and malformed events get the app shell, never a bare body', async () => {
  for (const [id, api, status] of [
    ['999999', new Response('Not found', { status: 404 }), 404],
    ['12', new Response('Forbidden', { status: 403 }), 404],
    ['12', Response.json({ title: 'Privado', isPublic: false }), 404],
    ['12', new Response('not json'), 404],
    ['abc', new Response('unused'), 404],
    ['12', new Response('boom', { status: 500 }), 503],
  ]) {
    const response = await call(id, api);
    assert.equal(response.status, status);
    const html = await response.text();
    assert.match(html, /<div id="root">/);
    assert.doesNotMatch(html, /Privado|og:title/);
    assert.equal(response.headers.get('cache-control'), 'no-store');
    assert.equal(response.headers.get('x-robots-tag'), 'noindex, follow');
    assert.equal(response.headers.get('content-type'), 'text/html');
  }
});
