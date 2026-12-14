import assert from 'node:assert/strict';
import test from 'node:test';
import { ingestCaption, syncArtist } from '../sync-artist-social.mjs';

const env = {
  TDF_API_BASE: 'http://127.0.0.1:8080', TDF_SOCIAL_ADMIN_TOKEN: 'tdf-test',
  TIKTOK_READ_TOKEN: 'tiktok-test', LINKEDIN_READ_TOKEN: 'linkedin-test',
  LINKEDIN_API_VERSION: '202608', INSTAGRAM_READ_TOKEN: 'ig-test', INSTAGRAM_GRAPH_USER_ID: '123', META_API_VERSION: 'v27.0',
};
const artistId = '28';

test('Instagram discovery identifies the artist before publishing a bounded public projection', async () => {
  const calls = [];
  const read = async (url, token, options) => {
    calls.push(url.hostname);
    if (url.hostname === 'graph.facebook.com') {
      assert.match(url.searchParams.get('fields'), /business_discovery.username\(artist\)/);
      assert.equal(token, 'ig-test');
      return { business_discovery: { username: 'artist', media: { data: [
        { id: 'ig1', permalink: 'https://www.instagram.com/p/one/?utm_source=test', caption: 'Nuevo concierto' },
      ] } } };
    }
    assert.equal(url.pathname, '/social-sync/ingest');
    assert.equal(token, 'tdf-test');
    const [post] = options.body.posts;
    assert.equal(post.sourcePublic, true);
    assert.equal(post.artistPartyId, artistId);
    assert.equal(post.permalink, 'https://www.instagram.com/p/one/');
    return { total: 1, inserted: 0, updated: 1 };
  };
  const result = await syncArtist({ account: 'artist', platform: 'instagram', artistId, apply: true, read, env });
  assert.equal(result.updated, 1);
  assert.deepEqual(calls, ['graph.facebook.com', '127.0.0.1']);
});

test('TikTok rejects a token for a different account before retrieving or importing posts', async () => {
  await assert.rejects(syncArtist({ platform: 'tiktok', artistId, env, read: () => assert.fail('Missing identity must fail before provider access') }), /TikTok open ID/);
  const read = async () => ({ error: { code: 'ok' }, data: { user: { open_id: 'different' } } });
  await assert.rejects(syncArtist({ account: 'artist', platform: 'tiktok', artistId, apply: true, read, env }), /does not identify/);
});

test('TikTok follows a cursor and submits each public video once', async () => {
  const cursors = [];
  const read = async (url, token, options) => {
    if (url.pathname.includes('info')) return { error: { code: 'ok' }, data: { user: { open_id: 'artist' } } };
    if (url.hostname === '127.0.0.1') {
      assert.deepEqual(options.body.posts.map(p => p.externalPostId), ['1', '2']);
      return { total: 2, inserted: 2, updated: 0 };
    }
    cursors.push(options.body.cursor);
    const ids = options.body.cursor ? ['1','2'] : ['1'];
    return { error: { code: 'ok' }, data: { videos: ids.map(id => ({ id, share_url: 'https://www.tiktok.com/@artist/video/'+id })),
      has_more: !options.body.cursor, cursor: 1000 } };
  };
  await syncArtist({ account: 'artist', platform: 'tiktok', artistId, apply: true, read, env });
  assert.deepEqual(cursors, [undefined, 1000]);
});

test('LinkedIn withdraws restricted posts and excludes their contents from the submitted payload', async () => {
  const author = 'urn:li:person:123';
  const read = async (url, token, options) => {
    if (url.hostname === 'api.linkedin.com') return { elements: [
      { author, id: 'urn:li:share:1', visibility: 'CONNECTIONS', commentary: 'Private' },
      { author, id: 'urn:li:share:2', visibility: 'PUBLIC', lifecycleState: 'PUBLISHED',
        distribution: { feedDistribution: 'MAIN_FEED' }, commentary: 'Public' },
    ] };
    const [restricted, published] = options.body.posts;
    assert.equal(restricted.sourcePublic, false);
    assert.equal(restricted.caption, undefined);
    assert.equal(published.sourcePublic, true);
    assert.equal(published.caption, 'Public');
    return { total: 2, inserted: 2, updated: 0 };
  };
  await syncArtist({ account: author, platform: 'linkedin', artistId, apply: true, read, env });
});

test('reports missing Facebook authorization without leaking the provider error or calling TDF', async t => {
  const provider = t.mock.method(globalThis, 'fetch', async url => {
    assert.equal(url.hostname, 'graph.facebook.com');
    return Response.json({ error: { code: 10, message: 'sensitive provider detail' } }, { status: 400 });
  });
  await assert.rejects(syncArtist({ account: 'artist', platform: 'instagram', artistId, apply: true, env }), error => {
    assert.match(error.message, /Graph 10.*instagram_manage_insights/);
    assert.doesNotMatch(error.message, /sensitive provider detail/);
    return true;
  });
  assert.equal(provider.mock.callCount(), 1);
});

test('production Instagram import uses the deployed v1 contract only for a missing canonical route', async () => {
  for (const status of [404, 401, 403, 500]) {
    const calls = [];
    const read = async (url, token, options) => {
      if (url.hostname === 'graph.facebook.com') {
        return { business_discovery: { username: 'artist', media: { data: [
          { id: 'ig1', permalink: 'https://www.instagram.com/p/one/' },
        ] } } };
      }
      calls.push(url.pathname);
      assert.equal(url.hostname, 'api.tdfrecords.net');
      assert.equal(token, 'tdf-test');
      if (url.pathname === '/social-sync/ingest') throw Object.assign(new Error('TDF failure'), { status });
      assert.equal(options.body.posts[0].artistPartyId, artistId);
      assert.equal('sourcePublic' in options.body.posts[0], false);
      return { total: 1, inserted: 1, updated: 0 };
    };
    const run = syncArtist({ account: 'artist', platform: 'instagram', artistId, apply: true, read,
      env: { ...env, TDF_API_BASE: 'https://api.tdfrecords.net' } });
    if (status === 404) {
      assert.equal((await run).submitted, 1);
      assert.deepEqual(calls, ['/social-sync/ingest', '/social-sync/social-sync/ingest']);
    } else {
      await assert.rejects(run, /TDF failure/);
      assert.deepEqual(calls, ['/social-sync/ingest']);
    }
  }
});

test('captions are reduced to what the ingest contract accepts so one post cannot fail the batch', async () => {
  const joiner = '\u200D';
  assert.equal(ingestCaption(`Familia \u{1F468}${joiner}\u{1F469}${joiner}\u{1F467} en vivo`), 'Familia \u{1F468}\u{1F469}\u{1F467} en vivo');
  assert.equal(ingestCaption('l\u00EDnea uno\nl\u00EDnea dos\ttab\r\n'), 'l\u00EDnea uno\nl\u00EDnea dos\ttab');
  assert.equal(ingestCaption('a\u2028b\u2029c\u0000d\u200Be\uFEFFf\u202Eg'), 'abcdefg');
  assert.equal(ingestCaption('coraz\u00F3n \u2764\uFE0F'), 'coraz\u00F3n \u2764\uFE0F');
  assert.equal(ingestCaption(` ${joiner} `), undefined);
  assert.equal(ingestCaption(undefined), undefined);
  assert.equal(Array.from(ingestCaption('\u{1F3B6}'.repeat(9000))).length, 8192);

  let submitted;
  const read = async (url, token, options) => {
    if (url.hostname === 'graph.facebook.com') {
      return { business_discovery: { username: 'artist', media: { data: [
        { id: 'ig1', permalink: 'https://www.instagram.com/p/one/', caption: `Cantante \u{1F9D1}${joiner}\u{1F3A4}` },
        { id: 'ig2', permalink: 'https://www.instagram.com/p/two/', caption: joiner },
      ] } } };
    }
    submitted = options.body.posts;
    return { total: 2, inserted: 2, updated: 0 };
  };
  await syncArtist({ account: 'artist', platform: 'instagram', artistId, apply: true, read, env });
  assert.equal(submitted[0].caption, 'Cantante \u{1F9D1}\u{1F3A4}');
  assert.equal('caption' in submitted[1], false);
  assert.equal(submitted.some(post => /[\p{Cf}\u2028\u2029]/u.test(post.caption ?? '')), false);
});

test('a backend without the provider import contract is named instead of reporting a bare 404', async () => {
  const missing = async url => {
    if (url.hostname === 'open.tiktokapis.com' && url.pathname.endsWith('/user/info/')) return { data: { user: { open_id: 'artist' } }, error: { code: 'ok' } };
    if (url.hostname === 'open.tiktokapis.com') {
      return { data: { videos: [{ id: 'v1', share_url: 'https://www.tiktok.com/@artist/video/1', create_time: 1765000000 }], has_more: false }, error: { code: 'ok' } };
    }
    if (url.hostname === 'graph.facebook.com') {
      return { business_discovery: { username: 'artist', media: { data: [{ id: 'ig1', permalink: 'https://www.instagram.com/p/one/' }] } } };
    }
    throw Object.assign(new Error(`${url.hostname} returned HTTP 404`), { status: 404 });
  };
  const expected = /does not serve the provider import contract at social-sync\/ingest; nothing was imported/;
  // Instagram outside production, and another provider against production, have no older route to use.
  await assert.rejects(syncArtist({ account: 'artist', platform: 'instagram', artistId, apply: true, read: missing, env }), expected);
  await assert.rejects(syncArtist({ account: 'artist', platform: 'tiktok', artistId, apply: true, read: missing,
    env: { ...env, TDF_API_BASE: 'https://api.tdfrecords.net' } }), expected);
});
