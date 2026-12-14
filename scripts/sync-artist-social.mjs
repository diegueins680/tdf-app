import { parseArgs } from 'node:util';
import { pathToFileURL } from 'node:url';

const PAGE_SIZE = 20;
const MAX_POSTS = 50;

function required(value, label, pattern) {
  if (!value || (pattern && !pattern.test(value))) throw new Error(`Missing or invalid ${label}`);
  return value;
}

async function request(url, token, { body, headers = {} } = {}) {
  const response = await fetch(url, {
    method: body ? 'POST' : 'GET', redirect: 'error',
    headers: { Authorization: `Bearer ${token}`, 'Content-Type': 'application/json', ...headers },
    body: body && JSON.stringify(body), signal: AbortSignal.timeout(30000),
  });
  if (!response.ok) {
    const message = `${url.hostname} returned HTTP ${response.status}`;
    if (url.hostname === 'graph.facebook.com') {
      const payload = await response.json().catch(() => null);
      const code = payload?.error?.code;
      if (code === 10 || code === 200) {
        throw new Error(`${message} (Graph ${code}). Check the TDF Facebook User grant for instagram_basic, instagram_manage_insights and pages_read_engagement.`);
      }
      if (code === 190) throw new Error(`${message} (Graph 190). Renew the Facebook User token for Business Discovery.`);
      if (Number.isInteger(code)) throw new Error(`${message} (Graph ${code})`);
    }
    throw Object.assign(new Error(message), { status: response.status });
  }
  return response.json();
}

function urlWithQuery(base, query) {
  const url = new URL(base);
  url.search = new URLSearchParams(query).toString();
  return url;
}

// The ingest contract rejects hidden formatting characters (the joiner inside
// some emoji, for one), line and paragraph separators, and control characters
// other than line breaks and tabs. It validates the whole batch before writing,
// so one such caption would fail every post of the import.
const UNSUPPORTED_CAPTION_CHARACTERS = /[\p{Cf}\u2028\u2029]|(?![\n\r\t])\p{Cc}/gu;
const MAX_CAPTION_CHARACTERS = 8192;

export function ingestCaption(caption) {
  if (typeof caption !== 'string') return undefined;
  const supported = Array.from(caption.replace(UNSUPPORTED_CAPTION_CHARACTERS, ''));
  return supported.slice(0, MAX_CAPTION_CHARACTERS).join('').trim() || undefined;
}

function publicPost(platform, id, permalink, rawCaption, postedAt) {
  const caption = ingestCaption(rawCaption);
  const link = new URL(permalink);
  const host = platform === 'tiktok' ? 'tiktok.com' : platform + '.com';
  if (link.protocol !== 'https:' || link.username || link.password || link.port ||
      !(link.hostname === host || link.hostname.endsWith('.' + host)) || link.pathname === '/') {
    throw new Error('Unexpected provider permalink');
  }
  link.search = '';
  link.hash = '';
  return {
    platform, externalPostId: required(id, 'provider post ID'), permalink: link.href, sourcePublic: true,
    ...(caption ? { caption } : {}), ...(postedAt ? { postedAt: new Date(postedAt).toISOString() } : {}),
  };
}

async function tiktok(account, token, read) {
  required(account, 'TikTok open ID', /^\S+$/);
  const host = 'https://open.tiktokapis.com/v2/';
  const profile = await read(urlWithQuery(host + 'user/info/', { fields: 'open_id' }), token);
  if (profile.error?.code !== 'ok' || profile.data?.user?.open_id !== account) {
    throw new Error('TikTok token does not identify the configured artist account');
  }
  const url = urlWithQuery(host + 'video/list/', { fields: 'id,video_description,share_url,create_time,like_count,comment_count,share_count,view_count' });
  const posts = [];
  const cursors = new Set();
  let cursor;
  do {
    const { data, error } = await read(url, token, { body: { max_count: PAGE_SIZE, ...(cursor ? { cursor } : {}) } });
    if (error?.code !== 'ok' || !Array.isArray(data?.videos)) throw new Error('Invalid TikTok video response');
    for (const video of data.videos) {
      posts.push({ ...publicPost('tiktok', video.id, video.share_url, video.video_description, video.create_time * 1000),
        likeCount: video.like_count, commentCount: video.comment_count, shareCount: video.share_count, viewCount: video.view_count });
    }
    if (!data.has_more || posts.length >= MAX_POSTS) break;
    cursor = data.cursor;
    if (!Number.isSafeInteger(cursor) || cursor <= 0 || cursors.has(cursor)) throw new Error('Invalid TikTok continuation');
    cursors.add(cursor);
  } while (cursors.size < MAX_POSTS);
  return posts.slice(0, MAX_POSTS);
}

async function linkedin(author, token, env, read) {
  required(author, 'LinkedIn author URN', /^urn:li:(person|organization):[a-zA-Z0-9_-]+$/);
  const version = required(env.LINKEDIN_API_VERSION, 'LinkedIn API version', /^[0-9]{6}$/);
  const headers = { 'LinkedIn-Version': version, 'X-Restli-Protocol-Version': '2.0.0', 'X-RestLi-Method': 'FINDER' };
  const posts = [];
  for (let start = 0; start < MAX_POSTS; start += PAGE_SIZE) {
    const url = urlWithQuery('https://api.linkedin.com/rest/posts', {
      q: 'author', author, sortBy: 'LAST_MODIFIED', start: String(start), count: String(PAGE_SIZE),
    });
    const page = await read(url, token, { headers });
    if (!Array.isArray(page.elements)) throw new Error('Invalid LinkedIn post response');
    for (const post of page.elements) {
      if (post.author !== author) throw new Error('LinkedIn returned another author');
      const id = required(post.id, 'LinkedIn post URN', /^urn:li:(share|ugcPost):[0-9]+$/);
      if (post.visibility !== 'PUBLIC' || post.lifecycleState !== 'PUBLISHED' || post.distribution?.feedDistribution !== 'MAIN_FEED') {
        posts.push({ platform: 'linkedin', externalPostId: id, sourcePublic: false });
      } else {
        posts.push(publicPost('linkedin', id, 'https://www.linkedin.com/feed/update/' + id + '/', post.commentary, post.publishedAt ?? post.createdAt));
      }
    }
    if (!page.paging?.links?.some(link => link.rel === 'next')) break;
  }
  return posts.slice(0, MAX_POSTS);
}

async function instagram(account, token, env, read) {
  required(account, 'Instagram username', /^[a-zA-Z0-9._]{1,30}$/);
  const viewer = required(env.INSTAGRAM_GRAPH_USER_ID, 'Instagram Graph user ID', /^[0-9]+$/);
  const version = required(env.META_API_VERSION, 'Meta API version', /^v[0-9]+\.0$/);
  const fields = `business_discovery.username(${account}){username,media.limit(50){id,caption,permalink,timestamp,like_count,comments_count}}`;
  const result = await read(urlWithQuery(`https://graph.facebook.com/${version}/${viewer}`, { fields }), token);
  const source = result.business_discovery;
  if (source?.username?.toLowerCase() !== account.toLowerCase() || !Array.isArray(source.media?.data)) {
    throw new Error('Instagram could not verify the public professional account');
  }
  return source.media.data.slice(0, MAX_POSTS).map(post => ({
    ...publicPost('instagram', post.id, post.permalink, post.caption, post.timestamp),
    likeCount: post.like_count, commentCount: post.comments_count,
  }));
}

export async function syncArtist({ platform, artistId, account, apply = false, env = process.env, read = request }) {
  required(artistId, 'TDF artist party ID', /^[1-9][0-9]*$/);
  if (!['tiktok', 'linkedin', 'instagram'].includes(platform)) throw new Error('Unsupported artist platform');
  const token = required(env[platform.toUpperCase() + '_READ_TOKEN'], platform + ' read token');
  const rows = platform === 'tiktok' ? await tiktok(account, token, read)
    : platform === 'linkedin' ? await linkedin(account, token, env, read)
    : await instagram(account, token, env, read);
  const posts = Array.from(new Map(rows.map(post => [post.externalPostId,
    { ...post, artistPartyId: artistId, ingestSource: 'provider_sync' }])).values());
  if (!apply || !posts.length) return { artistId, platform, observed: posts.length, submitted: 0 };
  const base = new URL(required(env.TDF_API_BASE, 'TDF API base'));
  const local = ['localhost', '127.0.0.1', '[::1]'].includes(base.hostname);
  if (!(base.protocol === 'https:' || (local && base.protocol === 'http:')) || base.username || base.password || base.search || base.hash) {
    throw new Error('Invalid TDF API base');
  }
  const destination = new URL('social-sync/ingest', base.href.replace(/\/?$/, '/'));
  const adminToken = required(env.TDF_SOCIAL_ADMIN_TOKEN, 'TDF social admin token');
  let result;
  try {
    result = await read(destination, adminToken, { body: { posts } });
  } catch (error) {
    if (error.status !== 404) throw error;
    // The deployed v1 API predates sourcePublic and mounts social-sync twice.
    // Only a fully public production Instagram batch fits that older contract.
    if (platform !== 'instagram' || destination.href !== 'https://api.tdfrecords.net/social-sync/ingest' ||
        !posts.every(post => post.sourcePublic === true)) {
      throw new Error('This TDF backend does not serve the provider import contract at social-sync/ingest; nothing was imported');
    }
    const legacy = new URL('/social-sync/social-sync/ingest', destination);
    const legacyPosts = posts.map(({ sourcePublic, ...post }) => post);
    result = await read(legacy, adminToken, { body: { posts: legacyPosts } });
  }
  if (result.total !== posts.length || !Number.isInteger(result.inserted) || !Number.isInteger(result.updated) ||
      result.inserted < 0 || result.updated < 0 || result.inserted + result.updated !== posts.length) throw new Error('Invalid TDF ingest receipt');
  return { artistId, platform, observed: posts.length, submitted: result.total, inserted: result.inserted, updated: result.updated };
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  try {
    const { values } = parseArgs({ options: { platform: { type: 'string' }, 'artist-id': { type: 'string' },
      account: { type: 'string' }, apply: { type: 'boolean' } } });
    console.log(JSON.stringify(await syncArtist({ ...values, artistId: values['artist-id'] })));
  } catch (err) {
    console.error(err.message);
    process.exitCode = 1;
  }
}
