import { PUBLIC_ORIGIN, safeAbsoluteImage } from './event-preview.mjs';

// Search and share metadata for public pages. Crawlers that do not run
// JavaScript (WhatsApp, Facebook, most AI crawlers) read only this HTML.

export function escapeHtml(value) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#39;');
}

function jsonForHtml(value) {
  return JSON.stringify(value)
    .replaceAll('<', '\\u003c')
    .replaceAll('>', '\\u003e')
    .replaceAll('&', '\\u0026')
    .replaceAll(' ', '\\u2028')
    .replaceAll(' ', '\\u2029');
}

/** One line of plain text, cut at a word so a search result does not end mid-word. */
export function summarize(value, limit = 160) {
  const line = String(value ?? '').replace(/\s+/gu, ' ').trim();
  const characters = [...line];
  if (characters.length <= limit) return line;
  const cut = characters.slice(0, limit - 1).join('');
  const space = cut.lastIndexOf(' ');
  return `${(space > limit / 2 ? cut.slice(0, space) : cut).replace(/[\s,;:.·-]+$/u, '')}…`;
}

export function apiBaseOf(env) {
  return String(env?.PUBLIC_API_BASE ?? 'https://api.tdfrecords.net').replace(/\/$/, '');
}

const RETRY_DELAY_MS = 250;

/**
 * Reads the public API, asking once more when it could not be reached. The edge
 * sometimes loses the API for a moment while the API itself is up; Cloudflare
 * reports that as a dropped request or as a 5xx answer of its own. A request
 * that ran out of time is not repeated: the visitor has waited long enough.
 */
export async function fetchPublicApi(env, path, userAgent = 'tdf-pages-preview/1.0') {
  const signal = AbortSignal.timeout(6000);
  const read = () => fetch(`${apiBaseOf(env)}${path}`, { headers: { Accept: 'application/json', 'User-Agent': userAgent }, signal });
  const first = await read().catch((error) => {
    if (signal.aborted) throw error;
    return error;
  });
  if (first instanceof Response && first.status < 500) return first;
  console.error('Public API retry:', path, first instanceof Response ? first.status : String(first));
  if (first instanceof Response) await first.body?.cancel().catch(() => {});
  await new Promise((resolve) => { setTimeout(resolve, RETRY_DELAY_MS); });
  return read();
}

export async function readPublicJson(env, path) {
  const response = await fetchPublicApi(env, path);
  if (response.status === 404 || response.status === 403 || response.status === 410) return null;
  if (!response.ok) throw new Error(`Public API answered ${response.status}.`);
  return response.json();
}

/**
 * @param {{ title: string, description: string, path: string, image?: unknown, type?: string,
 *   structuredData?: unknown, links?: { path: string, label: string }[], index?: boolean }} page
 */
export function renderPagePreview(page, origin = PUBLIC_ORIGIN) {
  const title = summarize(page.title, 180);
  if (!title) throw new Error('Public page title is missing.');
  const description = summarize(page.description);
  const canonical = new URL(page.path, origin).toString();
  const ownImage = safeAbsoluteImage(page.image, origin);
  const image = ownImage ?? new URL('/tdf-app-icon-1024.png', origin).toString();
  const meta = (attribute, name, content) =>
    `<meta data-tdf-page-preview ${attribute}="${name}" content="${escapeHtml(content)}" />`;
  const tags = [
    meta('name', 'description', description),
    meta('name', 'robots', page.index === false ? 'noindex,follow' : 'index,follow,max-image-preview:large'),
    meta('property', 'og:site_name', 'TDF Records'),
    meta('property', 'og:locale', 'es_EC'),
    meta('property', 'og:type', page.type ?? 'website'),
    meta('property', 'og:title', title),
    meta('property', 'og:description', description),
    meta('property', 'og:url', canonical),
    meta('property', 'og:image', image),
    meta('property', 'og:image:alt', title),
    meta('name', 'twitter:card', ownImage ? 'summary_large_image' : 'summary'),
    meta('name', 'twitter:title', title),
    meta('name', 'twitter:description', description),
    meta('name', 'twitter:image', image),
    `<link data-tdf-page-preview rel="canonical" href="${escapeHtml(canonical)}" />`,
    ...(page.structuredData
      ? [`<script data-tdf-page-preview type="application/ld+json">${jsonForHtml(page.structuredData)}</script>`]
      : []),
  ].join('\n    ');
  const links = (page.links ?? []).map((link) =>
    `<li><a href="${escapeHtml(new URL(link.path, origin).pathname)}">${escapeHtml(link.label)}</a></li>`);
  // Readable without JavaScript. It stays out of #root, so the blank-screen
  // watchdog in index.html still detects an app that failed to start.
  const body = `<noscript data-tdf-page-preview><h1>${escapeHtml(title)}</h1><p>${escapeHtml(description)}</p>${
    links.length > 0 ? `<ul>${links.join('')}</ul>` : ''}</noscript>`;
  return { title, description, canonical, image, tags, body };
}

export function injectPagePreview(html, preview) {
  return html
    .replace(/<title>[\s\S]*?<\/title>/i, () => `<title>${escapeHtml(preview.title === 'TDF Records' ? preview.title : `${preview.title} · TDF Records`)}</title>`)
    .replace(/<head(?:\s[^>]*)?>/i, (head) => `${head}\n    ${preview.tags}`)
    .replace(/<\/body>/i, () => `${preview.body}\n  </body>`);
}

function isAppHtml(response) {
  return response.status === 200 && (response.headers.get('Content-Type') ?? '').includes('text/html');
}

// A wrong or withdrawn link still gets the app, which explains it. The status
// tells crawlers the truth, and the shell names nothing that was asked for.
function appShell(asset, status) {
  const headers = new Headers(asset.headers);
  headers.set('Cache-Control', 'no-store');
  headers.set('X-Robots-Tag', 'noindex, follow');
  if (status === 503) headers.set('Retry-After', '600');
  return new Response(asset.body, { status, headers });
}

export async function withPagePreview(asset, preview, cacheControl = 'no-store') {
  const html = injectPagePreview(await asset.text(), preview);
  const headers = new Headers(asset.headers);
  headers.set('Content-Type', 'text/html; charset=utf-8');
  headers.delete('Content-Length');
  headers.delete('ETag');
  // A profile can be withdrawn at any moment; by default no cache may keep its name.
  headers.set('Cache-Control', cacheControl);
  return new Response(html, { status: 200, headers });
}

/**
 * Serves the app with the metadata of one public record. `load` returns the
 * page description, or null when the record is not public.
 */
export async function servePagePreview(context, load) {
  const [asset, page] = await Promise.all([
    context.next(),
    Promise.resolve().then(load).then(
      (value) => ({ value }),
      (error) => ({ error }),
    ),
  ]);
  // Redirects, revalidations (304) and anything that is not the app pass through.
  if (!isAppHtml(asset)) return asset;
  if (page.error) return appShell(asset, 503);
  if (!page.value) return appShell(asset, 404);
  return withPagePreview(asset, renderPagePreview(page.value));
}

export { isAppHtml };
