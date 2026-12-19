import { PUBLIC_ORIGIN } from './event-preview.mjs';
import { citiesWithEvents, readUpcomingEvents } from './city-events.mjs';
import { escapeHtml, readPublicJson } from './page-preview.mjs';
import { artistPath } from './public-records.mjs';

const PAGE_SIZE = 50;
// Cloudflare limits how many requests one page view may make.
const MAX_PAGES = 40;

async function readDirectory(env) {
  const items = [];
  let cursor = null;
  for (let page = 0; page < MAX_PAGES; page += 1) {
    const result = await readPublicJson(env, `/directory/search?limit=${PAGE_SIZE}${cursor ? `&cursor=${encodeURIComponent(cursor)}` : ''}`);
    if (!Array.isArray(result?.items)) throw new Error('The public directory is unavailable.');
    items.push(...result.items, ...(Array.isArray(result.sponsoredItems) ? result.sponsoredItems : []));
    if (!result.nextCursor || result.nextCursor === cursor) return items;
    cursor = result.nextCursor;
  }
  // A partial list would drop pages from search; the handler answers 503 instead.
  throw new Error(`The directory has more than ${MAX_PAGES * PAGE_SIZE} entries; the sitemap needs splitting.`);
}

async function readArtistSlugs(env) {
  try {
    const artists = await readPublicJson(env, '/fans/artists');
    return new Map((Array.isArray(artists) ? artists : []).map((artist) => [String(artist.apArtistId), artist.apSlug]));
  } catch {
    return new Map(); // Numeric addresses still work and name the readable one as canonical.
  }
}

function directoryPath(item, slugs) {
  if (item.type === 'event') return `/eventos/${item.id}`;
  if (item.type === 'venue') return `/venues/${item.id}`;
  if (item.type === 'classified') return item.slug ? `/clasificados/${encodeURIComponent(item.slug)}` : '';
  const path = String(item.canonicalPath ?? '');
  const artistId = /^\/artista\/(\d+)$/.exec(path)?.[1];
  return artistId ? artistPath(artistId, slugs.get(artistId)) : path;
}

export async function publicPaths(env, fixedPaths) {
  const [items, slugs, upcoming] = await Promise.all([readDirectory(env), readArtistSlugs(env), readUpcomingEvents(env)]);
  return [...new Set([
    ...fixedPaths,
    ...citiesWithEvents(upcoming).map((city) => `/conciertos/${city.slug}`),
    ...(Array.isArray(upcoming) ? upcoming : []).map((event) => `/eventos/${event.publicUpcomingEventId}`),
    ...items.map((item) => directoryPath(item, slugs)),
  ])].filter((path) => /^\/[^/\s]/.test(path));
}

export function renderSitemap(paths, origin = PUBLIC_ORIGIN) {
  const urls = paths.map((path) => `  <url><loc>${escapeHtml(new URL(path, origin).toString())}</loc></url>`);
  return `<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n${urls.join('\n')}\n</urlset>\n`;
}

/** The fixed pages live in the static tdf-hq-ui/public/sitemap.xml. */
export function pathsInSitemap(xml) {
  return [...xml.matchAll(/<loc>([^<]+)<\/loc>/g)].map((match) => new URL(match[1]).pathname);
}
