import { PUBLIC_ORIGIN } from './event-preview.mjs';
import { citiesWithEvents } from './city-events.mjs';
import { escapeHtml, readPublicJson } from './page-preview.mjs';
import { artistPath } from './public-records.mjs';

const PAGE_SIZE = 50;
// Cloudflare allows 50 outgoing requests per page view; every source shares
// them, and the ones left over are for retries.
const REQUEST_BUDGET = 40;

function budgetedReader(env) {
  let left = REQUEST_BUDGET;
  return (path) => {
    // A partial list would drop pages from search; the handler answers 503 instead.
    if (left <= 0) throw new Error('The sitemap needs more requests than one page view allows; it needs splitting.');
    left -= 1;
    return readPublicJson(env, path);
  };
}

async function readDirectory(read, entityType) {
  const items = [];
  const filter = entityType ? `&entityType=${encodeURIComponent(entityType)}` : '';
  let cursor = null;
  for (;;) {
    const result = await read(`/directory/search?limit=${PAGE_SIZE}${filter}${cursor ? `&cursor=${encodeURIComponent(cursor)}` : ''}`);
    if (!Array.isArray(result?.items)) throw new Error('The public directory is unavailable.');
    // Search shows at most three sponsored records; none exist yet (2026-12-19).
    // Once they do, they need an enumeration of their own.
    items.push(...result.items, ...(Array.isArray(result.sponsoredItems) ? result.sponsoredItems : []));
    if (!result.nextCursor || result.nextCursor === cursor) return items;
    cursor = result.nextCursor;
  }
}

async function readArtists(read) {
  const artists = await read('/fans/artists');
  if (!Array.isArray(artists)) throw new Error('The public artist list is unavailable.');
  return artists;
}

// The agenda answers at most 200 events from a start time on, so later pages
// start at the last event read. Long events repeat across pages; ids dedupe them.
const EVENT_PAGE = 200;

async function readAllUpcomingEvents(read) {
  const events = new Map();
  let startAfter = new Date().toISOString();
  for (;;) {
    const batch = await read(`/social-events/upcoming?limit=${EVENT_PAGE}&startAfter=${encodeURIComponent(startAfter)}`);
    if (!Array.isArray(batch)) throw new Error('The public agenda is unavailable.');
    const before = events.size;
    for (const event of batch) events.set(String(event.publicUpcomingEventId), event);
    if (batch.length < EVENT_PAGE) return [...events.values()];
    const last = batch[batch.length - 1]?.publicUpcomingEventStart;
    // Over 200 events sharing one start time would never advance.
    if (events.size === before || !last || last === startAfter) throw new Error('The public agenda cannot be paged.');
    startAfter = last;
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
  // Search leaves out listings derived from a profile unless asked for classifieds by name.
  const read = budgetedReader(env);
  const [items, classifieds, artists, upcoming] = await Promise.all([
    readDirectory(read), readDirectory(read, 'classified'), readArtists(read), readAllUpcomingEvents(read),
  ]);
  const slugs = new Map(artists.map((artist) => [String(artist.apArtistId), artist.apSlug]));
  return [...new Set([
    ...fixedPaths,
    ...citiesWithEvents(upcoming).map((city) => `/conciertos/${city.slug}`),
    ...upcoming.map((event) => `/eventos/${event.publicUpcomingEventId}`),
    // Artists with a directory profile are absent from search's artist results.
    ...artists.map((artist) => artistPath(artist.apArtistId, artist.apSlug)),
    ...[...items, ...classifieds].map((item) => directoryPath(item, slugs)),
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
