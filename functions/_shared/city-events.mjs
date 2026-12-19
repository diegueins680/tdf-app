import { readPublicJson } from './page-preview.mjs';

// Twin of tdf-hq-ui/src/utils/cityEvents.ts: the page and its metadata must
// agree on which events belong to a city. scripts/__tests__ compares them.
export function citySlug(name) {
  return String(name ?? '')
    .normalize('NFD')
    .replace(/\p{M}+/gu, '')
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '');
}

const SAFE_CITY = /^[a-z0-9](?:[a-z0-9-]{0,78}[a-z0-9])?$/;

/** The API matches cities by part of the name, ignoring accents; callers keep exact slug matches. */
export function cityQuery(slug) {
  return String(slug ?? '').replace(/-/g, ' ');
}

export function readUpcomingEvents(env, city) {
  const filter = city ? `&city=${encodeURIComponent(city)}` : '';
  return readPublicJson(env, `/social-events/upcoming?limit=200${filter}&startAfter=${encodeURIComponent(new Date().toISOString())}`);
}

/** Cities that have something on, with how many events; order follows the agenda. */
export function citiesWithEvents(events) {
  const cities = new Map();
  for (const event of Array.isArray(events) ? events : []) {
    const name = String(event.publicUpcomingEventCity ?? '').trim();
    const slug = citySlug(name);
    if (!slug) continue;
    const known = cities.get(slug);
    if (known) known.events.push(event);
    else cities.set(slug, { slug, name, events: [event] });
  }
  return [...cities.values()];
}

export async function loadCityEvents(env, slug) {
  if (!SAFE_CITY.test(slug)) return null;
  // Filtered before the API's 200-event limit, so a quiet city is not crowded out.
  const city = citiesWithEvents(await readUpcomingEvents(env, cityQuery(slug))).find((candidate) => candidate.slug === slug);
  // Nothing on: the page stays useful to a visitor, and is kept out of search.
  if (!city) {
    return {
      title: 'Conciertos y eventos',
      description: 'Esta ciudad todavía no tiene eventos próximos en la agenda de TDF Records.',
      path: `/conciertos/${slug}`,
      index: false,
    };
  }
  const events = [...city.events].sort((a, b) =>
    Date.parse(a.publicUpcomingEventStart) - Date.parse(b.publicUpcomingEventStart));
  const titles = [...new Set(events.map((event) => String(event.publicUpcomingEventTitle ?? '').trim()))].filter(Boolean);
  return {
    title: `Conciertos y eventos en ${city.name}`,
    description: `Agenda de conciertos y eventos en ${city.name}, con fechas, lugares y entradas: ${titles.slice(0, 3).join(', ')}.`,
    path: `/conciertos/${slug}`,
    image: events.find((event) => event.publicUpcomingEventImageUrl)?.publicUpcomingEventImageUrl,
    structuredData: {
      '@context': 'https://schema.org',
      '@type': 'ItemList',
      name: `Conciertos y eventos en ${city.name}`,
      numberOfItems: events.length,
      itemListElement: events.map((event, index) => ({
        '@type': 'ListItem',
        position: index + 1,
        url: `https://www.tdfrecords.net/eventos/${event.publicUpcomingEventId}`,
      })),
    },
    links: events.map((event) => ({
      path: `/eventos/${event.publicUpcomingEventId}`,
      label: String(event.publicUpcomingEventTitle ?? 'Evento'),
    })),
  };
}
