import type { PublicUpcomingEventDTO } from '../api/socialEvents';

// Twin of functions/_shared/city-events.mjs, which writes the search metadata
// of the same page. scripts/__tests__/seo-previews.test.mjs compares them.
export function citySlug(name: string | null | undefined): string {
  return (name ?? '')
    .normalize('NFD')
    .replace(/\p{M}+/gu, '')
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '');
}

export const cityEventsPath = (slug: string) => `/conciertos/${slug}`;

/** The API matches cities by part of the name, ignoring accents; callers keep exact slug matches. */
export function cityQuery(slug: string): string {
  return slug.replace(/-/g, ' ');
}

export interface CityEvents {
  slug: string;
  name: string;
  events: PublicUpcomingEventDTO[];
}

/** Cities that have something on; order follows the agenda. */
export function citiesWithEvents(events: readonly PublicUpcomingEventDTO[]): CityEvents[] {
  const cities = new Map<string, CityEvents>();
  for (const event of events) {
    const name = event.publicUpcomingEventCity?.trim() ?? '';
    const slug = citySlug(name);
    if (!slug) continue;
    const known = cities.get(slug);
    if (known) known.events.push(event);
    else cities.set(slug, { slug, name, events: [event] });
  }
  return [...cities.values()];
}
