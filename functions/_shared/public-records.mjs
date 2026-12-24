import { readPublicJson } from './page-preview.mjs';

// What each public record says about itself to search engines and share
// previews. Only facts the public API returns; nothing is guessed.

const SAFE_SLUG = /^[\p{L}\p{N}](?:[\p{L}\p{N}._-]{0,118}[\p{L}\p{N}])?$/u;
const SAFE_ID = /^[1-9][0-9]{0,18}$/;
// The classified table's own rule: derived listings add "-perfil" to a profile slug.
const SAFE_CLASSIFIED_SLUG = /^[a-z0-9][a-z0-9-]{1,159}$/;
const ORGANIZATION_KIND = /^(?:organization|company|venue|studio|agency|label|distributor|school|project)$/;

const text = (value) => (typeof value === 'string' ? value.trim() : '');
const join = (parts, separator) => parts.filter(Boolean).join(separator);

// Addresses under /artista/ that are app pages, not artists (publicRoutes.tsx).
const RESERVED_ARTIST_SLUGS = new Set(['crear']);

/** The readable address when the artist has one; the numeric id otherwise. */
export function artistPath(artistId, slug) {
  const candidate = text(slug);
  const readable = SAFE_SLUG.test(candidate) && !/^\d+$/.test(candidate) && !RESERVED_ARTIST_SLUGS.has(candidate.toLowerCase());
  return `/artista/${encodeURIComponent(readable ? candidate : String(artistId))}`;
}

function profileLinks(values) {
  return [...new Set(values.flatMap((value) => {
    try {
      const url = new URL(text(value));
      if (url.protocol !== 'https:' || url.username || url.password) return [];
      url.search = '';
      url.hash = '';
      return [url.toString()];
    } catch {
      return [];
    }
  }))];
}

export function artistPage(artist) {
  const name = text(artist.apDisplayName);
  const genres = text(artist.apGenres);
  const city = text(artist.apCity);
  const path = artistPath(artist.apArtistId, artist.apSlug);
  const bio = text(artist.apBio);
  const sameAs = profileLinks([artist.apSpotifyUrl, artist.apInstagramUrl, artist.apWebsiteUrl]);
  return {
    title: name,
    description: join([join([genres, city], ' · '), bio || `Música, videos y eventos de ${name} en TDF Records.`], '. '),
    path,
    image: artist.apHeroImageUrl,
    type: 'profile',
    structuredData: {
      '@context': 'https://schema.org',
      // schema.org uses MusicGroup for solo musicians too.
      '@type': 'MusicGroup',
      name,
      url: `https://www.tdfrecords.net${path}`,
      ...(bio ? { description: bio } : {}),
      ...(text(artist.apHeroImageUrl) ? { image: text(artist.apHeroImageUrl) } : {}),
      ...(genres ? { genre: genres.split(/\s*[,;]\s*/u).filter(Boolean) } : {}),
      ...(sameAs.length > 0 ? { sameAs } : {}),
    },
  };
}

const cityOf = (location) => text(location?.city);

function addressOf(location) {
  const city = cityOf(location);
  if (!city) return {};
  const country = text(location?.countryCode);
  return { address: { '@type': 'PostalAddress', addressLocality: city, ...(country ? { addressCountry: country } : {}) } };
}

export function directoryProfilePage(profile) {
  const name = text(profile.name);
  const location = Array.isArray(profile.locations) ? profile.locations[0] : null;
  const services = (Array.isArray(profile.services) ? profile.services : []).map((service) => text(service?.name)).filter(Boolean);
  const path = `/directorio/${encodeURIComponent(text(profile.slug))}`;
  const bio = text(profile.bio);
  const musicGroup = profile.kind === 'band';
  return {
    title: name,
    description: bio || join([`${name} en el directorio musical de TDF Records`, join([services.slice(0, 3).join(', '), cityOf(location)], ' · ')], '. '),
    path,
    image: profile.previewImageUrl,
    type: 'profile',
    structuredData: {
      '@context': 'https://schema.org',
      '@type': musicGroup ? 'MusicGroup' : ORGANIZATION_KIND.test(text(profile.kind)) ? 'Organization' : 'Person',
      name,
      url: `https://www.tdfrecords.net${path}`,
      ...(bio ? { description: bio } : {}),
      ...(text(profile.previewImageUrl) ? { image: text(profile.previewImageUrl) } : {}),
      ...addressOf(location),
    },
  };
}

export function venuePage(venue) {
  const name = text(venue.name);
  const city = cityOf(venue.location);
  const path = `/venues/${venue.id}`;
  return {
    title: city && !name.toLocaleLowerCase('es').includes(city.toLocaleLowerCase('es')) ? `${name}, ${city}` : name,
    description: `Próximos conciertos y eventos en ${join([name, city], ', ')}. Consulta fechas y entradas en TDF Records.`,
    path,
    image: venue.imageUrl,
    structuredData: {
      '@context': 'https://schema.org',
      '@type': 'MusicVenue',
      name,
      url: `https://www.tdfrecords.net${path}`,
      ...(text(venue.imageUrl) ? { image: text(venue.imageUrl) } : {}),
      ...addressOf(venue.location),
    },
  };
}

export function classifiedPage(classified, slug) {
  const title = text(classified.title);
  return {
    title,
    description: text(classified.description) || `${title} en los clasificados musicales de TDF Records.`,
    path: `/clasificados/${encodeURIComponent(slug)}`,
    image: classified.imageUrl,
  };
}

export async function loadArtist(env, reference) {
  if (!SAFE_SLUG.test(reference)) return null;
  const artist = await readPublicJson(env, `/artists/${encodeURIComponent(reference)}/public`);
  return artist ? artistPage(artist) : null;
}

export async function loadDirectoryProfile(env, slug) {
  if (!SAFE_SLUG.test(slug)) return null;
  const profile = await readPublicJson(env, `/directory/profiles/${encodeURIComponent(slug)}`);
  return profile ? directoryProfilePage(profile) : null;
}

export async function loadVenue(env, id) {
  if (!SAFE_ID.test(id)) return null;
  const venue = await readPublicJson(env, `/directory/venues/${id}`);
  return venue ? venuePage(venue) : null;
}

export async function loadClassified(env, slug) {
  if (!SAFE_CLASSIFIED_SLUG.test(slug)) return null;
  const classified = await readPublicJson(env, `/directory/classifieds/${encodeURIComponent(slug)}`);
  return classified ? classifiedPage(classified, slug) : null;
}
