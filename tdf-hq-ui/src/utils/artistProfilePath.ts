// Twin of artistPath in functions/_shared/public-records.mjs: the readable
// address when the artist has one, the numeric id otherwise.
const SAFE_SLUG = /^[\p{L}\p{N}](?:[\p{L}\p{N}._-]{0,118}[\p{L}\p{N}])?$/u;

// Addresses under /artista/ that are app pages, not artists (publicRoutes.tsx).
const RESERVED_ARTIST_SLUGS = new Set(['crear']);

export function artistProfilePath(artistId: number | string, slug?: string | null): string {
  const candidate = slug?.trim() ?? '';
  const readable = SAFE_SLUG.test(candidate) && !/^\d+$/.test(candidate) && !RESERVED_ARTIST_SLUGS.has(candidate.toLowerCase());
  return `/artista/${encodeURIComponent(readable ? candidate : String(artistId))}`;
}
