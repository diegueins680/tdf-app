// Twin of artistPath in functions/_shared/public-records.mjs: the readable
// address when the artist has one, the numeric id otherwise.
const SAFE_SLUG = /^[\p{L}\p{N}](?:[\p{L}\p{N}._-]{0,118}[\p{L}\p{N}])?$/u;

export function artistProfilePath(artistId: number | string, slug?: string | null): string {
  const candidate = slug?.trim() ?? '';
  return `/artista/${encodeURIComponent(SAFE_SLUG.test(candidate) && !/^\d+$/.test(candidate) ? candidate : String(artistId))}`;
}
