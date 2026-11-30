import { buildArtistPublicPath } from './artistIdentity';

export type ArtistShareMethod = 'native' | 'copy';

// A share starts at the public canonical identity, not window.location.href.
// Never propagate inbound referral, payment, auth, video, or other private query parameters.
export function artistShareUrl(origin: string, partyId: unknown, slug: string | null | undefined, method: ArtistShareMethod): string | null {
  const path = buildArtistPublicPath(partyId, slug);
  if (!path) return null;
  const base = new URL(origin);
  if (!['http:', 'https:'].includes(base.protocol) || base.username || base.password) return null;
  const url = new URL(path, base.origin);
  url.searchParams.set('utm_source', 'tdf_web');
  url.searchParams.set('utm_medium', method === 'native' ? 'share' : 'copy');
  url.searchParams.set('utm_campaign', 'artist_profile_share');
  return url.toString();
}

export function isArtistShareVisit(search: string): boolean {
  const params = new URLSearchParams(search);
  return params.getAll('utm_source').length === 1 && params.get('utm_source') === 'tdf_web'
    && params.getAll('utm_medium').length === 1 && ['share', 'copy'].includes(params.get('utm_medium') ?? '')
    && params.getAll('utm_campaign').length === 1 && params.get('utm_campaign') === 'artist_profile_share';
}
