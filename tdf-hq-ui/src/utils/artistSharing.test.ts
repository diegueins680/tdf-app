import { describe, expect, it } from '@jest/globals';
import { artistShareUrl, isArtistShareVisit } from './artistSharing';

describe('artist profile share attribution', () => {
  it('builds a canonical public URL with a bounded campaign and no inherited query or fragment', () => {
    expect(artistShareUrl('https://tdf.test/private?token=secret#access', 42, 'test-artist', 'native'))
      .toBe('https://tdf.test/a/test-artist?utm_source=tdf_web&utm_medium=share&utm_campaign=artist_profile_share');
  });
  it('falls back to the canonical party ID and identifies copy separately', () => {
    expect(artistShareUrl('https://tdf.test', 42, '../private', 'copy'))
      .toBe('https://tdf.test/a/42?utm_source=tdf_web&utm_medium=copy&utm_campaign=artist_profile_share');
    expect(artistShareUrl('https://tdf.test', null, 'artist', 'copy')).toBeNull();
    expect(artistShareUrl('https://user:pass@tdf.test', 42, 'artist', 'copy')).toBeNull();
    expect(artistShareUrl('ftp://tdf.test', 42, 'artist', 'copy')).toBeNull();
  });
  it('recognizes only the explicit reviewed campaign and rejects duplicated tags', () => {
    const valid = '?utm_source=tdf_web&utm_medium=share&utm_campaign=artist_profile_share';
    expect(isArtistShareVisit(valid)).toBe(true);
    expect(isArtistShareVisit(valid + '&utm_source=tdf_web')).toBe(false);
    expect(isArtistShareVisit(valid.replace('share&', 'email&'))).toBe(false);
    expect(isArtistShareVisit('?utm_campaign=artist_profile_share')).toBe(false);
  });
});
