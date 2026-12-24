import { artistProfilePath } from './artistProfilePath';

describe('artistProfilePath', () => {
  it('uses the readable slug, and the numeric id when the slug names an app page', () => {
    expect(artistProfilePath(9, 'skanka')).toBe('/artista/skanka');
    expect(artistProfilePath(9, 'crear')).toBe('/artista/9');
    expect(artistProfilePath(9, 'Crear')).toBe('/artista/9');
    expect(artistProfilePath(9, '123')).toBe('/artista/9');
    expect(artistProfilePath(9, null)).toBe('/artista/9');
  });
});
