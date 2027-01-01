import { jest } from '@jest/globals';

const getMock = jest.fn<(path: string) => Promise<unknown>>();
const delMock = jest.fn<(path: string) => Promise<unknown>>();
const postFormMock = jest.fn<(path: string, form: FormData) => Promise<unknown>>();

jest.unstable_mockModule('./client', () => ({ get: getMock, del: delMock, postForm: postFormMock }));

const { ArtistPhotos, artistPhotoFileProblem, isArtistPhotoType, ARTIST_PHOTO_MAX_BYTES } = await import('./artistPhotos');

describe('artist profile photo API (ART-PROFILE-PHOTOS-001)', () => {
  beforeEach(() => {
    getMock.mockReset();
    delMock.mockReset();
    postFormMock.mockReset();
  });

  it('lists the signed-in artist photos', async () => {
    getMock.mockResolvedValue([]);
    await expect(ArtistPhotos.listMine()).resolves.toEqual([]);
    expect(getMock).toHaveBeenCalledWith('/artists/me/photos');
  });

  it('uploads one multipart part named file and nothing else', async () => {
    postFormMock.mockResolvedValue({ appPhotoId: 7 });
    const file = new File([new Uint8Array([255, 216, 255])], 'show.jpg', { type: 'image/jpeg' });
    await ArtistPhotos.upload(file);
    expect(postFormMock).toHaveBeenCalledTimes(1);
    const [path, form] = postFormMock.mock.calls[0]!;
    expect(path).toBe('/artists/me/photos');
    expect([...form.keys()]).toEqual(['file']);
    const sent = form.get('file');
    expect(sent).toBeInstanceOf(File);
    expect((sent as File).name).toBe('show.jpg');
  });

  it('deletes a photo by id and refuses ids that are not positive integers', async () => {
    delMock.mockResolvedValue(undefined);
    await ArtistPhotos.remove(12);
    expect(delMock).toHaveBeenCalledWith('/artists/me/photos/12');
    await expect(ArtistPhotos.remove(0)).rejects.toThrow(RangeError);
    await expect(ArtistPhotos.remove(1.5)).rejects.toThrow(RangeError);
    expect(delMock).toHaveBeenCalledTimes(1);
  });

  it('accepts only JPEG, PNG and WebP up to 10 MB before sending', () => {
    expect(isArtistPhotoType('image/jpeg')).toBe(true);
    expect(isArtistPhotoType(' IMAGE/PNG ')).toBe(true);
    expect(isArtistPhotoType('image/webp')).toBe(true);
    expect(isArtistPhotoType('image/gif')).toBe(false);
    expect(isArtistPhotoType('image/svg+xml')).toBe(false);
    expect(isArtistPhotoType('')).toBe(false);
    expect(artistPhotoFileProblem({ type: 'image/jpeg', size: 1 })).toBeNull();
    expect(artistPhotoFileProblem({ type: 'image/jpeg', size: ARTIST_PHOTO_MAX_BYTES })).toBeNull();
    expect(artistPhotoFileProblem({ type: 'image/jpeg', size: ARTIST_PHOTO_MAX_BYTES + 1 })).toMatch(/10 MB/);
    expect(artistPhotoFileProblem({ type: 'image/jpeg', size: 0 })).toMatch(/vacío/);
    expect(artistPhotoFileProblem({ type: 'application/pdf', size: 1 })).toMatch(/JPG, PNG o WebP/);
  });
});
