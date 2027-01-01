import { del, get, postForm } from './client';
import type { ArtistProfilePhotoDTO } from './types';

// ART-PROFILE-PHOTOS-001: the signed-in artist's own profile gallery.
export const ARTIST_PHOTO_MAX_BYTES = 10 * 1024 * 1024;
export const ARTIST_PHOTO_MAX_COUNT = 60;
export const ARTIST_PHOTO_ACCEPT = 'image/jpeg,image/png,image/webp';

export const isArtistPhotoType = (mimeType: string): boolean =>
  ARTIST_PHOTO_ACCEPT.split(',').includes(mimeType.trim().toLowerCase());

/** Why the browser will not send this file, or null when the server may take it. */
export const artistPhotoFileProblem = (file: Pick<File, 'type' | 'size'>): string | null => {
  if (!isArtistPhotoType(file.type)) return 'Usa una imagen JPG, PNG o WebP.';
  if (file.size <= 0) return 'El archivo está vacío.';
  if (file.size > ARTIST_PHOTO_MAX_BYTES) return 'La foto supera los 10 MB.';
  return null;
};

export const ArtistPhotos = {
  listMine: () => get<ArtistProfilePhotoDTO[]>('/artists/me/photos'),
  upload: (file: File) => {
    const form = new FormData();
    form.append('file', file, file.name);
    return postForm<ArtistProfilePhotoDTO>('/artists/me/photos', form);
  },
  remove: async (photoId: number) => {
    if (!Number.isSafeInteger(photoId) || photoId <= 0) throw new RangeError('Invalid photo ID');
    await del<void>(`/artists/me/photos/${photoId}`);
  },
};
