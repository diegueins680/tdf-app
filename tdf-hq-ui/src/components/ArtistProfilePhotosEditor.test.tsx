import '@testing-library/jest-dom';
import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { ArtistProfilePhotoDTO } from '../api/types';

const listMine = jest.fn<() => Promise<ArtistProfilePhotoDTO[]>>();
const upload = jest.fn<(file: File) => Promise<ArtistProfilePhotoDTO>>();
const remove = jest.fn<(photoId: number) => Promise<void>>();
jest.unstable_mockModule('../api/artistPhotos', () => ({
  ARTIST_PHOTO_ACCEPT: 'image/jpeg,image/png,image/webp',
  ARTIST_PHOTO_MAX_COUNT: 60,
  ArtistPhotos: { listMine, upload, remove },
  artistPhotoFileProblem: (file: File) => (file.type === 'image/jpeg' ? null : 'Usa una imagen JPG, PNG o WebP.'),
}));
const { default: ArtistProfilePhotosEditor } = await import('./ArtistProfilePhotosEditor');

const photo = (id: number): ArtistProfilePhotoDTO => ({
  appPhotoId: id, appArtistId: 42, appPublicUrl: `https://assets.example/artists/42/photos/${id}.jpg`, appCreatedAt: '2026-12-05T12:00:00Z',
});
const jpeg = (name: string) => new File([new Uint8Array([255, 216, 255])], name, { type: 'image/jpeg' });
let client: QueryClient;
const renderEditor = () => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(<QueryClientProvider client={client}><ArtistProfilePhotosEditor ownerId={42} /></QueryClientProvider>);
};
afterEach(() => { cleanup(); client.clear(); listMine.mockReset(); upload.mockReset(); remove.mockReset(); });

it('uploads every chosen photo one at a time, names the file that failed and reloads the gallery', async () => {
  listMine.mockResolvedValueOnce([]).mockResolvedValue([photo(1), photo(2)]);
  upload.mockImplementation(async (file) => {
    if (file.name === 'roto.jpg') throw new Error('File content does not match its declared image type');
    return photo(1);
  });
  renderEditor();
  expect(await screen.findByText(/0 de 60/)).toBeInTheDocument();
  const input = screen.getByLabelText('Elegir fotos del perfil');
  expect(input).toHaveAttribute('multiple');
  expect(input).toHaveAttribute('accept', 'image/jpeg,image/png,image/webp');
  fireEvent.change(input, { target: { files: [
    jpeg('uno.jpg'), jpeg('roto.jpg'), new File(['x'], 'nota.pdf', { type: 'application/pdf' }), jpeg('dos.jpg'),
  ] } });
  expect(await screen.findByText('roto.jpg: File content does not match its declared image type')).toBeInTheDocument();
  expect(screen.getByText('nota.pdf: Usa una imagen JPG, PNG o WebP.')).toBeInTheDocument();
  expect(upload.mock.calls.map(([file]) => file.name)).toEqual(['uno.jpg', 'roto.jpg', 'dos.jpg']);
  expect(await screen.findByText(/2 de 60/)).toBeInTheDocument();
  expect(screen.getAllByRole('img')).toHaveLength(2);
  expect(screen.getByRole('button', { name: 'Agregar fotos' })).toBeEnabled();
});

it('deletes a photo and reloads the gallery', async () => {
  listMine.mockResolvedValueOnce([photo(5), photo(4)]).mockResolvedValue([photo(4)]);
  remove.mockResolvedValue(undefined);
  renderEditor();
  fireEvent.click(await screen.findByRole('button', { name: 'Eliminar foto 1' }));
  await waitFor(() => expect(remove).toHaveBeenCalledWith(5));
  await waitFor(() => expect(screen.getAllByRole('img')).toHaveLength(1));
  expect(screen.getByRole('img')).toHaveAttribute('src', 'https://assets.example/artists/42/photos/4.jpg');
});

it('stops offering uploads when the gallery is full', async () => {
  listMine.mockResolvedValue(Array.from({ length: 60 }, (_, index) => photo(index + 1)));
  renderEditor();
  expect(await screen.findByText(/60 de 60/)).toBeInTheDocument();
  expect(screen.getByRole('button', { name: 'Agregar fotos' })).toBeDisabled();
  expect(screen.getByText(/Llegaste al máximo/)).toBeInTheDocument();
});
