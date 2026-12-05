import '@testing-library/jest-dom';
import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { ArtistProfilePhotoDTO } from '../api/types';

const getArtistPhotos = jest.fn<(artistId: number) => Promise<ArtistProfilePhotoDTO[]>>();
jest.unstable_mockModule('../api/fans', () => ({ Fans: { getArtistPhotos } }));
const { default: ArtistPhotoGallery } = await import('./ArtistPhotoGallery');

const photo = (id: number, url: string): ArtistProfilePhotoDTO => ({
  appPhotoId: id, appArtistId: 337, appPublicUrl: url, appCreatedAt: '2026-12-05T12:00:00Z',
});
let client: QueryClient;
const renderGallery = () => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(<QueryClientProvider client={client}><ArtistPhotoGallery artistId={337} artistName="Cuco" /></QueryClientProvider>);
};
afterEach(() => { cleanup(); client.clear(); getArtistPhotos.mockReset(); });

it('shows the artist photos lazily and opens the full photo in a dialog', async () => {
  getArtistPhotos.mockResolvedValue([
    photo(2, 'https://assets.example/artists/337/photos/b.jpg'),
    photo(1, 'https://assets.example/artists/337/photos/a.jpg'),
  ]);
  renderGallery();
  expect(await screen.findByRole('heading', { name: 'Fotos' })).toBeInTheDocument();
  expect(getArtistPhotos).toHaveBeenCalledWith(337);
  const thumbnails = screen.getAllByRole('img');
  expect(thumbnails.map((image) => image.getAttribute('src'))).toEqual([
    'https://assets.example/artists/337/photos/b.jpg',
    'https://assets.example/artists/337/photos/a.jpg',
  ]);
  thumbnails.forEach((image) => expect(image).toHaveAttribute('loading', 'lazy'));
  expect(screen.queryByRole('dialog')).not.toBeInTheDocument();

  fireEvent.click(screen.getByRole('button', { name: 'Ampliar Foto 2 de 2 de Cuco' }));
  const dialog = await screen.findByRole('dialog', { name: 'Foto 2 de 2 de Cuco' });
  expect(dialog.querySelector('img')).toHaveAttribute('src', 'https://assets.example/artists/337/photos/a.jpg');
  fireEvent.click(screen.getByRole('button', { name: 'Cerrar foto' }));
  await waitFor(() => expect(screen.queryByRole('dialog')).not.toBeInTheDocument());
});

it('renders nothing for an artist without photos', async () => {
  getArtistPhotos.mockResolvedValue([]);
  const { container } = renderGallery();
  await waitFor(() => expect(getArtistPhotos).toHaveBeenCalled());
  await waitFor(() => expect(client.isFetching()).toBe(0));
  expect(container).toBeEmptyDOMElement();
});

it('renders nothing when the photos cannot be loaded', async () => {
  getArtistPhotos.mockRejectedValue(new Error('offline'));
  const { container } = renderGallery();
  await waitFor(() => expect(client.getQueryState(['artist-photos', 337])?.status).toBe('error'));
  expect(container).toBeEmptyDOMElement();
});

it('never renders a photo whose address is not http or https', async () => {
  getArtistPhotos.mockResolvedValue([photo(1, 'javascript:alert(1)'), photo(2, 'data:image/png;base64,AAAA')]);
  const { container } = renderGallery();
  await waitFor(() => expect(client.isFetching()).toBe(0));
  await waitFor(() => expect(getArtistPhotos).toHaveBeenCalled());
  expect(container).toBeEmptyDOMElement();
});
