import { jest } from '@jest/globals';
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const get = jest.fn<(path: string) => Promise<unknown>>();
jest.unstable_mockModule('../../api/client', () => ({ get, put: jest.fn() }));
jest.unstable_mockModule('../../player/PlayerProvider', () => ({ usePlayer: () => ({ currentTrack: null, status: 'idle' }) }));
jest.unstable_mockModule('../../player/RadioLink', () => ({ RadioLink: () => null }));
jest.unstable_mockModule('../../session/SessionContext', () => ({ useSession: () => ({ session: null, loading: false }) }));
const { ArtistSongs } = await import('./ProfileSongs');
afterEach(() => { cleanup(); get.mockReset(); });

const show = () => render(<QueryClientProvider client={new QueryClient()}><MemoryRouter>
  <ArtistSongs artistId={7} name="Luna" /></MemoryRouter></QueryClientProvider>);

it('stays hidden while the API does not offer artist songs', async () => {
  get.mockRejectedValue(Object.assign(new Error('Not Found'), { status: 404 }));
  const { container } = show();
  await waitFor(() => expect(container.textContent).toBe(''));
  expect(get).toHaveBeenCalledTimes(1);
});

it('offers a retry when loading fails for any other reason', async () => {
  get.mockRejectedValue(Object.assign(new Error('Unavailable'), { status: 503 }));
  show();
  expect(await screen.findByRole('button', { name: 'Reintentar carga de canciones' })).toBeTruthy();
});
