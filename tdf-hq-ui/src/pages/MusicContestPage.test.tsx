import { jest } from '@jest/globals';
import { cleanup, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter, Route, Routes } from 'react-router-dom';

const get = jest.fn<(path: string) => Promise<unknown>>();
let session: { partyId: number; username: string; roles: string[] } | null = null;
jest.unstable_mockModule('../api/client', () => ({ get, post: jest.fn(), put: jest.fn(), patch: jest.fn(), del: jest.fn(), postForm: jest.fn() }));
jest.unstable_mockModule('../api/fans', () => ({ Fans: { listFollows: async () => [] } }));
jest.unstable_mockModule('../api/drive', () => ({ uploadToDrive: jest.fn() }));
jest.unstable_mockModule('../api/records', () => ({ Records: { getFeed: jest.fn() }, nativeSessionMedia: jest.fn() }));
jest.unstable_mockModule('../features/contests/ProductionStudio', () => ({ default: () => null }));
jest.unstable_mockModule('../config/apiBase', () => ({ resolveApiBase: () => 'https://api.test' }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session }), getActiveSession: () => session, getStoredSessionToken: () => null }));
const { default: MusicContestPage } = await import('./MusicContestPage');
afterEach(() => { cleanup(); get.mockReset(); session = null; });

const show = () => render(<QueryClientProvider client={new QueryClient()}><MemoryRouter initialEntries={['/concursos/spacetrip-2027']}>
  <Routes><Route path="/concursos/:edition" element={<MusicContestPage />} /></Routes></MemoryRouter></QueryClientProvider>);

it('says the edition is not available yet while the API does not offer it', async () => {
  get.mockRejectedValue(Object.assign(new Error('Not Found'), { status: 404 }));
  show();
  expect(await screen.findByText('Esta edición todavía no está disponible. Vuelve pronto.')).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Reintentar' })).toBeNull();
  expect(screen.queryByText('Producción del concurso')).toBeNull();
});

it('offers contest management once the production studio has the edition', async () => {
  session = { partyId: 8, username: 'equipo', roles: ['Admin'] };
  get.mockImplementation(async (path) => {
    if (!path.endsWith('/desk')) throw Object.assign(new Error('Not Found'), { status: 404 });
    return { entries: [], supported: [], cohorts: [], observations: [],
      studio: { production: true, edition: { title: 'Edición nueva', contest: true } } };
  });
  show();
  expect(await screen.findByText('Producción del concurso')).toBeTruthy();
  expect(screen.getByRole('heading', { name: 'Edición nueva' })).toBeTruthy();
  expect(screen.queryByText('Esta edición todavía no está disponible. Vuelve pronto.')).toBeNull();
});

it('shows a draft edition without taking entries or payments', async () => {
  get.mockResolvedValue({ title: 'SpaceTrip', venue: 'Domo del Pululahua', showDate: '2027-07-17', genres: ['rock'],
    opens: '2027-06-01T17:00:00Z', closes: '2027-06-21T01:00:00Z', registrationStarts: '2027-05-03T14:00:00Z',
    registrationEnds: '2027-05-25T01:00:00Z', feeMinor: 1500, asOf: '2026-12-15T12:00:00Z', terms: '', eventId: null, tierId: null,
    phase: 'draft', ranking: [] });
  show();
  expect(await screen.findByText('Edición en preparación')).toBeTruthy();
  expect(screen.queryByText(/Pagar inscripción/)).toBeNull();
  expect(screen.queryByText('Iniciar sesión para inscribir mi proyecto')).toBeNull();
});
