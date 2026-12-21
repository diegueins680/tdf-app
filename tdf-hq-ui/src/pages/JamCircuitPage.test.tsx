import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';
import type { PublicUpcomingEventDTO } from '../api/socialEvents';

const listPublicUpcomingEvents = jest.fn<() => Promise<PublicUpcomingEventDTO[]>>();
const analytics = { ready: true, capture: jest.fn() };
let session: { username: string } | null = null;

jest.unstable_mockModule('../analytics/useAnalytics', () => ({ useAnalytics: () => analytics }));
jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: { listRecentMoments: async () => [], listPublicUpcomingEvents },
}));
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session }),
  getStoredSessionToken: () => null,
}));

const { default: JamCircuitPage } = await import('./JamCircuitPage');

const jam = (id: string, start: string, description: string | null): PublicUpcomingEventDTO => ({
  publicUpcomingEventId: id,
  publicUpcomingEventTitle: `Evento ${id}`,
  publicUpcomingEventDescription: description,
  publicUpcomingEventStart: start,
  publicUpcomingEventTimezone: 'America/Guayaquil',
  publicUpcomingEventWorkflowStateCode: 'announced',
});

const renderPage = () => render(
  <MemoryRouter>
    <QueryClientProvider client={new QueryClient({ defaultOptions: { queries: { retry: false } } })}>
      <JamCircuitPage />
    </QueryClientProvider>
  </MemoryRouter>,
);

describe('JamCircuitPage', () => {
  beforeEach(() => {
    session = null;
    listPublicUpcomingEvents.mockReset().mockResolvedValue([]);
  });
  afterEach(cleanup);

  it('lists only circuit jams, in date order, at the hour of the venue', async () => {
    listPublicUpcomingEvents.mockResolvedValue([
      jam('3', '2030-01-11T01:00:00Z', 'Con músicos locales\n\nCircuito de Jams'),
      jam('2', '2030-01-05T01:00:00Z', 'Un concierto cualquiera'),
      jam('4', '2030-01-06T01:00:00Z', null),
      jam('1', '2030-01-04T01:00:00Z', 'Suma tu espacio al circuito de jams.'),
    ]);
    renderPage();
    const cards = await screen.findAllByRole('heading', { level: 3 });
    expect(cards.map((card) => card.textContent)).toEqual(['Evento 1', 'Evento 3']);
    expect(screen.getByText('jueves 3 de enero, 20:00')).toBeTruthy();
    expect(screen.getByRole('link', { name: /Evento 1/ }).getAttribute('href')).toBe('/eventos/1');
    expect(listPublicUpcomingEvents).toHaveBeenCalledWith(expect.objectContaining({ limit: 200 }));
  });

  it.each([true, false])('leads to jam registration when signed in = %s', async (signedIn) => {
    session = signedIn ? { username: 'ana' } : null;
    renderPage();
    const target = '/social/eventos/nuevo?circuito=jams';
    expect(screen.getByRole('link', { name: 'Registrar una jam' }).getAttribute('href'))
      .toBe(signedIn ? target : `/login?redirect=${encodeURIComponent(target)}`);
    expect(Boolean(screen.queryByText(/Necesitas una cuenta TDF/))).toBe(!signedIn);
    expect(await screen.findByText(/Todavía no hay jams programadas/)).toBeTruthy();
  });

  it('keeps registration available and offers a retry when the list fails', async () => {
    listPublicUpcomingEvents.mockRejectedValueOnce(new Error('offline'));
    renderPage();
    expect(await screen.findByText('No pudimos cargar las próximas jams.')).toBeTruthy();
    expect(screen.queryByText(/Todavía no hay jams/)).toBeNull();
    expect(screen.getByRole('link', { name: 'Registrar una jam' })).toBeTruthy();
    listPublicUpcomingEvents.mockResolvedValue([jam('1', '2030-01-04T01:00:00Z', 'Circuito de Jams')]);
    fireEvent.click(screen.getByRole('button', { name: 'Reintentar' }));
    expect(await screen.findByText('Evento 1')).toBeTruthy();
  });
});
