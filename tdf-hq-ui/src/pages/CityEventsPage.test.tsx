import { jest } from '@jest/globals';
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter, Route, Routes } from 'react-router-dom';
import type { PublicUpcomingEventDTO } from '../api/socialEvents';

const listPublicUpcomingEvents = jest.fn<(opts?: { city?: string }) => Promise<PublicUpcomingEventDTO[]>>();
const analytics = { ready: true, capture: jest.fn() };
jest.unstable_mockModule('../analytics/useAnalytics', () => ({ useAnalytics: () => analytics }));
jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: { listRecentMoments: async () => [], listPublicUpcomingEvents },
}));

const { default: CityEventsPage } = await import('./CityEventsPage');

const event = (id: string, city: string | null, start: string): PublicUpcomingEventDTO => ({
  publicUpcomingEventId: id,
  publicUpcomingEventTitle: `Evento ${id}`,
  publicUpcomingEventCity: city,
  publicUpcomingEventStart: start,
  publicUpcomingEventTimezone: 'America/Guayaquil',
  publicUpcomingEventWorkflowStateCode: 'announced',
});

const renderCity = (slug: string) => render(
  <MemoryRouter initialEntries={[`/conciertos/${slug}`]}>
    <QueryClientProvider client={new QueryClient({ defaultOptions: { queries: { retry: false } } })}>
      <Routes><Route path="/conciertos/:city" element={<CityEventsPage />} /></Routes>
    </QueryClientProvider>
  </MemoryRouter>,
);

describe('CityEventsPage', () => {
  beforeEach(() => {
    listPublicUpcomingEvents.mockReset().mockResolvedValue([
      event('2', 'Samborondón', '2030-02-01T01:00:00Z'),
      event('3', 'Quito', '2030-01-02T01:00:00Z'),
      event('1', 'Samborondón', '2030-01-01T01:00:00Z'),
      event('4', null, '2030-01-01T01:00:00Z'),
    ]);
  });
  afterEach(cleanup);

  it('lists the events of the city in date order and links the other cities', async () => {
    renderCity('samborondon');
    expect(await screen.findByRole('heading', { level: 1, name: 'Conciertos y eventos en Samborondón' })).toBeTruthy();
    expect(screen.getAllByRole('heading', { level: 2 }).map((heading) => heading.textContent)).toEqual(['Evento 1', 'Evento 2']);
    expect(screen.getByRole('link', { name: 'Eventos en Quito' }).getAttribute('href')).toBe('/conciertos/quito');
    expect(document.title).toBe('Conciertos y eventos en Samborondón · TDF Records');
    expect(document.querySelector('script[type="application/ld+json"]')?.textContent).toContain('/eventos/1');
    expect(listPublicUpcomingEvents).toHaveBeenCalledWith(expect.objectContaining({ city: 'samborondon' }));
  });

  it('finds a city whose events fall outside the national agenda', async () => {
    const santoDomingo = event('9', 'Santo Domingo', '2031-01-01T01:00:00Z');
    // The API's own city match is loose; the page keeps the exact city.
    const nearby = event('8', 'Santo Domingo de los Tsáchilas', '2031-01-01T01:00:00Z');
    listPublicUpcomingEvents.mockImplementation(async (opts) => (opts?.city === 'santo domingo' ? [santoDomingo, nearby] : [event('3', 'Quito', '2030-01-02T01:00:00Z')]));
    renderCity('santo-domingo');
    expect(await screen.findByRole('heading', { level: 1, name: 'Conciertos y eventos en Santo Domingo' })).toBeTruthy();
    expect(screen.getAllByRole('heading', { level: 2 }).map((heading) => heading.textContent)).toEqual(['Evento 9']);
    expect(await screen.findByRole('link', { name: 'Eventos en Quito' })).toBeTruthy();
  });

  it('says so when nothing is on, and asks not to be indexed', async () => {
    renderCity('loja');
    expect(await screen.findByText('Todavía no hay eventos próximos en esta ciudad.')).toBeTruthy();
    await waitFor(() => expect(document.querySelector<HTMLMetaElement>('meta[name="robots"]')?.content).toBe('noindex,follow'));
  });

  it('offers a retry instead of calling a failure an empty city', async () => {
    listPublicUpcomingEvents.mockRejectedValue(new Error('offline'));
    renderCity('quito');
    expect(await screen.findByText('No pudimos cargar los eventos.')).toBeTruthy();
    expect(screen.queryByText(/Todavía no hay eventos/)).toBeNull();
  });
});
