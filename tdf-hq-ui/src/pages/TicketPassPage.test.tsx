/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { render, screen } from '@testing-library/react';
import { MemoryRouter, Route, Routes } from 'react-router-dom';
import type { PublicEventTicketStorefront } from '../api/eventTickets';

const getStorefront = jest.fn<(eventId: number) => Promise<PublicEventTicketStorefront>>();
jest.unstable_mockModule('../api/eventTickets', () => ({ EventTickets: { getStorefront } }));
jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({
  useLocalePreferences: () => ({ locale: 'es-EC', timezone: 'UTC' }),
}));
// jsdom has no canvas to draw on.
jest.unstable_mockModule('qrcode', () => ({ default: { toCanvas: () => Promise.resolve() } }));
const { default: TicketPassPage } = await import('./TicketPassPage');

const CODE = 'TDF-9504F76ACC3946A2B1D67A4A25E8962B';
function storefront(): PublicEventTicketStorefront {
  return {
    eventId: 243, title: 'Jueves de Jam en TDF Estudios', startsAt: '2099-12-24T19:00:00Z', timezone: 'America/Guayaquil',
    venueName: 'TDF Records', venueAddress: 'Quito',
  } as PublicEventTicketStorefront;
}
function open(path: string) {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter initialEntries={[path]}>
        <Routes><Route path="/eventos/:eventId/entradas" element={<TicketPassPage />} /></Routes>
      </MemoryRouter>
    </QueryClientProvider>,
  );
}

describe('TicketPassPage', () => {
  beforeEach(() => { getStorefront.mockReset().mockResolvedValue(storefront()); });

  it('shows the QR of the ticket in the link with the event it admits to, and keeps the page out of search', async () => {
    open(`/eventos/243/entradas#entrada=${CODE}`);
    expect(screen.getByRole('img', { name: `QR de ingreso de la entrada ${CODE}` })).toBeTruthy();
    expect(await screen.findByRole('heading', { name: 'Jueves de Jam en TDF Estudios' })).toBeTruthy();
    expect(screen.getByText('TDF Records · Quito')).toBeTruthy();
    // The event timezone decides the hour, not the visitor (UTC here would read 19:00).
    expect(screen.getByText(/24 de diciembre de 2099, (14|2):00/)).toBeTruthy();
    expect(getStorefront).toHaveBeenCalledWith(243);
    expect(document.querySelector('meta[name="robots"]')?.getAttribute('content')).toBe('noindex,nofollow');
    expect(screen.getByRole('link', { name: 'Ver el evento' }).getAttribute('href')).toBe('/eventos/243');
  });

  it('still shows the QR when the event cannot be read', async () => {
    getStorefront.mockRejectedValue(new Error('offline'));
    open(`/eventos/243/entradas#entrada=${CODE}`);
    expect(await screen.findByRole('img', { name: `QR de ingreso de la entrada ${CODE}` })).toBeTruthy();
    expect(screen.queryByRole('heading', { level: 2 })).toBeNull();
  });

  it('says so when the link carries no ticket and asks the server for nothing', () => {
    open('/eventos/243/entradas#acceso=abc');
    expect(screen.getByText(/Este enlace no trae una entrada/)).toBeTruthy();
    expect(screen.queryByRole('img')).toBeNull();
    expect(getStorefront).not.toHaveBeenCalled();
  });
});
