/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { Suspense } from 'react';
import { render, screen } from '@testing-library/react';
import { MemoryRouter, Route, Routes } from 'react-router-dom';

jest.unstable_mockModule('../pages/TicketPassPage', () => ({ default: () => <p>ticket pass</p> }));
jest.unstable_mockModule('../pages/PublicEventTicketsPage', () => ({ default: () => <p>storefront</p> }));
const { EventTicketsEntry } = await import('./publicRoutes');

const open = (path: string) => render(
  <MemoryRouter initialEntries={[path]}>
    <Suspense fallback={null}>
      <Routes><Route path="/eventos/:eventId/entradas" element={<EventTicketsEntry />} /></Routes>
    </Suspense>
  </MemoryRouter>,
);

describe('EventTicketsEntry', () => {
  it('opens the ticket when the link names one', async () => {
    open('/eventos/243/entradas#entrada=TDF-9504F76ACC3946A2B1D67A4A25E8962B');
    expect(await screen.findByText('ticket pass')).toBeTruthy();
    expect(screen.queryByText('storefront')).toBeNull();
  });

  it.each(['', '#acceso=' + 'a'.repeat(64), '#entrada=', '#tickets'])('keeps the storefront for the fragment "%s"', async (hash) => {
    open(`/eventos/243/entradas${hash}`);
    expect(await screen.findByText('storefront')).toBeTruthy();
    expect(screen.queryByText('ticket pass')).toBeNull();
  });
});
