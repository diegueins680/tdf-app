import { jest } from '@jest/globals';
import { act, fireEvent, render, screen } from '@testing-library/react';
import '@testing-library/jest-dom';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { Link, MemoryRouter, Route, Routes } from 'react-router-dom';

const crm = await import('../api/eventCrm');
const getEventCrm = jest.fn<(eventId: string) => Promise<unknown>>();
const lookupCrmRecipient = jest.fn<() => Promise<unknown>>();
let session: { partyId: number } = { partyId: 7101 };
jest.unstable_mockModule('../api/eventCrm', () => ({ ...crm, getEventCrm, lookupCrmRecipient }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session }) }));
const { default: Page } = await import('./EventCrmPage');

const snapshot = (eventId: string) => ({
  event: { id: Number(eventId), title: `Evento ${eventId}`, startTime: '2026-12-05T16:00:00Z', organizerId: '7101', venue: 'Domo', timezone: null },
  role: 'owner', leads: [], members: [], invitations: [], orders: [], manualPayments: [], sales: [], activities: [], transport: [],
  transportRequired: false, inventory: [], waitlist: [], combinationSalesEnabled: false, audit: [],
});
const tree = (client: QueryClient) => <QueryClientProvider client={client}><MemoryRouter initialEntries={['/social/eventos/10/crm']}>
  <Link to="/social/eventos/11/crm">Otro evento</Link>
  <Routes><Route path="/social/eventos/:eventId/crm" element={<Page />} /></Routes>
</MemoryRouter></QueryClientProvider>;
const show = () => { const client = new QueryClient(); const view = render(tree(client)); return () => view.rerender(tree(client)); };

beforeEach(() => {
  session = { partyId: 7101 };
  getEventCrm.mockReset().mockImplementation(eventId => Promise.resolve(snapshot(eventId)));
  lookupCrmRecipient.mockReset();
});

it('discards imported rows and contact drafts when the event changes', async () => {
  show(); await screen.findByText('Evento 10 · CRM');
  fireEvent.change(screen.getByLabelText('Nombre del contacto'), { target: { value: 'Contacto del evento 10' } });
  const file = new File(['Nombre\nAna'], 'lista.csv', { type: 'text/csv' });
  Object.defineProperty(file, 'text', { value: () => Promise.resolve('Nombre\nAna') });
  fireEvent.change(document.querySelector('input[type="file"]')!, { target: { files: [file] } });
  await screen.findByLabelText('Columna: Nombre');
  fireEvent.click(screen.getByText('Otro evento'));
  await screen.findByText('Evento 11 · CRM');
  expect(screen.getByLabelText('Nombre del contacto')).toHaveValue('');
  expect(screen.queryByLabelText('Columna: Nombre')).not.toBeInTheDocument();
});

it('ignores a late answer that belongs to the previous event', async () => {
  let answer: (value: unknown) => void = () => undefined;
  lookupCrmRecipient.mockReturnValue(new Promise(resolve => { answer = resolve; }));
  show(); await screen.findByText('Evento 10 · CRM');
  fireEvent.change(screen.getByLabelText('Cuenta o correo de la destinataria'), { target: { value: 'ana@example.test' } });
  fireEvent.click(screen.getByText('Resolver cuenta TDF antes de emitir'));
  fireEvent.click(screen.getByText('Otro evento'));
  await screen.findByText('Evento 11 · CRM');
  await act(async () => { answer([{ partyId: 5, name: 'Ana', hasAccount: true }]); await Promise.resolve(); });
  expect(screen.queryByText(/Usar cuenta 5/)).not.toBeInTheDocument();
  expect(screen.getByLabelText('Cuenta o correo de la destinataria')).toHaveValue('');
});

it('discards drafts when the account changes', async () => {
  const again = show(); await screen.findByText('Evento 10 · CRM');
  fireEvent.change(screen.getByLabelText('Nombre del contacto'), { target: { value: 'Borrador ajeno' } });
  session = { partyId: 7102 }; again();
  await screen.findByText('Evento 10 · CRM');
  expect(await screen.findByLabelText('Nombre del contacto')).toHaveValue('');
});
