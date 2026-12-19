import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter, Routes, Route } from 'react-router-dom';
import type { SocialEventDTO, SocialTicketTierDTO, SocialEventBudgetLineDTO, SocialEventFinanceEntryDTO } from '../api/socialEvents';

// These integration tests mount the full event page and submit multiple forms.
jest.setTimeout(15_000);

const createTicketTier = jest.fn<(id: string, body: SocialTicketTierDTO) => Promise<SocialTicketTierDTO>>();
const createBudgetLine = jest.fn<(id: string, body: SocialEventBudgetLineDTO) => Promise<SocialEventBudgetLineDTO>>();
const createFinanceEntry = jest.fn<(id: string, body: SocialEventFinanceEntryDTO) => Promise<SocialEventFinanceEntryDTO>>();
const createContract = jest.fn<(body: { amountCents: number; currency: string }) => Promise<{ id: string }>>();
const empty = jest.fn<() => Promise<never[]>>().mockResolvedValue([]);
jest.unstable_mockModule('../api/socialEvents', () => ({ SocialEventsAPI: {
  createTicketTier, createBudgetLine, createFinanceEntry,
  listBudgetLines: empty, listFinanceEntries: empty, getFinanceSummary: async () => ({ efsEventId: '7', efsCurrency: 'EUR' }),
  getEvent: async () => event, listMoments: empty, getEventAdminAccess: async () => ({ eaaAccess: 'none' }),
  listInvitations: empty, listTicketTiers: empty, listTicketOrders: empty,
} }));
jest.unstable_mockModule('../session/SessionContext', () => ({ getStoredSessionToken: () => null, useSession: () => ({ session: { partyId: 42, roles: [], modules: [] } }) }));
jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({ useLocalePreferences: () => ({ locale: 'es', currency: 'USD', timezone: 'America/Guayaquil' }) }));
jest.unstable_mockModule('../analytics/useTicketFunnel', () => ({ useTicketFunnel: () => jest.fn() }));
jest.unstable_mockModule('../api/contracts', () => ({ ContractsAPI: { create: createContract } }));
jest.unstable_mockModule('../api/catalogs', () => ({ Catalogs: {
  listItems: async () => ({ items: [] }), getPublicWorkflowStates: async () => ({ states: [] }),
} }));
jest.unstable_mockModule('../components/StripeCheckoutModal', () => ({ StripeCheckoutModal: () => null }));
jest.unstable_mockModule('../components/party-selector/PartySelector', () => ({ UserSelector: () => null, PartyMultiSelector: () => null }));
jest.unstable_mockModule('../components/events/EventRsvpControls', () => ({ default: () => null }));
jest.unstable_mockModule('../components/events/EventManualPaymentsPanel', () => ({ default: () => null }));
jest.unstable_mockModule('../components/events/EventTaxDocumentsPanel', () => ({ default: () => null }));
jest.unstable_mockModule('../components/RefundManagementPanel', () => ({ RefundManagementPanel: () => null }));
jest.unstable_mockModule('../components/events/EventPreparationPanel', () => ({ default: () => null }));
jest.unstable_mockModule('../components/events/EventLineupEditor', () => ({ default: () => null }));
jest.unstable_mockModule('../features/interactions/InteractionPanel', () => ({ InteractionPanel: () => null }));
jest.unstable_mockModule('../components/events/EventMemoryModeration', () => ({ EventMemoryModerationPanel: () => null }));
jest.unstable_mockModule('../api/eventMemoryInvitations', () => ({ EventMemoryInvitations: { preferences: async () => ({}) } }));
jest.unstable_mockModule('../components/events/EventMemoryInvitations', () => ({ default: () => null }));
jest.unstable_mockModule('../components/reviews/ExperienceReviews', () => ({ default: () => null }));
const { default: SocialEventDetailPage } = await import('./SocialEventDetailPage');

const event: SocialEventDTO = { eventId: '7', eventOrganizerPartyId: '42', eventTitle: 'Synthetic money inputs', eventStart: '2099-05-03T20:00:00Z', eventCurrency: 'EUR', eventArtists: [] };
let client: QueryClient;
function mount() {
  client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 5 * 60 * 1000 } } });
  return render(<MemoryRouter initialEntries={['/social/eventos/7']}><QueryClientProvider client={client}>
    <Routes><Route path="/social/eventos/:eventId" element={<SocialEventDetailPage />} /></Routes>
  </QueryClientProvider></MemoryRouter>);
}
beforeEach(() => {
  createTicketTier.mockReset().mockImplementation(async (_id, body) => body);
  createBudgetLine.mockReset().mockImplementation(async (_id, body) => body);
  createFinanceEntry.mockReset().mockImplementation(async (_id, body) => body);
  createContract.mockReset().mockResolvedValue({ id: 'synthetic-contract' });
});
afterEach(() => { cleanup(); client?.clear(); });

async function ready() {
  mount();
  await screen.findByText('Crear contrato', { selector: 'button' });
}
const change = (input: HTMLElement, value: string) => fireEvent.change(input, { target: { value } });
const submit = (name: string) => fireEvent.click(screen.getByText(name, { selector: 'button' }));

it('creates a ticket tier from currency units, keeps free distinct from blank, and preserves quantity units', async () => {
  await ready();
  change(screen.getByLabelText('Nombre', { exact: true }), 'General');
  change(screen.getByLabelText('Cantidad', { exact: true }), '12');
  submit('Crear tipo de entrada');
  await screen.findByText(/Ingresa un precio o/);
  expect(createTicketTier).not.toHaveBeenCalled();
  change(screen.getByLabelText('Moneda de la entrada'), 'USD');
  change(screen.getByLabelText(/^Precio \(/), '25,50');
  submit('Crear tipo de entrada');
  await waitFor(() => expect(createTicketTier).toHaveBeenCalledWith('7', expect.objectContaining({ ticketTierPriceCents: 2550, ticketTierQuantityTotal: 12, ticketTierCurrency: 'USD' })));
  await screen.findByText('Tipo de entrada creado.');
  change(screen.getByLabelText('Nombre', { exact: true }), 'Gratis');
  change(screen.getByLabelText('Cantidad', { exact: true }), '1');
  change(screen.getByLabelText(/^Precio \(/), '0');
  submit('Crear tipo de entrada');
  await waitFor(() => expect(createTicketTier).toHaveBeenLastCalledWith('7', expect.objectContaining({ ticketTierPriceCents: 0 })));
});

it('creates an event-currency budget in exact cents, including zero and the safe integer boundary', async () => {
  await ready();
  change(screen.getByLabelText('Nombre línea'), 'Producción');
  change(screen.getByLabelText('Plan (EUR)', { exact: true }), '90071992547409.91');
  submit('Agregar línea');
  await waitFor(() => expect(createBudgetLine).toHaveBeenCalledWith('7', expect.objectContaining({ eblPlannedCents: Number.MAX_SAFE_INTEGER })));
  await screen.findByText('Línea presupuestaria creada.');
  change(screen.getByLabelText('Nombre línea'), 'Sin prever');
  change(screen.getByLabelText('Plan (EUR)', { exact: true }), '0');
  submit('Agregar línea');
  await waitFor(() => expect(createBudgetLine).toHaveBeenLastCalledWith('7', expect.objectContaining({ eblPlannedCents: 0 })));
});

it('uses the same exact amount and selected currency for the contract and its accounting commitment', async () => {
  await ready();
  change(screen.getAllByLabelText('Concepto', { exact: true })[0]!, 'Sonido');
  change(screen.getAllByLabelText('Monto (EUR)', { exact: true })[0]!, '125.05');
  submit('Crear contrato');
  await waitFor(() => expect(createContract).toHaveBeenCalledWith(expect.objectContaining({ amountCents: 12505, currency: 'EUR' })));
  await waitFor(() => expect(createFinanceEntry).toHaveBeenCalledWith('7', expect.objectContaining({ efeAmountCents: 12505, efeCurrency: 'EUR', efeExternalRef: 'synthetic-contract' })));
});

it('posts finance currency units without rounding or changing its status', async () => {
  await ready();
  change(screen.getAllByLabelText('Concepto', { exact: true })[1]!, 'Iluminación');
  change(screen.getAllByLabelText('Monto (EUR)', { exact: true })[1]!, '17,09');
  submit('Registrar');
  await waitFor(() => expect(createFinanceEntry).toHaveBeenCalledWith('7', expect.objectContaining({ efeAmountCents: 1709, efeCurrency: 'EUR', efeStatus: 'posted' })));
  expect(createContract).not.toHaveBeenCalled();
});

it.each(['25.505', '-1', '90071992547409.92', '1e2'])('rejects %s in all four forms without any API mutation', async value => {
  await ready();
  change(screen.getByLabelText('Nombre', { exact: true }), 'General');
  change(screen.getByLabelText('Cantidad', { exact: true }), '12');
  change(screen.getByLabelText('Nombre línea'), 'Producción');
  screen.getAllByLabelText('Concepto', { exact: true }).forEach(input => change(input, 'Concepto sintético'));
  const inputs = [screen.getByLabelText(/^Precio \(/), screen.getByLabelText('Plan (EUR)'), ...screen.getAllByLabelText('Monto (EUR)')];
  inputs.forEach(input => { change(input, value); expect(input.getAttribute('aria-invalid')).toBe('true'); });
  for (const name of ['Crear tipo de entrada', 'Agregar línea', 'Crear contrato', 'Registrar']) submit(name);
  await waitFor(() => expect(screen.getAllByRole('alert').filter(node => node.textContent?.includes('precio'))).toHaveLength(2));
  expect(createTicketTier).not.toHaveBeenCalled();
  expect(createBudgetLine).not.toHaveBeenCalled();
  expect(createFinanceEntry).not.toHaveBeenCalled();
  expect(createContract).not.toHaveBeenCalled();
  inputs.forEach(input => expect((input as HTMLInputElement).value).toBe(value));
});

it('blocks blank budgets and zero-valued contract and finance entries', async () => {
  await ready();
  change(screen.getByLabelText('Nombre línea'), 'Producción');
  submit('Agregar línea');
  await screen.findByText(/Ingresa un presupuesto;/);
  screen.getAllByLabelText('Concepto', { exact: true }).forEach(input => change(input, 'Concepto sintético'));
  screen.getAllByLabelText('Monto (EUR)').forEach(input => change(input, '0'));
  submit('Crear contrato');
  await screen.findByText('El monto del contrato debe ser mayor que cero.');
  submit('Registrar');
  await screen.findAllByText('El monto debe ser mayor que cero.');
  expect(createBudgetLine).not.toHaveBeenCalled();
  expect(createFinanceEntry).not.toHaveBeenCalled();
  expect(createContract).not.toHaveBeenCalled();
});
