import { jest } from '@jest/globals';
jest.unstable_mockModule('../components/party-selector/PartySelector', () => ({ UserSelector: () => null }));
jest.unstable_mockModule('../components/RefundManagementPanel', () => ({ RefundManagementPanel: () => null }));
jest.unstable_mockModule('../components/StripeCheckoutModal', () => ({
  StripeCheckoutModal: ({ tier, onSuccess }: { tier: { ticketTierName: string }; onSuccess: (orderId: string) => void }) => (
    <button type="button" onClick={() => onSuccess('77')}>Confirmar {tier.ticketTierName}</button>
  ),
}));
jest.unstable_mockModule('../features/interactions/InteractionPanel', () => ({ InteractionPanel: () => null }));
jest.unstable_mockModule('../components/events/EventMemoryInvitations', () => ({ default: () => null }));
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { type Location, MemoryRouter, Route, Routes } from 'react-router-dom';
import type { EventTicketSaleDTO, EventAdminAccessDTO, EventAdminRosterDTO, EventOrganizerClaimStateDTO, SocialEventDTO, SocialEventMomentDTO, SocialInvitationDTO, SocialTicketOrderDTO, SocialTicketTierDTO } from '../api/socialEvents';

let agreementRollout: unknown = 'true';
jest.unstable_mockModule('../config/eventAgreementsRollout', () => ({ isEventAgreementsEnabled: () => agreementRollout === 'true' }));
const preferenceMock = jest.fn(async () => ({ inApp: false, supportsExtendedMoments: true }));
const uploadMomentMediaMock = jest.fn<(eventId: string, file: File) => Promise<{ eiuPublicUrl: string }>>();
const createMomentMock = jest.fn<(eventId: string, body: unknown) => Promise<SocialEventMomentDTO>>();
let activeSession: { partyId: number; roles?: string[]; modules?: string[] } | null = null;
jest.unstable_mockModule('../api/eventMemoryInvitations', () => ({ EventMemoryInvitations: { preferences: preferenceMock } }));
const listTicketOrders = jest.fn<(_id: string, _options?: { buyerPartyId: string }) => Promise<SocialTicketOrderDTO[]>>();
const listInvitations = jest.fn<() => Promise<SocialInvitationDTO[]>>();
const listBudgetLines = jest.fn(async (_id: string) => []);
const getEventMock = jest.fn<(eventId: string) => Promise<SocialEventDTO>>();
const listMomentsMock = jest.fn<(eventId: string) => Promise<SocialEventMomentDTO[]>>();
const getTicketSaleMock = jest.fn<(eventId: string) => Promise<EventTicketSaleDTO>>();
const createTicketTierMock = jest.fn<(eventId: string, payload: SocialTicketTierDTO) => Promise<SocialTicketTierDTO>>();
const updateTicketTierMock = jest.fn<(eventId: string, tierId: string, payload: SocialTicketTierDTO) => Promise<SocialTicketTierDTO>>();
const listTicketTiersMock = jest.fn<(eventId: string) => Promise<SocialTicketTierDTO[]>>();
const getEventAdminAccessMock = jest.fn<(eventId: string) => Promise<EventAdminAccessDTO>>();
const listEventAdminsMock = jest.fn<(eventId: string) => Promise<EventAdminRosterDTO>>();
const getEventOrganizerClaimMock = jest.fn<(eventId: string) => Promise<EventOrganizerClaimStateDTO>>();
const getStorefrontMock = jest.fn<(eventId: number) => Promise<{ checkoutAvailable: boolean }>>();

jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: {
    getEvent: (eventId: string) => getEventMock(eventId),
    listTicketOrders, listBudgetLines, listInvitations, listFinanceEntries: async () => [],
    getFinanceSummary: async () => null, listManualPayments: async () => [], listTaxDocuments: async () => [],
    getVenue: async () => ({ venueName: 'Sala Central', venueCity: 'Quito' }),
    listMoments: (eventId: string) => listMomentsMock(eventId),
    listTicketTiers: (eventId: string) => listTicketTiersMock(eventId),
    createMoment: createMomentMock,
    uploadMomentImage: jest.fn(),
    uploadMomentMedia: uploadMomentMediaMock,
    createTicketTier: createTicketTierMock,
    updateTicketTier: updateTicketTierMock,
    getTicketSale: getTicketSaleMock,
    getEventAdminAccess: (eventId: string) => getEventAdminAccessMock(eventId),
    listEventAdmins: (eventId: string) => listEventAdminsMock(eventId),
    getEventOrganizerClaim: (eventId: string) => getEventOrganizerClaimMock(eventId),
    submitEventOrganizerClaim: jest.fn(),
    listArtists: jest.fn(async () => []),
  },
}));

jest.unstable_mockModule('../api/catalogs', () => ({
  Catalogs: { getItem: jest.fn() },
}));

jest.unstable_mockModule('../api/eventTickets', () => ({
  EventTickets: {
    getStorefront: (eventId: number) => getStorefrontMock(eventId),
  },
}));

jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session: activeSession }),
  getStoredSessionToken: () => null,
}));

jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({
  useLocalePreferences: () => ({
    currency: 'USD',
    locale: 'es-EC',
    timezone: 'America/Guayaquil',
  }),
}));

jest.unstable_mockModule('../components/reviews/ExperienceReviews', () => ({
  default: () => null,
}));

const previewEditorial = jest.fn<(id: string) => Promise<boolean>>();
const publishEditorial = jest.fn<(id: string) => Promise<boolean>>();
jest.unstable_mockModule('../api/eventResearch', () => ({ editorialPublication: { preview: previewEditorial, publish: publishEditorial } }));

const { default: SocialEventDetailPage } = await import('./SocialEventDetailPage');
const { ApiError } = await import('../api/client');

const eventFixture: SocialEventDTO = {
  eventId: '121',
  eventOrganizerPartyId: '7',
  eventTitle: 'Listening Party — Labii & Llama Este Pez',
  eventDescription: 'Una noche de música en vivo.',
  eventStart: '2026-09-10T20:00:00-05:00',
  eventPublicListable: true,
  eventTicketPurchaseEnabled: true,
  eventCurrency: 'USD',
  eventArtists: [],
};

const tierFixture: SocialTicketTierDTO = {
  ticketTierId: 'tier-general',
  ticketTierEventId: '121',
  ticketTierCode: 'GENERAL',
  ticketTierName: 'General',
  ticketTierPriceCents: 500,
  ticketTierCurrency: 'USD',
  ticketTierQuantityTotal: 100,
  ticketTierQuantitySold: 0,
  ticketTierActive: true,
};

const saleEligibility = (hasPaidTier: boolean): EventTicketSaleDTO => ({
  etsEventId: '121',
  etsStatus: 'none',
  etsCanRequest: hasPaidTier,
  etsCanDecide: false,
  etsBlockedReason: hasPaidTier ? null : 'no_paid_tier',
  etsTerms: {
    etstCurrency: 'USD', etstBuyerFeeBps: 200, etstOrganizerFeeBps: 200, etstTaxBps: 0,
    etstHoldMinutes: 15, etstMaxTicketsPerOrder: 100, etstRefundPolicy: 'Reembolso total.',
    etstTermsSummary: 'Resumen',
  },
});

const renderPage = (entry: string | Partial<Location> = '/social/eventos/121') => {
  const queryClient = new QueryClient({
    defaultOptions: { queries: { retry: false, gcTime: 0 } },
  });
  const view = render(
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[entry]}>
        <Routes>
          <Route path="/social/eventos/:eventId" element={<SocialEventDetailPage />} />
        </Routes>
      </MemoryRouter>
    </QueryClientProvider>,
  );
  return {
    ...view,
    queryClient,
    unmount: () => {
      view.unmount();
      queryClient.clear();
    },
  };
};

describe('SocialEventDetailPage ticket sharing', () => {
  beforeEach(() => {
    agreementRollout = 'true';
    activeSession = null;
    preferenceMock.mockClear();
    listTicketOrders.mockReset().mockResolvedValue([]);
    listInvitations.mockReset().mockResolvedValue([]);
    listBudgetLines.mockClear();
    createMomentMock.mockReset();
    uploadMomentMediaMock.mockReset();
    getEventMock.mockReset().mockResolvedValue(eventFixture);
    listMomentsMock.mockReset().mockResolvedValue([]);
    getTicketSaleMock.mockReset().mockRejectedValue(new ApiError('Forbidden', 403));
    createTicketTierMock.mockReset();
    updateTicketTierMock.mockReset();
    listTicketTiersMock.mockReset().mockResolvedValue([tierFixture]);
    getStorefrontMock.mockReset().mockResolvedValue({ checkoutAvailable: true });
    getEventAdminAccessMock.mockReset().mockResolvedValue({ eaaEventId: '121', eaaAccess: 'none' });
    listEventAdminsMock.mockReset().mockResolvedValue({ earAccess: 'admin', earAdmins: [], earInvitations: [] });
    getEventOrganizerClaimMock.mockReset().mockResolvedValue({ eocsEventId: '121', eocsClaimable: true, eocsClaim: null });
    Object.defineProperty(navigator, 'share', { configurable: true, value: undefined });
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: undefined });
  });

  it('shows the selected event details and limits orders and finances to the viewer’s role', async () => {
    getEventMock.mockResolvedValue({ ...eventFixture, eventVenueId: '8', eventBudgetCents: 2000 });
    activeSession = { partyId: 9 };
    const attendee = renderPage();
    expect(await screen.findByText('Sala Central · Quito')).toBeTruthy();
    expect(await screen.findByText('Mis órdenes')).toBeTruthy();
    expect(screen.getByText('Invitar')).toBeTruthy();
    expect((await screen.findByRole('link', { name: 'Comprar entradas' })).getAttribute('href')).toBe('/eventos/121/entradas');
    expect(screen.queryByText('Comprar con tarjeta')).toBeNull();
    expect(listTicketOrders).toHaveBeenCalledWith('121', { buyerPartyId: '9' });
    expect(listBudgetLines).not.toHaveBeenCalled();
    expect(screen.queryByText(/Presupuesto general|Finanzas del evento|Eliminar evento/)).toBeNull();
    attendee.unmount();

    activeSession = { partyId: 7 };
    const owner = renderPage();
    expect(await screen.findByText('Órdenes del evento')).toBeTruthy();
    expect(screen.getByText('Finanzas del evento')).toBeTruthy();
    expect(screen.getByText(/Presupuesto general/)).toBeTruthy();
    expect(listBudgetLines).toHaveBeenCalledWith('121');
    expect(listTicketOrders).toHaveBeenLastCalledWith('121', undefined);
    owner.unmount();
  });

  it('offers no purchase while the public ticket page cannot take an order', async () => {
    activeSession = { partyId: 9 };
    getStorefrontMock.mockResolvedValue({ checkoutAvailable: false });
    const view = renderPage();
    expect(await screen.findByText('Mis órdenes')).toBeTruthy();
    await waitFor(() => expect(getStorefrontMock).toHaveBeenCalledWith(121));
    expect(screen.queryByRole('link', { name: 'Comprar entradas' })).toBeNull();
    view.unmount();
  });

  it('keeps free tickets claimable on the event page, because the public ticket page lists only paid tiers', async () => {
    activeSession = { partyId: 9 };
    listTicketTiersMock.mockResolvedValue([{ ...tierFixture, ticketTierId: 'tier-free', ticketTierName: 'Músico', ticketTierPriceCents: 0 }]);
    getStorefrontMock.mockResolvedValue({ checkoutAvailable: false });
    const freeOnly = renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Reservar entrada gratis: Músico' }));
    expect(screen.queryByRole('link', { name: 'Comprar entradas' })).toBeNull();
    fireEvent.click(await screen.findByRole('button', { name: 'Confirmar Músico' }));
    expect(await screen.findByText('Entrada gratis confirmada. Orden 77.')).toBeTruthy();
    freeOnly.unmount();

    listTicketTiersMock.mockResolvedValue([tierFixture, { ...tierFixture, ticketTierId: 'tier-free', ticketTierName: 'Músico', ticketTierPriceCents: 0 }]);
    getStorefrontMock.mockResolvedValue({ checkoutAvailable: true });
    const mixed = renderPage();
    expect(await screen.findByRole('link', { name: 'Comprar entradas' })).toBeTruthy();
    expect(screen.getByRole('button', { name: 'Reservar entrada gratis: Músico' })).toBeTruthy();
    mixed.unmount();
  });

  it('keeps invitation responses available when public RSVPs are closed', async () => {
    activeSession = { partyId: 9 };
    getEventMock.mockResolvedValue({ ...eventFixture, eventRsvpEligible: false });
    listInvitations.mockResolvedValue([{ invitationId: '5', invitationToPartyId: '9', invitationStatus: 'Pending' }]);
    const view = renderPage();
    expect(await screen.findByText('Aceptar', { selector: 'button' })).toBeTruthy();
    expect(screen.getByText('Rechazar', { selector: 'button' })).toBeTruthy();
    view.unmount();
  });

  it.each([7, 9])('hides conflicting actions on an order under refund review for party %i', async partyId => {
    activeSession = { partyId };
    listTicketOrders.mockResolvedValue([{
      ticketOrderId: '77', ticketOrderBuyerPartyId: '9', ticketOrderStatusValue: 'paid',
      ticketOrderQuantity: 1, ticketOrderFaceValueCents: 500, ticketOrderAmountCents: 510,
      ticketOrderBuyerPlatformFeeCents: 10, ticketOrderOrganizerPlatformFeeCents: 10, ticketOrderCurrency: 'USD',
      ticketOrderTickets: [{ ticketCode: 'test-ticket', ticketStatus: 'refund_pending' }],
    }]);
    const view = renderPage();
    expect(await screen.findByText(/Reembolso solicitado\./)).toBeTruthy();
    expect(screen.queryByText(/Solicitar reembolso|Cancelar orden|Marcar como reembolsada/)).toBeNull();
    view.unmount();
  });

  it('confirms the original imported event from its own detail page', async () => {
    activeSession = { partyId: 5, roles: ['admin'], modules: ['admin'] };
    getEventMock.mockResolvedValue({ ...eventFixture, eventOrganizerPartyId: 'system:event-discovery', eventIsPublic: false });
    previewEditorial.mockResolvedValue(true);
    publishEditorial.mockResolvedValue(true);
    const view = renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar en la agenda' }));
    expect(publishEditorial).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Confirmar publicación' }));
    await waitFor(() => expect(publishEditorial).toHaveBeenCalledWith('121'));
    view.unmount();
  });

  it('hides editorial publication when server denies this admin the record', async () => {
    activeSession = { partyId: 5, roles: ['admin'], modules: ['admin'] };
    getEventMock.mockResolvedValue({ ...eventFixture, eventOrganizerPartyId: 'system:event-discovery', eventIsPublic: false });
    previewEditorial.mockReset().mockResolvedValue(false);
    const view = renderPage();
    await waitFor(() => expect(previewEditorial).toHaveBeenCalledWith('121'));
    expect(screen.queryByRole('button', { name: 'Publicar en la agenda' })).toBeNull();
    view.unmount();
  });

  it('enables the sale request after creating the first paid tier without reloading', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    let paidTierCreated = false;
    listTicketTiersMock.mockImplementation(async () => paidTierCreated ? [tierFixture] : []);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(paidTierCreated));
    createTicketTierMock.mockImplementation(async () => {
      paidTierCreated = true;
      return tierFixture;
    });
    const view = renderPage();
    const request = await screen.findByText('Solicitar venta de entradas pagadas', { selector: 'button' });
    expect(request.hasAttribute('disabled')).toBe(true);

    fireEvent.change(screen.getByRole('textbox', { name: 'Precio (USD)' }), { target: { value: '5' } });
    fireEvent.click(screen.getByRole('button', { name: 'Crear tipo de entrada' }));

    await waitFor(() => expect(request.hasAttribute('disabled')).toBe(false));
    expect(createTicketTierMock).toHaveBeenCalledWith('121', expect.objectContaining({
      ticketTierCurrency: 'USD', ticketTierPriceCents: 500, ticketTierActive: true,
    }));
    expect(getTicketSaleMock).toHaveBeenCalledTimes(2);
    view.unmount();
  });

  it('creates a musician tier whose buyers are listed as event artists', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    listTicketTiersMock.mockResolvedValue([]);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(false));
    createTicketTierMock.mockResolvedValue({ ...tierFixture, ticketTierCode: 'MUSICO' });
    const view = renderPage();
    await screen.findByRole('button', { name: 'Crear tipo de entrada' });

    fireEvent.change(screen.getByRole('textbox', { name: 'Precio (USD)' }), { target: { value: '5' } });
    fireEvent.click(screen.getByRole('checkbox', { name: /Entrada de músico/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Crear tipo de entrada' }));

    await waitFor(() => expect(createTicketTierMock).toHaveBeenCalledWith('121', expect.objectContaining({
      ticketTierPriceCents: 500, ticketTierCode: 'MUSICO',
    })));
    view.unmount();
  });

  it('does not give the musician code to a tier that is only named Musico', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    listTicketTiersMock.mockResolvedValue([]);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(false));
    createTicketTierMock.mockResolvedValue({ ...tierFixture, ticketTierCode: 'MUSICO-GENERAL' });
    const view = renderPage();
    await screen.findByRole('button', { name: 'Crear tipo de entrada' });

    fireEvent.change(screen.getByRole('textbox', { name: 'Nombre' }), { target: { value: 'Musico' } });
    fireEvent.change(screen.getByRole('textbox', { name: 'Precio (USD)' }), { target: { value: '5' } });
    fireEvent.click(screen.getByRole('button', { name: 'Crear tipo de entrada' }));

    await waitFor(() => expect(createTicketTierMock).toHaveBeenCalledWith('121', expect.objectContaining({
      ticketTierPriceCents: 500, ticketTierCode: 'MUSICO-GENERAL',
    })));
    view.unmount();
  });

  it('does not give the musician code to a typed MUSICO code without the switch', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    listTicketTiersMock.mockResolvedValue([]);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(false));
    createTicketTierMock.mockResolvedValue({ ...tierFixture, ticketTierCode: 'musico-GENERAL' });
    const view = renderPage();
    await screen.findByRole('button', { name: 'Crear tipo de entrada' });

    const tierForm = screen.getByRole('textbox', { name: 'Nombre' }).closest<HTMLElement>('.MuiStack-root');
    if (!tierForm) throw new Error('missing tier form');
    fireEvent.change(within(tierForm).getByRole('textbox', { name: 'Código' }), { target: { value: 'musico' } });
    fireEvent.change(screen.getByRole('textbox', { name: 'Precio (USD)' }), { target: { value: '5' } });
    fireEvent.click(screen.getByRole('button', { name: 'Crear tipo de entrada' }));

    await waitFor(() => expect(createTicketTierMock).toHaveBeenCalledWith('121', expect.objectContaining({
      ticketTierPriceCents: 500, ticketTierCode: 'musico-GENERAL',
    })));
    view.unmount();
  });

  it('lets the organizer require recording consent on a tier and shows the stored setting when editing', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    const originalTier = { ...tierFixture, ticketTierRequiresRecordingConsent: true };
    listTicketTiersMock.mockImplementation(async () => [originalTier]);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(true));
    updateTicketTierMock.mockImplementation(async (_, __, payload) => ({ ...originalTier, ...payload }));
    const view = renderPage();
    await screen.findByRole('button', { name: 'Editar General' });
    const consentSwitch = screen.getByRole<HTMLInputElement>('checkbox', { name: /Requiere autorización de grabación/ });
    expect(consentSwitch.checked).toBe(false);

    fireEvent.click(screen.getByRole('button', { name: 'Editar General' }));
    expect(screen.getByRole<HTMLInputElement>('checkbox', { name: /Requiere autorización de grabación/ }).checked).toBe(true);
    fireEvent.click(screen.getByRole('checkbox', { name: /Requiere autorización de grabación/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Guardar cambios' }));
    await waitFor(() => expect(updateTicketTierMock).toHaveBeenCalledWith('121', 'tier-general',
      expect.objectContaining({ ticketTierRequiresRecordingConsent: false })));
    view.unmount();
  });

  it('disables the sale request after deactivating the last paid tier', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    const originalTier = { ...tierFixture, ticketTierDescription: 'Descripción existente', ticketTierPosition: 2 };
    let tier = originalTier;
    listTicketTiersMock.mockImplementation(async () => [tier]);
    getTicketSaleMock.mockImplementation(async () => saleEligibility(tier.ticketTierActive));
    updateTicketTierMock.mockImplementation(async (_, __, payload) => {
      tier = { ...originalTier, ...payload };
      return tier;
    });
    const view = renderPage();
    const request = await screen.findByText('Solicitar venta de entradas pagadas', { selector: 'button' });
    expect(request.hasAttribute('disabled')).toBe(false);

    fireEvent.click(screen.getByRole('button', { name: 'Editar General' }));
    fireEvent.click(screen.getByRole('checkbox', { name: 'Categoría activa' }));
    fireEvent.click(screen.getByRole('button', { name: 'Guardar cambios' }));

    await waitFor(() => expect(request.hasAttribute('disabled')).toBe(true));
    expect(updateTicketTierMock).toHaveBeenCalledWith('121', 'tier-general', {
      ...originalTier, ticketTierActive: false, ticketTierRequiresRecordingConsent: false,
    });
    expect(getTicketSaleMock).toHaveBeenCalledTimes(2);
    view.unmount();
  });

  it.each([403, 404])('keeps a planning event visible when memories return HTTP %i', async (status) => {
    activeSession = { partyId: 9, modules: ['Scheduling'] };
    getEventMock.mockResolvedValue({
      ...eventFixture,
      eventWorkflowStateCode: 'planning',
      eventPublicListable: false,
    });
    listMomentsMock.mockRejectedValue(new ApiError('Event not found', status));
    const view = renderPage();

    await screen.findByText('Los recuerdos de este evento no están disponibles para tu cuenta.');
    expect(screen.getByRole('heading', { name: eventFixture.eventTitle })).toBeTruthy();
    expect(screen.getByRole('link', { name: 'Logística' }).getAttribute('href')).toBe('/social/eventos/121/logistica');
    expect(screen.queryByText('Event not found')).toBeNull();
    expect(screen.queryByText('No se encontró el evento.')).toBeNull();
    expect(screen.queryByRole('button', { name: 'Publicar' })).toBeNull();
    expect(listMomentsMock).toHaveBeenCalledTimes(1);
    view.unmount();
  });

  it('offers planning to the event organizer without any module', async () => {
    activeSession = { partyId: 7 };
    getEventMock.mockResolvedValue({ ...eventFixture, eventWorkflowStateCode: 'planning', eventPublicListable: false });
    const view = renderPage();

    await screen.findByRole('heading', { name: eventFixture.eventTitle });
    expect(screen.getByRole('link', { name: 'Logística' }).getAttribute('href')).toBe('/social/eventos/121/logistica');
    expect(screen.queryByRole('link', { name: 'Torneo por parejas' })).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Extras del evento|Event extras/i }));
    expect((await screen.findByRole('link', { name: 'Torneo por parejas' })).getAttribute('href')).toBe('/social/eventos/121?torneo=1');
    view.unmount();
  });

  it('keeps memories available when the API allows access to a planning event', async () => {
    activeSession = { partyId: 9 };
    getEventMock.mockResolvedValue({
      ...eventFixture,
      eventWorkflowStateCode: 'planning',
      eventPublicListable: false,
    });
    const view = renderPage();

    expect(await screen.findByRole('button', { name: 'Publicar' })).toBeTruthy();
    expect(screen.getByText('Todavía no hay publicaciones')).toBeTruthy();
    // A signed-in visitor who neither manages the event nor has scheduling access is not offered planning.
    expect(screen.queryByRole('link', { name: 'Logística' })).toBeNull();
    expect(screen.queryByRole('button', { name: /Extras del evento|Event extras/i })).toBeNull();
    expect(listMomentsMock).toHaveBeenCalledWith('121');
    view.unmount();
  });

  it('lets the viewer retry a temporary memories failure without reloading the event', async () => {
    listMomentsMock.mockRejectedValueOnce(new ApiError('Service unavailable', 503));
    const view = renderPage();

    await screen.findByText('No se pudieron cargar los recuerdos del evento.');
    fireEvent.click(screen.getByRole('button', { name: 'Reintentar' }));
    await screen.findByText('Todavía no hay publicaciones');
    expect(getEventMock).toHaveBeenCalledTimes(1);
    expect(listMomentsMock).toHaveBeenCalledTimes(2);
    view.unmount();
  });

  it('shows the event-level error when the event request itself returns 404', async () => {
    getEventMock.mockRejectedValue(new ApiError('Event not found', 404));
    const view = renderPage();

    await screen.findByText('No se encontró el evento.');
    expect(listMomentsMock).not.toHaveBeenCalled();
    expect(screen.queryByText('Recuerdos de la comunidad')).toBeNull();
    view.unmount();
  });

  it('publishes a text memory with its server-supported type and keeps failed text in the editor', async () => {
    activeSession = { partyId: 9 };
    createMomentMock.mockRejectedValueOnce(new Error('Connection failed'));
    const view = renderPage('/social/eventos/121?compose=1');
    const type = await screen.findByRole('combobox', { name: 'Tipo de recuerdo' });
    fireEvent.mouseDown(type);
    fireEvent.click(await screen.findByRole('option', { name: 'Solo texto' }));
    const caption = screen.getByRole('textbox', { name: 'Describe tu publicación' });
    fireEvent.change(caption, { target: { value: 'Un recuerdo sin archivo' } });
    fireEvent.click(screen.getByRole('button', { name: 'Publicar' }));
    await screen.findByText('Connection failed');
    expect(createMomentMock).toHaveBeenCalledWith('121', { emCreateCaption: 'Un recuerdo sin archivo', emCreateMediaUrl: '', emCreateMediaType: 'text' });
    expect((caption as HTMLInputElement).value).toBe('Un recuerdo sin archivo');
    expect(caption.getAttribute('maxlength')).toBe('280');
    view.unmount();
  });

  it('retains the exact event and composer intent through registration or sign-in', async () => {
    const view = renderPage('/social/eventos/121?compose=1#momentos');
    const link = await screen.findByRole('link', { name: 'Iniciar sesión o crear una cuenta' });
    expect(new URL(link.getAttribute('href')!, 'https://example.test').searchParams.get('redirect')).toBe('/social/eventos/121?compose=1#momentos');
    view.unmount();
  });

  it('keeps the chosen input focused when the current account snapshot refreshes after returning to compose', async () => {
    activeSession = { partyId: 9 };
    const entry = '/social/eventos/121?compose=1#momentos';
    const view = renderPage(entry);
    const caption = await screen.findByRole('textbox', { name: 'Describe tu publicación' });
    await waitFor(() => expect((caption as HTMLTextAreaElement).disabled).toBe(false));
    const media = screen.getByRole('textbox', { name: 'Enlace de imagen o video' });
    act(() => { media.focus(); });
    expect(document.activeElement).toBe(media);
    activeSession = { partyId: 9 };
    view.rerender(<QueryClientProvider client={view.queryClient}><MemoryRouter initialEntries={[entry]}>
      <Routes><Route path="/social/eventos/:eventId" element={<SocialEventDetailPage />} /></Routes>
    </MemoryRouter></QueryClientProvider>);
    expect(document.activeElement).toBe(media);
    view.unmount();
  });

  it('keeps a user-selected input and draft when the same event refreshes after returning to compose', async () => {
    activeSession = { partyId: 9 };
    const view = renderPage('/social/eventos/121?compose=1#momentos');
    const caption = await screen.findByRole('textbox', { name: 'Describe tu publicación' });
    await waitFor(() => expect((caption as HTMLTextAreaElement).disabled).toBe(false));
    fireEvent.change(caption, { target: { value: 'Borrador que sigo preparando' } });
    const media = screen.getByRole('textbox', { name: 'Enlace de imagen o video' });
    act(() => { media.focus(); });
    getEventMock.mockResolvedValue({ ...eventFixture, eventDescription: 'Información actualizada del mismo evento' });
    await act(async () => { await view.queryClient.refetchQueries({ type: 'active' }); });
    expect((caption as HTMLTextAreaElement).value).toBe('Borrador que sigo preparando');
    expect(document.activeElement).toBe(media);
    view.unmount();
  });

  it('focuses the requested composer when its owned draft first becomes ready', async () => {
    activeSession = { partyId: 9 };
    const view = renderPage('/social/eventos/121?compose=1#momentos');
    const caption = await screen.findByRole('textbox', { name: 'Describe tu publicación' });
    await waitFor(() => expect((caption as HTMLTextAreaElement).disabled).toBe(false));
    await waitFor(() => expect(document.activeElement).toBe(caption));
    view.unmount();
  });

  it('links artists by the existing canonical Party identity without treating a social artist ID as a Party', async () => {
    getEventMock.mockResolvedValue({ ...eventFixture, eventArtists: [
      { artistId: '999', artistPartyId: '55', artistName: 'Synthetic Artist' },
      { artistId: '1000', artistName: 'Unlinked Artist' },
    ] });
    const view = renderPage();
    expect((await screen.findByRole('link', { name: 'Synthetic Artist' })).getAttribute('href')).toBe('/a/55');
    expect(screen.queryByRole('link', { name: 'Unlinked Artist' })).toBeNull();
    view.unmount();
  });

  it('does not dispatch a draft when credentials change before the session render', async () => {
    activeSession = { partyId: 9 };
    createMomentMock.mockResolvedValue({ emId: '999', emAuthorName: 'Synthetic B', emCaption: 'Private draft for A', emMediaType: 'text', emMediaUrl: '' });
    const view = renderPage();
    const kind = await screen.findByRole('combobox', { name: 'Tipo de recuerdo' });
    fireEvent.mouseDown(kind);
    fireEvent.click(await screen.findByRole('option', { name: 'Solo texto' }));
    fireEvent.change(screen.getByRole('textbox', { name: 'Describe tu publicación' }), { target: { value: 'Private draft for A' } });
    const { advanceAuthSessionEpoch } = await import('../auth/authEvents');
    advanceAuthSessionEpoch();
    activeSession = { partyId: 10 };
    // Credentials change synchronously; the old button can still exist until
    // React commits the session update. No publication may cross that boundary.
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await waitFor(() => expect(Boolean(screen.queryByText('Tu sesión cambió. Vuelve al evento antes de publicar.')) || createMomentMock.mock.calls.length > 0).toBe(true));
    expect(createMomentMock).not.toHaveBeenCalled();
    await screen.findByText('Tu sesión cambió. Vuelve al evento antes de publicar.');
    expect(uploadMomentMediaMock).not.toHaveBeenCalled();
    view.unmount();
  });

  it('does not upload the previous account file when credentials change before render', async () => {
    activeSession = { partyId: 9 };
    const view = renderPage();
    await screen.findByRole('combobox', { name: 'Tipo de recuerdo' });
    fireEvent.change(view.container.querySelector('input[type="file"]')!, { target: { files: [new File(['synthetic'], 'private-A.png', { type: 'image/png' })] } });
    const { advanceAuthSessionEpoch } = await import('../auth/authEvents');
    advanceAuthSessionEpoch(); activeSession = { partyId: 10 };
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await waitFor(() => expect(Boolean(screen.queryByText('Tu sesión cambió. Vuelve al evento antes de publicar.')) || uploadMomentMediaMock.mock.calls.length > 0).toBe(true));
    expect(uploadMomentMediaMock).not.toHaveBeenCalled();
    expect(createMomentMock).not.toHaveBeenCalled();
    view.unmount();
  });

  it('retains the selected file after a malformed upload reply and permits a confirmed retry', async () => {
    activeSession = { partyId: 9 };
    uploadMomentMediaMock.mockResolvedValueOnce({} as { eiuPublicUrl: string }).mockResolvedValueOnce({ eiuPublicUrl: 'https://assets.persona.test/confirmed.png' });
    createMomentMock.mockResolvedValue({ emId: '993', emAuthorName: 'Synthetic', emMediaUrl: 'https://assets.persona.test/confirmed.png', emMediaType: 'image' });
    const view = renderPage();
    await screen.findByRole('combobox', { name: 'Tipo de recuerdo' });
    fireEvent.change(view.container.querySelector('input[type="file"]')!, { target: { files: [new File(['synthetic'], 'retry.png', { type: 'image/png' })] } });
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await screen.findByText('No se pudo confirmar la carga. Conservamos el archivo para reintentar.');
    expect(createMomentMock).not.toHaveBeenCalled();
    expect(screen.getByText('retry.png')).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await waitFor(() => expect(createMomentMock).toHaveBeenCalledTimes(1));
    expect(uploadMomentMediaMock).toHaveBeenCalledTimes(2);
    view.unmount();
  });

  it('does not publish an uploaded draft after the authentication epoch changes', async () => {
    activeSession = { partyId: 9 };
    let finishUpload!: (value: { eiuPublicUrl: string }) => void;
    uploadMomentMediaMock.mockImplementation(() => new Promise((resolve) => { finishUpload = resolve; }));
    const view = renderPage();
    await screen.findByRole('combobox', { name: 'Tipo de recuerdo' });
    fireEvent.change(view.container.querySelector('input[type="file"]')!, { target: { files: [new File(['synthetic'], 'memory.png', { type: 'image/png' })] } });
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await waitFor(() => expect(uploadMomentMediaMock).toHaveBeenCalledTimes(1));
    const { advanceAuthSessionEpoch } = await import('../auth/authEvents');
    advanceAuthSessionEpoch();
    finishUpload({ eiuPublicUrl: 'https://assets.persona.test/previous-account.png' });
    await screen.findByText('Tu sesión cambió. Vuelve al evento antes de publicar.');
    expect(createMomentMock).not.toHaveBeenCalled();
    view.unmount();
  });

  it('removes the previous account memories while the new account feed is pending', async () => {
    activeSession = { partyId: 9 };
    listMomentsMock.mockResolvedValueOnce([
      { emId: '987', emAuthorName: 'Ana', emCaption: 'Recuerdo privado de la cuenta anterior', emMediaUrl: '', emMediaType: 'text' },
    ]);
    const view = renderPage();
    await screen.findByText('Recuerdo privado de la cuenta anterior');
    let finishFeed!: (moments: SocialEventMomentDTO[]) => void;
    listMomentsMock.mockImplementation(() => new Promise((resolve) => { finishFeed = resolve; }));
    activeSession = { partyId: 10 };
    view.rerender(
      <QueryClientProvider client={view.queryClient}>
        <MemoryRouter initialEntries={['/social/eventos/121']}>
          <Routes><Route path="/social/eventos/:eventId" element={<SocialEventDetailPage />} /></Routes>
        </MemoryRouter>
      </QueryClientProvider>,
    );
    await waitFor(() => expect(listMomentsMock).toHaveBeenCalledTimes(2));
    expect(screen.queryByText('Recuerdo privado de la cuenta anterior')).toBeNull();
    finishFeed([]);
    await screen.findByText('Todavía no hay publicaciones');
    expect(screen.queryByText('Recuerdo privado de la cuenta anterior')).toBeNull();
    view.unmount();
  });

  it('preserves the new account draft when an earlier publication finishes late', async () => {
    activeSession = { partyId: 9 };
    let finish!: (value: SocialEventMomentDTO) => void;
    const pending = new Promise<SocialEventMomentDTO>((resolve) => { finish = resolve; });
    createMomentMock.mockReturnValueOnce(pending);
    const view = renderPage();
    fireEvent.mouseDown(await screen.findByRole('combobox', { name: 'Tipo de recuerdo' }));
    fireEvent.click(await screen.findByRole('option', { name: 'Solo texto' }));
    fireEvent.change(screen.getByRole('textbox', { name: 'Describe tu publicación' }), { target: { value: 'Synthetic account A draft' } });
    fireEvent.click(screen.getByRole('button', { name: 'Publicar', exact: true }));
    await waitFor(() => expect(createMomentMock).toHaveBeenCalledTimes(1));
    const { advanceAuthSessionEpoch } = await import('../auth/authEvents');
    advanceAuthSessionEpoch(); activeSession = { partyId: 10 };
    view.rerender(<QueryClientProvider client={view.queryClient}><MemoryRouter initialEntries={['/social/eventos/121']}>
      <Routes><Route path="/social/eventos/:eventId" element={<SocialEventDetailPage />} /></Routes>
    </MemoryRouter></QueryClientProvider>);
    const caption = await screen.findByRole('textbox', { name: 'Describe tu publicación' });
    await waitFor(() => expect(caption).toHaveProperty('disabled', false));
    expect(caption).toHaveProperty('value', '');
    fireEvent.change(caption, { target: { value: 'Synthetic account B draft' } });
    await act(async () => { finish({ emId: '991', emAuthorName: 'Synthetic A', emMediaType: 'text', emMediaUrl: '', emCaption: 'Synthetic account A draft' }); await pending; });
    await waitFor(() => expect(view.queryClient.isMutating()).toBe(0));
    expect(screen.getByRole('textbox', { name: 'Describe tu publicación' })).toHaveProperty('value', 'Synthetic account B draft');
    expect(createMomentMock).toHaveBeenCalledTimes(1);
    view.unmount();
  });

  it('loads, displays and focuses the exact deep-linked moment after the list arrives', async () => {
    const scroll = jest.fn();
    Object.defineProperty(HTMLElement.prototype, 'scrollIntoView', { configurable: true, value: scroll });
    let resolveEvent!: (event: SocialEventDTO) => void;
    getEventMock.mockImplementation(() => new Promise((resolve) => { resolveEvent = resolve; }));
    listMomentsMock.mockResolvedValue([
      { emId: '986', emAuthorName: 'Other', emMediaUrl: 'https://example.test/other.jpg', emMediaType: 'image' },
      { emId: '987', emAuthorName: 'Ana', emCaption: 'Exact moment', emMediaUrl: 'https://example.test/moment.jpg', emMediaType: 'image' },
    ]);
    const view = renderPage('/social/eventos/121?moment=987');
    await waitFor(() => expect(getEventMock).toHaveBeenCalledWith('121'));
    expect(listMomentsMock).not.toHaveBeenCalled();
    resolveEvent(eventFixture);
    const region = await screen.findByRole('region', { name: 'Publicación de Ana' });
    await waitFor(() => expect(document.activeElement).toBe(region));
    expect(screen.getByAltText('Exact moment').getAttribute('src')).toBe('https://example.test/moment.jpg');
    expect(scroll).toHaveBeenCalledTimes(1);
    expect(listMomentsMock).toHaveBeenCalledWith('121');
    view.unmount();
  });

  it('preserves list filters when browsing adjacent moments, including a moment without an ID', async () => {
    Object.defineProperty(HTMLElement.prototype, 'scrollIntoView', { configurable: true, value: jest.fn() });
    listMomentsMock.mockResolvedValue(['Ana', 'Luis', 'Sol'].map((name, index) => ({
      emId: index === 2 ? null : String(index + 1), emAuthorName: name,
      emMediaType: 'image', emMediaUrl: `/${name}.jpg`,
    })));
    const eventFilters = 'f.city=quito&page=3';
    const view = renderPage({ pathname: '/social/eventos/121', search: '?moment=2', state: { eventFilters } });
    const middle = await screen.findByRole('region', { name: 'Publicación de Luis' });
    const first = screen.getByRole('region', { name: 'Publicación de Ana' });
    const last = screen.getByRole('region', { name: 'Publicación de Sol' });
    expect(document.activeElement).toBe(middle);
    expect(within(middle).getByText('2 de 3')).toBeTruthy();
    const button = (region: HTMLElement, name: string) => within(region).getByRole<HTMLButtonElement>('button', { name });
    fireEvent.click(button(middle, 'Siguiente'));
    expect(document.activeElement).toBe(last);
    expect(button(last, 'Siguiente').disabled).toBe(true);
    fireEvent.click(button(last, 'Anterior'));
    expect(document.activeElement).toBe(middle);
    fireEvent.click(button(middle, 'Anterior'));
    expect(document.activeElement).toBe(first);
    expect(button(first, 'Anterior').disabled).toBe(true);
    expect(screen.getByRole('link', { name: 'Eventos' }).getAttribute('href')).toBe(`/social/eventos?${eventFilters}`);
    view.unmount();
  });

  it('explains unavailable moment links without focusing unrelated media', async () => {
    const view = renderPage('/social/eventos/121?moment=987');
    expect(await screen.findByText('Esta publicación ya no está disponible o no tienes acceso.')).toBeTruthy();
    view.unmount();
  });

  it('gives a delegated administrator the management tools but not the organizer-only invitation controls', async () => {
    activeSession = { partyId: 9 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'admin' });
    listEventAdminsMock.mockResolvedValue({
      earAccess: 'admin',
      earAdmins: [{ eamPartyId: '9', eamDisplayName: 'Ana Pérez', eamGrantedAt: '2026-11-01T15:00:00Z' }],
      earInvitations: [],
    });
    const view = renderPage();
    expect(await screen.findByRole('heading', { name: 'Administradores del evento' })).toBeTruthy();
    expect(await screen.findByText('Ana Pérez')).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Preparar evento' })).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Artistas del evento' })).toBeTruthy();
    expect(screen.getByText('Crear tipo de ticket')).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Entradas de cortesía' })).toBeTruthy();
    expect(screen.getByRole('button', { name: 'Emitir cortesía' })).toBeTruthy();
    expect(screen.queryByRole('button', { name: 'Generar enlace de invitación' })).toBeNull();
    expect(getEventAdminAccessMock).toHaveBeenCalledWith('121');
    view.unmount();
  });

  it('lets the organizer invite administrators and keeps every management tool away from other accounts', async () => {
    activeSession = { partyId: 7 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'owner' });
    listEventAdminsMock.mockResolvedValue({ earAccess: 'owner', earAdmins: [], earInvitations: [] });
    const organizerView = renderPage();
    expect(await screen.findByRole('button', { name: 'Generar enlace de invitación' })).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Entradas de cortesía' })).toBeTruthy();
    organizerView.unmount();

    activeSession = { partyId: 9 };
    getEventAdminAccessMock.mockResolvedValue({ eaaEventId: '121', eaaAccess: 'none' });
    const attendeeView = renderPage();
    expect(await screen.findByText('General')).toBeTruthy();
    await waitFor(() => expect(getEventAdminAccessMock).toHaveBeenCalledTimes(2));
    expect(screen.queryByRole('heading', { name: 'Administradores del evento' })).toBeNull();
    expect(screen.queryByRole('heading', { name: 'Entradas de cortesía' })).toBeNull();
    expect(screen.queryByRole('heading', { name: 'Preparar evento' })).toBeNull();
    expect(screen.queryByText('Crear tipo de ticket')).toBeNull();
    attendeeView.unmount();

    activeSession = null;
    const guestView = renderPage();
    expect(await screen.findByText('General')).toBeTruthy();
    expect(getEventAdminAccessMock).toHaveBeenCalledTimes(2);
    guestView.unmount();
  });

  it('offers the organizer claim only to a signed-in account on an event without an organizer', async () => {
    activeSession = { partyId: 9 };
    const organizedView = renderPage();
    expect(await screen.findByText('General')).toBeTruthy();
    expect(screen.queryByRole('heading', { name: 'Este evento no tiene quien lo administre' })).toBeNull();
    expect(getEventOrganizerClaimMock).not.toHaveBeenCalled();
    organizedView.unmount();

    getEventMock.mockResolvedValue({ ...eventFixture, eventOrganizerPartyId: '   ' });
    const ownerlessView = renderPage();
    expect(await screen.findByRole('heading', { name: 'Este evento no tiene quien lo administre' })).toBeTruthy();
    expect(await screen.findByRole('button', { name: 'Solicitar administración del evento' })).toBeTruthy();
    expect(getEventOrganizerClaimMock).toHaveBeenCalledWith('121');
    // A claim form grants nothing: no management tool appears with it.
    expect(screen.queryByRole('heading', { name: 'Preparar evento' })).toBeNull();
    expect(screen.queryByText('Crear tipo de ticket')).toBeNull();
    ownerlessView.unmount();

    activeSession = null;
    getEventOrganizerClaimMock.mockClear();
    getEventMock.mockResolvedValue({ ...eventFixture, eventOrganizerPartyId: null });
    const guestView = renderPage();
    expect(await screen.findByText('General')).toBeTruthy();
    expect(screen.queryByRole('heading', { name: 'Este evento no tiene quien lo administre' })).toBeNull();
    expect(getEventOrganizerClaimMock).not.toHaveBeenCalled();
    guestView.unmount();
  });

  it('shows the share action only after a ticket tier exists', async () => {
    listTicketTiersMock.mockResolvedValue([]);
    const view = renderPage();

    expect(await screen.findByText('Aún no hay tickets para este evento.')).toBeTruthy();
    expect(screen.queryByRole('button', { name: 'Compartir entradas' })).toBeNull();
    expect(getStorefrontMock).not.toHaveBeenCalled();

    view.unmount();
  });

  it('hides the share action when the public storefront cannot accept checkout', async () => {
    getStorefrontMock.mockResolvedValue({ checkoutAvailable: false });
    const view = renderPage();

    expect(await screen.findByText('General')).toBeTruthy();
    await waitFor(() => expect(getStorefrontMock).toHaveBeenCalledWith(121));
    expect(screen.queryByRole('button', { name: 'Compartir entradas' })).toBeNull();

    view.unmount();
  });

  it('does not load or share a storefront for a non-public event', async () => {
    getEventMock.mockResolvedValue({ ...eventFixture, eventPublicListable: false });
    const view = renderPage();

    expect(await screen.findByText('General')).toBeTruthy();
    expect(getStorefrontMock).not.toHaveBeenCalled();
    expect(screen.queryByRole('button', { name: 'Compartir entradas' })).toBeNull();

    view.unmount();
  });

  it('hides a cached share action when the event stops allowing public ticket purchases', async () => {
    const view = renderPage();

    expect(await screen.findByRole('button', { name: 'Compartir entradas' })).toBeTruthy();
    getEventMock.mockResolvedValue({ ...eventFixture, eventPublicListable: false });
    await view.queryClient.invalidateQueries({ queryKey: ['social-event', '121'] });

    await waitFor(() => {
      expect(screen.queryByRole('button', { name: 'Compartir entradas' })).toBeNull();
    });
    expect(getStorefrontMock).toHaveBeenCalledTimes(1);

    view.unmount();
  });

  it('hides a cached share action when the event loses its last ticket tier', async () => {
    const view = renderPage();

    expect(await screen.findByRole('button', { name: 'Compartir entradas' })).toBeTruthy();
    listTicketTiersMock.mockResolvedValue([]);
    await view.queryClient.invalidateQueries({
      queryKey: ['social-event-ticket-tiers', '121'],
    });

    await waitFor(() => {
      expect(screen.queryByRole('button', { name: 'Compartir entradas' })).toBeNull();
    });
    expect(getStorefrontMock).toHaveBeenCalledTimes(1);

    view.unmount();
  });

  it('shares the canonical public purchase URL through the device share sheet', async () => {
    const shareMock = jest.fn<(data?: ShareData) => Promise<void>>().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'share', { configurable: true, value: shareMock });
    const view = renderPage();

    fireEvent.click(await screen.findByRole('button', { name: 'Compartir entradas' }));

    await waitFor(() => {
      expect(shareMock).toHaveBeenCalledWith({
        title: `Entradas para ${eventFixture.eventTitle}`,
        text: `Compra tus entradas para ${eventFixture.eventTitle}.`,
        url: 'http://localhost/eventos/121/entradas',
      });
    });
    expect(await screen.findByText('Enlace de compra compartido.')).toBeTruthy();

    view.unmount();
  });

  it('copies the canonical public purchase URL when native sharing is unavailable', async () => {
    const writeTextMock = jest.fn<(text: string) => Promise<void>>().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'clipboard', {
      configurable: true,
      value: { writeText: writeTextMock },
    });
    const view = renderPage();

    fireEvent.click(await screen.findByRole('button', { name: 'Compartir entradas' }));

    await waitFor(() => {
      expect(writeTextMock).toHaveBeenCalledWith('http://localhost/eventos/121/entradas');
    });
    expect(await screen.findByText('Enlace de compra copiado al portapapeles.')).toBeTruthy();

    view.unmount();
  });
});

describe('event agreement rollout on existing event detail', () => {
  it.each([undefined, 'false'])('rollout: keeps current event detail without advertising an unavailable workspace (%j)', async setting => {
    agreementRollout = setting; activeSession = { partyId: 9 };
    getEventMock.mockReset().mockResolvedValue(eventFixture);
    listMomentsMock.mockReset().mockResolvedValue([]);
    listTicketTiersMock.mockReset().mockResolvedValue([tierFixture]);
    getStorefrontMock.mockReset().mockResolvedValue({ checkoutAvailable: true });
    const view = renderPage();
    await screen.findByRole('button', { name: 'Compartir entradas' });
    expect(getEventMock).toHaveBeenCalledWith('121');
    expect(screen.queryByRole('link', { name: 'Acuerdos y plan' })).toBeNull();
    view.unmount();
  });
});
