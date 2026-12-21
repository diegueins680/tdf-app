import { jest } from '@jest/globals';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter, useLocation } from 'react-router-dom';
import type { RecentMomentDTO, SocialEventDTO, SocialArtistDTO, SocialVenueDTO } from '../api/socialEvents';

interface Filters { city?: string; artistIds?: string[]; startAfter?: string; limit?: number; offset?: number; signal?: AbortSignal }
const listRecentMoments = jest.fn<() => Promise<RecentMomentDTO[]>>();
const listEvents = jest.fn<(filters: Filters) => Promise<SocialEventDTO[]>>();
const artists: SocialArtistDTO[] = [{ artistId: '7', artistName: 'Alpha' }, { artistId: '8', artistName: 'Beta' }];
const empty = jest.fn<() => Promise<never[]>>().mockResolvedValue([]);
const listArtistOptions = jest.fn<(options?: { name?: string; signal?: AbortSignal }) => Promise<SocialArtistDTO[]>>();
const getArtistOption = jest.fn<(id: string) => Promise<SocialArtistDTO>>();
const listVenues = jest.fn<() => Promise<SocialVenueDTO[]>>();
const getVenue = jest.fn<(venueId: string, signal?: AbortSignal) => Promise<SocialVenueDTO>>();
jest.unstable_mockModule('../api/socialEvents', () => ({ SocialEventsAPI: {
  listRecentMoments, listRefundQueue: empty, listBudgetLines: empty, listFinanceEntries: empty, getFinanceSummary: empty,
  listEvents, listVenues, getVenue, listInvitations: empty, listTicketTiers: empty, listTicketOrders: empty,
  listArtists: listArtistOptions,
  getArtist: getArtistOption,
} }));
jest.unstable_mockModule('../session/SessionContext', () => ({ useSession: () => ({ session: { partyId: 42, roles: [], modules: [] } }) }));
jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({ useLocalePreferences: () => ({ locale: 'es' }) }));
jest.unstable_mockModule('../analytics/useTicketFunnel', () => ({ useTicketFunnel: () => jest.fn() }));
jest.unstable_mockModule('../api/contracts', () => ({ ContractsAPI: {} }));
jest.unstable_mockModule('../api/catalogs', () => ({ Catalogs: {
  listItems: async () => ({ items: [] }), getPublicWorkflowStates: async () => ({ states: [] }),
} }));
jest.unstable_mockModule('../components/StripeCheckoutModal', () => ({ StripeCheckoutModal: () => null }));
jest.unstable_mockModule('../components/party-selector/PartySelector', () => ({ UserSelector: () => null }));
jest.unstable_mockModule('../components/events/EventRsvpControls', () => ({ default: () => null }));
jest.unstable_mockModule('../components/events/EventManualPaymentsPanel', () => ({ default: () => null }));
jest.unstable_mockModule('../components/events/EventTaxDocumentsPanel', () => ({ default: () => null }));
jest.unstable_mockModule('../components/RefundManagementPanel', () => ({ RefundManagementPanel: () => null }));
// Native calendar rendering is exercised by the browser suite. Jest's CJS
// picker entry cannot resolve this workspace's nested @mui/system peer.
jest.unstable_mockModule('@mui/x-date-pickers/DateCalendar', () => ({
  DateCalendar: ({ onChange }: { onChange: (value: { toISODate: () => string }) => void }) => (
    <button type="button" onClick={() => onChange({ toISODate: () => '2099-05-10' })}>Elegir 2099-05-10</button>
  ),
}));
// TAX-FILTER-001: shared filter options and the profile-city default are not under test here.
jest.unstable_mockModule('../api/taxonomy', () => ({
  Taxonomy: {
    filterOptions: jest.fn(async () => ({ countries: [], regions: [], cities: [], genres: [] })),
    radioFacets: jest.fn(async () => ({})), musicReleaseFacets: jest.fn(async () => ({})), eventFacets: jest.fn(async () => ({})),
    myGenreSuggestions: jest.fn(async () => []), checkGenreSuggestion: jest.fn(), submitGenreSuggestion: jest.fn(),
  },
  appendTaxonomyParams: (params: URLSearchParams, selection?: Record<string, string[]>) => {
    Object.entries(selection ?? {}).forEach(([key, values]) => (values ?? []).forEach((value) => params.append(key, value)));
    return params;
  },
}));
jest.unstable_mockModule('../components/taxonomyFilters/useProfileCityDefault', () => ({ useProfileCityDefault: () => undefined }));
const { default: SocialEventsPage } = await import('./SocialEventsPage');

const future = (id: number, artist = artists[0]): SocialEventDTO => ({ eventId: String(id), eventTitle: `Evento ${id}`, eventStart: '2099-05-03T20:00:00Z', eventArtists: [artist] });
let client: QueryClient;
function Location() { return <output data-testid="location">{useLocation().search}</output>; }
function mount(path = '/social/eventos') {
  client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 5 * 60 * 1000 } } });
  return render(<MemoryRouter initialEntries={[path]}><QueryClientProvider client={client}><SocialEventsPage /><Location /></QueryClientProvider></MemoryRouter>);
}
beforeEach(() => {
  empty.mockClear();
  listRecentMoments.mockReset().mockResolvedValue([]);
  listEvents.mockReset().mockResolvedValue([]);
  listArtistOptions.mockReset().mockResolvedValue(artists);
  getArtistOption.mockReset().mockImplementation(async id => artists.find(artist => artist.artistId === id)!);
  listVenues.mockReset().mockRejectedValue(new Error('No global venue query expected'));
  getVenue.mockReset().mockImplementation(async venueId => ({ venueId, venueName: `Sala ${venueId}` }));
});
afterEach(() => { cleanup(); client?.clear(); });

it('links the summary and calendar to the event without reading or showing operational data', async () => {
  listEvents.mockResolvedValue([{
    ...future(17), eventOrganizerPartyId: '42', eventImageUrl: '/poster.jpg', eventVenueId: '8',
    eventBudgetCents: 5000, eventDescription: 'Descripción completa',
  }]);
  mount('/social/eventos?city=Quito');
  const card = await screen.findByRole('link', { name: 'Ver evento Evento 17' });
  expect(card.getAttribute('href')).toBe('/social/eventos/17');
  expect((await screen.findByRole('link', { name: 'Evento 17' })).getAttribute('href')).toBe('/social/eventos/17');
  expect(card.querySelector('img')?.getAttribute('src')).toBe('/poster.jpg');
  expect(card.querySelector('time')?.getAttribute('datetime')).toBe(future(17).eventStart);
  await waitFor(() => expect(card.textContent).toContain('Sala 8'));
  expect(screen.queryByText(/Descripción completa|Presupuesto general|Invitar|Órdenes del evento|Comprar con tarjeta/)).toBeNull();
  expect(empty).not.toHaveBeenCalled();
  expect(listRecentMoments).not.toHaveBeenCalled();
});

it('shows a still video preview linked to the exact moment for signed-in visitors', async () => {
  listRecentMoments.mockResolvedValue([{
    recentEventId: '240', recentEventTitle: 'Jueves de Jam', recentMomentId: '5',
    recentPublishedAt: new Date(Date.now() - 60_000).toISOString(), recentMomentCount: 3,
    recentPreviewKind: 'video', recentPreviewUrl: 'https://media.example.test/jam.mp4',
  }]);
  mount();
  fireEvent.click(screen.getByRole('button', { name: 'Actividad y solicitudes' }));
  const card = await screen.findByRole('link', { name: /Jueves de Jam/ });
  expect(card.getAttribute('href')).toBe('/social/eventos/240?moment=5');
  expect(card.querySelector('video')?.autoplay).toBe(false);
  expect(listRecentMoments).toHaveBeenCalledWith(true, expect.any(AbortSignal));
});

it('keeps the past-events control available on an empty upcoming page and removes the time restriction', async () => {
  listEvents.mockImplementation(async filters => filters.startAfter ? [] : [{ ...future(1), eventStart: '2020-01-01T12:00:00Z' }]);
  mount('/social/eventos?city=New+York&artists=7,8');
  await screen.findByText(/No hay eventos que coincidan/);
  fireEvent.click(screen.getByRole('checkbox', { name: 'Incluir eventos pasados' }));
  await screen.findByText('Evento pasado');
  expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'New York', artistIds: ['7', '8'], startAfter: undefined, limit: 21, offset: 0, signal: expect.any(AbortSignal) }));
  expect(screen.getByTestId('location').textContent).toContain('past=1');
});

it('debounces the city request and retains server matches even when the selected date was today', async () => {
  listEvents.mockImplementation(async filters => filters.city === 'New York' ? [future(2)] : []);
  mount();
  await screen.findByText(/No hay eventos que coincidan/);
  fireEvent.change(screen.getByRole('textbox', { name: 'Ciudad' }), { target: { value: 'N' } });
  fireEvent.change(screen.getByRole('textbox', { name: 'Ciudad' }), { target: { value: 'New York' } });
  await screen.findByText('1 evento en esta página');
  expect(screen.getAllByText('Evento 2').length).toBeGreaterThan(0);
  expect(listEvents.mock.calls.some(([filters]) => filters.city === 'N')).toBe(false);
  expect(screen.queryByText(/Sin eventos programados para esta fecha/)).toBeNull();
});

it('selects several artists through autocomplete and keeps the OR selection in the request and URL', async () => {
  mount('/social/eventos?city=Quito');
  const input = screen.getByRole('combobox', { name: 'Artistas' });
  fireEvent.change(input, { target: { value: 'Alpha' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Alpha · #7' }));
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'Quito', artistIds: ['7'] })));
  fireEvent.change(input, { target: { value: 'Beta' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Beta · #8' }));
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'Quito', artistIds: ['7', '8'] })));
  expect(new URLSearchParams(screen.getByTestId('location').textContent ?? '').get('artists')).toBe('7,8');
  fireEvent.click(screen.getByRole('button', { name: 'Limpiar filtros' }));
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: undefined, artistIds: [] })));
});

it('paginates without presenting a loaded-page count as the total and restores shared filters', async () => {
  const rows = Array.from({ length: 23 }, (_value, index) => future(index + 1));
  listEvents.mockImplementation(async filters => rows.slice(filters.offset, (filters.offset ?? 0) + (filters.limit ?? 21)));
  mount('/social/eventos?city=New+York&artists=7&past=1');
  await screen.findByText('20 eventos en esta página');
  fireEvent.click(screen.getByRole('button', { name: 'Siguiente' }));
  await screen.findByText('3 eventos en esta página');
  expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'New York', artistIds: ['7'], startAfter: undefined, offset: 20 }));
  expect(screen.getByTestId('location').textContent).toContain('page=2');
});

it('does not let an older city response replace a newer search and distinguishes errors from no matches', async () => {
  let resolveOld!: (events: SocialEventDTO[]) => void;
  listEvents.mockImplementation(filters => filters.city === 'Old' ? new Promise(resolve => { resolveOld = resolve; }) : Promise.resolve([future(3)]));
  mount('/social/eventos?city=Old');
  await waitFor(() => expect(resolveOld).toBeDefined());
  fireEvent.change(screen.getByRole('textbox', { name: 'Ciudad' }), { target: { value: 'New York' } });
  await screen.findByText('1 evento en esta página');
  await act(async () => resolveOld([future(99)]));
  expect(screen.queryByText('Evento 99')).toBeNull();
  listEvents.mockRejectedValue(new Error('Offline'));
  fireEvent.click(screen.getByRole('button', { name: 'Refrescar' }));
  await screen.findByRole('alert', { name: '' });
  await screen.findByText('No pudimos cargar los eventos. Intenta de nuevo.');
  expect(screen.queryByText(/No hay eventos que coincidan/)).toBeNull();
});

it('keeps an explicitly selected date without events instead of snapping back to the first event date', async () => {
  listEvents.mockResolvedValue([future(4)]);
  mount('/social/eventos');
  await screen.findByText('1 evento en esta página');
  await waitFor(() => expect(screen.queryByText(/Sin eventos programados para esta fecha/)).toBeNull());
  fireEvent.click(screen.getByRole('button', { name: 'Elegir 2099-05-10' }));
  await screen.findByText(/Sin eventos programados para esta fecha/);
  await act(async () => { await Promise.resolve(); });
  expect(screen.getByText(/Sin eventos programados para esta fecha/)).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Ver una fecha con eventos' }));
  await waitFor(() => expect(screen.queryByText(/Sin eventos programados para esta fecha/)).toBeNull());
});

it('resolves only referenced venues across a 250-venue catalog, cities and event pages', async () => {
  const venues = Array.from({ length: 250 }, (_, index) => ({
    venueId: String(index + 1), venueName: `Sala ${String(index + 1).padStart(3, '0')}`,
    venueCity: index < 225 ? 'Quito' : 'New York',
  }));
  // The old global query sees only the first 200 alphabetical venues.
  listVenues.mockResolvedValue(venues.slice(0, 200));
  getVenue.mockImplementation(async id => venues.find(venue => venue.venueId === id)!);
  const rows = Array.from({ length: 23 }, (_, index) => ({
    ...future(index + 1), eventVenueId: index < 20 ? '225' : '250',
  }));
  listEvents.mockImplementation(async filters => {
    const matching = filters.city === 'New York' ? rows.slice(20) : rows;
    return matching.slice(filters.offset, (filters.offset ?? 0) + (filters.limit ?? 21));
  });
  mount('/social/eventos?city=Quito&artists=7,8&past=1');
  // Both calendar and cards use the same resolved name. Shared venues are fetched once;
  // the lookahead row's venue is not fetched until that page is displayed.
  await waitFor(() => expect(screen.getAllByText('Sala 225')).toHaveLength(40));
  expect(screen.getByRole('link', { name: /Olímpico Atahualpa en Live Nation/ })).toBeTruthy();
  expect(getVenue.mock.calls.map(([id]) => id)).toEqual(['225']);
  expect(getVenue.mock.calls[0]?.[1]).toBeInstanceOf(AbortSignal);
  fireEvent.click(screen.getByRole('button', { name: 'Siguiente' }));
  await waitFor(() => expect(screen.getAllByText('Sala 250')).toHaveLength(6));
  expect(screen.queryByText('Sala 225')).toBeNull();
  expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'Quito', artistIds: ['7', '8'], startAfter: undefined, offset: 20 }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Ciudad' }), { target: { value: 'New York' } });
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ city: 'New York', artistIds: ['7', '8'], startAfter: undefined, offset: 0 })));
  await waitFor(() => expect(screen.getAllByText('Sala 250')).toHaveLength(6));
  expect(getVenue.mock.calls.map(([id]) => id)).toEqual(['225', '250']);
  expect(listVenues).not.toHaveBeenCalled();
  expect(screen.queryByText('Venue por definir')).toBeNull();
}, 15_000);

it('shows venue read failures separately and refreshes them without losing other venue names', async () => {
  listEvents.mockResolvedValue([{ ...future(1), eventVenueId: '225' }, { ...future(2), eventVenueId: '250' }]);
  getVenue.mockImplementation(async id => {
    if (id === '250') throw new Error('offline');
    return { venueId: id, venueName: 'Sala Quito' };
  });
  mount();
  await screen.findAllByText('Sala Quito');
  expect((await screen.findAllByText('No se pudo cargar la sede')).length).toBe(2);
  expect(screen.queryByText('Venue por definir')).toBeNull();
  getVenue.mockImplementation(async id => ({ venueId: id, venueName: id === '225' ? 'Sala Quito' : 'Sala New York' }));
  fireEvent.click(screen.getByRole('button', { name: 'Refrescar' }));
  await screen.findAllByText('Sala New York');
  expect(screen.getAllByText('Sala Quito')).toHaveLength(2);
  await waitFor(() => expect(screen.queryByText('No se pudo cargar la sede')).toBeNull());
  expect(listVenues).not.toHaveBeenCalled();
});

it('cancels a previous city venue read and never applies its late result to the current page', async () => {
  let finishOld!: (venue: SocialVenueDTO) => void;
  getVenue.mockImplementation((id) => id === '225'
    ? new Promise(resolve => { finishOld = resolve; })
    : Promise.resolve({ venueId: id, venueName: 'Sala New York' }));
  listEvents.mockImplementation(async filters => [{ ...future(1), eventVenueId: filters.city === 'Quito' ? '225' : '250' }]);
  mount('/social/eventos?city=Quito');
  await screen.findAllByText('Cargando sede…');
  await waitFor(() => expect(finishOld).toBeDefined());
  const oldSignal = getVenue.mock.calls[0]?.[1];
  fireEvent.change(screen.getByRole('textbox', { name: 'Ciudad' }), { target: { value: 'New York' } });
  await screen.findAllByText('Sala New York');
  expect(oldSignal?.aborted).toBe(true);
  await act(async () => finishOld({ venueId: '225', venueName: 'Sala Quito tardía' }));
  expect(screen.queryByText('Sala Quito tardía')).toBeNull();
  expect(screen.getAllByText('Sala New York')).toHaveLength(2);
});


it.each([{ initial: [] }, { initial: ['7'] }])('searches past the first fifty artists in the actual event filter with initial IDs $initial', async ({ initial }) => {
  const remote = { artistId: '51', artistName: 'Beyond initial fifty' };
  listArtistOptions.mockImplementation(async options => options?.name ? [remote]
    : Array.from({ length: 50 }, (_, index) => ({ artistId: String(index + 1), artistName: `Artist ${index + 1}` })));
  getArtistOption.mockImplementation(async id => id === '51' ? remote : { artistId: id, artistName: `Artist ${id}` });
  mount(`/social/eventos${initial.length ? '?artists=7' : ''}`);
  await screen.findByText(/No hay eventos que coincidan/);
  const input = screen.getByRole('combobox', { name: 'Artistas' });
  act(() => input.focus());
  fireEvent.change(input, { target: { value: 'Beyond' } });
  expect(input.value).toBe('Beyond');
  // Wait for the debounced request before scanning the full initial option list.
  await waitFor(() => expect(listArtistOptions).toHaveBeenLastCalledWith(expect.objectContaining({ name: 'Beyond', signal: expect.any(AbortSignal) })));
  await screen.findByRole('option', { name: 'Beyond initial fifty · #51' });
  expect(input.value).toBe('Beyond');
  fireEvent.click(screen.getByRole('option', { name: 'Beyond initial fifty · #51' }));
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ artistIds: [...initial, '51'] })));
  expect(new URLSearchParams(screen.getByTestId('location').textContent ?? '').get('artists')).toBe([...initial, '51'].join(','));
  fireEvent.click(screen.getByRole('button', { name: 'Limpiar filtros' }));
  await waitFor(() => expect(listEvents).toHaveBeenLastCalledWith(expect.objectContaining({ artistIds: [] })));
});
