import { jest } from '@jest/globals';
jest.unstable_mockModule('../features/interactions/InteractionPanel', () => ({ InteractionPanel: () => null }));
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { act } from 'react';
import { MemoryRouter, Route, Routes, useLocation } from 'react-router-dom';

import type { Directory } from '../api/directory';
import { expectNoSeriousAccessibilityViolations } from '../test/accessibility';

const profileMock = jest.fn<(slug: string) => Promise<Record<string, unknown>>>();
const venueUpcomingEventsMock = jest.fn<typeof Directory.venueUpcomingEvents>();
const profileReviewsMock = jest.fn(async () => ({ items: [], nextCursor: null }));
const reviewEligibilityMock = jest.fn(async () => []);
const directoryRsvpFeedMock = jest.fn(async () => ({ feedItems: [], feedNextCursor: null }));
// The public storefront decides whether the event sells through TDF. Unless a
// test says otherwise it rejects, which the page treats as "not sold here".
const storefrontMock = jest.fn<(eventId: number) => Promise<Record<string, unknown>>>();
const adminAccessMock = jest.fn(async (_eventId: string) => ({ eaaAccess: 'none' }));
// EVT-TOURNAMENT-001: most events have no tournament, so the default is none.
const tournamentMock = jest.fn<(eventId: number) => Promise<Record<string, unknown> | null>>(async () => null);
let sessionMock: {
  username: string;
  displayName: string;
  roles: string[];
  modules: string[];
  partyId: number;
} | null = null;

jest.unstable_mockModule('../api/directory', () => ({
  Directory: {
    profile: profileMock,
    event: profileMock,
    venue: profileMock,
    venueUpcomingEvents: venueUpcomingEventsMock,
    profileReviews: profileReviewsMock,
    reviewEligibility: reviewEligibilityMock,
    createReview: jest.fn(),
  },
}));

jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: {
    deleteMyRsvp: jest.fn(),
    listDirectoryProfileRsvpFeed: jest.fn(async () => ({
      feedItems: [],
      feedNextCursor: null,
    })),
    listRsvpFeed: jest.fn(async () => ({
      feedItems: [],
      feedNextCursor: null,
    })),
  },
}));

jest.unstable_mockModule('../session/SessionContext', () => ({
  getActiveSession: () => sessionMock,
  getStoredSessionToken: () => null,
  useSession: () => ({ session: sessionMock }),
}));

jest.unstable_mockModule('../hooks/useMetaTags', () => ({ useMetaTags: jest.fn() }));
const merchCapabilitiesMock = jest.fn<() => Promise<{ features: Record<string, boolean> }>>(async () => ({ features: {} }));
jest.unstable_mockModule('../api/merch', () => ({ Merch: { capabilities: merchCapabilitiesMock } }));
jest.unstable_mockModule('../api/eventAttendees', () => ({ listAttendees: jest.fn() }));
jest.unstable_mockModule('../api/eventTickets', () => ({ EventTickets: { getStorefront: storefrontMock } }));
jest.unstable_mockModule('../api/eventTournament', () => ({
  EventTournamentAPI: { getPublic: tournamentMock, signUp: jest.fn() },
  tournamentErrorCode: () => null,
  tournamentPublicQueryKey: (eventId: number) => ['event-tournament-public', eventId],
}));
// Keep the real feed component while isolating its explicit domain API boundary.
// Do not invent successful low-level transport methods merely to satisfy imports.
jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: { getEventAdminAccess: adminAccessMock, listDirectoryProfileRsvpFeed: directoryRsvpFeedMock },
}));
const { ApiError } = await import('../api/client');
// EVT-INCENTIVE-001 has its own suite; here the event has no campaign.
jest.unstable_mockModule('../components/events/EventIncentiveSection', () => ({ default: () => null }));
jest.unstable_mockModule('../api/client', () => ({ ApiError, API_BASE_URL: 'https://tdf-hq.example.test' }));

const { default: DirectoryPublicDetailPage } = await import('./DirectoryPublicDetailPage');
const { useMetaTags: metaTagsMock } = await import('../hooks/useMetaTags');
const { default: appI18n } = await import('../i18n');

const profile = {
  id: 'profile-17',
  slug: 'ana',
  name: 'Ana Sintética',
  bio: 'Perfil profesional sintético para pruebas.',
  canonicalUrl: '/directorio/ana',
  kind: 'person',
  portfolio: [],
  professions: [],
  instruments: [],
  genres: [],
  reputation: { reviewAverage: null, reviewCount: 0 },
};

function LocationProbe() {
  const location = useLocation();
  return <output aria-label="Destino protegido">{`${location.pathname}${location.search}`}</output>;
}

const testClients = new Set<QueryClient>();
afterEach(() => { for (const client of testClients) client.clear(); testClients.clear(); });

function renderPage(initialEntry: string, authenticationFallback?: string) {
  const queryClient = new QueryClient({
    defaultOptions: {
      queries: { retry: false },
      mutations: { retry: false },
    },
  });
  testClients.add(queryClient);
  const view = render(
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[initialEntry]}>
        <Routes>
          <Route path="/directorio/:slug" element={<DirectoryPublicDetailPage kind="profile" />} />
          <Route path="/eventos/:eventId" element={<DirectoryPublicDetailPage kind="event" authenticationFallback={authenticationFallback} />} />
          <Route path="/venues/:venueId" element={<DirectoryPublicDetailPage kind="venue" />} />
          <Route path="/social/eventos/:eventId" element={<LocationProbe />} />
          <Route path="/mis-clasificados" element={<LocationProbe />} />
          <Route path="/login" element={<LocationProbe />} />
        </Routes>
      </MemoryRouter>
    </QueryClientProvider>,
  );
  return { ...view, queryClient };
}

describe('DirectoryPublicDetailPage contact continuity', () => {
  beforeEach(async () => {
    await appI18n.changeLanguage('es');
    sessionMock = null;
    adminAccessMock.mockReset().mockResolvedValue({ eaaAccess: 'none' });
    profileMock.mockReset().mockResolvedValue(profile);
    venueUpcomingEventsMock.mockReset().mockResolvedValue([]);
    profileReviewsMock.mockReset().mockResolvedValue({ items: [], nextCursor: null });
    reviewEligibilityMock.mockReset().mockResolvedValue([]);
    directoryRsvpFeedMock.mockReset().mockResolvedValue({ feedItems: [], feedNextCursor: null });
    storefrontMock.mockReset().mockRejectedValue(new Error('storefront unavailable'));
  });

  afterEach(() => {
    cleanup();
    jest.restoreAllMocks();
  });

  it.each([true, false])('keeps the circuit registration destination when signed in = %s', async (signedIn) => {
    if (signedIn) sessionMock = { username: 'ana', displayName: 'Ana', roles: [], modules: [], partyId: 42 };
    profileMock.mockResolvedValue({ id: '238', title: 'Jueves de Jam', description: 'Suma tu espacio al Circuito de Jams.' });
    renderPage('/eventos/238');
    const link = await screen.findByRole('link', { name: 'Registrar una jam' });
    const target = '/social/eventos/nuevo?circuito=jams';
    expect(link.getAttribute('href')).toBe(signedIn ? target : '/login?redirect=' + encodeURIComponent(target));
    expect(screen.getByRole('link', { name: 'Ver todas las jams' }).getAttribute('href')).toBe('/jams');
  });

  it.each(['owner', 'admin'])('links an event %s to management even without ticket sales', async (access) => {
    adminAccessMock.mockResolvedValue({ eaaAccess: access });
    sessionMock = { username: 'ana', displayName: 'Ana', roles: [], modules: [], partyId: 42 };
    renderPage('/eventos/238');
    fireEvent.click(await screen.findByRole('link', { name: 'Gestionar evento' }));
    expect(adminAccessMock).toHaveBeenCalledWith('238');
    expect((await screen.findByLabelText('Destino protegido')).textContent).toBe('/social/eventos/238');
  });

  it.each([
    [true, '/tienda/marca-sintetica', true],
    [false, '/tienda/marca-sintetica', false],
    [true, 'https://elsewhere.example.test/tienda/x', false],
  ])('links a brand profile to its store only while the catalog is open (open=%s, url=%s)', async (open, storefrontUrl, shown) => {
    merchCapabilitiesMock.mockResolvedValue({ features: { storefronts: open, publicCatalog: open } });
    profileMock.mockResolvedValue({ ...profile, kind: 'brand', name: 'Marca sintética', storefrontUrl });
    renderPage('/directorio/marca-sintetica');
    expect(await screen.findByText('Marca sintética')).toBeTruthy();
    if (shown) {
      expect((await screen.findByRole('link', { name: 'Ver tienda' })).getAttribute('href')).toBe(storefrontUrl);
    } else {
      await waitFor(() => expect(merchCapabilitiesMock).toHaveBeenCalled());
      expect(screen.queryByRole('link', { name: 'Ver tienda' })).toBeNull();
    }
  });

  it('shows the studio profile with the previous API response', async () => {
    profileMock.mockResolvedValue({ ...profile, kind: 'studio', name: 'Estudio anterior' });
    renderPage('/directorio/tdf-records-estudio');
    expect(await screen.findByText('Estudio anterior')).toBeTruthy();
    expect(screen.queryByRole('region', { name: 'Feed' })).toBeNull();
  });

  it('routes a public moment discussion to the existing media page', async () => {
    const view = renderPage('/eventos/121?moment=987');
    expect((await screen.findByLabelText('Destino protegido')).textContent).toBe('/social/eventos/121?moment=987');
    expect(profileMock).toHaveBeenCalledWith('121');
    view.unmount();
    view.queryClient.clear();
  });

  it('sends a guest who opens an invitation link to account creation and back to the event', async () => {
    const view = renderPage('/eventos/211?signup=1');
    expect((await screen.findByLabelText('Destino protegido')).textContent).toBe('/login?signup=1&intent=events&redirect=%2Feventos%2F211');
    view.unmount();
    view.queryClient.clear();
  });

  it('shows the event to a signed-in visitor who opens an invitation link', async () => {
    sessionMock = { username: 'ana-fan', displayName: 'Ana Fan', roles: ['fan'], modules: [], partyId: 42 };
    const view = renderPage('/eventos/211?signup=1');
    expect(await screen.findByText(profile.name)).toBeTruthy();
    expect(screen.queryByRole('link', { name: 'Gestionar evento' })).toBeNull();
    expect(screen.queryByLabelText('Destino protegido')).toBeNull();
    view.unmount();
    view.queryClient.clear();
  });

  it('does not redirect an unavailable public event to its protected contents', async () => {
    profileMock.mockRejectedValue(new Error('unavailable'));
    const view = renderPage('/eventos/121?moment=987');
    expect(await screen.findByText('Este contenido no está publicado, vigente o disponible.')).toBeTruthy();
    expect(screen.queryByLabelText('Destino protegido')).toBeNull();
    view.unmount();
    view.queryClient.clear();
  });

  it('gives profile, review, and eligibility loading states distinct accessible names', async () => {
    sessionMock = {
      username: 'ana-fan',
      displayName: 'Ana Fan',
      roles: ['customer'],
      modules: [],
      partyId: 42,
    };
    let resolveProfile: ((value: Record<string, unknown>) => void) | undefined;
    profileMock.mockImplementation(() => new Promise((resolve) => {
      resolveProfile = resolve;
    }));
    profileReviewsMock.mockImplementation(() => new Promise(() => undefined));
    reviewEligibilityMock.mockImplementation(() => new Promise(() => undefined));
    const view = renderPage('/directorio/ana');

    expect(await screen.findByRole('progressbar', { name: 'Cargando perfil del directorio' })).toBeTruthy();
    await act(async () => {
      resolveProfile?.(profile);
    });
    expect(await screen.findByRole('progressbar', { name: 'Cargando reseñas' })).toBeTruthy();
    expect(screen.getByRole('progressbar', { name: 'Comprobando interacciones elegibles' })).toBeTruthy();
    view.queryClient.clear();
  });

  it('sends a guest through authentication with an exact profile-bound return path', async () => {
    const view = renderPage('/directorio/ana');

    const contact = await screen.findByRole('link', { name: 'Ingresar para contactar' });
    expect(contact.getAttribute('href')).toBe(
      '/login?redirect=%2Fdirectorio%2Fana%3Fresume%3Dcontact%26profileId%3Dprofile-17&intent=professional_tools',
    );
    expect(profileMock).toHaveBeenCalledWith('ana');
    expect(reviewEligibilityMock).not.toHaveBeenCalled();
    expect(directoryRsvpFeedMock).not.toHaveBeenCalled();
    await waitFor(() => expect(screen.queryByRole('progressbar')).toBeNull());
    await expectNoSeriousAccessibilityViolations(view.container);
    view.queryClient.clear();
  });

  it('offers an explicit protected composer transition only for the exact authenticated target', async () => {
    sessionMock = {
      username: 'ana-fan',
      displayName: 'Ana Fan',
      roles: ['customer'],
      modules: [],
      partyId: 42,
    };
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-17');

    expect(await screen.findByText('Continúa tu contacto con Ana Sintética')).toBeTruthy();
    expect(screen.getByText('Nada se enviará automáticamente.', { exact: false })).toBeTruthy();
    const continueLink = screen.getByRole('link', { name: 'Revisar y escribir mensaje' });
    expect(continueLink.getAttribute('href')).toBe(
      '/mis-clasificados?contact=profile-17&contextKind=profile',
    );

    fireEvent.click(continueLink);
    expect((await screen.findByRole('status', { name: 'Destino protegido' })).textContent).toBe(
      '/mis-clasificados?contact=profile-17&contextKind=profile',
    );
    view.queryClient.clear();
  });

  it('fails closed for a mismatched target and keeps contact explicit', async () => {
    sessionMock = {
      username: 'ana-fan',
      displayName: 'Ana Fan',
      roles: ['customer'],
      modules: [],
      partyId: 42,
    };
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-99');

    expect(await screen.findByText('¿Quieres contactar este perfil?')).toBeTruthy();
    expect(screen.queryByText('Continúa tu contacto con Ana Sintética')).toBeNull();
    expect(screen.getByRole('link', { name: 'Contactar desde uno de mis perfiles' }).getAttribute('href')).toBe(
      '/mis-clasificados?contact=profile-17&contextKind=profile',
    );
    expect(await screen.findByText('Todavía no hay actividad de RSVP visible.')).toBeTruthy();
    expect(directoryRsvpFeedMock).toHaveBeenCalledWith('ana', undefined, 20);
    view.queryClient.clear();
  });

  it('does not resume contact or read account activity for a guest with forged resume parameters', async () => {
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-17');

    expect(await screen.findByRole('link', { name: 'Ingresar para contactar' })).toBeTruthy();
    expect(screen.queryByText('Continúa tu contacto con Ana Sintética')).toBeNull();
    expect(screen.queryByRole('link', { name: 'Revisar y escribir mensaje' })).toBeNull();
    expect(directoryRsvpFeedMock).not.toHaveBeenCalled();
    expect(reviewEligibilityMock).not.toHaveBeenCalled();
    view.queryClient.clear();
  });

  it('stays in Spanish, the app default, for a browser set to English', async () => {
    jest.spyOn(navigator, 'language', 'get').mockReturnValue('en-US');
    sessionMock = { username: 'ana-fan', displayName: 'Ana Fan', roles: ['customer'], modules: [], partyId: 42 };
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-17');

    expect(await screen.findByText('Continúa tu contacto con Ana Sintética')).toBeTruthy();
    expect(screen.queryByText('Continue your contact with Ana Sintética')).toBeNull();
    view.queryClient.clear();
  });

  it('offers the same explicit target-bound continuation in English', async () => {
    await act(async () => { await appI18n.changeLanguage('en'); });
    sessionMock = { username: 'ana-fan', displayName: 'Ana Fan', roles: ['customer'], modules: [], partyId: 42 };
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-17');

    expect(await screen.findByText('Continue your contact with Ana Sintética')).toBeTruthy();
    expect(screen.getByRole('link', { name: 'Review and write a message' }).getAttribute('href')).toBe(
      '/mis-clasificados?contact=profile-17&contextKind=profile',
    );
    expect(screen.getByRole('link', { name: 'Not now' }).getAttribute('href')).toBe('/directorio/ana');
    expect(screen.getByText('Nothing will be sent automatically.', { exact: false })).toBeTruthy();
    view.queryClient.clear();
  });

  it('cancels the resumed action by removing its query state', async () => {
    sessionMock = {
      username: 'ana-fan',
      displayName: 'Ana Fan',
      roles: ['customer'],
      modules: [],
      partyId: 42,
    };
    const view = renderPage('/directorio/ana?resume=contact&profileId=profile-17');

    const cancel = await screen.findByRole('link', { name: 'Ahora no' });
    fireEvent.click(cancel);

    await waitFor(() => {
      expect(screen.queryByText('Continúa tu contacto con Ana Sintética')).toBeNull();
      expect(screen.getByText('¿Quieres contactar este perfil?')).toBeTruthy();
    });
    expect(cancel.getAttribute('href')).toBe('/directorio/ana');
    view.queryClient.clear();
  });

  it('shows the kind placeholder on the detail page when the profile has no media', async () => {
    const view = renderPage('/directorio/ana');
    const image = await screen.findByRole('img', { name: 'Imagen de referencia de Ana Sintética' });
    expect(image.getAttribute('data-preview-source')).toBe('placeholder');
    expect(image.getAttribute('src')).toContain('/artist-fallback.svg');
    view.unmount();
    view.queryClient.clear();
  });

  it('shows the canonical preview image on the profile detail page', async () => {
    profileMock.mockResolvedValue({ ...profile, previewImageUrl: 'https://cdn.example.test/ana.jpg' });
    const view = renderPage('/directorio/ana');
    const image = await screen.findByRole('img', { name: 'Foto de Ana Sintética' });
    expect(image.getAttribute('data-preview-source')).toBe('media');
    expect(image.getAttribute('src')).toBe('https://cdn.example.test/ana.jpg');
    view.unmount();
    view.queryClient.clear();
  });

  it('shows the TDF verified badge with the day of the identity check', async () => {
    profileMock.mockResolvedValue({ ...profile, verification: [{ type: 'identity', status: 'verified', verifiedAt: '2026-12-03T15:00:00Z' }] });
    const view = renderPage('/directorio/ana');
    expect(await screen.findByText('Verificado por TDF')).toBeTruthy();
    expect(screen.getByText('TDF comprobó la identidad del titular de este perfil el 3 de diciembre de 2026.')).toBeTruthy();
    view.unmount();
    view.queryClient.clear();
  });

  it('shows the TDF verified badge in English when the visitor chose English', async () => {
    await act(async () => { await appI18n.changeLanguage('en'); });
    profileMock.mockResolvedValue({ ...profile, verification: [{ type: 'identity', status: 'verified', verifiedAt: '2026-12-03T15:00:00Z' }] });
    const view = renderPage('/directorio/ana');
    expect(await screen.findByText('Verified by TDF')).toBeTruthy();
    expect(screen.getByText('TDF checked the identity of the holder of this profile on December 3, 2026.')).toBeTruthy();
    view.unmount();
    view.queryClient.clear();
  });

  it('keeps the TDF verified badge off a profile whose identity check is still under review', async () => {
    profileMock.mockResolvedValue({ ...profile, verification: [{ type: 'identity', status: 'under_review', verifiedAt: null }] });
    const view = renderPage('/directorio/ana');
    await screen.findByRole('img', { name: 'Imagen de referencia de Ana Sintética' });
    expect(screen.queryByText('Verificado por TDF')).toBeNull();
    expect(screen.queryByText(/comprobó la identidad/)).toBeNull();
    view.unmount();
    view.queryClient.clear();
  });

  it('does not present another verification type as the TDF identity badge', async () => {
    profileMock.mockResolvedValue({ ...profile, verification: [{ type: 'ownership', status: 'verified', verifiedAt: '2026-12-03T15:00:00Z' }] });
    const view = renderPage('/directorio/ana');
    await screen.findByRole('img', { name: 'Imagen de referencia de Ana Sintética' });
    expect(screen.queryByText('Verificado por TDF')).toBeNull();
    view.unmount();
    view.queryClient.clear();
  });

  it.each(['22', '83'])('lists the public schedule for venue %s and links to each event', async (venueId) => {
    profileMock.mockResolvedValue({ name: 'Sala de conciertos', id: Number(venueId) });
    venueUpcomingEventsMock.mockResolvedValue([
      { id: '301', title: 'Concierto de cuerdas', startTime: '2030-06-02T02:00:00Z', timezone: 'Europe/Madrid' },
      { id: '302', title: 'Jam de verano', startTime: '2030-06-03T19:00:00Z' },
    ]);
    renderPage(`/venues/${venueId}`);
    const agenda = within(await screen.findByRole('region', { name: 'Próximos eventos' }));
    const first = await agenda.findByRole('link', { name: /Concierto de cuerdas/ });
    expect(venueUpcomingEventsMock).toHaveBeenCalledWith(venueId, expect.anything());
    expect(first.querySelector('time')?.textContent).toMatch(/2 de junio.*04:00/);
    expect(agenda.getAllByRole('link').map(link => link.getAttribute('href'))).toEqual(['/eventos/301', '/eventos/302']);
  });

  it('keeps venue details available when the agenda fails and retries the same venue', async () => {
    profileMock.mockResolvedValue({ name: 'Casa de la música' });
    venueUpcomingEventsMock.mockRejectedValueOnce(new Error('offline'));
    renderPage('/venues/41');
    fireEvent.click(await screen.findByRole('button', { name: 'Reintentar' }));
    expect(await screen.findByText('Por ahora no hay eventos públicos programados.')).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Casa de la música' })).toBeTruthy();
    expect(venueUpcomingEventsMock.mock.calls.map(([id]) => id)).toEqual(['41', '41']);
  });

  it('shows the venue image from the public venue projection', async () => {
    profileMock.mockResolvedValue({
      id: 22,
      name: 'Venue Sintético',
      capacity: 120,
      location: { city: 'Quito', countryCode: 'EC', precision: 'city' },
      imageUrl: 'https://cdn.example.test/venue.jpg',
      canonicalUrl: '/venues/22',
    });
    const view = renderPage('/venues/22');
    const image = await screen.findByRole('img', { name: 'Foto de Venue Sintético' });
    expect(image.getAttribute('src')).toBe('https://cdn.example.test/venue.jpg');
    view.unmount();
    view.queryClient.clear();
  });
});


describe('canonical public event authentication fallback', () => {
  const event = { id: 141, title: 'Synthetic completed event', startTime: '2026-10-24T19:00:00Z', endTime: '2026-10-25T02:00:00Z', timezone: 'America/Guayaquil', isPublic: true, workflowStateCode: 'completed', publicShareEligible: true, rsvpEligible: false };
  beforeEach(async () => {
    sessionMock = null;
    profileMock.mockReset();
    storefrontMock.mockReset().mockRejectedValue(new Error('storefront unavailable'));
    await appI18n.changeLanguage('es');
  });
  afterEach(() => { cleanup(); jest.restoreAllMocks(); });

  it.each([
    ['Dirección del evento: Calle de Prueba 12, Quito\n\nJam de barrio', 'Calle de Prueba 12, Quito'],
    ['Jam de barrio', 'Quito, EC'],
  ])('renders the organizer-provided location or city for %s', async (description, expected) => {
    profileMock.mockResolvedValueOnce({ ...event, description, location: { city: 'Quito', countryCode: 'EC' } });
    renderPage('/eventos/141', '/login?redirect=event');
    expect(await screen.findByText(expected)).toBeTruthy();
    expect(screen.queryByText(/ubicación pública es aproximada/i)).toBeNull();
  });

  it('shows the pairs tournament of an event that has one, and none on a cancelled event', async () => {
    const tournament = {
      eventId: 141, title: 'Torneo de 40', status: 'registration', registrationOpen: true, closedReason: null,
      registrationDeadline: '2026-12-02T04:59:59Z', feeMinor: 2000, currency: 'USD', maxPairs: null, pairsRegistered: 0,
      placesLeft: null, chicasToWin: 2, rulesText: null, prizeText: null, thirdPlace: false, rounds: 0, matches: [], podium: null,
    };
    tournamentMock.mockResolvedValue(tournament);
    profileMock.mockResolvedValueOnce({ ...event, workflowStateCode: 'published' });
    const view = renderPage('/eventos/141');
    expect((await screen.findByRole('region', { name: 'Torneo de 40' })).textContent).toContain('USD 20,00 por pareja');
    expect(tournamentMock).toHaveBeenCalledWith(141);
    expect(screen.queryByRole('link', { name: 'Administrar torneo' })).toBeNull();
    view.unmount();
    tournamentMock.mockClear();
    profileMock.mockResolvedValueOnce({ ...event, workflowStateCode: 'cancelled' });
    renderPage('/eventos/141');
    expect(await screen.findByText(event.title)).toBeTruthy();
    expect(tournamentMock).not.toHaveBeenCalled();
    expect(screen.queryByRole('region', { name: 'Torneo de 40' })).toBeNull();
    tournamentMock.mockReset().mockResolvedValue(null);
  });

  it.each([401, 403, 404])('retains the original protected target when public metadata is unavailable (%s)', async status => {
    profileMock.mockRejectedValueOnce(new ApiError('Unavailable', status));
    const login = '/login?redirect=%2Fsocial%2Feventos%2F141%3Futm_source%3Dinvitation%23momentos';
    renderPage('/eventos/141', login);
    expect((await screen.findByLabelText('Destino protegido')).textContent).toBe(login);
    expect(screen.queryByText(event.title)).toBeNull();
  });

  it('offers retry after transient failure instead of classifying it as a private event', async () => {
    profileMock.mockRejectedValueOnce(new ApiError('Temporary unavailable', 503)).mockResolvedValueOnce(event);
    renderPage('/eventos/141', '/login?redirect=%2Fsocial%2Feventos%2F141');
    const retry = await screen.findByRole('button', { name: 'Reintentar' });
    expect(screen.queryByLabelText('Destino protegido')).toBeNull();
    fireEvent.click(retry);
    expect(await screen.findByText(event.title)).toBeTruthy();
    expect(profileMock).toHaveBeenCalledTimes(2);
  });

  it('preserves invitation attribution when the guest explicitly chooses to publish', async () => {
    profileMock.mockResolvedValueOnce(event);
    renderPage('/eventos/141?utm_source=invitation&memoryInvite=synthetic', '/login?redirect=event');
    const link = await screen.findByRole('link', { name: 'Compartir mis momentos' });
    expect(link.getAttribute('href')).toBe('/social/eventos/141?utm_source=invitation&memoryInvite=synthetic&compose=1#momentos');
  });

  it.each([
    ['completed', '2026-11-24T05:00:00Z', null, false],
    ['published', '2026-11-24T05:00:00Z', null, false],
    ['published', '2026-11-24T05:00:00Z', '2026-11-25T01:00:00Z', false],
    ['published', '2026-11-24T05:00:00Z', '2026-11-26T01:00:00Z', true],
    ['published', '2026-11-26T05:00:00Z', null, true],
  ] as const)('gates the external CTA and retains Momentos for %s, %s to %s', async (workflowStateCode, startTime, endTime, canBuy) => {
    jest.spyOn(Date, 'now').mockReturnValue(Date.parse('2026-11-25T18:00:00Z'));
    profileMock.mockResolvedValueOnce({ ...event, id: 261, title: 'The Strokes en Quito',
      description: 'Fuente: https://www.livenation.lat/event/the-strokes-reality-awaits-quito-tickets-edp1687929',
      workflowStateCode, startTime, endTime });
    renderPage('/eventos/261');
    const moments = await screen.findByRole('link', { name: 'Compartir mis momentos' });
    expect(moments.getAttribute('href')).toBe('/social/eventos/261?compose=1#momentos');
    expect(Boolean(screen.queryByRole('link', { name: 'Comprar entradas en Live Nation' }))).toBe(canBuy);
  });

  it('sends buyers to the external vendor when TDF has no storefront for the event', async () => {
    profileMock.mockResolvedValueOnce({
      ...event,
      id: 211, workflowStateCode: 'published', startTime: '2099-08-20T22:00:00Z', endTime: null,
      description: 'Verde 70 en Miami.\nEntradas y detalles: https://www.eventbrite.com/e/verde-70-en-miami-tickets-2001152275325',
    });
    storefrontMock.mockResolvedValueOnce({ eventId: 211, checkoutAvailable: false, tiers: [], policy: null,
      unavailableReason: 'This event has no approved active ticket price and fee policy' });
    renderPage('/eventos/211');
    const buy = await screen.findByRole('link', { name: /Comprar entradas en Eventbrite/ });
    expect(buy.getAttribute('href')).toBe('https://www.eventbrite.com/e/verde-70-en-miami-tickets-2001152275325');
    expect(buy.getAttribute('target')).toBe('_blank');
    expect(screen.queryByRole('link', { name: 'Ver entradas' })).toBeNull();
    expect(screen.getByText('Las entradas de este evento se venden en Eventbrite.')).toBeTruthy();
  });

  it('offers the TDF checkout only when the storefront is open', async () => {
    profileMock.mockResolvedValueOnce(event);
    storefrontMock.mockResolvedValueOnce({ eventId: 141, checkoutAvailable: true, tiers: [{ tierId: 1 }], policy: {}, unavailableReason: null });
    renderPage('/eventos/141');
    const link = await screen.findByRole('link', { name: 'Ver entradas' });
    expect(link.getAttribute('href')).toBe('/eventos/141/entradas');
  });

  it('states the lowest in-stock price beside the buy button and drops the profile contact panel on events', async () => {
    profileMock.mockResolvedValueOnce(event);
    storefrontMock.mockResolvedValueOnce({ eventId: 141, checkoutAvailable: true, policy: {}, unavailableReason: null, tiers: [
      { tierId: 1, unitPriceMinor: 1000, currency: 'USD', remaining: 0 },
      { tierId: 2, unitPriceMinor: 3500, currency: 'USD', remaining: 4 },
      { tierId: 3, unitPriceMinor: 2000, currency: 'USD', remaining: 9 },
    ] });
    renderPage('/eventos/141');
    await screen.findByRole('link', { name: 'Ver entradas' });
    expect(screen.getByText(/^(Desde|From) .*20[,.]00/)).toBeTruthy();
    expect(screen.queryByText('¿Quieres contactar este perfil?')).toBeNull();
    expect(screen.queryByRole('link', { name: 'Ingresar para contactar' })).toBeNull();
  });

  it('explains a closed storefront in Spanish instead of exposing the raw server reason', async () => {
    profileMock.mockResolvedValueOnce(event);
    storefrontMock.mockResolvedValueOnce({ eventId: 141, checkoutAvailable: false, tiers: [], policy: null, unavailableReason: 'Ticket inventory is currently exhausted' });
    renderPage('/eventos/141');
    expect(await screen.findByText('Las entradas están agotadas.')).toBeTruthy();
    expect(screen.queryByRole('link', { name: 'Ver entradas' })).toBeNull();
    expect(screen.queryByText('Ticket inventory is currently exhausted')).toBeNull();
  });
});

describe('public detail dead ends and previews', () => {
  const lastMetaTags = () => (metaTagsMock as unknown as jest.Mock<(tags: Record<string, unknown>) => void>).mock.calls.at(-1)?.[0];
  beforeEach(async () => {
    sessionMock = null;
    profileMock.mockReset();
    venueUpcomingEventsMock.mockReset().mockResolvedValue([]);
    storefrontMock.mockReset().mockRejectedValue(new Error('storefront unavailable'));
    await appI18n.changeLanguage('es');
  });
  afterEach(() => { cleanup(); jest.restoreAllMocks(); });

  it('tells a visitor with a wrong event link what happened and where the events are', async () => {
    profileMock.mockRejectedValue(new ApiError('Not found', 404));
    renderPage('/eventos/999999');
    expect(await screen.findByRole('heading', { level: 1, name: 'No encontramos este evento' })).toBeTruthy();
    expect(screen.getByRole('link', { name: 'Ver eventos' }).getAttribute('href')).toBe('/social/eventos');
    expect(lastMetaTags()).toMatchObject({ title: 'Evento no encontrado', robots: 'noindex,follow' });
  });

  it('leaves the agenda out when the server has none for the venue, instead of a retry error', async () => {
    profileMock.mockResolvedValue({ name: 'Casa de la música' });
    venueUpcomingEventsMock.mockRejectedValue(new ApiError('Not found', 404));
    renderPage('/venues/7');
    expect(await screen.findByRole('heading', { level: 1, name: 'Casa de la música' })).toBeTruthy();
    await waitFor(() => expect(venueUpcomingEventsMock).toHaveBeenCalledTimes(1));
    await waitFor(() => expect(screen.queryByRole('region', { name: 'Próximos eventos' })).toBeNull());
    expect(screen.queryByText(/No pudimos actualizar la agenda/)).toBeNull();
    expect(screen.queryByRole('button', { name: 'Reintentar' })).toBeNull();
  });

  it('leads the share description with the date and place, and shows site names for pasted addresses', async () => {
    profileMock.mockResolvedValue({
      id: 141, title: 'Jueves de Jam', startTime: '2030-06-06T01:00:00Z', timezone: 'America/Guayaquil',
      venue: { id: 7, name: 'TDF Estudios' },
      description: 'Dirección del evento: Calle de Prueba 12, Quito\n\nJam abierta. Más información: https://www.passline.example/eventos/jam?utm_source=x',
    });
    renderPage('/eventos/141');
    const link = await screen.findByRole('link', { name: 'passline.example' });
    expect(link.getAttribute('href')).toBe('https://www.passline.example/eventos/jam?utm_source=x');
    expect(link.getAttribute('rel')).toBe('noopener noreferrer nofollow');
    const tags = lastMetaTags();
    const description = typeof tags?.['description'] === 'string' ? tags['description'] : '';
    expect(description).toMatch(/^miércoles, 5 de junio de 2030.* · TDF Estudios\. Jam abierta\./);
    expect(description).not.toContain('Dirección del evento');
  });
});
