import { jest } from '@jest/globals';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { StrictMode } from 'react';

const navigateMock = jest.fn();
const captureMock = jest.fn();
const listAttendees = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const getEvent = jest.fn<() => Promise<unknown>>();
const getPublicArtist = jest.fn<(id: number) => Promise<unknown>>();
jest.unstable_mockModule('../../api/fans', () => ({ Fans: { getPublicArtist } }));
const getMyRsvpMock = jest.fn<() => Promise<unknown>>();
const getRsvpSummaryMock = jest.fn<() => Promise<unknown>>();
const upsertMyRsvpMock = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const deleteMyRsvpMock = jest.fn<(...args: unknown[]) => Promise<unknown>>();
let sessionValue: Record<string, unknown> | null = null;

jest.unstable_mockModule('react-router-dom', () => ({
  useNavigate: () => navigateMock,
}));

jest.unstable_mockModule('../../session/SessionContext', () => ({
  useSession: () => ({ session: sessionValue }),
}));

jest.unstable_mockModule('../../analytics/useAnalytics', () => ({
  useAnalytics: () => ({ capture: captureMock }),
}));

jest.unstable_mockModule('../../api/eventAttendees', () => ({ listAttendees }));

jest.unstable_mockModule('../../api/socialEvents', () => ({
  SocialEventsAPI: {
    getEvent,
    getMyRsvp: getMyRsvpMock,
    getRsvpSummary: getRsvpSummaryMock,
    upsertMyRsvp: upsertMyRsvpMock,
    deleteMyRsvp: deleteMyRsvpMock,
  },
}));

const { default: EventRsvpControls } = await import('./EventRsvpControls');

function renderControls() {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  return render(
    <StrictMode>
      <QueryClientProvider client={client}>
        <EventRsvpControls
          eventId="42"
          title="Festival TDF"
          start="2030-03-02T20:00:00Z"
          timezone="UTC"
          venue="Teatro Sucre"
          locale="es-EC"
          eligible
          publicShareEligible
          initialSummary={{ rsvpAcceptedCount: 2, rsvpMaybeCount: 3 }}
          origin="public_event_detail"
        />
      </QueryClientProvider>
    </StrictMode>,
  );
}

describe('EventRsvpControls', () => {
  beforeEach(() => {
    jest.clearAllMocks();
    window.sessionStorage.clear();
    sessionValue = null;
    getEvent.mockResolvedValue({ eventId: '42', eventIsPublic: true, eventPublicListable: true, eventRsvpEligible: true,
      eventArtists: [{ artistId: '4' }, { artistPartyId: '7' }, { artistPartyId: '08' },
        { artistPartyId: '8' }, { artistPartyId: '8' }, { artistPartyId: '9' }, { artistPartyId: '10' }, { artistPartyId: '11' }] });
    getPublicArtist.mockImplementation(async (id) => {
      if (id === 9) throw new Error('unavailable');
      return { apArtistId: id === 8 ? 8 : 11, apDisplayName: 'Quito Sur' };
    });
    getMyRsvpMock.mockResolvedValue(null);
    getRsvpSummaryMock.mockResolvedValue({ rsvpAcceptedCount: 2, rsvpMaybeCount: 3 });
    upsertMyRsvpMock.mockResolvedValue({
      rsvpEventId: '42',
      rsvpStatus: 'accepted',
      rsvpShowOnProfile: true,
    });
    deleteMyRsvpMock.mockResolvedValue(undefined);
  });

  it('opens each status, shows profile pictures and pages through visible attendees', async () => {
    sessionValue = { partyId: '7' };
    listAttendees.mockImplementation(async (_event, status, after) => {
      if (status === 'maybe') return { items: [], nextCursor: null };
      return after ? { items: [{ id: '22', name: 'Luis', avatarUrl: null }], nextCursor: null }
        : { items: [{ id: '21', name: 'Ana', avatarUrl: '/ana.jpg' }], nextCursor: '21' };
    });
    renderControls();
    fireEvent.click(await screen.findByRole('button', { name: 'Personas que van (2)' }));
    expect(await screen.findByText('Ana')).toBeTruthy();
    expect(screen.getByRole('dialog').querySelector('img')?.getAttribute('src')).toBe('/ana.jpg');
    fireEvent.click(screen.getByRole('button', { name: 'Siguiente' }));
    expect(await screen.findByText('Luis')).toBeTruthy();
    expect(listAttendees).toHaveBeenCalledWith('42', 'accepted', '21');
    fireEvent.click(screen.getByRole('button', { name: 'Anterior' }));
    expect(await screen.findByText('Ana')).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Cerrar' }));
    fireEvent.click(screen.getByRole('button', { name: 'Personas interesadas (3)' }));
    expect(await screen.findByText('No hay confirmaciones visibles en esta página.')).toBeTruthy();
    expect(upsertMyRsvpMock).not.toHaveBeenCalled();
  });

  it('preserves an anonymous RSVP intent and opens signup with the public return route', () => {
    renderControls();

    fireEvent.click(screen.getByRole('button', { name: 'Voy' }));

    expect(navigateMock).toHaveBeenCalledWith('/login?signup=1&intent=events&redirect=%2Feventos%2F42');
    const stored = window.sessionStorage.getItem('tdf:event-rsvp-intent:v1') ?? '';
    expect(stored).toContain('"eventId":"42"');
    expect(stored).toContain('"status":"accepted"');
    expect(stored).not.toMatch(/partyId|email|token/);
  });

  it('sends a self-scoped upsert and confirms the authoritative selected state', async () => {
    sessionValue = { partyId: '7', preferences: { showEventRsvpsOnProfile: true } };
    renderControls();

    const interestedButton = await screen.findByRole('button', { name: 'Tal vez' });
    await waitFor(() => expect((interestedButton as HTMLButtonElement).disabled).toBe(false));
    fireEvent.click(interestedButton);

    await waitFor(() => expect(upsertMyRsvpMock).toHaveBeenCalledWith('42', {
      rsvpStatus: 'maybe',
      rsvpShowOnProfile: true,
    }));
    expect(upsertMyRsvpMock.mock.calls[0]?.[1]).not.toHaveProperty('rsvpPartyId');
    await waitFor(() => expect(screen.getByRole('region', { name: '¿Vas?' }).getAttribute('aria-busy')).toBe('false'));
  });

  it('offers only verified artist profiles after a positive response and hides them on withdrawal', async () => {
    sessionValue = { partyId: '7' };
    renderControls();
    const going = screen.getByRole('button', { name: 'Voy' });
    await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
    expect(getEvent).not.toHaveBeenCalled();
    fireEvent.click(going);
    expect((await screen.findByRole('link', { name: 'Quito Sur' })).getAttribute('href')).toBe('/a/8');
    expect(getPublicArtist.mock.calls).toEqual([[8], [9], [10]]);
    upsertMyRsvpMock.mockResolvedValueOnce({ rsvpEventId: '42', rsvpStatus: 'declined', rsvpShowOnProfile: false });
    fireEvent.click(screen.getByRole('button', { name: 'No voy' }));
    await waitFor(() => expect(screen.queryByRole('link', { name: 'Quito Sur' })).toBeNull());
  });

  it('offers an optional invitation only after a confirmed first positive RSVP', async () => {
    sessionValue = { partyId: '7' };
    renderControls();
    const going = screen.getByRole('button', { name: 'Voy' });
    await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
    fireEvent.click(going);
    expect(await screen.findByText('¿Quieres invitar a alguien?')).toBeTruthy();
    expect(captureMock.mock.calls.filter(([name]) => name === 'event_share_prompt_shown')).toHaveLength(1);
    fireEvent.click(screen.getByRole('checkbox'));
    await waitFor(() => expect(upsertMyRsvpMock).toHaveBeenCalledTimes(2));
    await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
    expect(captureMock.mock.calls.filter(([name]) => name === 'event_share_prompt_shown')).toHaveLength(1);
    fireEvent.click(going);
    await waitFor(() => expect(upsertMyRsvpMock).toHaveBeenCalledTimes(3));
    await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
    expect(captureMock.mock.calls.filter(([name]) => name === 'event_share_prompt_shown')).toHaveLength(1);
    fireEvent.click(screen.getByRole('button', { name: 'Quitar mi respuesta' }));
    await waitFor(() => expect(screen.queryByText('¿Quieres invitar a alguien?')).toBeNull());
  });

  it('does not treat privacy edits or repeated positive responses as shared conversions', async () => {
    sessionValue = { partyId: '7' };
    getMyRsvpMock.mockResolvedValue({ rsvpEventId: '42', rsvpStatus: 'accepted', rsvpShowOnProfile: true });
    window.history.replaceState({}, '', '/eventos/42?utm_campaign=event_rsvp&utm_source=tdf_web');
    try {
      renderControls();
      const going = screen.getByRole('button', { name: 'Voy' });
      await waitFor(() => expect(going.getAttribute('aria-pressed')).toBe('true'));
      fireEvent.click(screen.getByRole('checkbox'));
      await waitFor(() => expect(upsertMyRsvpMock).toHaveBeenCalledTimes(1));
      await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
      fireEvent.click(going);
      await waitFor(() => expect(upsertMyRsvpMock).toHaveBeenCalledTimes(2));
      await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
      expect(screen.queryByText('¿Quieres invitar a alguien?')).toBeNull();
      expect(captureMock.mock.calls.some(([name]) => name === 'event_shared_visit_to_rsvp' || name === 'event_share_prompt_shown')).toBe(false);
    } finally { window.history.replaceState({}, '', '/'); }
  });

  it('does not count a decline, but counts a later confirmed positive RSVP from a shared link', async () => {
    sessionValue = { partyId: '7' };
    upsertMyRsvpMock.mockResolvedValueOnce({ rsvpEventId: '42', rsvpStatus: 'declined', rsvpShowOnProfile: false });
    window.history.replaceState({}, '', '/eventos/42?utm_campaign=event_rsvp&utm_source=tdf_web');
    try {
      renderControls();
      const decline = screen.getByRole('button', { name: 'No voy' });
      await waitFor(() => expect((decline as HTMLButtonElement).disabled).toBe(false));
      fireEvent.click(decline);
      await waitFor(() => expect(decline.getAttribute('aria-pressed')).toBe('true'));
      await waitFor(() => expect((decline as HTMLButtonElement).disabled).toBe(false));
      expect(captureMock.mock.calls.some(([name]) => name === 'event_shared_visit_to_rsvp')).toBe(false);
      fireEvent.click(screen.getByRole('button', { name: 'Voy' }));
      expect(await screen.findByText('¿Quieres invitar a alguien?')).toBeTruthy();
      expect(captureMock.mock.calls.filter(([name]) => name === 'event_shared_visit_to_rsvp')).toHaveLength(1);
    } finally { window.history.replaceState({}, '', '/'); }
  });

  it('never emits an invitation or conversion after a failed RSVP write', async () => {
    sessionValue = { partyId: '7' };
    upsertMyRsvpMock.mockRejectedValueOnce(new Error('network failure'));
    renderControls();
    const going = screen.getByRole('button', { name: 'Voy' });
    await waitFor(() => expect((going as HTMLButtonElement).disabled).toBe(false));
    fireEvent.click(going);
    expect(await screen.findByText('No pudimos guardar tu respuesta. Inténtalo otra vez.')).toBeTruthy();
    expect(screen.queryByText('¿Quieres invitar a alguien?')).toBeNull();
    expect(captureMock.mock.calls.some(([name]) => name === 'event_share_prompt_shown' || name === 'event_shared_visit_to_rsvp')).toBe(false);
  });

  it('copies only the canonical public event URL', async () => {
    const writeText = jest.fn<() => Promise<void>>().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText } });
    renderControls();

    fireEvent.click(screen.getByRole('button', { name: 'Copiar enlace' }));

    await waitFor(() => expect(writeText).toHaveBeenCalledWith('http://localhost/eventos/42?utm_source=tdf_web&utm_medium=copy&utm_campaign=event_rsvp'));
  });

  it('offers a single share control where the device has a share sheet', async () => {
    const shareSheet = jest.fn<(data?: ShareData) => Promise<void>>().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'share', { configurable: true, value: shareSheet });
    try {
      renderControls();
      expect(screen.queryByRole('button', { name: 'Copiar enlace' })).toBeNull();
      expect(screen.queryByRole('link', { name: 'WhatsApp' })).toBeNull();
      fireEvent.click(screen.getByRole('button', { name: 'Compartir' }));
      await waitFor(() => expect(shareSheet).toHaveBeenCalledTimes(1));
      expect(shareSheet.mock.calls[0]?.[0]?.url).toBe('http://localhost/eventos/42?utm_source=tdf_web&utm_medium=share&utm_campaign=event_rsvp');
    } finally { Reflect.deleteProperty(navigator, 'share'); }
  });

  it('brings back copy and WhatsApp when the share sheet fails', async () => {
    Object.defineProperty(navigator, 'share', { configurable: true, value: jest.fn<() => Promise<void>>().mockRejectedValue(new Error('share unavailable')) });
    try {
      renderControls();
      fireEvent.click(screen.getByRole('button', { name: 'Compartir' }));
      await waitFor(() => expect(screen.queryByRole('button', { name: 'Copiar enlace' })).not.toBeNull());
      expect(screen.queryByRole('link', { name: 'WhatsApp' })).not.toBeNull();
    } finally { Reflect.deleteProperty(navigator, 'share'); }
  });

  it('offers copy and WhatsApp, not a share button, where there is no share sheet', () => {
    renderControls();
    expect(screen.queryByRole('button', { name: 'Compartir' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Copiar enlace' })).not.toBeNull();
    expect(screen.queryByRole('link', { name: 'WhatsApp' })).not.toBeNull();
  });

  it('shows the plain event link only after copying fails', async () => {
    const writeText = jest.fn<() => Promise<void>>().mockRejectedValue(new Error('blocked'));
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText } });
    renderControls();

    expect(screen.queryByLabelText('Enlace público del evento')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Copiar enlace' }));

    const link = await screen.findByLabelText('Enlace público del evento');
    expect((link as HTMLInputElement).value).toContain('/eventos/42');
  });
});
