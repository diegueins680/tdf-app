import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';
import type { WorkflowState } from '../../api/catalogs';
import type { SocialEventDTO } from '../../api/socialEvents';

const readEvent = jest.fn<() => Promise<SocialEventDTO>>();
const updateEvent = jest.fn<(eventId: string, payload: SocialEventDTO) => Promise<SocialEventDTO>>();
const readStates = jest.fn<() => Promise<{ states: WorkflowState[] }>>();
jest.unstable_mockModule('../../api/socialEvents', () => ({ SocialEventsAPI: { getEvent: readEvent, updateEvent } }));
jest.unstable_mockModule('../../api/catalogs', () => ({ Catalogs: { getPublicWorkflowStates: readStates } }));
const { default: EventPublishControl, resolvePublishTarget } = await import('./EventPublishControl');
const { advanceAuthSessionEpoch } = await import('../../auth/authEvents');

// Capabilities and transition targets are space-separated here: these are
// fixtures of the server's lifecycle catalog, not lists the web app owns.
const words = (value: string) => value.split(' ').filter(Boolean);
const state = (id: string, code: string, capabilities: string, to: string): WorkflowState => ({
  id, code, capabilities: words(capabilities), workflowId: 'w', workflowCode: 'social-event-lifecycle', name: code, nameEs: code, nameEn: code,
  sortOrder: Number(id), terminal: false, active: true, initialContexts: [], version: 1,
  transitions: words(to).map((toStateId) => ({ toStateId, directExecutionAllowed: true, requiresReview: false, requiresDistinctApprover: false, version: 1 })),
});
const states = [
  state('1', 'planning', '', '3 2 9'),
  state('2', 'announced', 'public-listable rsvp', '3'),
  state('3', 'on-sale', 'public-listable rsvp ticket-purchase', ''),
  state('9', 'cancelled', '', ''),
];
const draft: SocialEventDTO = {
  eventId: '222', eventTitle: 'Noche de prueba', eventStart: '2027-03-21T01:00:00Z', eventEnd: '2027-03-21T03:00:00Z',
  eventTimezone: 'America/Guayaquil', eventTypeId: 't', eventWorkflowStateId: '1', eventIsPublic: false, eventPublicListable: false,
  eventArtists: [{ artistId: '51', artistName: 'Liquid Paper Girl' }],
};

function setup(event: SocialEventDTO = draft) {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  return render(<QueryClientProvider client={client}><MemoryRouter><EventPublishControl event={event} /></MemoryRouter></QueryClientProvider>);
}
beforeEach(() => {
  readStates.mockReset().mockResolvedValue({ states });
  readEvent.mockReset().mockResolvedValue(draft);
  updateEvent.mockReset().mockResolvedValue({ ...draft, eventIsPublic: true, eventPublicListable: true });
});
afterEach(cleanup);

describe('resolvePublishTarget', () => {
  it('moves a draft to the earliest public state the organizer may enter directly', () => {
    expect(resolvePublishTarget(draft, states)).toEqual({ workflowStateId: '2' });
  });
  it('only turns visibility on when the state is already public', () => {
    expect(resolvePublishTarget({ eventWorkflowStateId: '2' }, states)).toEqual({});
  });
  it('offers nothing from a state with no direct public transition', () => {
    expect(resolvePublishTarget({ eventWorkflowStateId: '9' }, states)).toBeNull();
    expect(resolvePublishTarget({ eventWorkflowStateId: 'unknown' }, states)).toBeNull();
    const reviewed = [state('1', 'planning', '', '2'), state('2', 'announced', 'public-listable', '')];
    reviewed[0]!.transitions[0]!.requiresReview = true;
    expect(resolvePublishTarget(draft, reviewed)).toBeNull();
  });
});

describe('resolvePublishTarget effective windows', () => {
  const now = Date.parse('2027-01-10T12:00:00Z');
  const withWindows = (windows: Record<string, { effectiveFrom?: string; effectiveUntil?: string }>) => states.map((item) => item.id !== '1' ? item : {
    ...item, transitions: item.transitions.map((transition) => ({ ...transition, ...windows[transition.toStateId] })),
  });
  it('skips a public transition that has not started or has already ended', () => {
    expect(resolvePublishTarget(draft, withWindows({ 2: { effectiveFrom: '2027-02-01T00:00:00Z' } }), now)).toEqual({ workflowStateId: '3' });
    expect(resolvePublishTarget(draft, withWindows({ 2: { effectiveUntil: '2027-01-10T12:00:00Z' } }), now)).toEqual({ workflowStateId: '3' });
    expect(resolvePublishTarget(draft, withWindows({
      2: { effectiveFrom: '2027-02-01T00:00:00Z' }, 3: { effectiveUntil: '2027-01-01T00:00:00Z' },
    }), now)).toBeNull();
  });
  it('keeps a transition whose window contains the present', () => {
    expect(resolvePublishTarget(draft, withWindows({
      2: { effectiveFrom: '2027-01-10T12:00:00Z', effectiveUntil: '2027-01-11T00:00:00Z' },
    }), now)).toEqual({ workflowStateId: '2' });
  });
});

describe('EventPublishControl', () => {
  it('does not publish under another account when the session changes during the read', async () => {
    let finishRead: ((event: SocialEventDTO) => void) | undefined;
    readEvent.mockImplementation(() => new Promise((resolve) => { finishRead = resolve; }));
    setup();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    fireEvent.click(screen.getByRole('button', { name: 'Publicar ahora' }));
    await waitFor(() => expect(finishRead).toBeDefined());
    advanceAuthSessionEpoch();
    finishRead?.(draft);
    expect(await screen.findByText(/Tu sesión cambió/)).toBeTruthy();
    expect(updateEvent).not.toHaveBeenCalled();
  });

  it('publishes only after an explicit confirmation, from the latest saved fields', async () => {
    readEvent.mockResolvedValue({ ...draft, eventTitle: 'Título corregido por otra persona' });
    setup();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    expect(updateEvent).not.toHaveBeenCalled();
    expect(screen.getByText(/Cualquier persona podrá ver el nombre/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Publicar ahora' }));
    await waitFor(() => expect(updateEvent).toHaveBeenCalledTimes(1));
    expect(updateEvent).toHaveBeenCalledWith('222', {
      eventTitle: 'Título corregido por otra persona',
      eventStart: draft.eventStart,
      eventEnd: draft.eventEnd,
      eventDescription: undefined,
      eventTimezone: 'America/Guayaquil',
      eventVenueId: undefined,
      eventPriceCents: undefined,
      eventCapacity: undefined,
      eventTypeId: 't',
      eventArtists: [{ artistId: '51', artistName: '' }],
      eventIsPublic: true,
      eventWorkflowStateId: '2',
    });
  });

  it('lets the organizer back out without writing anything', async () => {
    setup();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    fireEvent.click(screen.getByRole('button', { name: 'Cancelar' }));
    expect(await screen.findByRole('button', { name: 'Publicar evento' })).toBeTruthy();
    expect(readEvent).not.toHaveBeenCalled();
    expect(updateEvent).not.toHaveBeenCalled();
  });

  it('keeps the confirmation open and says why when publishing fails', async () => {
    updateEvent.mockRejectedValue(new Error('Event workflow changed; reload before updating'));
    setup();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    fireEvent.click(screen.getByRole('button', { name: 'Publicar ahora' }));
    expect(await screen.findByText('Event workflow changed; reload before updating')).toBeTruthy();
    expect(screen.getByRole('button', { name: 'Publicar ahora' })).toBeTruthy();
  });

  it('refuses to publish when the event left the publishable state meanwhile', async () => {
    readEvent.mockResolvedValue({ ...draft, eventWorkflowStateId: '9' });
    setup();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    fireEvent.click(screen.getByRole('button', { name: 'Publicar ahora' }));
    expect(await screen.findByText(/El estado del evento cambió/)).toBeTruthy();
    expect(updateEvent).not.toHaveBeenCalled();
  });

  it('links to the public page once published and offers nothing for a cancelled event', async () => {
    const view = setup({ ...draft, eventWorkflowStateId: '2', eventIsPublic: true, eventPublicListable: true });
    expect(screen.getByRole('link', { name: 'Ver página pública' }).getAttribute('href')).toBe('/eventos/222');
    expect(readStates).not.toHaveBeenCalled();
    view.unmount();

    setup({ ...draft, eventWorkflowStateId: '9' });
    await waitFor(() => expect(readStates).toHaveBeenCalled());
    expect(screen.queryByRole('button', { name: 'Publicar evento' })).toBeNull();
  });
});

// EVT-SERIES-001: the other dates of a series are published with the event.
describe('EventPublishControl with other dates', () => {
  it('publishes every date and offers to retry a date that failed', async () => {
    updateEvent.mockImplementation(async (eventId) => {
      if (eventId === '224' && updateEvent.mock.calls.length <= 3) throw new Error('Sin conexión');
      return { ...draft, eventId, eventIsPublic: true, eventPublicListable: true };
    });
    const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
    render(
      <QueryClientProvider client={client}>
        <MemoryRouter><EventPublishControl event={draft} promptAfterSave alsoPublish={['223', '224']} /></MemoryRouter>
      </QueryClientProvider>,
    );
    const publish = await screen.findByRole('button', { name: 'Publicar ahora' });
    expect(screen.getByRole('dialog', { name: '¿Publicar las 3 fechas?' })).toBeTruthy();
    await waitFor(() => expect(publish.hasAttribute('disabled')).toBe(false));
    fireEvent.click(publish);
    await screen.findByText('Una de las demás fechas no se pudo publicar.');
    expect(updateEvent.mock.calls.map(([eventId]) => eventId)).toEqual(['222', '223', '224']);

    // The closing dialog hides the page from assistive technology until it is gone.
    fireEvent.click(await screen.findByRole('button', { name: 'Reintentar' }));
    await waitFor(() => expect(screen.queryByText('Una de las demás fechas no se pudo publicar.')).toBeNull());
    expect(updateEvent.mock.calls.map(([eventId]) => eventId)).toEqual(['222', '223', '224', '224']);
  });
});
