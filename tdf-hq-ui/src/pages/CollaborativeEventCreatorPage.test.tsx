import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

import { DateTime } from 'luxon';

import type { EventSeriesDTO, SocialArtistDTO, SocialEventDTO } from '../api/socialEvents';

const EVENT_TYPE_ID = '41000000-0000-4000-8000-000000000001';
const JAM_TYPE_ID = '41000000-0000-4000-8000-000000000002';
const createEvent = jest.fn<(payload: SocialEventDTO) => Promise<SocialEventDTO>>();
const getEvent = jest.fn<(eventId: string) => Promise<SocialEventDTO>>();
const updateEvent = jest.fn<(eventId: string, payload: SocialEventDTO) => Promise<SocialEventDTO>>();
const uploadEventImage = jest.fn<(eventId: string, file: File, name?: string) => Promise<unknown>>();
const listArtists = jest.fn<() => Promise<SocialArtistDTO[]>>(async () => []);
const repeatEvent = jest.fn<(eventId: string, starts: string[]) => Promise<EventSeriesDTO>>();

jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: {
    createEvent, getEvent, updateEvent, uploadEventImage, listArtists, repeatEvent,
    listVenues: async () => [],
    createLogisticsMember: jest.fn(),
  },
}));
jest.unstable_mockModule('../api/catalogs', () => ({
  Catalogs: {
    getPublicWorkflowStates: async () => ({
      states: [
        { id: 'planning', active: true, capabilities: [], transitions: [{ toStateId: 'announced', directExecutionAllowed: true, requiresReview: false }] },
        { id: 'announced', active: true, capabilities: ['public-listable'], transitions: [], sortOrder: 2 },
      ],
    }),
    listPublicBatch: async () => ({
      catalogs: [{
        catalog: { code: 'event-types' },
        items: [{ id: EVENT_TYPE_ID, code: 'concert', name: 'Concierto' }, { id: JAM_TYPE_ID, code: 'jam', name: 'Jam' }],
        defaults: [{ scopeKind: 'social-event', scopeId: 'global', entityId: EVENT_TYPE_ID }],
      }],
    }),
  },
}));
jest.unstable_mockModule('../session/SessionContext', () => ({
  useSession: () => ({ session: { partyId: 42 }, loading: false }),
}));
jest.unstable_mockModule('../contexts/LocalePreferencesContext', () => ({
  useLocalePreferences: () => ({ locale: 'es', timezone: 'America/Guayaquil', currency: 'USD' }),
  wasTimezoneChosenOnThisDevice: () => false,
}));
jest.unstable_mockModule('../components/party-selector/PartySelector', () => ({ UserSelector: () => null }));
jest.unstable_mockModule('../components/events/TicketPricePreview', () => ({ default: () => null }));
jest.unstable_mockModule('../components/PageShell', () => ({
  default: ({ title, children }: { title: string; children: React.ReactNode }) => <main><h1>{title}</h1>{children}</main>,
}));

const { default: CollaborativeEventCreatorPage } = await import('./CollaborativeEventCreatorPage');

function renderPage(entry = "/social/eventos/nuevo") {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  return render(
    <MemoryRouter initialEntries={[entry]}>
      <QueryClientProvider client={client}>
        <CollaborativeEventCreatorPage />
      </QueryClientProvider>
    </MemoryRouter>,
  );
}
const art = () => new File(['png'], 'afiche.png', { type: 'image/png' });
const chooseArt = (file: File) =>
  fireEvent.change(screen.getByTestId('event-art-input'), { target: { files: [file] } });
const publishDialog = () => screen.findByRole('dialog', { name: '¿Publicar el evento?' });
async function keepPlanning() {
  const dialog = await publishDialog();
  fireEvent.click(within(dialog).getByRole('button', { name: 'Seguir en planificación' }));
  await screen.findByRole('heading', { name: 'Evento creado' });
}

beforeEach(() => {
  window.localStorage.clear();
  jest.clearAllMocks();
  createEvent.mockImplementation(async (payload) => ({ ...payload, eventId: '42', eventWorkflowStateId: 'planning' }));
  getEvent.mockImplementation(async () => await createEvent.mock.results[0]!.value);
  updateEvent.mockImplementation(async (_eventId, payload) => ({
    ...payload,
    eventId: '42',
    eventWorkflowStateId: payload.eventWorkflowStateId ?? 'planning',
    eventPublicListable: payload.eventWorkflowStateId === 'announced',
  }));
  uploadEventImage.mockResolvedValue({});
  repeatEvent.mockImplementation(async (eventId, starts) => ({
    esSeriesId: '9',
    esDates: [eventId, ...starts.map((_, index) => String(43 + index))].map((id, index) => ({
      esdEventId: id,
      esdStart: index === 0 ? '2026-12-17T01:00:00.000Z' : starts[index - 1]!,
    })),
  }));
});
afterEach(() => { cleanup(); });

describe('CollaborativeEventCreatorPage', () => {
  it('registers a circuit jam and preserves the ordinary event draft', async () => {
    const key = 'tdf-event-creator:draft:v1';
    const saved = JSON.stringify({ title: 'Otro evento' });
    localStorage.setItem(key, saved);
    renderPage('/social/eventos/nuevo?circuito=jams');
    expect(screen.getByRole('heading', { name: 'Registrar una jam' })).toBeTruthy();
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Jam del café' } });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Jam' }).getAttribute('aria-pressed')).toBe('true'));
    expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('false');
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));
    await keepPlanning();
    expect(createEvent.mock.calls[0]?.[0]).toMatchObject({
      eventTitle: 'Jam del café', eventDescription: 'Circuito de Jams', eventTypeId: JAM_TYPE_ID,
    });
    expect(localStorage.getItem(key)).toBe(saved);

    fireEvent.click(await screen.findByRole('button', { name: 'Crear otro' }));
    await waitFor(() => expect(screen.getByRole('button', { name: 'Jam' }).getAttribute('aria-pressed')).toBe('true'));
    expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('false');
  });

  it('keeps the catalog default for an ordinary event', async () => {
    renderPage();
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    expect(screen.getByRole('button', { name: 'Jam' }).getAttribute('aria-pressed')).toBe('false');
  });

  it('lets a jam organiser choose another type and keeps that choice after a reload', async () => {
    const view = renderPage('/social/eventos/nuevo?circuito=jams');
    await waitFor(() => expect(screen.getByRole('button', { name: 'Jam' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.click(screen.getByRole('button', { name: 'Concierto' }));
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    view.unmount();
    renderPage('/social/eventos/nuevo?circuito=jams');
    await screen.findByRole('button', { name: 'Jam' });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    expect(screen.getByRole('button', { name: 'Jam' }).getAttribute('aria-pressed')).toBe('false');
  });

  it('keeps a typed place that is not a listed venue as the public address', async () => {
    renderPage();
    const place = screen.getByRole('combobox', { name: /Lugar/ });
    fireEvent.change(place, { target: { value: 'Casa Pukara, La Floresta' } });
    fireEvent.blur(place);
    expect(await screen.findByText(/«Casa Pukara, La Floresta» no está en la lista de lugares/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    expect((await screen.findByRole('textbox', { name: 'Dirección pública del evento' })).value)
      .toBe('Casa Pukara, La Floresta');
  });

  it('updates the copied address when the organiser corrects the place', async () => {
    renderPage();
    const place = screen.getByRole('combobox', { name: /Lugar/ });
    fireEvent.change(place, { target: { value: 'Casa Pukra' } });
    fireEvent.blur(place);
    fireEvent.change(place, { target: { value: 'Casa Pukara' } });
    fireEvent.blur(place);
    expect(await screen.findByText(/«Casa Pukara» no está en la lista de lugares/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    expect((await screen.findByRole('textbox', { name: 'Dirección pública del evento' })).value).toBe('Casa Pukara');
  });

  it('still replaces the copied address with a corrected place after a reload', async () => {
    const first = renderPage();
    const place = screen.getByRole('combobox', { name: /Lugar/ });
    fireEvent.change(place, { target: { value: 'Casa Pukra' } });
    fireEvent.blur(place);
    await screen.findByText(/«Casa Pukra» no está en la lista de lugares/);
    first.unmount();

    renderPage();
    const reloaded = screen.getByRole('combobox', { name: /Lugar/ });
    expect((reloaded as HTMLInputElement).value).toBe('Casa Pukra');
    fireEvent.change(reloaded, { target: { value: 'Casa Pukara' } });
    fireEvent.blur(reloaded);
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    expect((await screen.findByRole('textbox', { name: 'Dirección pública del evento' })).value).toBe('Casa Pukara');
  });

  it('never overwrites an address the organiser already wrote', async () => {
    renderPage();
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    fireEvent.change(await screen.findByRole('textbox', { name: 'Dirección pública del evento' }), { target: { value: 'Av. Amazonas N24' } });
    const place = screen.getByRole('combobox', { name: /Lugar/ });
    fireEvent.change(place, { target: { value: 'Casa Pukara' } });
    fireEvent.blur(place);
    expect((screen.getByRole('textbox', { name: 'Dirección pública del evento' })).value).toBe('Av. Amazonas N24');
  });

  it('opens on the event art picker, ahead of every other field', () => {
    renderPage();
    const picker = screen.getByRole('button', { name: 'Subir el arte del evento' });
    const title = screen.getByRole('textbox', { name: /Nombre del evento/ });

    expect(picker.compareDocumentPosition(title) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(screen.getByTestId('event-art-input').getAttribute('accept')).toBe('image/jpeg,image/png,image/webp,image/gif');
  });

  it('rejects a file that is not an image and keeps the picker', () => {
    renderPage();
    chooseArt(new File(['%PDF'], 'afiche.pdf', { type: 'application/pdf' }));

    expect(screen.getByText('El arte debe ser una imagen JPG, PNG, WebP o GIF.')).toBeTruthy();
    expect(screen.getByRole('button', { name: 'Subir el arte del evento' })).toBeTruthy();
  });

  it('keeps the external ticket field collapsed and preserves its value when reopened', async () => {
    renderPage();
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    const disclosure = screen.getByRole('button', { name: 'Venta externa de entradas' });
    const linkField = () => screen.queryByRole('textbox', { name: 'Enlace externo de entradas' });
    expect(disclosure.getAttribute('aria-expanded')).toBe('false');
    expect(linkField()).toBeNull();

    const url = 'https://entradas.example/knight-riders';
    fireEvent.click(disclosure);
    fireEvent.change(screen.getByRole('textbox', { name: 'Enlace externo de entradas' }), { target: { value: url } });
    fireEvent.click(disclosure);
    await waitFor(() => expect(linkField()).toBeNull());
    fireEvent.click(disclosure);
    expect(linkField()).toHaveProperty('value', url);
  });

  it('creates the event with a newly named artist and uploads the chosen art', async () => {
    renderPage();
    const file = art();
    chooseArt(file);
    expect(screen.getByText('afiche.png')).toBeTruthy();
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Noche Modular' } });
    const lineup = screen.getByRole('combobox', { name: 'Artistas que se presentan' });
    fireEvent.change(lineup, { target: { value: 'Banda Invitada' } });
    fireEvent.keyDown(lineup, { key: 'Enter' });
    expect(screen.getByText('Banda Invitada · nuevo')).toBeTruthy();
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));

    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));

    await keepPlanning();
    expect(createEvent.mock.calls[0]?.[0]).toMatchObject({ eventTitle: 'Noche Modular', eventArtists: [] });
    expect(updateEvent.mock.calls[0]?.[0]).toBe('42');
    expect(updateEvent.mock.calls[0]?.[1].eventArtists).toEqual([{ artistName: 'Banda Invitada' }]);
    expect(uploadEventImage).toHaveBeenCalledWith('42', file, 'afiche.png');
    expect(screen.getByText('Arte cargado')).toBeTruthy();
    expect(screen.getByText('1 artista')).toBeTruthy();
  });

  it.each([
    ['/social/eventos/nuevo', 'Con músicos locales'],
    ['/social/eventos/nuevo?circuito=jams', 'Con músicos locales\n\nCircuito de Jams'],
  ])('keeps the event description when retrying art and lineup saves on %s', async (entry, expectedDescription) => {
    updateEvent.mockRejectedValueOnce(new Error('eventArtists[].artistId is required'));
    uploadEventImage.mockRejectedValueOnce(new Error('Sin conexión'));
    renderPage(entry);
    fireEvent.click(screen.getByRole('button', { name: /Detalles opcionales/ }));
    fireEvent.change(await screen.findByRole('textbox', { name: 'Descripción' }), { target: { value: 'Con músicos locales' } });
    chooseArt(art());
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Noche Modular' } });
    const lineup = screen.getByRole('combobox', { name: 'Artistas que se presentan' });
    fireEvent.change(lineup, { target: { value: 'Banda Invitada' } });
    fireEvent.keyDown(lineup, { key: 'Enter' });
    const expectedType = entry.includes('circuito=jams') ? 'Jam' : 'Concierto';
    await waitFor(() => expect(screen.getByRole('button', { name: expectedType }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));

    const dialog = await publishDialog();
    expect(within(dialog).getByText(/El afiche aún no se ha subido/)).toBeTruthy();
    await keepPlanning();
    expect(screen.getByText(/no se pudo subir el arte: Sin conexión/)).toBeTruthy();
    expect(screen.getByText(/falta agregar a Banda Invitada/)).toBeTruthy();

    const retries = screen.getAllByRole('button', { name: 'Reintentar' });
    retries.forEach((retry) => fireEvent.click(retry));
    await waitFor(() => expect(screen.queryAllByRole('button', { name: 'Reintentar' })).toHaveLength(0));
    expect(uploadEventImage).toHaveBeenCalledTimes(2);
    expect(updateEvent).toHaveBeenCalledTimes(2);
    expect(createEvent.mock.calls[0]?.[0].eventDescription).toBe(expectedDescription);
    expect(updateEvent.mock.calls.map(([, event]) => event.eventDescription)).toEqual([expectedDescription, expectedDescription]);
    expect(screen.getByText('Arte cargado')).toBeTruthy();
  });

  it('uploads a replacement poster to the saved event after a failed upload', async () => {
    uploadEventImage.mockRejectedValueOnce(new Error('Sin conexión'));
    renderPage();
    chooseArt(art());
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Noche Modular' } });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));
    await keepPlanning();

    const picker = screen.getByTestId('event-art-input');
    const openPicker = jest.spyOn(picker, 'click');
    fireEvent.click(screen.getByRole('button', { name: 'Elegir otro archivo' }));
    expect(openPicker).toHaveBeenCalledTimes(1);
    openPicker.mockRestore();

    chooseArt(new File(['%PDF'], 'otro.pdf', { type: 'application/pdf' }));
    expect(screen.getByText('El arte debe ser una imagen JPG, PNG, WebP o GIF.')).toBeTruthy();
    expect(screen.getByRole('button', { name: 'Reintentar' }).hasAttribute('disabled')).toBe(true);

    const replacement = new File(['jpg'], 'otro.jpg', { type: 'image/jpeg' });
    chooseArt(replacement);
    fireEvent.click(screen.getByRole('button', { name: 'Reintentar' }));
    await screen.findByText('Arte cargado');
    expect(uploadEventImage).toHaveBeenLastCalledWith('42', replacement, 'otro.jpg');
    expect(createEvent).toHaveBeenCalledTimes(1);
  });

  it('asks after saving and publishes the existing event only when confirmed', async () => {
    renderPage();
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Noche Modular' } });
    expect(screen.queryByRole('dialog')).toBeNull();
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));

    const dialog = await publishDialog();
    expect(within(dialog).getByText('El evento se guardó en planificación.')).toBeTruthy();
    expect(updateEvent).not.toHaveBeenCalled();
    await keepPlanning();
    expect(updateEvent).not.toHaveBeenCalled();
    fireEvent.click(await screen.findByRole('button', { name: 'Publicar evento' }));
    const publish = within(await publishDialog()).getByRole('button', { name: 'Publicar ahora' });
    fireEvent.click(publish);

    const publicPage = await screen.findByRole('link', { name: 'Ver página pública' });
    expect(publicPage.getAttribute('href')).toBe('/eventos/42');
    expect(screen.getByText('Visible públicamente')).toBeTruthy();
    expect(updateEvent).toHaveBeenCalledWith('42', expect.objectContaining({
      eventIsPublic: true,
      eventWorkflowStateId: 'announced',
    }));
    expect(createEvent).toHaveBeenCalledTimes(1);
  });

  // EVT-SERIES-001
  it('repeats the event every week and publishes all its dates together', async () => {
    renderPage();
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Jueves de Jam' } });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.mouseDown(screen.getByRole('combobox', { name: 'Se repite' }));
    fireEvent.click(await screen.findByRole('option', { name: 'Cada semana' }));
    const start = DateTime.now().setZone('America/Guayaquil').plus({ hours: 1 }).startOf('hour');
    fireEvent.change(screen.getByLabelText(/Hasta/), { target: { value: start.plus({ days: 14 }).toFormat('yyyy-MM-dd') } });
    expect(screen.getByText(/2 fechas más/)).toBeTruthy();

    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));

    const dialog = await screen.findByRole('dialog', { name: '¿Publicar las 3 fechas?' });
    expect(repeatEvent).toHaveBeenCalledWith('42', [
      start.plus({ weeks: 1 }).toUTC().toISO(),
      start.plus({ weeks: 2 }).toUTC().toISO(),
    ]);
    const publish = within(dialog).getByRole('button', { name: 'Publicar ahora' });
    await waitFor(() => expect(publish.hasAttribute('disabled')).toBe(false));
    fireEvent.click(publish);
    await screen.findByText(/Tus fechas son públicas/);
    expect(updateEvent.mock.calls.map(([eventId]) => eventId)).toEqual(['42', '43', '44']);
    expect(screen.getByText(/También se crearon 2 fechas más/)).toBeTruthy();
    expect(screen.getByText('3 fechas')).toBeTruthy();
  });

  it('creates the other dates only once the art is in, and keeps them when publishing them cannot start', async () => {
    uploadEventImage.mockRejectedValueOnce(new Error('Sin conexión'));
    renderPage();
    chooseArt(art());
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Jueves de Jam' } });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.mouseDown(screen.getByRole('combobox', { name: 'Se repite' }));
    fireEvent.click(await screen.findByRole('option', { name: 'Cada semana' }));
    const start = DateTime.now().setZone('America/Guayaquil').plus({ hours: 1 }).startOf('hour');
    fireEvent.change(screen.getByLabelText(/Hasta/), { target: { value: start.plus({ days: 14 }).toFormat('yyyy-MM-dd') } });
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));
    await keepPlanning();

    const createDates = screen.getByRole('button', { name: 'Crear las demás fechas' });
    expect(createDates.hasAttribute('disabled')).toBe(true);
    expect(repeatEvent).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Reintentar' }));
    await screen.findByText('Arte cargado');
    await waitFor(() => expect(createDates.hasAttribute('disabled')).toBe(false));

    getEvent.mockRejectedValueOnce(new Error('Sin conexión'));
    fireEvent.click(createDates);
    await screen.findByText(/También se crearon 2 fechas más/);
    expect(await screen.findByText(/2 de las fechas quedaron en planificación/)).toBeTruthy();
    expect(repeatEvent).toHaveBeenCalledTimes(1);
    expect(screen.queryByRole('button', { name: 'Crear las demás fechas' })).toBeNull();
  });

  it('starts another event without the previous unlisted place', async () => {
    renderPage();
    fireEvent.change(screen.getByRole('textbox', { name: /Nombre del evento/ }), { target: { value: 'Noche Modular' } });
    const place = screen.getByRole('combobox', { name: /Lugar/ });
    fireEvent.change(place, { target: { value: 'Casa Pukara' } });
    fireEvent.blur(place);
    await waitFor(() => expect(screen.getByRole('button', { name: 'Concierto' }).getAttribute('aria-pressed')).toBe('true'));
    fireEvent.click(screen.getByRole('button', { name: 'Crear evento' }));
    await publishDialog();
    await keepPlanning();
    fireEvent.click(await screen.findByRole('button', { name: 'Crear otro' }));
    const freshPlace = await screen.findByRole('combobox', { name: /Lugar/ });
    expect((freshPlace as HTMLInputElement).value).toBe('');
    expect(screen.queryByText(/no está en la lista de lugares/)).toBeNull();
  });
});
