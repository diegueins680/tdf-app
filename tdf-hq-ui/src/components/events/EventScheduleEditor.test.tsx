import { jest } from '@jest/globals';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { SocialEventDTO } from '../../api/socialEvents';
import { advanceAuthSessionEpoch } from '../../auth/authEvents';

const read = jest.fn<() => Promise<SocialEventDTO>>();
const update = jest.fn<(id: string, event: SocialEventDTO) => Promise<SocialEventDTO>>();
jest.unstable_mockModule('../../api/socialEvents', () => ({ SocialEventsAPI: { getEvent: read, updateEvent: update } }));
const { default: EventScheduleEditor, parseEventSchedule } = await import('./EventScheduleEditor');

function jamEvent(): SocialEventDTO {
  return {
    eventId: '243', eventTitle: 'Jueves de Jam', eventDescription: 'Jam abierta', eventTimezone: 'America/Guayaquil',
    eventStart: '2099-12-24T22:00:00Z', eventEnd: '2099-12-25T02:00:00Z', eventVenueId: '14', eventCapacity: 42,
    eventPriceCents: 500, eventTypeId: 'type-1', eventArtists: [{ artistId: '7', artistName: 'Banda' }],
  };
}
const event = jamEvent();
function setup(shown: SocialEventDTO = event) {
  const client = new QueryClient({ defaultOptions: { mutations: { retry: false } } });
  return render(<QueryClientProvider client={client}><EventScheduleEditor event={shown} ownerId={42} fallbackTimezone="UTC" /></QueryClientProvider>);
}
const setTimes = (start: string, end: string) => {
  fireEvent.change(screen.getByLabelText('Empieza'), { target: { value: start } });
  fireEvent.change(screen.getByLabelText('Termina'), { target: { value: end } });
};
const saveButton = () => screen.getByRole('button', { name: 'Guardar horario' });

beforeEach(() => {
  read.mockReset().mockResolvedValue({ ...event, eventTitle: 'Título actualizado', eventImageUrl: 'https://example.test/poster.png' });
  update.mockReset().mockResolvedValue(event);
});
afterEach(cleanup);

it('shows the schedule in the event timezone and keeps saving disabled until it changes', () => {
  setup();
  expect(screen.getByLabelText<HTMLInputElement>('Empieza').value).toBe('2099-12-24T17:00');
  expect(screen.getByLabelText<HTMLInputElement>('Termina').value).toBe('2099-12-24T21:00');
  expect(saveButton()).toHaveProperty('disabled', true);
});

it('saves the new start and end with the latest event fields and leaves poster and workflow untouched', async () => {
  setup();
  setTimes('2099-12-24T14:00', '2099-12-24T18:00');
  fireEvent.click(saveButton());
  await screen.findByText('Horario guardado.');
  expect(update).toHaveBeenCalledTimes(1);
  const body: SocialEventDTO = update.mock.calls[0][1];
  expect(update.mock.calls[0][0]).toBe('243');
  expect(body).toMatchObject({
    eventTitle: 'Título actualizado', eventDescription: 'Jam abierta', eventTimezone: 'America/Guayaquil',
    eventVenueId: '14', eventCapacity: 42, eventPriceCents: 500, eventTypeId: 'type-1',
    eventArtists: [{ artistId: '7', artistName: '' }],
  });
  expect(new Date(body.eventStart).toISOString()).toBe('2099-12-24T19:00:00.000Z');
  expect(new Date(body.eventEnd ?? '').toISOString()).toBe('2099-12-24T23:00:00.000Z');
  expect(body).not.toHaveProperty('eventImageUrl');
  expect(body).not.toHaveProperty('eventWorkflowStateId');
  expect(body).not.toHaveProperty('eventIsPublic');
});

it('saves an event without an end time when the end is cleared', async () => {
  setup();
  setTimes('2099-12-24T14:00', '');
  fireEvent.click(saveButton());
  await screen.findByText('Horario guardado.');
  expect(update.mock.calls[0][1].eventEnd).toBeNull();
});

it('refuses an end that is not after the start without calling the server', async () => {
  setup();
  setTimes('2099-12-24T18:00', '2099-12-24T14:00');
  fireEvent.click(saveButton());
  await screen.findByText('El evento debe terminar después de empezar.');
  expect(read).not.toHaveBeenCalled();
  expect(update).not.toHaveBeenCalled();
});

it('stops when someone else already moved the schedule', async () => {
  read.mockResolvedValue({ ...event, eventStart: '2099-12-24T20:00:00Z' });
  setup();
  setTimes('2099-12-24T14:00', '2099-12-24T18:00');
  fireEvent.click(saveButton());
  await screen.findByText(/Alguien más cambió el horario/);
  expect(update).not.toHaveBeenCalled();
});

it.each(['session', 'unmount'])('stops a late event read after %s revocation', async (boundary) => {
  let resolve!: (value: SocialEventDTO) => void;
  read.mockImplementation(() => new Promise((done) => { resolve = done; }));
  const view = setup();
  setTimes('2099-12-24T14:00', '2099-12-24T18:00');
  fireEvent.click(saveButton());
  await waitFor(() => expect(read).toHaveBeenCalled());
  if (boundary === 'session') advanceAuthSessionEpoch(); else view.unmount();
  await act(async () => resolve(event));
  expect(update).not.toHaveBeenCalled();
  expect(screen.queryByText('Horario guardado.')).toBeNull();
});

it('keeps the chosen times and allows a retry after a write failure', async () => {
  update.mockRejectedValueOnce(new Error('Conexión interrumpida'));
  setup();
  setTimes('2099-12-24T14:00', '2099-12-24T18:00');
  fireEvent.click(saveButton());
  await screen.findByText('Conexión interrumpida');
  expect(screen.getByLabelText<HTMLInputElement>('Empieza').value).toBe('2099-12-24T14:00');
  fireEvent.click(saveButton());
  await screen.findByText('Horario guardado.');
  expect(update).toHaveBeenCalledTimes(2);
});

it('uses the fallback timezone for an event that has none', () => {
  setup({ ...event, eventTimezone: null });
  expect(screen.getByLabelText<HTMLInputElement>('Empieza').value).toBe('2099-12-24T22:00');
});

it('refuses a clock time that daylight saving skips', () => {
  expect(() => parseEventSchedule({ start: '2099-03-08T02:30', end: '' }, 'America/New_York'))
    .toThrow('Esa hora cambia por el horario de verano. Selecciona otra hora.');
  expect(parseEventSchedule({ start: '2099-12-24T14:00', end: '2099-12-24T18:00' }, 'America/Guayaquil'))
    .toEqual({ eventStart: '2099-12-24T19:00:00.000Z', eventEnd: '2099-12-24T23:00:00.000Z' });
});

it('refuses unsaved edits after a background refresh brings a schedule someone else saved', async () => {
  const client = new QueryClient({ defaultOptions: { mutations: { retry: false } } });
  const page = (shown: SocialEventDTO) => <QueryClientProvider client={client}><EventScheduleEditor event={shown} ownerId={42} fallbackTimezone="UTC" /></QueryClientProvider>;
  const view = render(page(event));
  setTimes('2099-12-24T14:00', '2099-12-24T18:00');
  const moved = { ...jamEvent(), eventStart: '2099-12-24T20:00:00Z', eventEnd: '2099-12-25T00:00:00Z' };
  read.mockResolvedValue(moved);
  view.rerender(page(moved));
  expect(screen.getByLabelText<HTMLInputElement>('Empieza').value).toBe('2099-12-24T14:00');
  expect(screen.getByText(/mientras lo editabas/)).toBeTruthy();
  fireEvent.click(saveButton());
  await screen.findByText('Alguien más cambió el horario de este evento. Recarga la página y revisa antes de guardar.');
  expect(update).not.toHaveBeenCalled();
});
