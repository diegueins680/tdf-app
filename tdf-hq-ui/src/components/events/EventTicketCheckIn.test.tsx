/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { ApiError } from '../../api/client';
import type { SocialTicketDTO } from '../../api/socialEvents';
import type { QrFrameDecoder } from './TicketCheckInScanner';

interface CheckInPayload { ticketCheckInTicketId?: string | null; ticketCheckInTicketCode?: string | null }
const checkInMock = jest.fn<(eventId: string, payload: CheckInPayload) => Promise<SocialTicketDTO>>();

jest.unstable_mockModule('../../api/socialEvents', () => ({
  SocialEventsAPI: { checkInTicket: (eventId: string, payload: CheckInPayload) => checkInMock(eventId, payload) },
}));

const { default: EventTicketCheckIn } = await import('./EventTicketCheckIn');

const CODE = 'TDF-0123456789ABCDEF0123456789ABCDEF';
const admitted = (code: string): SocialTicketDTO => ({
  ticketId: '5', ticketCode: code, ticketStatus: 'checked_in', ticketHolderName: 'Ana Pérez', ticketCheckedInAt: '2026-11-29T22:00:00Z',
});

let stopTrack: jest.Mock;
let getUserMedia: jest.Mock<(constraints: MediaStreamConstraints) => Promise<MediaStream>>;
let frames: (string | null)[];

const decoder: QrFrameDecoder = {
  detect: () => Promise.resolve(frames.length > 1 ? frames.shift() ?? null : frames[0] ?? null),
};
const createDecoder = () => Promise.resolve(decoder);

const renderCheckIn = () => {
  const client = new QueryClient({ defaultOptions: { mutations: { retry: false } } });
  const onCheckedIn = jest.fn();
  const onError = jest.fn();
  const view = render(
    <QueryClientProvider client={client}>
      <EventTicketCheckIn eventId="121" onCheckedIn={onCheckedIn} onError={onError} createDecoder={createDecoder} />
    </QueryClientProvider>,
  );
  return { ...view, onCheckedIn, onError };
};

beforeAll(() => {
  Object.defineProperty(HTMLMediaElement.prototype, 'readyState', { configurable: true, get: () => 4 });
  Object.defineProperty(HTMLMediaElement.prototype, 'play', { configurable: true, value: () => Promise.resolve() });
});

beforeEach(() => {
  checkInMock.mockReset().mockImplementation((_eventId, payload) => Promise.resolve(admitted(payload.ticketCheckInTicketCode ?? '')));
  stopTrack = jest.fn();
  getUserMedia = jest.fn(() => Promise.resolve({ getTracks: () => [{ stop: stopTrack }] } as unknown as MediaStream));
  Object.defineProperty(navigator, 'mediaDevices', { configurable: true, value: { getUserMedia } });
  frames = [null];
});

describe('EventTicketCheckIn', () => {
  it('checks in a typed code through the event check-in API', async () => {
    const { onCheckedIn } = renderCheckIn();
    fireEvent.change(screen.getByRole('textbox', { name: 'Código ticket para check-in' }), { target: { value: ` ${CODE} ` } });
    fireEvent.click(screen.getByRole('button', { name: 'Check-in' }));
    await waitFor(() => expect(onCheckedIn).toHaveBeenCalledTimes(1));
    expect(checkInMock).toHaveBeenCalledWith('121', { ticketCheckInTicketCode: CODE });
  });

  it('checks in a scanned QR with the same request, once per code, and stops the camera on close', async () => {
    frames = [CODE];
    const { onCheckedIn } = renderCheckIn();
    fireEvent.click(screen.getByRole('button', { name: 'Escanear con la cámara' }));

    expect(await screen.findByText('Entrada válida: ingreso registrado')).toBeTruthy();
    expect(screen.getByText(`Ana Pérez · ${CODE}`)).toBeTruthy();
    expect(getUserMedia).toHaveBeenCalledWith({ video: { facingMode: { ideal: 'environment' } }, audio: false });
    expect(checkInMock).toHaveBeenCalledWith('121', { ticketCheckInTicketCode: CODE });
    expect(onCheckedIn).toHaveBeenCalledTimes(1);

    // The same QR stays in front of the camera for several frames: it is not resubmitted.
    await new Promise((resolve) => setTimeout(resolve, 700));
    expect(checkInMock).toHaveBeenCalledTimes(1);

    fireEvent.click(screen.getByRole('button', { name: 'Cerrar' }));
    await waitFor(() => expect(stopTrack).toHaveBeenCalled());
  });

  it('reports an already used ticket and keeps scanning the next one', async () => {
    const next = 'TDF-FEDCBA9876543210FEDCBA9876543210';
    frames = [CODE, null, next];
    checkInMock.mockImplementation((_eventId, payload) => payload.ticketCheckInTicketCode === CODE
      ? Promise.reject(new ApiError('Ticket was already checked in', 409))
      : Promise.resolve(admitted(next)));
    renderCheckIn();
    fireEvent.click(screen.getByRole('button', { name: 'Escanear con la cámara' }));
    expect(await screen.findByText('Esta entrada ya fue usada')).toBeTruthy();
    expect(await screen.findByText('Entrada válida: ingreso registrado', undefined, { timeout: 2000 })).toBeTruthy();
    expect(checkInMock.mock.calls.map(([, payload]) => payload.ticketCheckInTicketCode)).toEqual([CODE, next]);
  });

  it('replaces the previous result with a pending state while the next ticket is checked', async () => {
    const next = 'TDF-FEDCBA9876543210FEDCBA9876543210';
    frames = [CODE, null, next];
    let release: (ticket: SocialTicketDTO) => void = () => undefined;
    checkInMock.mockImplementation((_eventId, payload) => payload.ticketCheckInTicketCode === CODE
      ? Promise.resolve(admitted(CODE))
      : new Promise<SocialTicketDTO>((resolve) => { release = resolve; }));
    renderCheckIn();
    fireEvent.click(screen.getByRole('button', { name: 'Escanear con la cámara' }));
    expect(await screen.findByText('Entrada válida: ingreso registrado')).toBeTruthy();
    expect(await screen.findByText('Verificando entrada…', undefined, { timeout: 2000 })).toBeTruthy();
    expect(screen.queryByText('Entrada válida: ingreso registrado')).toBeNull();
    release(admitted(next));
    expect(await screen.findByText('Entrada válida: ingreso registrado')).toBeTruthy();
  });

  it('stops the camera when the page unmounts', async () => {
    const { unmount } = renderCheckIn();
    fireEvent.click(screen.getByRole('button', { name: 'Escanear con la cámara' }));
    await waitFor(() => expect(getUserMedia).toHaveBeenCalled());
    await screen.findByText(/Apunta la cámara/);
    unmount();
    expect(stopTrack).toHaveBeenCalled();
  });

  it('points back to the typed field when camera permission is denied', async () => {
    getUserMedia.mockImplementation(() => Promise.reject(Object.assign(new Error('denied'), { name: 'NotAllowedError' })));
    renderCheckIn();
    fireEvent.click(screen.getByRole('button', { name: 'Escanear con la cámara' }));
    expect(await screen.findByText(/No tenemos permiso para usar la cámara/)).toBeTruthy();
    expect(screen.getByText(/Código ticket para check-in/, { selector: '.MuiAlert-message' })).toBeTruthy();
    expect(checkInMock).not.toHaveBeenCalled();
  });
});
