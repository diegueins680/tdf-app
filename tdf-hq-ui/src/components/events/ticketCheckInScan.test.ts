import { ApiError } from '../../api/client';
import {
  acceptedOutcome,
  cameraErrorMessage,
  createRecentCodeGate,
  extractTicketCode,
  rejectedOutcome,
} from './ticketCheckInScan';

const CODE = 'TDF-0123456789ABCDEF0123456789ABCDEF';

describe('extractTicketCode', () => {
  it('returns the bare code a ticket QR encodes, trimmed and unchanged otherwise', () => {
    expect(extractTicketCode(CODE)).toBe(CODE);
    expect(extractTicketCode(`  ${CODE}\n`)).toBe(CODE);
    expect(extractTicketCode('TDF-AAA-111')).toBe('TDF-AAA-111');
    expect(extractTicketCode('legacy-code-42')).toBe('legacy-code-42');
  });

  it('extracts the code from a ticket URL query parameter or TDF path segment', () => {
    expect(extractTicketCode(`https://tdf.example/entradas?ticketCode=${CODE}`)).toBe(CODE);
    expect(extractTicketCode(`https://tdf.example/check-in?code=${encodeURIComponent(CODE)}`)).toBe(CODE);
    expect(extractTicketCode(`https://tdf.example/tickets/${CODE}/`)).toBe(CODE);
  });

  it('rejects empty text, prose and URLs that carry no ticket code', () => {
    expect(extractTicketCode('   ')).toBeNull();
    expect(extractTicketCode('hola mundo')).toBeNull();
    expect(extractTicketCode('https://tdf.example/eventos/12')).toBeNull();
    expect(extractTicketCode('https://')).toBeNull();
    expect(extractTicketCode('x'.repeat(201))).toBeNull();
  });
});

describe('createRecentCodeGate', () => {
  it('admits a code again only after it has been out of view for a whole window', () => {
    const gate = createRecentCodeGate(4000);
    expect(gate.admit(CODE, 0)).toBe(true);
    expect(gate.admit(CODE, 1000)).toBe(false);
    expect(gate.admit('TDF-OTHER', 1500)).toBe(true);
    expect(gate.admit(CODE, 3999)).toBe(false);
    expect(gate.admit(CODE, 7998)).toBe(false);
    expect(gate.admit(CODE, 11998)).toBe(true);
  });

  it('keeps a QR held in front of the camera suppressed past the window', () => {
    const gate = createRecentCodeGate(4000);
    expect(gate.admit(CODE, 0)).toBe(true);
    for (let t = 200; t <= 10000; t += 200) expect(gate.admit(CODE, t)).toBe(false);
  });

  it('restarts the window when a slow check-in finishes', () => {
    const gate = createRecentCodeGate(4000);
    expect(gate.admit(CODE, 0)).toBe(true);
    gate.touch(CODE, 6000);
    expect(gate.admit(CODE, 6100)).toBe(false);
    expect(gate.admit(CODE, 10101)).toBe(true);
  });
});

describe('scan outcomes', () => {
  it('names the holder of an accepted ticket', () => {
    expect(acceptedOutcome(CODE, ' Ana ')).toEqual({ severity: 'success', title: 'Entrada válida: ingreso registrado', detail: `Ana · ${CODE}` });
    expect(acceptedOutcome(CODE).detail).toBe(CODE);
  });

  it('separates already used, invalid and failed check-ins', () => {
    expect(rejectedOutcome(CODE, new ApiError('Ticket was already checked in', 409))).toMatchObject({ severity: 'warning', title: 'Esta entrada ya fue usada' });
    expect(rejectedOutcome(CODE, new ApiError('Ticket not found for this event', 404))).toMatchObject({ severity: 'error', title: 'Entrada no válida para este evento' });
    expect(rejectedOutcome(CODE, new ApiError('Ticket is refunded', 409))).toMatchObject({ title: 'Entrada no válida', detail: `La entrada fue reembolsada. ${CODE}` });
    expect(rejectedOutcome(CODE, new ApiError('Ticket payment is not confirmed', 409)).detail).toMatch(/pago no está confirmado/);
    expect(rejectedOutcome(CODE, new Error('Sin conexión.'))).toMatchObject({ title: 'No se pudo registrar el ingreso', detail: 'Sin conexión. Intenta de nuevo o escribe el código.' });
  });
});

describe('cameraErrorMessage', () => {
  it('points staff back to the typed field in every case', () => {
    const named = (name: string) => Object.assign(new Error(name), { name });
    expect(cameraErrorMessage(named('NotAllowedError'))).toMatch(/permiso/);
    expect(cameraErrorMessage(named('NotFoundError'))).toMatch(/No encontramos una cámara/);
    for (const err of [named('NotAllowedError'), named('NotFoundError'), named('NotReadableError'), 'x']) {
      expect(cameraErrorMessage(err)).toMatch(/Código ticket para check-in/);
    }
  });
});
