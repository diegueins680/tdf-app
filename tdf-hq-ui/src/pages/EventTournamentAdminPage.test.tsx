/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import { ApiError } from '../api/client';
import type {
  AdminTournament, AdminTournamentPair, TournamentConfig, TournamentManualPair, TournamentMatchUpdate, TournamentPairAction,
} from '../api/eventTournament';

const getAdminMock = jest.fn<(eventId: number) => Promise<AdminTournament | null>>();
const saveConfigMock = jest.fn<(eventId: number, config: TournamentConfig) => Promise<AdminTournament>>();
const addPairMock = jest.fn<(eventId: number, pair: TournamentManualPair) => Promise<AdminTournament>>();
const pairActionMock = jest.fn<(eventId: number, pairId: number, action: TournamentPairAction) => Promise<AdminTournament>>();
const drawMock = jest.fn<(eventId: number, options: { includePending: boolean; thirdPlace: boolean }) => Promise<AdminTournament>>();
const resetDrawMock = jest.fn<(eventId: number) => Promise<AdminTournament>>();
const updateMatchMock = jest.fn<(eventId: number, matchId: number, update: TournamentMatchUpdate) => Promise<AdminTournament>>();

jest.unstable_mockModule('../api/eventTournament', () => ({
  EventTournamentAPI: {
    getAdmin: (eventId: number) => getAdminMock(eventId),
    saveConfig: (eventId: number, config: TournamentConfig) => saveConfigMock(eventId, config),
    addPair: (eventId: number, pair: TournamentManualPair) => addPairMock(eventId, pair),
    pairAction: (eventId: number, pairId: number, action: TournamentPairAction) => pairActionMock(eventId, pairId, action),
    draw: (eventId: number, options: { includePending: boolean; thirdPlace: boolean }) => drawMock(eventId, options),
    resetDraw: (eventId: number) => resetDrawMock(eventId),
    updateMatch: (eventId: number, matchId: number, update: TournamentMatchUpdate) => updateMatchMock(eventId, matchId, update),
  },
  tournamentErrorCode: (message: string) => /^(tournament_[a-z_]+):/.exec(message)?.[1] ?? null,
  tournamentAdminQueryKey: (eventId: number) => ['event-tournament-admin', eventId],
  tournamentPublicQueryKey: (eventId: number) => ['event-tournament-public', eventId],
}));
jest.unstable_mockModule('../api/socialEvents', () => ({
  SocialEventsAPI: { getEvent: () => Promise.resolve({ eventTitle: 'Quito en lo Alto', eventTimezone: 'America/Guayaquil', eventStart: '2026-12-05T19:00:00Z' }) },
}));

const { default: EventTournamentAdminPage, tournamentAdminError, tournamentConfigFromDraft } = await import('./EventTournamentAdminPage');

const pair = (pairId: number, overrides: Partial<AdminTournamentPair> = {}): AdminTournamentPair => ({
  pairId, code: `T-0000000${pairId}`, label: `Jugadora ${pairId} / Jugador ${pairId}`, pairName: null,
  player1Name: `Jugadora ${pairId}`, player2Name: `Jugador ${pairId}`, contactPhone: `099123450${pairId}`,
  contactEmail: null, paymentStatus: 'pending', paidAt: null, status: 'registered', source: 'public',
  seedPosition: null, createdAt: '2026-11-28T17:00:00Z', ...overrides,
});
const tournament = (overrides: Partial<AdminTournament> = {}): AdminTournament => ({
  eventId: 220, enabled: true, title: 'Torneo de 40', registrationDeadline: '2026-12-02T04:59:59Z', feeMinor: 2000,
  currency: 'USD', maxPairs: null, chicasToWin: 2, rulesText: null, prizeText: 'Premios para los ganadores',
  status: 'registration', thirdPlace: false, drawSeed: null, drawnAt: null, rounds: 0,
  pairs: [pair(1, { paymentStatus: 'paid', paidAt: '2026-11-28T18:00:00Z' }), pair(2), pair(3, { status: 'withdrawn' })],
  matches: [], podium: null, ...overrides,
});
const drawn = tournament({
  status: 'drawn', drawSeed: '2026', drawnAt: '2026-12-05T19:00:00Z', rounds: 1,
  pairs: [pair(1, { paymentStatus: 'paid', seedPosition: 1 }), pair(2, { paymentStatus: 'paid', seedPosition: 2 })],
  matches: [{
    matchId: 31, round: 1, position: 0, thirdPlace: false, bye: false,
    pairA: { pairId: 1, label: 'Jugadora 1 / Jugador 1' }, pairB: { pairId: 2, label: 'Jugadora 2 / Jugador 2' },
  }],
});

const renderPage = () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter><EventTournamentAdminPage eventId="220" /></MemoryRouter>
    </QueryClientProvider>,
  );
};

const draft = {
  enabled: true, title: ' Torneo  de 40 ', deadline: '2026-12-01T23:59', fee: '20.00', currency: 'usd', maxPairs: '',
  chicasToWin: '2', rulesText: '', prizeText: ' Premios ', thirdPlace: false,
};

describe('EventTournamentAdminPage (EVT-TOURNAMENT-001)', () => {
  beforeEach(() => {
    getAdminMock.mockReset().mockResolvedValue(tournament());
    saveConfigMock.mockReset().mockResolvedValue(tournament());
    addPairMock.mockReset().mockResolvedValue(tournament());
    pairActionMock.mockReset().mockResolvedValue(tournament());
    drawMock.mockReset().mockResolvedValue(drawn);
    resetDrawMock.mockReset().mockResolvedValue(tournament());
    updateMatchMock.mockReset().mockResolvedValue(drawn);
  });

  it('turns the form into a request, with the deadline at the end of its minute in the event zone', () => {
    expect(tournamentConfigFromDraft(draft, 'America/Guayaquil')).toEqual({
      enabled: true, title: 'Torneo de 40', registrationDeadline: '2026-12-02T04:59:59Z', feeMinor: 2000, currency: 'USD',
      maxPairs: undefined, chicasToWin: 2, rulesText: '', prizeText: 'Premios', thirdPlace: false,
    });
    expect(tournamentConfigFromDraft({ ...draft, deadline: '' }, 'America/Guayaquil')).toMatchObject({ registrationDeadline: undefined });
    expect(tournamentConfigFromDraft({ ...draft, fee: '20,5' }, 'America/Guayaquil')).toMatchObject({ feeMinor: 2050 });
    expect(tournamentConfigFromDraft({ ...draft, fee: 'veinte' }, 'America/Guayaquil')).toMatch(/monto/);
    expect(tournamentConfigFromDraft({ ...draft, title: ' ' }, 'America/Guayaquil')).toMatch(/título/);
    expect(tournamentConfigFromDraft({ ...draft, currency: 'US' }, 'America/Guayaquil')).toMatch(/moneda/);
    expect(tournamentConfigFromDraft({ ...draft, maxPairs: '1' }, 'America/Guayaquil')).toMatch(/máximo/);
    expect(tournamentConfigFromDraft({ ...draft, chicasToWin: '6' }, 'America/Guayaquil')).toMatch(/chicas/);
  });

  it('words refusals by what the organizer was doing', () => {
    const conflict = new ApiError('tournament_state_conflict: nope', 409);
    expect(tournamentAdminError(conflict, 'draw')).toMatch(/al menos dos parejas/);
    expect(tournamentAdminError(conflict, 'reset')).toMatch(/hay resultados/);
    expect(tournamentAdminError(conflict, 'match')).toMatch(/el siguiente ya se jugó/);
    expect(tournamentAdminError(new ApiError('Only the event organizer can manage this event', 403), 'config')).toMatch(/Solo el organizador/);
    expect(tournamentAdminError(new ApiError('tournament_invalid_input: x', 400), 'match')).toMatch(/exactamente una pareja/);
    expect(tournamentAdminError(new Error('offline'), 'pair')).toMatch(/conexión/);
  });

  it('creates the tournament of an event that has none', async () => {
    getAdminMock.mockResolvedValue(null);
    renderPage();
    expect(await screen.findByText(/aún no tiene torneo/)).toBeTruthy();
    expect(screen.queryByRole('heading', { name: 'Parejas' })).toBeNull();
    fireEvent.change(screen.getByLabelText(/Cierre de inscripciones/), { target: { value: '2026-12-01T23:59' } });
    fireEvent.click(screen.getByRole('checkbox', { name: /Mostrar el torneo/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Crear torneo' }));
    await waitFor(() => expect(saveConfigMock).toHaveBeenCalledWith(220, {
      enabled: true, title: 'Torneo de 40', registrationDeadline: '2026-12-02T04:59:59Z', feeMinor: 2000, currency: 'USD',
      maxPairs: undefined, chicasToWin: 2, rulesText: '', prizeText: '', thirdPlace: false,
    }));
    expect((await screen.findByRole('status')).textContent).toContain('Configuración guardada.');
    expect(screen.getByRole('heading', { name: 'Parejas' })).toBeTruthy();
  });

  it('loads the stored configuration and summarises pairs and money', async () => {
    renderPage();
    const summary = await screen.findByLabelText('Resumen del torneo');
    expect(summary.textContent).toBe('InscripcionesVisible al público2 inscritas1 pagada1 pendienteRecaudado USD 20,00');
    expect(screen.getByLabelText<HTMLInputElement>(/Cierre de inscripciones/).value).toBe('2026-12-01T23:59');
    expect(screen.getByLabelText<HTMLInputElement>(/Valor por pareja/).value).toBe('20.00');
    expect(await screen.findByText('Torneo · Quito en lo Alto')).toBeTruthy();
  });

  it('lists contact data and marks payments, withdraws and restores', async () => {
    renderPage();
    const list = await screen.findByRole('list', { name: 'Parejas inscritas' });
    const second = within(list).getByRole('listitem', { name: 'Jugadora 2 / Jugador 2' });
    expect(within(second).getByRole('link', { name: '0991234502' }).getAttribute('href')).toBe('tel:0991234502');
    expect(within(second).getByRole('link', { name: 'WhatsApp' }).getAttribute('href')).toBe('https://wa.me/593991234502');
    fireEvent.click(within(second).getByRole('button', { name: 'Marcar pagado' }));
    await waitFor(() => expect(pairActionMock).toHaveBeenCalledWith(220, 2, 'mark_paid'));
    const first = within(list).getByRole('listitem', { name: 'Jugadora 1 / Jugador 1' });
    await waitFor(() => expect(within(first).getByRole<HTMLButtonElement>('button', { name: 'Retirar' }).disabled).toBe(false));
    fireEvent.click(within(first).getByRole('button', { name: 'Marcar pendiente' }));
    await waitFor(() => expect(pairActionMock).toHaveBeenCalledWith(220, 1, 'mark_unpaid'));
    await waitFor(() => expect(within(first).getByRole<HTMLButtonElement>('button', { name: 'Retirar' }).disabled).toBe(false));
    fireEvent.click(within(first).getByRole('button', { name: 'Retirar' }));
    await waitFor(() => expect(pairActionMock).toHaveBeenCalledWith(220, 1, 'withdraw'));
    const third = within(list).getByRole('listitem', { name: 'Jugadora 3 / Jugador 3' });
    expect(within(third).queryByRole('button', { name: /Marcar/ })).toBeNull();
    await waitFor(() => expect(within(third).getByRole<HTMLButtonElement>('button', { name: 'Restaurar' }).disabled).toBe(false));
    fireEvent.click(within(third).getByRole('button', { name: 'Restaurar' }));
    await waitFor(() => expect(pairActionMock).toHaveBeenCalledWith(220, 3, 'restore'));
  });

  it('adds a walk-in pair and refuses an incomplete one locally', async () => {
    renderPage();
    const form = await screen.findByRole('form', { name: 'Agregar pareja' });
    fireEvent.click(within(form).getByRole('button', { name: 'Agregar pareja' }));
    expect((await screen.findByRole('alert')).textContent).toContain('los dos nombres completos');
    expect(addPairMock).not.toHaveBeenCalled();
    fireEvent.change(within(form).getByLabelText(/Jugador o jugadora 1/), { target: { value: ' Ana Pérez ' } });
    fireEvent.change(within(form).getByLabelText(/Jugador o jugadora 2/), { target: { value: 'Luis Mora' } });
    fireEvent.change(within(form).getByLabelText(/Teléfono de contacto/), { target: { value: '0991234567' } });
    fireEvent.click(within(form).getByRole('checkbox', { name: 'Ya pagó' }));
    fireEvent.click(within(form).getByRole('button', { name: 'Agregar pareja' }));
    await waitFor(() => expect(addPairMock).toHaveBeenCalledWith(220, {
      pairName: '', player1Name: 'Ana Pérez', player2Name: 'Luis Mora', contactPhone: '0991234567', contactEmail: '', paid: true,
    }));
  });

  it('draws paid pairs by default and only after confirming', async () => {
    renderPage();
    const button = await screen.findByRole<HTMLButtonElement>('button', { name: 'Hacer sorteo con 1 pareja' });
    expect(button.disabled).toBe(true);
    fireEvent.click(screen.getByRole('checkbox', { name: 'Incluir parejas con pago pendiente' }));
    fireEvent.click(screen.getByRole('checkbox', { name: /tercer lugar/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Hacer sorteo con 2 parejas' }));
    expect(drawMock).not.toHaveBeenCalled();
    fireEvent.click(await screen.findByRole('button', { name: 'Sortear' }));
    await waitFor(() => expect(drawMock).toHaveBeenCalledWith(220, { includePending: true, thirdPlace: true }));
    expect((await screen.findByLabelText('Llaves del torneo')).textContent).toContain('Jugadora 1 / Jugador 1');
    expect(screen.queryByRole('form', { name: 'Agregar pareja' })).toBeNull();
  });

  it('records a result, assigns a table and explains a refused correction', async () => {
    getAdminMock.mockResolvedValue(drawn);
    renderPage();
    const editor = await screen.findByRole('group', { name: 'Partido: Jugadora 1 / Jugador 1 contra Jugadora 2 / Jugador 2' });
    const save = within(editor).getByRole<HTMLButtonElement>('button', { name: 'Guardar resultado' });
    expect(save.disabled).toBe(true);
    const select = (label: string, value: string) => {
      fireEvent.mouseDown(within(editor).getByLabelText(label));
      fireEvent.click(screen.getByRole('option', { name: value }));
    };
    select('Chicas A', '2');
    select('Chicas B', '2');
    expect(save.disabled).toBe(true);
    select('Chicas B', '1');
    fireEvent.change(within(editor).getByLabelText('Puntos A'), { target: { value: '118' } });
    fireEvent.click(save);
    await waitFor(() => expect(updateMatchMock).toHaveBeenCalledWith(220, 31, { action: 'result', chicasA: 2, chicasB: 1, pointsA: 118, pointsB: undefined }));
    await waitFor(() => expect(save.disabled).toBe(false));
    fireEvent.change(within(editor).getByLabelText('Mesa'), { target: { value: '5' } });
    fireEvent.click(within(editor).getByRole('button', { name: 'Asignar mesa' }));
    await waitFor(() => expect(updateMatchMock).toHaveBeenCalledWith(220, 31, { action: 'table', tableNumber: 5 }));
    updateMatchMock.mockRejectedValue(new ApiError('tournament_state_conflict: The next match was already played; clear it first', 409));
    await waitFor(() => expect(save.disabled).toBe(false));
    fireEvent.click(save);
    expect((await screen.findByRole('alert')).textContent).toContain('el siguiente ya se jugó');
  });

  it('resets the draw after confirming and tells a non-manager why nothing loads', async () => {
    getAdminMock.mockResolvedValue(drawn);
    const view = renderPage();
    fireEvent.click(await screen.findByRole('button', { name: 'Reiniciar sorteo' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Reiniciar' }));
    await waitFor(() => expect(resetDrawMock).toHaveBeenCalledWith(220));
    view.unmount();
    getAdminMock.mockRejectedValue(new ApiError('Only the event organizer can manage this event', 403));
    renderPage();
    expect(await screen.findByText('Solo el organizador o un administrador del evento puede gestionar el torneo.')).toBeTruthy();
    expect(screen.queryByRole('form', { name: 'Configuración del torneo' })).toBeNull();
  });
});
