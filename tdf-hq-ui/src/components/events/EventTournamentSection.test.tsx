/** @jest-environment jsdom */
import { jest } from '@jest/globals';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import { ApiError } from '../../api/client';
import type { PublicTournament, TournamentSignupRequest, TournamentSignupResponse } from '../../api/eventTournament';

const getPublicMock = jest.fn<(eventId: number) => Promise<PublicTournament | null>>();
const signUpMock = jest.fn<(eventId: number, payload: TournamentSignupRequest) => Promise<TournamentSignupResponse>>();

jest.unstable_mockModule('../../api/eventTournament', () => ({
  EventTournamentAPI: {
    getPublic: (eventId: number) => getPublicMock(eventId),
    signUp: (eventId: number, payload: TournamentSignupRequest) => signUpMock(eventId, payload),
  },
  tournamentErrorCode: (message: string) => /^(tournament_[a-z_]+):/.exec(message)?.[1] ?? null,
  tournamentPublicQueryKey: (eventId: number) => ['event-tournament-public', eventId],
}));

const {
  default: EventTournamentSection,
  formatTournamentDeadline,
  formatTournamentFee,
  tournamentSignupError,
  validateTournamentSignup,
} = await import('./EventTournamentSection');

const tournament = (overrides: Partial<PublicTournament> = {}): PublicTournament => ({
  eventId: 220, title: 'Torneo de 40', status: 'registration', registrationOpen: true, closedReason: null,
  registrationDeadline: '2026-12-02T04:59:59Z', feeMinor: 2000, currency: 'USD', maxPairs: 16, pairsRegistered: 3,
  placesLeft: 13, chicasToWin: 2, rulesText: null, prizeText: 'Premios para los ganadores', thirdPlace: false,
  rounds: 0, matches: [], podium: null, ...overrides,
});

const renderSection = (props: { canManage?: boolean; eventId?: string } = {}) => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false, gcTime: 0 } } });
  return render(
    <QueryClientProvider client={client}>
      <MemoryRouter>
        <EventTournamentSection eventId={props.eventId ?? '220'} timeZone="America/Guayaquil" canManage={props.canManage} />
      </MemoryRouter>
    </QueryClientProvider>,
  );
};

const fill = (label: RegExp | string, value: string) => {
  fireEvent.change(screen.getByLabelText(label), { target: { value } });
};

const fillValidPair = () => {
  fill(/Jugador o jugadora 1/, ' Ana  Pérez ');
  fill(/Jugador o jugadora 2/, 'Luis Mora');
  fill(/Teléfono o WhatsApp/, '099 123 4567');
  fireEvent.click(screen.getByRole('checkbox'));
};

describe('EventTournamentSection (EVT-TOURNAMENT-001)', () => {
  beforeEach(() => {
    getPublicMock.mockReset().mockResolvedValue(tournament());
    signUpMock.mockReset().mockResolvedValue({
      code: 'T-7KQ2M9PX', label: 'Ana Pérez / Luis Mora', title: 'Torneo de 40', paymentStatus: 'pending', feeMinor: 2000, currency: 'USD',
    });
  });

  it('formats the fee and the deadline in the event time zone', () => {
    expect(formatTournamentFee(2000, 'USD')).toBe('USD 20,00');
    expect(formatTournamentDeadline('2026-12-02T04:59:59Z', 'America/Guayaquil')).toBe('1 de diciembre, 23:59');
    expect(formatTournamentDeadline(null)).toBeNull();
    expect(formatTournamentDeadline('nope')).toBeNull();
  });

  it('validates the pair before sending', () => {
    const valid = { pairName: '', player1Name: 'Ana Pérez', player2Name: 'Luis Mora', contactPhone: '+593 99 123 4567', contactEmail: '', termsAccepted: true };
    expect(validateTournamentSignup(valid)).toEqual({});
    expect(Object.keys(validateTournamentSignup({ ...valid, player1Name: 'A', contactPhone: '123', contactEmail: 'nope', termsAccepted: false })).sort())
      .toEqual(['contactEmail', 'contactPhone', 'player1Name', 'termsAccepted']);
    expect(validateTournamentSignup({ ...valid, player2Name: ' ana  pérez ' }).player2Name).toBe('Una pareja necesita dos personas distintas.');
    expect(validateTournamentSignup({ ...valid, pairName: 'x'.repeat(61) }).pairName).toBe('Máximo 60 caracteres.');
  });

  it('renders nothing for an event without a public tournament', async () => {
    getPublicMock.mockResolvedValue(null);
    const { container } = renderSection();
    await waitFor(() => expect(getPublicMock).toHaveBeenCalledWith(220));
    expect(container.textContent).toBe('');
  });

  it('does not query for a malformed event id', () => {
    const { container } = renderSection({ eventId: 'abc' });
    expect(getPublicMock).not.toHaveBeenCalled();
    expect(container.textContent).toBe('');
  });

  it('keeps unpublished extras off the public page even for organizers', async () => {
    getPublicMock.mockResolvedValue(null);
    renderSection({ canManage: true });
    await waitFor(() => expect(getPublicMock).toHaveBeenCalledWith(220));
    expect(screen.queryByRole('heading', { name: 'Extras del evento' })).toBeNull();
    expect(screen.queryByRole('link')).toBeNull();
  });

  it('groups the published tournament and its management link under event extras', async () => {
    renderSection({ canManage: true });
    const extras = await screen.findByRole('region', { name: 'Extras del evento' });
    const link = await screen.findByRole('link', { name: 'Administrar torneo' });
    expect(extras.contains(link)).toBe(true);
    expect(link.getAttribute('href')).toBe('/social/eventos/220?torneo=1');
  });

  it('states the fee, the deadline, the places and how the fee is paid', async () => {
    renderSection();
    const section = await screen.findByRole('region', { name: 'Torneo de 40' });
    expect(section.textContent).toContain('USD 20,00 por pareja');
    expect(section.textContent).toContain('Inscripciones hasta el 1 de diciembre, 23:59');
    expect(section.textContent).toContain('3 parejas inscritas');
    expect(section.textContent).toContain('13 cupos disponibles');
    expect(section.textContent).toContain('Premios para los ganadores');
    expect(section.textContent).toContain('No se paga en línea: se paga al organizador, por transferencia o en la puerta');
    expect(screen.queryByRole('link', { name: 'Administrar torneo' })).toBeNull();
  });

  it('shows what is missing and sends nothing until the form is valid', async () => {
    renderSection();
    fireEvent.click(await screen.findByRole('button', { name: 'Inscribir pareja' }));
    expect(screen.getAllByText('Escribe el nombre completo.')).toHaveLength(2);
    expect(screen.getByText('Escribe un teléfono válido, por ejemplo 099 123 4567.')).toBeTruthy();
    expect(screen.getByText('Debes aceptar las condiciones del torneo.')).toBeTruthy();
    expect(signUpMock).not.toHaveBeenCalled();
  });

  it('sends the trimmed pair and confirms with the code and the payment note', async () => {
    renderSection();
    await screen.findByRole('button', { name: 'Inscribir pareja' });
    fillValidPair();
    fireEvent.click(screen.getByRole('button', { name: 'Inscribir pareja' }));
    await waitFor(() => expect(signUpMock).toHaveBeenCalledWith(220, {
      pairName: '', player1Name: 'Ana Pérez', player2Name: 'Luis Mora', contactPhone: '099 123 4567', contactEmail: '', termsAccepted: true,
    }));
    const status = await screen.findByRole('status');
    expect(status.textContent).toContain('¡Pareja inscrita! Ana Pérez / Luis Mora');
    expect(status.textContent).toContain('T-7KQ2M9PX');
    expect(status.textContent).toContain('USD 20,00 por pareja');
    expect(screen.getByLabelText<HTMLInputElement>(/Jugador o jugadora 1/).value).toBe('');
    await waitFor(() => expect(getPublicMock).toHaveBeenCalledTimes(2));
  });

  it('explains a refusal in Spanish and keeps what was typed', async () => {
    signUpMock.mockRejectedValue(new ApiError('tournament_duplicate_pair: This pair is already registered', 409));
    renderSection();
    await screen.findByRole('button', { name: 'Inscribir pareja' });
    fillValidPair();
    fireEvent.click(screen.getByRole('button', { name: 'Inscribir pareja' }));
    expect(await screen.findByText('Esta pareja ya está inscrita con ese teléfono.')).toBeTruthy();
    expect(screen.getByLabelText<HTMLInputElement>(/Jugador o jugadora 2/).value).toBe('Luis Mora');
    expect(tournamentSignupError(new ApiError('tournament_full: no places', 409))).toBe('Ya no quedan cupos para este torneo.');
    expect(tournamentSignupError(new ApiError('tournament_rate_limited: slow down', 429))).toMatch(/demasiadas inscripciones/);
    expect(tournamentSignupError(new Error('offline'))).toMatch(/Revisa tu conexión/);
  });

  it.each([
    ['deadline', 'registration', 'Las inscripciones ya cerraron.'],
    ['full', 'registration', 'Ya no quedan cupos para este torneo.'],
    ['drawn', 'drawn', 'Las inscripciones cerraron y el sorteo ya está hecho.'],
    ['drawn', 'finished', 'El torneo terminó.'],
  ] as const)('replaces the form when registration is closed (%s, %s)', async (closedReason, status, message) => {
    getPublicMock.mockResolvedValue(tournament({ registrationOpen: false, closedReason, status }));
    renderSection();
    expect(await screen.findByText(message)).toBeTruthy();
    expect(screen.queryByRole('button', { name: 'Inscribir pareja' })).toBeNull();
  });

  it('shows the bracket and the podium once drawn', async () => {
    getPublicMock.mockResolvedValue(tournament({
      registrationOpen: false, closedReason: 'drawn', status: 'finished', rounds: 1,
      matches: [{
        matchId: 1, round: 1, position: 0, thirdPlace: false, bye: false, tableNumber: 2,
        pairA: { pairId: 1, label: 'Los Compadres' }, pairB: { pairId: 2, label: 'Ana Pérez / Luis Mora' },
        chicasA: 2, chicasB: 1, winnerPairId: 1,
      }],
      podium: { champion: { pairId: 1, label: 'Los Compadres' }, runnerUp: { pairId: 2, label: 'Ana Pérez / Luis Mora' }, semifinalists: [] },
    }));
    renderSection();
    expect((await screen.findByLabelText('Podio del torneo')).textContent).toContain('Campeones: Los Compadres');
    expect(screen.getByLabelText('Llaves del torneo').textContent).toContain('Mesa 2');
  });
});
