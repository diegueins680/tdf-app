import { jest } from '@jest/globals';

const mockGet = jest.fn<(path: string) => Promise<unknown>>();
const mockPost = jest.fn<(path: string, body: unknown) => Promise<unknown>>();
const mockPut = jest.fn<(path: string, body: unknown) => Promise<unknown>>();
const mockPatch = jest.fn<(path: string, body: unknown) => Promise<unknown>>();
const mockDel = jest.fn<(path: string) => Promise<unknown>>();

jest.unstable_mockModule('./client', () => ({
  get: (path: string) => mockGet(path),
  post: (path: string, body: unknown) => mockPost(path, body),
  put: (path: string, body: unknown) => mockPut(path, body),
  patch: (path: string, body: unknown) => mockPatch(path, body),
  del: (path: string) => mockDel(path),
}));

const { EventTournamentAPI, tournamentErrorCode } = await import('./eventTournament');

describe('EventTournamentAPI (EVT-TOURNAMENT-001)', () => {
  beforeEach(() => {
    jest.clearAllMocks();
    mockGet.mockResolvedValue({ tournament: null });
    mockPost.mockResolvedValue({});
    mockPut.mockResolvedValue({});
    mockPatch.mockResolvedValue({});
    mockDel.mockResolvedValue({});
  });

  it('reads the public tournament without credentials in the path and unwraps the envelope', async () => {
    await expect(EventTournamentAPI.getPublic(220)).resolves.toBeNull();
    expect(mockGet).toHaveBeenCalledWith('/public/events/220/tournament');
    mockGet.mockResolvedValue({ tournament: { eventId: 220, title: 'Torneo de 40' } });
    await expect(EventTournamentAPI.getPublic(220)).resolves.toMatchObject({ title: 'Torneo de 40' });
  });

  it('omits blank optional sign-up fields instead of sending them empty', async () => {
    await EventTournamentAPI.signUp(220, {
      pairName: '', player1Name: 'Ana Pérez', player2Name: 'Luis Mora', contactPhone: '0991234567', contactEmail: '', termsAccepted: true,
    });
    expect(mockPost).toHaveBeenCalledWith('/public/events/220/tournament/registrations', {
      player1Name: 'Ana Pérez', player2Name: 'Luis Mora', contactPhone: '0991234567', termsAccepted: true,
    });
  });

  it('addresses the organizer routes of the event', async () => {
    await EventTournamentAPI.getAdmin(220);
    await EventTournamentAPI.saveConfig(220, {
      enabled: true, title: 'Torneo de 40', feeMinor: 2000, currency: 'USD', chicasToWin: 2, thirdPlace: false, rulesText: '', prizeText: '',
    });
    await EventTournamentAPI.addPair(220, { player1Name: 'Ana', player2Name: 'Luis', contactPhone: '0991234567', paid: false, pairName: '' });
    await EventTournamentAPI.pairAction(220, 7, 'mark_paid');
    await EventTournamentAPI.draw(220, { includePending: false, thirdPlace: true });
    await EventTournamentAPI.resetDraw(220);
    await EventTournamentAPI.updateMatch(220, 31, { action: 'result', chicasA: 2, chicasB: 0 });
    await EventTournamentAPI.updateMatch(220, 31, { action: 'table' });
    expect(mockGet).toHaveBeenCalledWith('/social-events/events/220/tournament');
    expect(mockPut).toHaveBeenCalledWith('/social-events/events/220/tournament', {
      enabled: true, title: 'Torneo de 40', feeMinor: 2000, currency: 'USD', chicasToWin: 2, thirdPlace: false,
    });
    expect(mockPost).toHaveBeenCalledWith('/social-events/events/220/tournament/pairs', {
      player1Name: 'Ana', player2Name: 'Luis', contactPhone: '0991234567', paid: false,
    });
    expect(mockPatch).toHaveBeenCalledWith('/social-events/events/220/tournament/pairs/7', { action: 'mark_paid' });
    expect(mockPost).toHaveBeenCalledWith('/social-events/events/220/tournament/draw', { includePending: false, thirdPlace: true });
    expect(mockDel).toHaveBeenCalledWith('/social-events/events/220/tournament/draw');
    expect(mockPatch).toHaveBeenCalledWith('/social-events/events/220/tournament/matches/31', { action: 'result', chicasA: 2, chicasB: 0 });
    expect(mockPatch).toHaveBeenCalledWith('/social-events/events/220/tournament/matches/31', { action: 'table' });
  });

  it('refuses an event id that is not a positive integer before any request', () => {
    expect(() => EventTournamentAPI.signUp(0, {
      player1Name: 'Ana', player2Name: 'Luis', contactPhone: '0991234567', termsAccepted: true,
    })).toThrow('eventId must be a positive integer.');
    expect(mockPost).not.toHaveBeenCalled();
  });

  it('extracts the stable refusal code', () => {
    expect(tournamentErrorCode('tournament_full: The tournament has no places left')).toBe('tournament_full');
    expect(tournamentErrorCode('Event not found')).toBeNull();
  });
});
