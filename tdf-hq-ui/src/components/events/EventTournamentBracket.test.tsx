/** @jest-environment jsdom */
import { render, screen, within } from '@testing-library/react';
import type { TournamentMatch } from '../../api/eventTournament';
import EventTournamentBracket, { EventTournamentPodium, tournamentRoundName } from './EventTournamentBracket';

const pair = (pairId: number) => ({ pairId, label: `Pareja ${pairId}` });
const match = (overrides: Partial<TournamentMatch>): TournamentMatch => ({
  matchId: 1, round: 1, position: 0, thirdPlace: false, bye: false, ...overrides,
});

describe('EventTournamentBracket (EVT-TOURNAMENT-001)', () => {
  it('names rounds from the final backwards', () => {
    expect([1, 2, 3, 4, 5].map((round) => tournamentRoundName(round, 5)))
      .toEqual(['Ronda 1', 'Octavos de final', 'Cuartos de final', 'Semifinales', 'Final']);
    expect(tournamentRoundName(1, 1)).toBe('Final');
  });

  it('shows rounds, tables, byes, results, the winner and the third-place match', () => {
    render(<EventTournamentBracket
      rounds={2}
      matches={[
        match({ matchId: 1, position: 0, pairA: pair(1), bye: true, winnerPairId: 1 }),
        match({ matchId: 2, position: 1, pairA: pair(2), pairB: pair(3), chicasA: 2, chicasB: 1, pointsA: 118, pointsB: 96, winnerPairId: 2, tableNumber: 4 }),
        match({ matchId: 3, round: 2, position: 0, pairA: pair(1), pairB: pair(2) }),
        match({ matchId: 4, round: 2, position: 1, thirdPlace: true }),
      ]}
    />);
    const semis = screen.getByRole('region', { name: 'Semifinales' });
    const bye = within(semis).getByTestId('tournament-match-1-0');
    expect(bye.textContent).toContain('Pareja 1');
    expect(bye.textContent).toContain('Pasa directo');
    const played = within(semis).getByTestId('tournament-match-1-1');
    expect(played.textContent).toContain('Mesa 4');
    expect(played.textContent).toContain('Pareja 2✓2 (118)');
    expect(played.textContent).toContain('Pareja 31 (96)');
    const final = screen.getByRole('region', { name: 'Final' });
    expect(within(final).getByTestId('tournament-match-2-0').textContent).toBe('Pareja 1Pareja 2');
    const third = within(final).getByTestId('tournament-match-2-1');
    expect(third.textContent).toBe('Tercer lugarPor definirPor definir');
  });

  it('shows organizer controls only where the caller renders them', () => {
    render(<EventTournamentBracket
      rounds={1}
      matches={[match({ matchId: 9, pairA: pair(1), pairB: pair(2) })]}
      renderMatchActions={(item) => <button type="button">Editar {item.matchId}</button>}
    />);
    expect(screen.getByRole('button', { name: 'Editar 9' })).toBeTruthy();
  });

  it('shows the podium once there is a champion and semi-finalists only without a third place', () => {
    const { rerender, container } = render(<EventTournamentPodium podium={{ semifinalists: [pair(3)] }} />);
    expect(container.textContent).toBe('');
    rerender(<EventTournamentPodium podium={{ champion: pair(1), runnerUp: pair(2), semifinalists: [pair(3), pair(4)] }} />);
    expect(screen.getByLabelText('Podio del torneo').textContent)
      .toBe('Campeones: Pareja 1Segundo lugar: Pareja 2Semifinalistas: Pareja 3 · Pareja 4');
    rerender(<EventTournamentPodium podium={{ champion: pair(1), runnerUp: pair(2), third: pair(3), fourth: pair(4), semifinalists: [pair(3), pair(4)] }} />);
    expect(screen.getByLabelText('Podio del torneo').textContent)
      .toBe('Campeones: Pareja 1Segundo lugar: Pareja 2Tercer lugar: Pareja 3Cuarto lugar: Pareja 4');
  });
});
