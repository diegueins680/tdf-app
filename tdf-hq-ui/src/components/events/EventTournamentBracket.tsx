import type { ReactNode } from 'react';
import { Box, Chip, Paper, Stack, Typography } from '@mui/material';
import EmojiEventsIcon from '@mui/icons-material/EmojiEvents';
import type { TournamentMatch, TournamentPairLabel, TournamentPodium } from '../../api/eventTournament';

/** "Final", "Semifinales", "Cuartos de final"… counted from the last round. */
export const tournamentRoundName = (round: number, rounds: number): string => {
  switch (rounds - round) {
    case 0: return 'Final';
    case 1: return 'Semifinales';
    case 2: return 'Cuartos de final';
    case 3: return 'Octavos de final';
    default: return `Ronda ${round}`;
  }
};

interface MatchSideProps {
  pair?: TournamentPairLabel | null;
  chicas?: number | null;
  points?: number | null;
  winner: boolean;
  placeholder: string;
}

function MatchSide({ pair, chicas, points, winner, placeholder }: MatchSideProps) {
  return (
    <Stack direction="row" alignItems="center" justifyContent="space-between" gap={1}>
      <Typography
        fontWeight={winner ? 800 : 500}
        color={pair ? 'text.primary' : 'text.secondary'}
        sx={{ minWidth: 0, overflowWrap: 'anywhere' }}
      >
        {pair?.label ?? placeholder}
        {winner && <Box component="span" sx={{ ml: 0.5 }} aria-label="ganadora">✓</Box>}
      </Typography>
      {typeof chicas === 'number' && (
        <Typography fontWeight={winner ? 800 : 500} sx={{ flexShrink: 0 }}>
          {chicas}
          {typeof points === 'number' && (
            <Typography component="span" variant="caption" color="text.secondary"> ({points})</Typography>
          )}
        </Typography>
      )}
    </Stack>
  );
}

interface EventTournamentBracketProps {
  matches: TournamentMatch[];
  rounds: number;
  /** Organizer controls shown under a match. */
  renderMatchActions?: (match: TournamentMatch) => ReactNode;
}

/**
 * EVT-TOURNAMENT-001: the bracket by rounds. Columns side by side on wide
 * screens, one round under another on a phone.
 */
export default function EventTournamentBracket({ matches, rounds, renderMatchActions }: EventTournamentBracketProps) {
  const roundNumbers = Array.from({ length: rounds }, (_, index) => index + 1);
  const bracketMatches = (round: number) =>
    matches.filter((match) => match.round === round && !match.thirdPlace).sort((a, b) => a.position - b.position);
  const thirdPlace = matches.find((match) => match.thirdPlace);

  const card = (match: TournamentMatch, heading?: string) => (
    <Paper
      key={match.matchId}
      variant="outlined"
      data-testid={`tournament-match-${match.round}-${match.position}`}
      sx={{ p: 1.5, borderRadius: 2 }}
    >
      <Stack spacing={0.75}>
        {(heading ?? match.tableNumber ?? match.bye) && (
          <Stack direction="row" gap={1} alignItems="center" flexWrap="wrap">
            {heading && <Typography variant="caption" fontWeight={700}>{heading}</Typography>}
            {typeof match.tableNumber === 'number' && <Chip size="small" label={`Mesa ${match.tableNumber}`} />}
            {match.bye && <Chip size="small" variant="outlined" label="Pasa directo" />}
          </Stack>
        )}
        <MatchSide
          pair={match.pairA}
          chicas={match.chicasA}
          points={match.pointsA}
          winner={!match.bye && match.winnerPairId != null && match.winnerPairId === match.pairA?.pairId}
          placeholder="Por definir"
        />
        {!match.bye && (
          <MatchSide
            pair={match.pairB}
            chicas={match.chicasB}
            points={match.pointsB}
            winner={match.winnerPairId != null && match.winnerPairId === match.pairB?.pairId}
            placeholder="Por definir"
          />
        )}
        {renderMatchActions?.(match)}
      </Stack>
    </Paper>
  );

  return (
    <Box
      aria-label="Llaves del torneo"
      sx={{
        display: 'grid',
        gap: 2,
        gridTemplateColumns: { xs: '1fr', md: `repeat(${Math.max(rounds, 1)}, minmax(220px, 1fr))` },
        overflowX: { md: 'auto' },
      }}
    >
      {roundNumbers.map((round) => (
        <Stack key={round} spacing={1.5} component="section" aria-label={tournamentRoundName(round, rounds)}>
          <Typography variant="subtitle1" component="h4" fontWeight={800}>
            {tournamentRoundName(round, rounds)}
          </Typography>
          {bracketMatches(round).map((match) => card(match))}
          {round === rounds && thirdPlace && card(thirdPlace, 'Tercer lugar')}
        </Stack>
      ))}
    </Box>
  );
}

/** Champion, runner-up and the rest of the podium, once matches decide them. */
export function EventTournamentPodium({ podium }: { podium?: TournamentPodium | null }) {
  if (!podium?.champion) return null;
  const semifinalists = podium.third ? [] : podium.semifinalists;
  return (
    <Paper variant="outlined" sx={{ p: 2, borderRadius: 2 }} aria-label="Podio del torneo">
      <Stack spacing={0.5}>
        <Stack direction="row" alignItems="center" gap={1}>
          <EmojiEventsIcon color="warning" />
          <Typography variant="h6" component="h4" fontWeight={800}>Campeones: {podium.champion.label}</Typography>
        </Stack>
        {podium.runnerUp && <Typography>Segundo lugar: {podium.runnerUp.label}</Typography>}
        {podium.third && <Typography>Tercer lugar: {podium.third.label}</Typography>}
        {podium.fourth && <Typography>Cuarto lugar: {podium.fourth.label}</Typography>}
        {semifinalists.length > 0 && (
          <Typography>Semifinalistas: {semifinalists.map((pair) => pair.label).join(' · ')}</Typography>
        )}
      </Stack>
    </Paper>
  );
}
