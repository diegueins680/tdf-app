import { useState, type FormEvent } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Box,
  Button,
  Checkbox,
  Chip,
  FormControlLabel,
  Paper,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { ApiError } from '../../api/client';
import {
  EventTournamentAPI,
  tournamentErrorCode,
  tournamentPublicQueryKey,
  type PublicTournament,
  type TournamentSignupResponse,
} from '../../api/eventTournament';
import { formatInEventTimeZone } from '../../utils/dateTime';
import EventTournamentBracket, { EventTournamentPodium } from './EventTournamentBracket';

export const formatTournamentFee = (feeMinor: number, currency: string): string => {
  try {
    return new Intl.NumberFormat('es-EC', { style: 'currency', currency, currencyDisplay: 'code' })
      .format(feeMinor / 100)
      .split(String.fromCharCode(160)).join(' ');
  } catch {
    return `${currency} ${(feeMinor / 100).toFixed(2)}`;
  }
};

export const formatTournamentDeadline = (value: string | null | undefined, timeZone?: string | null): string | null => {
  if (!value) return null;
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return null;
  // Two parts, so the wording does not depend on the browser's joiner ("," or "a las").
  const zone = timeZone ?? 'America/Guayaquil';
  const day = formatInEventTimeZone(date, 'es-EC', zone, { day: 'numeric', month: 'long' });
  const time = formatInEventTimeZone(date, 'es-EC', zone, { hour: '2-digit', minute: '2-digit', hour12: false });
  return `${day}, ${time}`;
};

export const tournamentPaymentNote = (tournament: Pick<PublicTournament, 'feeMinor' | 'currency'>): string =>
  tournament.feeMinor > 0
    ? `La inscripción cuesta ${formatTournamentFee(tournament.feeMinor, tournament.currency)} por pareja. No se paga en línea: se paga al organizador, por transferencia o en la puerta, y el organizador confirma el pago.`
    : 'La inscripción no tiene costo.';

const closedMessage = (tournament: PublicTournament): string => {
  switch (tournament.closedReason) {
    case 'deadline': return 'Las inscripciones ya cerraron.';
    case 'full': return 'Ya no quedan cupos para este torneo.';
    case 'drawn': return tournament.status === 'finished' ? 'El torneo terminó.' : 'Las inscripciones cerraron y el sorteo ya está hecho.';
    default: return 'Las inscripciones no están abiertas.';
  }
};

export const tournamentSignupError = (error: unknown): string => {
  if (!(error instanceof ApiError)) return 'No se pudo enviar la inscripción. Revisa tu conexión e inténtalo de nuevo.';
  switch (tournamentErrorCode(error.message)) {
    case 'tournament_duplicate_pair': return 'Esta pareja ya está inscrita con ese teléfono.';
    case 'tournament_full': return 'Ya no quedan cupos para este torneo.';
    case 'tournament_registration_closed': return 'Las inscripciones ya cerraron.';
    case 'tournament_rate_limited': return 'Hay demasiadas inscripciones en este momento. Inténtalo de nuevo más tarde.';
    case 'tournament_terms_required': return 'Debes aceptar las condiciones del torneo.';
    case 'tournament_invalid_input': return 'Revisa los datos: dos nombres completos distintos y un teléfono válido.';
    default: return 'No se pudo enviar la inscripción. Inténtalo de nuevo.';
  }
};

interface SignupDraft {
  pairName: string;
  player1Name: string;
  player2Name: string;
  contactPhone: string;
  contactEmail: string;
  termsAccepted: boolean;
}

const emptyDraft: SignupDraft = {
  pairName: '', player1Name: '', player2Name: '', contactPhone: '', contactEmail: '', termsAccepted: false,
};

const collapse = (value: string): string => value.trim().replace(/\s+/g, ' ');

/** The same bounds the server applies, so most mistakes are caught before sending. */
export const validateTournamentSignup = (draft: SignupDraft): Partial<Record<keyof SignupDraft, string>> => {
  const errors: Partial<Record<keyof SignupDraft, string>> = {};
  const player1 = collapse(draft.player1Name);
  const player2 = collapse(draft.player2Name);
  const nameError = (name: string): string | undefined =>
    name.length < 2 ? 'Escribe el nombre completo.' : name.length > 80 ? 'Máximo 80 caracteres.' : undefined;
  const first = nameError(player1);
  const second = nameError(player2)
    ?? (player1.toLowerCase() === player2.toLowerCase() ? 'Una pareja necesita dos personas distintas.' : undefined);
  if (first) errors.player1Name = first;
  if (second) errors.player2Name = second;
  if (collapse(draft.pairName).length > 60) errors.pairName = 'Máximo 60 caracteres.';
  const phone = draft.contactPhone.trim();
  const digits = phone.replace(/\D/g, '').length;
  if (!/^\+?[0-9 ().-]+$/.test(phone) || digits < 7 || digits > 15) {
    errors.contactPhone = 'Escribe un teléfono válido, por ejemplo 099 123 4567.';
  }
  const email = draft.contactEmail.trim();
  if (email && !/^[^\s@]+@[^\s@.]+(\.[^\s@.]+)+$/.test(email)) errors.contactEmail = 'Escribe un correo válido o déjalo vacío.';
  if (!draft.termsAccepted) errors.termsAccepted = 'Debes aceptar las condiciones del torneo.';
  return errors;
};

interface EventTournamentSectionProps {
  eventId: string;
  timeZone?: string | null;
  canManage?: boolean;
}

/**
 * EVT-TOURNAMENT-001: the tournament block of the public event page: what it
 * costs and until when, the sign-up form for a pair, and the bracket once the
 * organizer draws it. Renders nothing for an event without a public tournament.
 */
export default function EventTournamentSection({ eventId, timeZone, canManage = false }: EventTournamentSectionProps) {
  const numericEventId = Number(eventId);
  const validEventId = /^[1-9][0-9]{0,17}$/.test(eventId);
  const queryClient = useQueryClient();
  const [draft, setDraft] = useState<SignupDraft>(emptyDraft);
  const [touched, setTouched] = useState(false);
  const [confirmation, setConfirmation] = useState<TournamentSignupResponse | null>(null);

  const tournamentQuery = useQuery({
    queryKey: tournamentPublicQueryKey(numericEventId),
    queryFn: () => EventTournamentAPI.getPublic(numericEventId),
    enabled: validEventId,
    retry: false,
    staleTime: 30_000,
  });
  const signUp = useMutation({
    mutationFn: () => EventTournamentAPI.signUp(numericEventId, {
      pairName: collapse(draft.pairName),
      player1Name: collapse(draft.player1Name),
      player2Name: collapse(draft.player2Name),
      contactPhone: draft.contactPhone.trim(),
      contactEmail: draft.contactEmail.trim(),
      termsAccepted: draft.termsAccepted,
    }),
    onSuccess: (response) => {
      setConfirmation(response);
      setDraft(emptyDraft);
      setTouched(false);
      void queryClient.invalidateQueries({ queryKey: tournamentPublicQueryKey(numericEventId) });
    },
    onError: () => {
      void queryClient.invalidateQueries({ queryKey: tournamentPublicQueryKey(numericEventId) });
    },
  });

  const tournament = tournamentQuery.data ?? null;
  const managePath = `/social/eventos/${encodeURIComponent(eventId)}?torneo=1`;
  if (!tournament) {
    if (!canManage || !validEventId) return null;
    return (
      <Paper sx={{ p: { xs: 2, md: 3 }, bgcolor: 'action.hover', borderRadius: 3 }} elevation={0}>
        <Stack direction="row" alignItems="center" justifyContent="space-between" gap={2} flexWrap="wrap">
          <Typography color="text.secondary">Este evento no tiene un torneo visible para el público.</Typography>
          <Button component={RouterLink} to={managePath} variant="outlined">Administrar torneo</Button>
        </Stack>
      </Paper>
    );
  }

  const errors = validateTournamentSignup(draft);
  const visibleErrors = touched ? errors : {};
  const deadline = formatTournamentDeadline(tournament.registrationDeadline, timeZone);
  const set = (field: keyof SignupDraft) => (event: { target: { value: string } }) => {
    setDraft((current) => ({ ...current, [field]: event.target.value }));
  };
  const submit = (event: FormEvent) => {
    event.preventDefault();
    setTouched(true);
    if (Object.keys(errors).length > 0 || signUp.isPending) return;
    signUp.mutate();
  };

  return (
    <Paper
      component="section"
      aria-label={tournament.title}
      sx={{ p: { xs: 2, md: 3 }, bgcolor: 'action.hover', borderRadius: 3 }}
      elevation={0}
    >
      <Stack spacing={2}>
        <Stack direction="row" alignItems="center" justifyContent="space-between" gap={2} flexWrap="wrap">
          <Typography variant="h5" component="h2" fontWeight={800}>{tournament.title}</Typography>
          {canManage && <Button component={RouterLink} to={managePath} variant="outlined">Administrar torneo</Button>}
        </Stack>
        <Stack direction="row" gap={1} flexWrap="wrap">
          <Chip label={tournament.feeMinor > 0 ? `${formatTournamentFee(tournament.feeMinor, tournament.currency)} por pareja` : 'Inscripción gratuita'} />
          {deadline && <Chip variant="outlined" label={`Inscripciones hasta el ${deadline}`} />}
          <Chip variant="outlined" label={`${tournament.pairsRegistered} pareja${tournament.pairsRegistered === 1 ? '' : 's'} inscrita${tournament.pairsRegistered === 1 ? '' : 's'}`} />
          {typeof tournament.placesLeft === 'number' && tournament.registrationOpen && (
            <Chip variant="outlined" color="success" label={`${tournament.placesLeft} cupo${tournament.placesLeft === 1 ? '' : 's'} disponible${tournament.placesLeft === 1 ? '' : 's'}`} />
          )}
        </Stack>
        <Typography color="text.secondary">
          Torneo por parejas a eliminación directa. Gana el partido la pareja que llega primero a {tournament.chicasToWin} chica{tournament.chicasToWin === 1 ? '' : 's'}.
        </Typography>
        {tournament.prizeText && <Typography><strong>Premios:</strong> {tournament.prizeText}</Typography>}
        {tournament.rulesText && (
          <Typography sx={{ whiteSpace: 'pre-line' }}><strong>Reglas:</strong> {tournament.rulesText}</Typography>
        )}

        {confirmation && (
          <Alert severity="success" role="status" onClose={() => setConfirmation(null)}>
            <Typography fontWeight={800}>¡Pareja inscrita! {confirmation.label}</Typography>
            <Typography>Código de inscripción: <strong>{confirmation.code}</strong>. Guárdalo y muéstralo al organizador.</Typography>
            <Typography>{tournamentPaymentNote(confirmation)}</Typography>
          </Alert>
        )}

        {tournament.registrationOpen ? (
          <Box component="form" noValidate onSubmit={submit} aria-label="Inscripción de pareja">
            <Stack spacing={1.5}>
              <Typography variant="h6" component="h3" fontWeight={800}>
                {confirmation ? 'Inscribir otra pareja' : 'Inscribe a tu pareja'}
              </Typography>
              <Typography color="text.secondary">{tournamentPaymentNote(tournament)}</Typography>
              <TextField
                label="Jugador o jugadora 1 (nombre completo)" required value={draft.player1Name} onChange={set('player1Name')}
                error={Boolean(visibleErrors.player1Name)} helperText={visibleErrors.player1Name} autoComplete="name"
                slotProps={{ htmlInput: { maxLength: 80 } }}
              />
              <TextField
                label="Jugador o jugadora 2 (nombre completo)" required value={draft.player2Name} onChange={set('player2Name')}
                error={Boolean(visibleErrors.player2Name)} helperText={visibleErrors.player2Name} autoComplete="off"
                slotProps={{ htmlInput: { maxLength: 80 } }}
              />
              <TextField
                label="Nombre de la pareja (opcional)" value={draft.pairName} onChange={set('pairName')}
                error={Boolean(visibleErrors.pairName)} helperText={visibleErrors.pairName ?? 'Así aparecerán en las llaves.'}
                autoComplete="off" slotProps={{ htmlInput: { maxLength: 60 } }}
              />
              <TextField
                label="Teléfono o WhatsApp de contacto" required type="tel" value={draft.contactPhone} onChange={set('contactPhone')}
                error={Boolean(visibleErrors.contactPhone)}
                helperText={visibleErrors.contactPhone ?? 'Solo lo ve el organizador.'}
                autoComplete="tel" slotProps={{ htmlInput: { maxLength: 32, inputMode: 'tel' } }}
              />
              <TextField
                label="Correo (opcional)" type="email" value={draft.contactEmail} onChange={set('contactEmail')}
                error={Boolean(visibleErrors.contactEmail)} helperText={visibleErrors.contactEmail}
                autoComplete="email" slotProps={{ htmlInput: { maxLength: 254 } }}
              />
              <FormControlLabel
                control={(
                  <Checkbox
                    checked={draft.termsAccepted}
                    onChange={(event) => setDraft((current) => ({ ...current, termsAccepted: event.target.checked }))}
                  />
                )}
                label="Aceptamos las reglas del torneo, que nuestros nombres aparezcan en las llaves públicas y que la inscripción queda confirmada cuando el organizador registra el pago."
              />
              {visibleErrors.termsAccepted && <Typography color="error" variant="body2">{visibleErrors.termsAccepted}</Typography>}
              {signUp.isError && <Alert severity="error">{tournamentSignupError(signUp.error)}</Alert>}
              <Button type="submit" variant="contained" size="large" disabled={signUp.isPending} sx={{ minHeight: 48, alignSelf: { sm: 'flex-start' } }}>
                {signUp.isPending ? 'Enviando…' : 'Inscribir pareja'}
              </Button>
            </Stack>
          </Box>
        ) : (
          <Alert severity="info">{closedMessage(tournament)}</Alert>
        )}

        {tournament.matches.length > 0 && (
          <Stack spacing={2}>
            <Typography variant="h6" component="h3" fontWeight={800}>Llaves</Typography>
            <EventTournamentPodium podium={tournament.podium} />
            <EventTournamentBracket matches={tournament.matches} rounds={tournament.rounds} />
          </Stack>
        )}
      </Stack>
    </Paper>
  );
}
