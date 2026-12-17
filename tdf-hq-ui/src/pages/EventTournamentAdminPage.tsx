import { useEffect, useState, type FormEvent } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Alert,
  Button,
  Card,
  CardContent,
  Checkbox,
  Chip,
  Divider,
  FormControlLabel,
  Link,
  MenuItem,
  Stack,
  Switch,
  TextField,
  Typography,
} from '@mui/material';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import { Link as RouterLink } from 'react-router-dom';
import { DateTime } from 'luxon';
import { ApiError } from '../api/client';
import {
  EventTournamentAPI,
  tournamentAdminQueryKey,
  tournamentErrorCode,
  tournamentPublicQueryKey,
  type AdminTournament,
  type AdminTournamentPair,
  type TournamentConfig,
  type TournamentMatch,
  type TournamentMatchUpdate,
  type TournamentPairAction,
} from '../api/eventTournament';
import { SocialEventsAPI } from '../api/socialEvents';
import { firstNonEmptyString } from '../utils/stringValues';
import ConfirmDialog from '../components/ConfirmDialog';
import PageShell from '../components/PageShell';
import EventTournamentBracket, { EventTournamentPodium } from '../components/events/EventTournamentBracket';
import { formatTournamentFee } from '../components/events/EventTournamentSection';

const DEFAULT_ZONE = 'America/Guayaquil';
const LOCAL_FORMAT = "yyyy-LL-dd'T'HH:mm";

type TournamentTask = 'config' | 'pair' | 'draw' | 'reset' | 'match';

/** Organizer-facing text for a refusal, by what was being attempted. */
export const tournamentAdminError = (error: unknown, task: TournamentTask): string => {
  if (!(error instanceof ApiError)) return 'No se pudo completar la acción. Revisa tu conexión e inténtalo de nuevo.';
  if (error.status === 401 || error.status === 403) return 'Solo el organizador o un administrador del evento puede gestionar el torneo.';
  switch (tournamentErrorCode(error.message)) {
    case 'tournament_duplicate_pair': return 'Esa pareja ya está inscrita con ese teléfono.';
    case 'tournament_full': return 'No quedan cupos. Sube el máximo de parejas en la configuración.';
    case 'tournament_invalid_input':
      return task === 'match'
        ? 'Resultado no válido: exactamente una pareja debe llegar a las chicas necesarias para ganar.'
        : 'Revisa los datos ingresados.';
    case 'tournament_state_conflict':
      switch (task) {
        case 'draw': return 'El sorteo necesita al menos dos parejas pagadas (o incluye las pendientes) y que no exista ya un sorteo.';
        case 'reset': return 'No se puede reiniciar: hay resultados registrados. Bórralos primero.';
        case 'match': return 'No se puede cambiar este partido: el siguiente ya se jugó o aún faltan parejas por definir.';
        case 'config': return 'Las chicas para ganar y el partido por el tercer lugar no cambian después del sorteo.';
        default: return 'Después del sorteo no se agregan, retiran ni restauran parejas. Registra el resultado o reinicia el sorteo.';
      }
    default: return 'No se pudo completar la acción. Inténtalo de nuevo.';
  }
};

interface ConfigDraft {
  enabled: boolean;
  title: string;
  deadline: string;
  fee: string;
  currency: string;
  maxPairs: string;
  chicasToWin: string;
  rulesText: string;
  prizeText: string;
  thirdPlace: boolean;
}

const defaultConfigDraft: ConfigDraft = {
  enabled: false, title: 'Torneo de 40', deadline: '', fee: '20.00', currency: 'USD', maxPairs: '',
  chicasToWin: '2', rulesText: '', prizeText: '', thirdPlace: false,
};

const draftFromTournament = (tournament: AdminTournament, zone: string): ConfigDraft => ({
  enabled: tournament.enabled,
  title: tournament.title,
  deadline: tournament.registrationDeadline
    ? DateTime.fromISO(tournament.registrationDeadline, { zone: 'utc' }).setZone(zone).toFormat(LOCAL_FORMAT)
    : '',
  fee: (tournament.feeMinor / 100).toFixed(2),
  currency: tournament.currency,
  maxPairs: tournament.maxPairs == null ? '' : String(tournament.maxPairs),
  chicasToWin: String(tournament.chicasToWin),
  rulesText: tournament.rulesText ?? '',
  prizeText: tournament.prizeText ?? '',
  thirdPlace: tournament.thirdPlace,
});

/** The request for a draft, or the first problem found. The deadline covers its whole minute. */
export const tournamentConfigFromDraft = (draft: ConfigDraft, zone: string): TournamentConfig | string => {
  const title = draft.title.trim().replace(/\s+/g, ' ');
  if (title.length < 1 || title.length > 80) return 'El título debe tener entre 1 y 80 caracteres.';
  const fee = Number(draft.fee.replace(',', '.'));
  const feeMinor = Math.round(fee * 100);
  if (!/^\d+([.,]\d{1,2})?$/.test(draft.fee.trim()) || feeMinor < 0 || feeMinor > 1_000_000) {
    return 'El valor por pareja debe ser un monto como 20.00.';
  }
  const currency = draft.currency.trim().toUpperCase();
  if (!/^[A-Z]{3}$/.test(currency)) return 'La moneda debe ser un código de tres letras, por ejemplo USD.';
  const maxPairs = draft.maxPairs.trim() === '' ? undefined : Number(draft.maxPairs);
  if (maxPairs !== undefined && (!Number.isInteger(maxPairs) || maxPairs < 2 || maxPairs > 256)) {
    return 'El máximo de parejas debe estar entre 2 y 256, o vacío.';
  }
  const chicasToWin = Number(draft.chicasToWin);
  if (!Number.isInteger(chicasToWin) || chicasToWin < 1 || chicasToWin > 5) return 'Las chicas para ganar deben estar entre 1 y 5.';
  let registrationDeadline: string | undefined;
  if (draft.deadline) {
    const parsed = DateTime.fromFormat(draft.deadline, LOCAL_FORMAT, { zone });
    if (!parsed.isValid) return 'La fecha de cierre no es válida.';
    registrationDeadline = parsed.set({ second: 59 }).toUTC().toISO({ suppressMilliseconds: true }) ?? undefined;
  }
  return {
    enabled: draft.enabled, title, registrationDeadline, feeMinor, currency, maxPairs, chicasToWin,
    rulesText: draft.rulesText.trim(), prizeText: draft.prizeText.trim(), thirdPlace: draft.thirdPlace,
  };
};

const statusLabel: Record<AdminTournament['status'], string> = {
  registration: 'Inscripciones', drawn: 'Sorteo hecho', finished: 'Terminado',
};

const whatsappLink = (phone: string): string => {
  const digits = phone.replace(/\D/g, '');
  return `https://wa.me/${digits.startsWith('0') && digits.length === 10 ? `593${digits.slice(1)}` : digits}`;
};

interface MatchEditorProps {
  match: TournamentMatch;
  chicasToWin: number;
  busy: boolean;
  onUpdate: (update: TournamentMatchUpdate) => void;
}

function MatchEditor({ match, chicasToWin, busy, onUpdate }: MatchEditorProps) {
  const [chicasA, setChicasA] = useState(match.chicasA == null ? '' : String(match.chicasA));
  const [chicasB, setChicasB] = useState(match.chicasB == null ? '' : String(match.chicasB));
  const [pointsA, setPointsA] = useState(match.pointsA == null ? '' : String(match.pointsA));
  const [pointsB, setPointsB] = useState(match.pointsB == null ? '' : String(match.pointsB));
  const [table, setTable] = useState(match.tableNumber == null ? '' : String(match.tableNumber));
  const options = Array.from({ length: chicasToWin + 1 }, (_, index) => String(index));
  const ready = Boolean(match.pairA && match.pairB) && !match.bye;
  const a = Number(chicasA);
  const b = Number(chicasB);
  const decided = chicasA !== '' && chicasB !== '' && (a === chicasToWin) !== (b === chicasToWin);
  const optionalPoints = (value: string): number | undefined => (value.trim() === '' ? undefined : Number(value));
  const tableNumber = table.trim() === '' ? undefined : Number(table);
  const tableValid = tableNumber === undefined || (Number.isInteger(tableNumber) && tableNumber >= 1 && tableNumber <= 999);
  const label = `${match.pairA?.label ?? 'Por definir'} contra ${match.pairB?.label ?? 'Por definir'}`;

  return (
    <Stack spacing={1} sx={{ pt: 1 }} component="fieldset" aria-label={`Partido: ${label}`} style={{ border: 0, margin: 0, padding: 0 }}>
      <Divider />
      <Stack direction="row" gap={1} alignItems="center" flexWrap="wrap">
        <TextField
          label="Mesa" size="small" type="number" value={table} onChange={(event) => setTable(event.target.value)}
          error={!tableValid} sx={{ width: 96 }} slotProps={{ htmlInput: { min: 1, max: 999, inputMode: 'numeric' } }}
        />
        <Button size="small" disabled={busy || !tableValid} onClick={() => onUpdate({ action: 'table', tableNumber })}>
          {tableNumber === undefined ? 'Quitar mesa' : 'Asignar mesa'}
        </Button>
      </Stack>
      {ready && (
        <>
          <Stack direction="row" gap={1} flexWrap="wrap">
            <TextField select label="Chicas A" size="small" value={chicasA} onChange={(event) => setChicasA(event.target.value)} sx={{ width: 104 }}>
              {options.map((option) => <MenuItem key={option} value={option}>{option}</MenuItem>)}
            </TextField>
            <TextField select label="Chicas B" size="small" value={chicasB} onChange={(event) => setChicasB(event.target.value)} sx={{ width: 104 }}>
              {options.map((option) => <MenuItem key={option} value={option}>{option}</MenuItem>)}
            </TextField>
            <TextField
              label="Puntos A" size="small" type="number" value={pointsA} onChange={(event) => setPointsA(event.target.value)}
              sx={{ width: 104 }} slotProps={{ htmlInput: { min: 0, max: 9999, inputMode: 'numeric' } }}
            />
            <TextField
              label="Puntos B" size="small" type="number" value={pointsB} onChange={(event) => setPointsB(event.target.value)}
              sx={{ width: 104 }} slotProps={{ htmlInput: { min: 0, max: 9999, inputMode: 'numeric' } }}
            />
          </Stack>
          <Stack direction="row" gap={1} flexWrap="wrap">
            <Button
              size="small" variant="contained" disabled={busy || !decided}
              onClick={() => onUpdate({ action: 'result', chicasA: a, chicasB: b, pointsA: optionalPoints(pointsA), pointsB: optionalPoints(pointsB) })}
            >
              {match.winnerPairId == null ? 'Guardar resultado' : 'Corregir resultado'}
            </Button>
            {match.winnerPairId != null && (
              <Button size="small" color="warning" disabled={busy} onClick={() => onUpdate({ action: 'clear_result' })}>
                Borrar resultado
              </Button>
            )}
          </Stack>
        </>
      )}
    </Stack>
  );
}

interface PairRowProps {
  pair: AdminTournamentPair;
  beforeDraw: boolean;
  busy: boolean;
  onAction: (action: TournamentPairAction) => void;
}

function PairRow({ pair, beforeDraw, busy, onAction }: PairRowProps) {
  const withdrawn = pair.status === 'withdrawn';
  return (
    <Stack spacing={0.5} sx={{ py: 1.5, opacity: withdrawn ? 0.6 : 1 }} component="li" aria-label={pair.label}>
      <Stack direction="row" gap={1} alignItems="center" flexWrap="wrap">
        <Typography fontWeight={800}>{pair.label}</Typography>
        <Chip size="small" color={pair.paymentStatus === 'paid' ? 'success' : 'warning'} label={pair.paymentStatus === 'paid' ? 'Pagado' : 'Pago pendiente'} />
        {withdrawn && <Chip size="small" label="Retirada" />}
        {pair.seedPosition != null && <Chip size="small" variant="outlined" label={`Sorteo n.º ${pair.seedPosition}`} />}
        {pair.source === 'organizer' && <Chip size="small" variant="outlined" label="Agregada por el organizador" />}
      </Stack>
      <Typography variant="body2" color="text.secondary">
        {pair.player1Name} · {pair.player2Name} · Código {pair.code}
      </Typography>
      <Typography variant="body2">
        <Link href={`tel:${pair.contactPhone}`}>{pair.contactPhone}</Link>
        {' · '}
        <Link href={whatsappLink(pair.contactPhone)} target="_blank" rel="noopener noreferrer">WhatsApp</Link>
        {pair.contactEmail && <>{' · '}<Link href={`mailto:${pair.contactEmail}`}>{pair.contactEmail}</Link></>}
      </Typography>
      <Stack direction="row" gap={1} flexWrap="wrap">
        {!withdrawn && (
          <Button size="small" variant={pair.paymentStatus === 'paid' ? 'text' : 'contained'} disabled={busy}
            onClick={() => onAction(pair.paymentStatus === 'paid' ? 'mark_unpaid' : 'mark_paid')}>
            {pair.paymentStatus === 'paid' ? 'Marcar pendiente' : 'Marcar pagado'}
          </Button>
        )}
        {beforeDraw && (
          <Button size="small" color={withdrawn ? 'primary' : 'warning'} disabled={busy} onClick={() => onAction(withdrawn ? 'restore' : 'withdraw')}>
            {withdrawn ? 'Restaurar' : 'Retirar'}
          </Button>
        )}
      </Stack>
    </Stack>
  );
}

const emptyPair = { pairName: '', player1Name: '', player2Name: '', contactPhone: '', contactEmail: '', paid: false };

/**
 * EVT-TOURNAMENT-001: the organizer's tournament tools for one event:
 * configuration, pairs and payments, the draw, tables and results.
 */
export default function EventTournamentAdminPage({ eventId }: { eventId: string }) {
  const numericEventId = Number(eventId);
  const validEventId = /^[1-9][0-9]{0,17}$/.test(eventId);
  const queryClient = useQueryClient();
  const eventQuery = useQuery({
    queryKey: ['social-event', eventId], queryFn: () => SocialEventsAPI.getEvent(eventId), enabled: validEventId, retry: false,
  });
  const tournamentQuery = useQuery({
    queryKey: tournamentAdminQueryKey(numericEventId),
    queryFn: () => EventTournamentAPI.getAdmin(numericEventId),
    enabled: validEventId,
    retry: false,
  });
  const zone = firstNonEmptyString(eventQuery.data?.eventTimezone, DEFAULT_ZONE);
  const tournament = tournamentQuery.data ?? null;

  const [configDraft, setConfigDraft] = useState<ConfigDraft>(defaultConfigDraft);
  const [configProblem, setConfigProblem] = useState<string | null>(null);
  const [pairDraft, setPairDraft] = useState(emptyPair);
  const [includePending, setIncludePending] = useState(false);
  const [thirdPlace, setThirdPlace] = useState(false);
  const [confirming, setConfirming] = useState<'draw' | 'reset' | null>(null);
  const [failure, setFailure] = useState<string | null>(null);
  const [saved, setSaved] = useState<string | null>(null);

  // Load the stored configuration into the form once per stored version.
  const storedVersion = tournament ? JSON.stringify([tournament.enabled, tournament.title, tournament.registrationDeadline, tournament.feeMinor,
    tournament.currency, tournament.maxPairs, tournament.chicasToWin, tournament.rulesText, tournament.prizeText, tournament.thirdPlace, zone]) : null;
  useEffect(() => {
    if (!tournament) return;
    setConfigDraft(draftFromTournament(tournament, zone));
    setThirdPlace(tournament.thirdPlace);
    // eslint-disable-next-line react-hooks/exhaustive-deps -- storedVersion captures every field read here
  }, [storedVersion]);

  const settle = (message: string) => (next: AdminTournament) => {
    queryClient.setQueryData(tournamentAdminQueryKey(numericEventId), next);
    void queryClient.invalidateQueries({ queryKey: tournamentPublicQueryKey(numericEventId) });
    setFailure(null);
    setSaved(message);
  };
  const fail = (task: TournamentTask) => (error: unknown) => {
    setSaved(null);
    setFailure(tournamentAdminError(error, task));
    void queryClient.invalidateQueries({ queryKey: tournamentAdminQueryKey(numericEventId) });
  };
  const saveConfig = useMutation({
    mutationFn: (config: TournamentConfig) => EventTournamentAPI.saveConfig(numericEventId, config),
    onSuccess: settle('Configuración guardada.'), onError: fail('config'),
  });
  const addPair = useMutation({
    mutationFn: () => EventTournamentAPI.addPair(numericEventId, {
      ...pairDraft, pairName: pairDraft.pairName.trim(), player1Name: pairDraft.player1Name.trim(),
      player2Name: pairDraft.player2Name.trim(), contactPhone: pairDraft.contactPhone.trim(), contactEmail: pairDraft.contactEmail.trim(),
    }),
    onSuccess: (next) => { settle('Pareja agregada.')(next); setPairDraft(emptyPair); }, onError: fail('pair'),
  });
  const pairAction = useMutation({
    mutationFn: (input: { pairId: number; action: TournamentPairAction }) => EventTournamentAPI.pairAction(numericEventId, input.pairId, input.action),
    onSuccess: settle('Pareja actualizada.'), onError: fail('pair'),
  });
  const draw = useMutation({
    mutationFn: () => EventTournamentAPI.draw(numericEventId, { includePending, thirdPlace }),
    onSuccess: settle('Sorteo hecho.'), onError: fail('draw'), onSettled: () => setConfirming(null),
  });
  const resetDraw = useMutation({
    mutationFn: () => EventTournamentAPI.resetDraw(numericEventId),
    onSuccess: settle('Sorteo reiniciado.'), onError: fail('reset'), onSettled: () => setConfirming(null),
  });
  const updateMatch = useMutation({
    mutationFn: (input: { matchId: number; update: TournamentMatchUpdate }) => EventTournamentAPI.updateMatch(numericEventId, input.matchId, input.update),
    onSuccess: settle('Partido actualizado.'), onError: fail('match'),
  });
  const busy = saveConfig.isPending || addPair.isPending || pairAction.isPending || draw.isPending || resetDraw.isPending || updateMatch.isPending;

  const submitConfig = (event: FormEvent) => {
    event.preventDefault();
    const config = tournamentConfigFromDraft(configDraft, zone);
    if (typeof config === 'string') { setConfigProblem(config); return; }
    setConfigProblem(null);
    saveConfig.mutate(config);
  };
  const submitPair = (event: FormEvent) => {
    event.preventDefault();
    if (pairDraft.player1Name.trim().length < 2 || pairDraft.player2Name.trim().length < 2 || pairDraft.contactPhone.replace(/\D/g, '').length < 7) {
      setSaved(null);
      setFailure('Para agregar una pareja escribe los dos nombres completos y un teléfono de contacto.');
      return;
    }
    addPair.mutate();
  };
  const setConfig = <K extends keyof ConfigDraft>(field: K, value: ConfigDraft[K]) => setConfigDraft((current) => ({ ...current, [field]: value }));
  const setPair = (field: keyof typeof emptyPair) => (event: { target: { value: string } }) =>
    setPairDraft((current) => ({ ...current, [field]: event.target.value }));

  const beforeDraw = !tournament || tournament.status === 'registration';
  const registered = tournament?.pairs.filter((pair) => pair.status === 'registered') ?? [];
  const paid = registered.filter((pair) => pair.paymentStatus === 'paid');
  const drawCount = includePending ? registered.length : paid.length;
  const accessDenied = tournamentQuery.error instanceof ApiError && (tournamentQuery.error.status === 403 || tournamentQuery.error.status === 401);
  const eventTitle = eventQuery.data?.eventTitle;

  return (
    <PageShell
      title={`Torneo${eventTitle ? ` · ${eventTitle}` : ''}`}
      subtitle="Inscripciones, pagos, sorteo, mesas y resultados"
      loading={tournamentQuery.isLoading}
      maxWidth="lg"
      actions={<Stack direction="row" spacing={1}>
        <Button component={RouterLink} to={`/social/eventos/${encodeURIComponent(eventId)}`} startIcon={<ArrowBackIcon />}>Evento</Button>
        <Button component={RouterLink} to={`/eventos/${encodeURIComponent(eventId)}`}>Página pública</Button>
      </Stack>}
    >
      <Stack spacing={2.5}>
        {!validEventId && <Alert severity="error">El evento no es válido.</Alert>}
        {tournamentQuery.isError && (
          <Alert severity="error">
            {accessDenied ? 'Solo el organizador o un administrador del evento puede gestionar el torneo.' : 'No se pudo cargar el torneo. Actualiza la página.'}
          </Alert>
        )}
        {failure && <Alert severity="error" role="alert" onClose={() => setFailure(null)}>{failure}</Alert>}
        {saved && <Alert severity="success" role="status" onClose={() => setSaved(null)}>{saved}</Alert>}

        {tournamentQuery.isSuccess && (
          <>
            {tournament && (
              <Stack direction="row" gap={1} flexWrap="wrap" aria-label="Resumen del torneo">
                <Chip color="primary" label={statusLabel[tournament.status]} />
                <Chip label={tournament.enabled ? 'Visible al público' : 'Oculto al público'} color={tournament.enabled ? 'success' : 'default'} />
                <Chip variant="outlined" label={`${registered.length} inscrita${registered.length === 1 ? '' : 's'}`} />
                <Chip variant="outlined" label={`${paid.length} pagada${paid.length === 1 ? '' : 's'}`} />
                <Chip variant="outlined" label={`${registered.length - paid.length} pendiente${registered.length - paid.length === 1 ? '' : 's'}`} />
                <Chip variant="outlined" label={`Recaudado ${formatTournamentFee(paid.length * tournament.feeMinor, tournament.currency)}`} />
              </Stack>
            )}
            {!tournament && <Alert severity="info">Este evento aún no tiene torneo. Guarda la configuración para crearlo.</Alert>}

            <Card variant="outlined">
              <CardContent component="form" noValidate onSubmit={submitConfig} aria-label="Configuración del torneo">
                <Stack spacing={2}>
                  <Typography variant="h6" component="h2" fontWeight={800}>Configuración</Typography>
                  <FormControlLabel
                    control={<Switch checked={configDraft.enabled} onChange={(event) => setConfig('enabled', event.target.checked)} />}
                    label="Mostrar el torneo en la página pública y aceptar inscripciones"
                  />
                  <TextField label="Título" required value={configDraft.title} onChange={(event) => setConfig('title', event.target.value)} slotProps={{ htmlInput: { maxLength: 80 } }} />
                  <Stack direction={{ xs: 'column', sm: 'row' }} gap={2}>
                    <TextField
                      label="Cierre de inscripciones" type="datetime-local" value={configDraft.deadline}
                      onChange={(event) => setConfig('deadline', event.target.value)} fullWidth
                      helperText={`Hora de ${zone}. Incluye todo ese minuto. Vacío: sin fecha de cierre.`}
                      slotProps={{ inputLabel: { shrink: true } }}
                    />
                    <TextField label="Máximo de parejas" type="number" value={configDraft.maxPairs} onChange={(event) => setConfig('maxPairs', event.target.value)} fullWidth helperText="Vacío: sin límite." slotProps={{ htmlInput: { min: 2, max: 256, inputMode: 'numeric' } }} />
                  </Stack>
                  <Stack direction={{ xs: 'column', sm: 'row' }} gap={2}>
                    <TextField label="Valor por pareja" required value={configDraft.fee} onChange={(event) => setConfig('fee', event.target.value)} fullWidth slotProps={{ htmlInput: { inputMode: 'decimal' } }} />
                    <TextField label="Moneda" required value={configDraft.currency} onChange={(event) => setConfig('currency', event.target.value)} fullWidth slotProps={{ htmlInput: { maxLength: 3 } }} />
                    <TextField
                      label="Chicas para ganar" type="number" required value={configDraft.chicasToWin} disabled={!beforeDraw}
                      onChange={(event) => setConfig('chicasToWin', event.target.value)} fullWidth
                      helperText="2 = al mejor de 3." slotProps={{ htmlInput: { min: 1, max: 5, inputMode: 'numeric' } }}
                    />
                  </Stack>
                  <TextField label="Premios" value={configDraft.prizeText} onChange={(event) => setConfig('prizeText', event.target.value)} multiline minRows={2} slotProps={{ htmlInput: { maxLength: 1000 } }} />
                  <TextField label="Reglas" value={configDraft.rulesText} onChange={(event) => setConfig('rulesText', event.target.value)} multiline minRows={3} slotProps={{ htmlInput: { maxLength: 4000 } }} />
                  {configProblem && <Alert severity="warning">{configProblem}</Alert>}
                  <Button type="submit" variant="contained" disabled={busy} sx={{ alignSelf: { sm: 'flex-start' }, minHeight: 44 }}>
                    {tournament ? 'Guardar configuración' : 'Crear torneo'}
                  </Button>
                </Stack>
              </CardContent>
            </Card>

            {tournament && (
              <Card variant="outlined">
                <CardContent>
                  <Stack spacing={1}>
                    <Typography variant="h6" component="h2" fontWeight={800}>Parejas</Typography>
                    {tournament.pairs.length === 0 && <Typography color="text.secondary">Aún no hay parejas inscritas.</Typography>}
                    <Stack component="ul" divider={<Divider component="li" />} sx={{ listStyle: 'none', p: 0, m: 0 }} aria-label="Parejas inscritas">
                      {tournament.pairs.map((pair) => (
                        <PairRow key={pair.pairId} pair={pair} beforeDraw={beforeDraw} busy={busy}
                          onAction={(action) => pairAction.mutate({ pairId: pair.pairId, action })} />
                      ))}
                    </Stack>
                    {beforeDraw && (
                      <Stack component="form" noValidate onSubmit={submitPair} spacing={1.5} sx={{ pt: 2 }} aria-label="Agregar pareja">
                        <Typography fontWeight={800}>Agregar pareja (por ejemplo, en la puerta)</Typography>
                        <Stack direction={{ xs: 'column', sm: 'row' }} gap={1.5}>
                          <TextField label="Jugador o jugadora 1" required value={pairDraft.player1Name} onChange={setPair('player1Name')} fullWidth size="small" />
                          <TextField label="Jugador o jugadora 2" required value={pairDraft.player2Name} onChange={setPair('player2Name')} fullWidth size="small" />
                        </Stack>
                        <Stack direction={{ xs: 'column', sm: 'row' }} gap={1.5}>
                          <TextField label="Nombre de la pareja (opcional)" value={pairDraft.pairName} onChange={setPair('pairName')} fullWidth size="small" />
                          <TextField label="Teléfono de contacto" required type="tel" value={pairDraft.contactPhone} onChange={setPair('contactPhone')} fullWidth size="small" />
                          <TextField label="Correo (opcional)" type="email" value={pairDraft.contactEmail} onChange={setPair('contactEmail')} fullWidth size="small" />
                        </Stack>
                        <FormControlLabel
                          control={<Checkbox checked={pairDraft.paid} onChange={(event) => setPairDraft((current) => ({ ...current, paid: event.target.checked }))} />}
                          label="Ya pagó"
                        />
                        <Button type="submit" variant="outlined" disabled={busy} sx={{ alignSelf: { sm: 'flex-start' }, minHeight: 44 }}>Agregar pareja</Button>
                      </Stack>
                    )}
                  </Stack>
                </CardContent>
              </Card>
            )}

            {tournament && (
              <Card variant="outlined">
                <CardContent>
                  <Stack spacing={2}>
                    <Typography variant="h6" component="h2" fontWeight={800}>Sorteo y llaves</Typography>
                    {beforeDraw ? (
                      <>
                        <Typography color="text.secondary">
                          El sorteo es al azar y queda guardado con su semilla. Si las parejas no completan 2, 4, 8 o 16, las primeras sorteadas pasan directo a la segunda ronda.
                        </Typography>
                        <FormControlLabel
                          control={<Checkbox checked={includePending} onChange={(event) => setIncludePending(event.target.checked)} />}
                          label="Incluir parejas con pago pendiente"
                        />
                        <FormControlLabel
                          control={<Checkbox checked={thirdPlace} onChange={(event) => setThirdPlace(event.target.checked)} />}
                          label="Jugar partido por el tercer lugar (desde 4 parejas)"
                        />
                        <Button variant="contained" disabled={busy || drawCount < 2} onClick={() => setConfirming('draw')} sx={{ alignSelf: { sm: 'flex-start' }, minHeight: 44 }}>
                          Hacer sorteo con {drawCount} pareja{drawCount === 1 ? '' : 's'}
                        </Button>
                        {drawCount < 2 && <Typography variant="body2" color="text.secondary">Se necesitan al menos dos parejas para sortear.</Typography>}
                      </>
                    ) : (
                      <>
                        <Typography variant="body2" color="text.secondary">
                          Semilla del sorteo: {tournament.drawSeed ?? '—'}. Gana quien llega a {tournament.chicasToWin} chica{tournament.chicasToWin === 1 ? '' : 's'}.
                        </Typography>
                        <EventTournamentPodium podium={tournament.podium} />
                        <EventTournamentBracket
                          matches={tournament.matches}
                          rounds={tournament.rounds}
                          renderMatchActions={(match) => (match.bye ? null : (
                            <MatchEditor
                              key={`${match.matchId}:${match.chicasA ?? ''}:${match.chicasB ?? ''}:${match.pointsA ?? ''}:${match.pointsB ?? ''}:${match.tableNumber ?? ''}:${match.pairA?.pairId ?? ''}:${match.pairB?.pairId ?? ''}`}
                              match={match} chicasToWin={tournament.chicasToWin} busy={busy}
                              onUpdate={(update) => updateMatch.mutate({ matchId: match.matchId, update })}
                            />
                          ))}
                        />
                        <Button color="warning" disabled={busy} onClick={() => setConfirming('reset')} sx={{ alignSelf: { sm: 'flex-start' } }}>
                          Reiniciar sorteo
                        </Button>
                      </>
                    )}
                  </Stack>
                </CardContent>
              </Card>
            )}
          </>
        )}
      </Stack>
      <ConfirmDialog
        open={confirming === 'draw'}
        onClose={() => setConfirming(null)}
        onConfirm={() => draw.mutate()}
        title="Hacer el sorteo"
        description={`Se sortearán ${drawCount} parejas y se cerrarán las inscripciones. Podrás reiniciar el sorteo mientras no haya resultados.`}
        confirmLabel="Sortear"
        confirming={draw.isPending}
      />
      <ConfirmDialog
        open={confirming === 'reset'}
        onClose={() => setConfirming(null)}
        onConfirm={() => resetDraw.mutate()}
        title="Reiniciar el sorteo"
        description="Se borran las llaves y las mesas, y vuelven a abrirse las inscripciones si la fecha lo permite. Solo es posible si no hay resultados."
        confirmLabel="Reiniciar"
        severity="danger"
        confirming={resetDraw.isPending}
      />
    </PageShell>
  );
}
