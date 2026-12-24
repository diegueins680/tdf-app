import MediaFrame from '../components/MediaFrame';
import RecordDescription from '../features/records/RecordDescription';
import SessionVideoPreview from '../components/SessionVideoPreview';
import { NativeRecordingPlayer } from '../features/sessions/NativeRecordingPlayer';
import { PublicationAnchor, usePublicationSelection, type PublicationSelection } from '../features/interactions/PublicationSelection';
import { premiereEntry, usePremiereEngagement, type PremiereEntry } from '../features/contests/premiereEngagement';
import { InteractionPanel } from '../features/interactions/InteractionPanel';
import RecordThumbnail from '../features/records/RecordThumbnail';
import { SelectedRecordPublication } from '../features/records/SelectedRecordPublication';
import { useTranslation } from 'react-i18next';
import { useContactCreation } from '../hooks/useContactCreation';
import { logger } from '../utils/logger';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  Container,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Grid,
  Link as MuiLink,
  Autocomplete,
  CircularProgress,
  MenuItem,
  Stack,
  TextField,
  Typography,
  IconButton,
  Tooltip,
} from '@mui/material';
import { useEffect, useMemo, useState } from 'react';
import { Link as RouterLink } from 'react-router-dom';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { DateTime } from 'luxon';
import PublicBrandBar from '../components/PublicBrandBar';
import {
  Records, nativeSessionMedia, type NativeSessionMedia,
  type RecordsRecordingDTO,
  type RecordsReleaseDTO,
  type RecordsResourceDTO,
  type RecordsSessionDTO,
} from '../api/records';
import { Bookings } from '../api/bookings';
import { friendlyErrorMessage } from '../api/errorMessage';
import { Rooms } from '../api/rooms';
import { Admin } from '../api/admin';
import { Services } from '../api/services';
import { Engineers } from '../api/engineers';
import LazyPaginatedList from '../components/LazyPaginatedList';
import { useSession } from '../session/SessionContext';
import { canAccessPath } from '../utils/accessControl';
import { STUDIO_WHATSAPP_URL } from '../config/appConfig';
import EditIcon from '@mui/icons-material/Edit';
import PlayCircleOutlineIcon from '@mui/icons-material/PlayCircleOutline';
import { useDocumentTitle } from '../hooks/useDocumentTitle';

const BOOKING_ZONE = 'America/Bogota';
const DEFAULT_DURATION = 120;

const parseDurationMinutes = (raw: string, fallback: number): number => {
  const parsed = Number(raw);
  if (!Number.isFinite(parsed)) return fallback;
  const rounded = Math.round(parsed);
  return Math.max(30, rounded);
};

const overlap = (startA: DateTime, endA: DateTime, startB: DateTime, endB: DateTime) =>
  endA > startB && startA < endB;

function _BookingRequestDialog({
  open,
  onClose,
  hasToken,
}: {
  open: boolean;
  onClose: () => void;
  hasToken: boolean;
}) {
  const qc = useQueryClient();
  const [contactName, setContactName] = useState('');
  const [email, setEmail] = useState('');
  const [phone, setPhone] = useState('');
  const [serviceOfferingId, setServiceOfferingId] = useState<string>('');
  const serviceCatalogQuery = useQuery({
    queryKey: ['service-catalog-public'],
    queryFn: () => Services.listPublic(),
    staleTime: 5 * 60 * 1000,
  });
  const serviceOptions = useMemo(
    () => (serviceCatalogQuery.data ?? []).filter((service) => service.scActive),
    [serviceCatalogQuery.data],
  );
  const defaultServiceOfferingId = serviceOptions[0]?.scId ?? '';
  const selectedService = serviceOptions.find((service) => service.scId === serviceOfferingId) ?? null;
  const selectedServiceLabel = selectedService?.scName ?? '';
  useEffect(() => {
    if (!serviceOfferingId && defaultServiceOfferingId) {
      setServiceOfferingId(defaultServiceOfferingId);
      setDuration(serviceOptions[0]?.scDefaultDurationMinutes ?? DEFAULT_DURATION);
    } else if (serviceOptions.length > 0 && serviceOfferingId && !selectedService) {
      setServiceOfferingId(defaultServiceOfferingId);
    }
  }, [defaultServiceOfferingId, selectedService, serviceOfferingId, serviceOptions]);
  const initialStartValue = useMemo(
    () =>
      DateTime.now()
        .setZone(BOOKING_ZONE)
        .plus({ days: 1 })
        .set({ hour: 10, minute: 0, second: 0, millisecond: 0 })
        .toFormat("yyyy-LL-dd'T'HH:mm"),
    [],
  );
  const [startInput, setStartInput] = useState<string>(initialStartValue);
  const [duration, setDuration] = useState<number>(DEFAULT_DURATION);
  const [notes, setNotes] = useState('');
  const [selectedRoomId, setSelectedRoomId] = useState<string>('');
  const [engineerName, setEngineerName] = useState<string>('');
  const [formError, setFormError] = useState<string | null>(null);
  const [successMessage, setSuccessMessage] = useState<string | null>(null);

  const bookingsQuery = useQuery({
    queryKey: ['bookings'],
    queryFn: () => Bookings.list(),
    enabled: open && hasToken,
  });
  const roomsQuery = useQuery({
    queryKey: ['rooms'],
    queryFn: () => Rooms.list(),
    enabled: open && hasToken,
  });
  const engineersQuery = useQuery({
    queryKey: ['engineers-public'],
    queryFn: () => Engineers.listPublic(),
    enabled: open && hasToken,
    staleTime: 5 * 60 * 1000,
  });

  const engineerOptions = useMemo(() => {
    const engineers = new Set<string>();
    (engineersQuery.data ?? []).forEach((engineer) => {
      const name = engineer.peName?.trim();
      if (name) engineers.add(name);
    });
    (bookingsQuery.data ?? []).forEach((booking) => {
      const directName = booking.engineerName?.trim();
      if (directName) engineers.add(directName);
      booking.resources.forEach((res) => {
        if (res.brRole.toLowerCase().includes('engineer')) {
          const name = res.brRoomName?.trim();
          if (name) engineers.add(name);
        }
      });
    });
    return Array.from(engineers).sort((a, b) => a.localeCompare(b));
  }, [bookingsQuery.data, engineersQuery.data]);

  const selectedEngineerPartyId = useMemo(() => {
    const engineerLower = engineerName.trim().toLowerCase();
    if (!engineerLower) return null;
    const matched = (engineersQuery.data ?? []).find((engineer) => engineer.peName.trim().toLowerCase() === engineerLower);
    return matched?.peId ?? null;
  }, [engineerName, engineersQuery.data]);

  const parsedStart = useMemo(
    () => DateTime.fromFormat(startInput, "yyyy-LL-dd'T'HH:mm", { zone: BOOKING_ZONE }),
    [startInput],
  );
  const parsedEnd = useMemo(() => parsedStart.plus({ minutes: duration }), [parsedStart, duration]);
  const isTimeValid = parsedStart.isValid && parsedEnd.isValid && parsedEnd > parsedStart;

  const relevantConflicts = useMemo(() => {
    const bookings = bookingsQuery.data ?? [];
    if (!isTimeValid) return [];
    return bookings
      .filter((booking) => {
        const bStart = DateTime.fromISO(booking.startsAt);
        const bEnd = DateTime.fromISO(booking.endsAt);
        if (!bStart.isValid || !bEnd.isValid) return false;
        return overlap(parsedStart.toUTC(), parsedEnd.toUTC(), bStart, bEnd);
      })
      .sort((a, b) => DateTime.fromISO(a.startsAt).toMillis() - DateTime.fromISO(b.startsAt).toMillis());
  }, [bookingsQuery.data, parsedStart, parsedEnd, isTimeValid]);

  const selectedRoom = useMemo(
    () => (roomsQuery.data ?? []).find((room) => room.roomId === selectedRoomId) ?? null,
    [roomsQuery.data, selectedRoomId],
  );

  const roomConflicts = useMemo(() => {
    if (!selectedRoomId || !isTimeValid) return [];
    return relevantConflicts.filter((booking) =>
      booking.resources.some(
        (res) =>
          res.brRoomId === selectedRoomId ||
          (selectedRoom?.rName && res.brRoomName?.toLowerCase() === selectedRoom.rName.toLowerCase()),
      ),
    );
  }, [selectedRoomId, relevantConflicts, selectedRoom, isTimeValid]);

  const engineerConflicts = useMemo(() => {
    if (!engineerName.trim() || !isTimeValid) return [];
    const engineerLower = engineerName.trim().toLowerCase();
    return relevantConflicts.filter((booking) =>
      (selectedEngineerPartyId != null && booking.engineerPartyId === selectedEngineerPartyId) ||
      booking.engineerName?.trim().toLowerCase() === engineerLower ||
      booking.resources.some(
        (res) =>
          res.brRole.toLowerCase().includes('engineer') &&
          res.brRoomName &&
          res.brRoomName.toLowerCase() === engineerLower,
      ),
    );
  }, [engineerName, relevantConflicts, isTimeValid, selectedEngineerPartyId]);

  const nextRoomConflict = roomConflicts[0] ?? null;
  const nextEngineerConflict = engineerConflicts[0] ?? null;

  const isDirty = useMemo(
    () =>
      Boolean(
        contactName ||
          email ||
          phone ||
          notes ||
          selectedRoomId ||
          engineerName ||
          serviceOfferingId !== defaultServiceOfferingId ||
          startInput !== initialStartValue ||
          duration !== DEFAULT_DURATION,
      ),
    [contactName, email, phone, notes, selectedRoomId, engineerName, serviceOfferingId, startInput, duration, initialStartValue, defaultServiceOfferingId],
  );

  const formatRange = (isoStart: string, isoEnd: string) =>
    `${DateTime.fromISO(isoStart).setZone(BOOKING_ZONE).toFormat("dd LLL yyyy, HH:mm")} - ${DateTime.fromISO(isoEnd)
      .setZone(BOOKING_ZONE)
      .toFormat("HH:mm")}`;

  const contactCreation = useContactCreation();
  const mutation = useMutation({
    mutationFn: async () => {
      if (!parsedStart.isValid || !parsedEnd.isValid) {
        throw new Error('Revisa la fecha y hora seleccionadas.');
      }
      if (!contactName.trim() || !email.trim()) {
        throw new Error('Agrega nombre y correo para continuar.');
      }
      if (!selectedService) {
        throw new Error('Selecciona un servicio publicado para continuar.');
      }
      const party = await contactCreation.create({
        cDisplayName: contactName.trim(),
        cIsOrg: false,
        cPrimaryEmail: email.trim(),
        cPrimaryPhone: phone.trim() || null,
      });
      const augmentedNotes = [
        'Solicitud web (Lanzamientos)',
        `Servicio: ${selectedServiceLabel}`,
        selectedRoom?.rName ? `Sala: ${selectedRoom.rName}` : null,
        engineerName.trim() ? `Ingeniero solicitado: ${engineerName.trim()}` : null,
        phone ? `Teléfono: ${phone}` : null,
        notes ? `Notas: ${notes}` : null,
      ]
        .filter(Boolean)
        .join(' · ');

      if (email.trim()) {
        try {
          await Admin.createUser({
            partyId: party.partyId,
            username: email.trim(),
          });
        } catch (err) {
          logger.warn('No se pudo crear el usuario, continuando con la reserva', err);
        }
      }

      const startIso = parsedStart.toUTC().toISO();
      const endIso = parsedEnd.toUTC().toISO();

      return Bookings.create({
        cbTitle: `${selectedServiceLabel} - ${contactName}`,
        cbStartsAt: startIso ?? '',
        cbEndsAt: endIso ?? '',
        cbStatus: 'Tentative',
        cbNotes: augmentedNotes || null,
        cbServiceOfferingId: selectedService.scId,
        cbPartyId: party.partyId,
        cbEngineerPartyId: selectedEngineerPartyId,
        cbEngineerName: engineerName.trim() || null,
        cbResourceIds: selectedRoomId ? [selectedRoomId] : null,
      });
    },
    onSuccess: (created) => {
      contactCreation.reset();
      setSuccessMessage(`Sesión creada para ${created.title} el ${DateTime.fromISO(created.startsAt).setZone(BOOKING_ZONE).toFormat("dd LLL yyyy, HH:mm")}.`);
      setFormError(null);
      void qc.invalidateQueries({ queryKey: ['bookings'] });
    },
    onError: (err) => {
      setFormError(friendlyErrorMessage(err, 'No se pudo reservar la sesión.'));
    },
  });

  const handleSubmit = (evt: React.FormEvent) => {
    evt.preventDefault();
    if (!hasToken) {
      setFormError('La reserva en línea no está disponible ahora. Escríbenos y te confirmamos manualmente.');
      return;
    }
    if (!parsedStart.isValid || !parsedEnd.isValid || parsedEnd <= parsedStart) {
      setFormError('Revisa las fechas y duración.');
      return;
    }
    if (!Number.isFinite(duration) || duration <= 0) {
      setFormError('La duración debe ser mayor a 0 minutos.');
      return;
    }
    if (roomConflicts.length > 0) {
      const first = roomConflicts[0]!;
      setFormError(
        `La sala ${selectedRoom?.rName ?? ''} no está disponible (${formatRange(first.startsAt, first.endsAt)}). Elige otro horario o sala.`,
      );
      return;
    }
    if (engineerConflicts.length > 0) {
      const first = engineerConflicts[0]!;
      setFormError(
        `El ingeniero ${engineerName} tiene un cruce (${formatRange(first.startsAt, first.endsAt)}). Ajusta el horario o elige otro ingeniero.`,
      );
      return;
    }
    if (relevantConflicts.length > 0) {
      const first = relevantConflicts[0]!;
      setFormError(`Hay un cruce con otra reserva (${first.title}) en ${formatRange(first.startsAt, first.endsAt)}. Ajusta la hora.`);
      return;
    }
    mutation.mutate();
  };

  const resetAndClose = () => {
    if (mutation.isPending) return;
    setFormError(null);
    setSuccessMessage(null);
    onClose();
  };

  useEffect(() => {
    if (!(open && isDirty && !successMessage)) return;
    const handleBeforeUnload = (event: BeforeUnloadEvent) => {
      event.preventDefault();
      event.returnValue = '';
    };
    window.addEventListener('beforeunload', handleBeforeUnload);
    return () => window.removeEventListener('beforeunload', handleBeforeUnload);
  }, [open, isDirty, successMessage]);

  return (
    <Dialog open={open} onClose={resetAndClose} maxWidth="md" fullWidth>
      <form onSubmit={handleSubmit}>
        <DialogTitle>Reservar sesión en el estudio</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={2}>
            {!hasToken && (
              <Alert
                severity="warning"
                action={(
                  <Button
                    color="inherit"
                    size="small"
                    component="a"
                    href={STUDIO_WHATSAPP_URL}
                    target="_blank"
                    rel="noreferrer"
                    sx={{ textTransform: 'none' }}
                  >
                    WhatsApp
                  </Button>
                )}
              >
                La reserva directa no está habilitada en este momento. Puedes revisar lanzamientos y escribirnos para coordinar tu sesión.
              </Alert>
            )}
            {successMessage && <Alert severity="success">{successMessage}</Alert>}
            {roomConflicts.length > 0 && (
              <Alert severity="warning">
                La sala {selectedRoom?.rName ?? ''} ya está reservada en este horario. Ajusta la hora o elige otra sala.
              </Alert>
            )}
            {engineerConflicts.length > 0 && (
              <Alert severity="warning">
                El ingeniero {engineerName} ya tiene sesión en ese horario. Ajusta la hora o elige otra persona.
              </Alert>
            )}
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
              <TextField
                label="Nombre / artista"
                value={contactName}
                onChange={(e) => setContactName(e.target.value)}
                required
                fullWidth
              />
              <TextField
                label="Correo"
                type="email"
                value={email}
                onChange={(e) => setEmail(e.target.value)}
                required
                fullWidth
              />
            </Stack>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
              <TextField
                type="tel"
                label="Teléfono"
                value={phone}
                onChange={(e) => setPhone(e.target.value)}
                fullWidth
              />
              <TextField
                label="Servicio"
                select
                value={serviceOfferingId}
                onChange={(e) => {
                  const nextId = e.target.value;
                  setServiceOfferingId(nextId);
                  const nextService = serviceOptions.find((service) => service.scId === nextId);
                  if (nextService?.scDefaultDurationMinutes) setDuration(nextService.scDefaultDurationMinutes);
                }}
                fullWidth
                helperText="Elige la opción que mejor describe tu sesión para prepararla mejor."
              >
                {serviceOptions.map((service) => (
                  <MenuItem key={service.scId} value={service.scId}>
                    {service.scName}
                  </MenuItem>
                ))}
              </TextField>
            </Stack>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
              <TextField
                label="Inicio"
                type="datetime-local"
                value={startInput}
                onChange={(e) => setStartInput(e.target.value)}
                fullWidth
                InputLabelProps={{ shrink: true }}
              />
              <TextField
                label="Duración (min)"
                type="number"
                value={duration}
                onChange={(e) => setDuration(parseDurationMinutes(e.target.value, duration))}
                fullWidth
                inputProps={{ min: 30, step: 15 }}
              />
            </Stack>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
              <TextField
                label="Sala"
                select
                value={selectedRoomId}
                onChange={(e) => setSelectedRoomId(e.target.value)}
                fullWidth
                SelectProps={{ native: true }}
                helperText={
                  selectedRoom
                    ? nextRoomConflict
                      ? `Cruce: ${formatRange(nextRoomConflict.startsAt, nextRoomConflict.endsAt)}`
                      : `Seleccionaste ${selectedRoom.rName} (sin choques en la ventana elegida)`
                    : roomsQuery.data?.length
                      ? 'Elige una sala para validar disponibilidad.'
                      : undefined
                }
              >
                <option value="">Cualquier sala disponible</option>
                {(roomsQuery.data ?? []).map((room) => (
                  <option key={room.roomId} value={room.roomId}>
                    {room.rName}
                  </option>
                ))}
              </TextField>
              <Autocomplete
                options={engineerOptions}
                freeSolo
                value={engineerName || null}
                onChange={(_, value) => setEngineerName(value ?? '')}
                onInputChange={(_, value, reason) => {
                  if (reason === 'clear') setEngineerName('');
                  if (reason === 'input') setEngineerName(value);
                }}
                renderInput={(params) => (
                  <TextField
                    {...params}
                    label="Ingeniero (opcional)"
                    placeholder={engineerOptions.length ? 'Selecciona o escribe para validar choques' : 'Escribe el nombre del ingeniero'}
                    InputProps={{
                      ...params.InputProps,
                      endAdornment: (
                        <>
                          {engineersQuery.isFetching ? <CircularProgress size={16} /> : null}
                          {params.InputProps.endAdornment}
                        </>
                      ),
                    }}
                    helperText={
                      engineerName
                        ? nextEngineerConflict
                          ? `Cruce: ${formatRange(nextEngineerConflict.startsAt, nextEngineerConflict.endsAt)}`
                          : 'Sin choques en este horario.'
                        : engineersQuery.isError
                          ? 'Catálogo no disponible; puedes escribir el nombre manualmente.'
                          : 'Selecciona un ingeniero para asegurar disponibilidad.'
                    }
                    fullWidth
                  />
                )}
              />
            </Stack>
            <TextField
              label="Notas adicionales"
              multiline
              minRows={3}
              value={notes}
              onChange={(e) => setNotes(e.target.value)}
              fullWidth
            />
            {formError && <Alert severity="error">{formError}</Alert>}
            {relevantConflicts.length > 0 && !formError && (
              <Alert severity="warning">
                Hay cruces en el horario elegido. Ajusta la hora para evitar conflictos.
              </Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={resetAndClose} disabled={mutation.isPending}>
            {hasToken ? 'Cancelar' : 'Cerrar'}
          </Button>
          {hasToken ? (
            <Button variant="contained" type="submit" disabled={mutation.isPending}>
              {mutation.isPending ? 'Reservando…' : 'Confirmar reserva'}
            </Button>
          ) : (
            <Button
              variant="contained"
              component="a"
              href={STUDIO_WHATSAPP_URL}
              target="_blank"
              rel="noreferrer"
              sx={{ textTransform: 'none' }}
            >
              Escribir por WhatsApp
            </Button>
          )}
        </DialogActions>
      </form>
    </Dialog>
  );
}

const SectionTitle = ({
  title,
  kicker,
  actions,
}: {
  title: string;
  kicker?: string;
  actions?: React.ReactNode;
}) => (
  <Stack spacing={1} direction="row" alignItems="center" justifyContent="space-between" sx={{ mb: 2 }}>
    <Stack direction="row" spacing={1} alignItems="center">
      {kicker && (
        <Chip
          label={kicker}
          size="small"
          sx={{ bgcolor: 'rgba(255,255,255,0.12)', color: 'primary.contrastText', fontWeight: 600 }}
        />
      )}
      <Typography variant="h4" sx={{ fontWeight: 800, letterSpacing: '-0.02em' }}>
        {title}
      </Typography>
    </Stack>
    {actions && <Box sx={{ display: 'flex', alignItems: 'center', gap: 1 }}>{actions}</Box>}
  </Stack>
);

const GradientCard = ({
  title,
  children,
  actions,
}: {
  title: string;
  children: React.ReactNode;
  actions?: React.ReactNode;
}) => (
  <Box
    sx={{
      p: 3,
      borderRadius: 3,
      background: 'linear-gradient(180deg, rgba(10,16,28,0.84), rgba(10,16,28,0.72))',
      backdropFilter: 'blur(14px)',
      border: '1px solid rgba(255,255,255,0.1)',
      boxShadow: '0 30px 60px rgba(0,0,0,0.35)',
    }}
  >
    <Stack direction="row" justifyContent="space-between" alignItems="center" sx={{ mb: 2 }}>
      <Typography variant="h6" sx={{ fontWeight: 700 }}>
        {title}
      </Typography>
      {actions}
    </Stack>
    {children}
  </Box>
);

interface RecordingItem {
  id: string;
  title: string;
  artist: string;
  description: string;
  resource: RecordsResourceDTO;
  media?: NativeSessionMedia;
  youtubeUrl?: string;
  recordedAt: string;
  vibe: string;
  youtubeId?: string;
  url?: string;
  duration?: string;
  sortOrder: number;
}
interface ReleaseLink {
  platform: string;
  url: string;
  accent: string;
}

interface ReleaseItem {
  id: string;
  title: string;
  artist: string;
  blurb: string;
  cover: string;
  releasedOn: string;
  links: ReleaseLink[];
  primaryUrl?: string;
  duration?: string;
  sortOrder: number;
}
interface SessionItem {
  id: string;
  title: string;
  guests: string;
  media?: NativeSessionMedia;
  embedUrl?: string;
  resource: RecordsResourceDTO;
  premiere?: PremiereEntry;
  duration: string;
  description: string;
  url: string;
  sortOrder: number;
}

const sortSessions = (items: SessionItem[]): SessionItem[] =>
  [...items].sort((a, b) => a.sortOrder - b.sortOrder || a.title.localeCompare(b.title));

const sortRecordings = (items: RecordingItem[]): RecordingItem[] =>
  [...items].sort((a, b) => a.sortOrder - b.sortOrder || a.title.localeCompare(b.title));

const formatDurationMs = (ms?: number): string => {
  if (ms == null || ms < 0) return '';
  const totalSeconds = Math.floor(ms / 1000);
  const hours = Math.floor(totalSeconds / 3600);
  const minutes = Math.floor((totalSeconds % 3600) / 60);
  const seconds = totalSeconds % 60;
  return hours > 0
    ? `${hours}:${String(minutes).padStart(2, '0')}:${String(seconds).padStart(2, '0')}`
    : `${minutes}:${String(seconds).padStart(2, '0')}`;
};

const primaryResource = (resources: RecordsResourceDTO[], kind?: RecordsResourceDTO['kind']) =>
  resources.find((resource) => resource.primary && (!kind || resource.kind === kind))
    ?? resources.find((resource) => !kind || resource.kind === kind);

const resourceLink = (resource: RecordsResourceDTO): ReleaseLink => ({
  platform: resource.label ?? (resource.providerCode === 'spotify' ? 'Spotify' : resource.providerCode === 'youtube' ? 'YouTube' : resource.providerCode),
  url: resource.url,
  accent: resource.providerCode === 'spotify' ? '#1db954' : resource.providerCode === 'youtube' ? '#ff0033' : '#a5b4fc',
});

const mapRecordsRelease = (release: RecordsReleaseDTO): ReleaseItem => {
  const resource = primaryResource(release.resources, 'audio-track');
  const duration = formatDurationMs(resource?.durationMs);
  return {
    id: release.id,
    title: release.title,
    artist: release.contributors.map((contributor) => contributor.name).join(', ') || 'TDF Records',
    releasedOn: release.releaseDate ?? duration,
    duration: duration.length > 0 ? duration : undefined,
    blurb: release.description ?? '',
    cover: resource?.thumbnailUrl ?? '',
    links: release.resources.map(resourceLink),
    primaryUrl: resource?.url ?? release.resources[0]?.url,
    sortOrder: release.sortOrder,
  };
};

const mapRecordsRecording = (recording: RecordsRecordingDTO): RecordingItem | null => {
  // A recording hosted by TDF plays here even when it also has a YouTube copy.
  const hosted = recording.resources.find((candidate) => candidate.kind === 'video' && nativeSessionMedia(candidate));
  const resource = hosted ?? primaryResource(recording.resources, 'video');
  if (!resource) return null;
  const media = hosted && nativeSessionMedia(hosted);
  const duration = formatDurationMs(media?.range ? media.range.endMs - media.range.startMs : recording.durationMs ?? resource.durationMs);
  return {
    id: recording.id,
    title: recording.title,
    artist: recording.contributors.map((contributor) => contributor.name).join(', ') || (media?.artist ?? ''),
    description: recording.description ?? '',
    media,
    youtubeUrl: media && recording.resources.find((candidate) => candidate.providerCode === 'youtube' && candidate.availability !== 'unavailable')?.url,
    resource,
    recordedAt: duration,
    vibe: 'Video',
    youtubeId: resource.providerCode === 'youtube' ? resource.externalCode : undefined,
    url: media ? `/records?recording=${encodeURIComponent(recording.id)}` : resource.url,
    duration: duration || undefined,
    sortOrder: recording.sortOrder,
  };
};

const mapRecordsSession = (session: RecordsSessionDTO): SessionItem | null => {
  const resource = primaryResource(session.resources, 'video');
  if (!resource) return null;
  const media = nativeSessionMedia(resource);
  if (resource.providerCode !== 'youtube' && !media) return null;
  return {
    id: session.id,
    title: session.title,
    guests: session.contributors.map((contributor) => contributor.name).join(', '),
    media,
    resource,
    premiere: media ? premiereEntry(resource.providerMetadata) : undefined,
    embedUrl: media || resource.availability === 'unavailable' || resource.providerMetadata?.['embeddable'] === false
      ? undefined : `https://www.youtube.com/embed/${resource.externalCode}`,
    duration: formatDurationMs(resource.durationMs),
    description: session.description ?? '',
    url: media ? `/records?session=${encodeURIComponent(session.id)}` : resource.url,
    sortOrder: session.sortOrder,
  };
};

const sortReleases = (items: ReleaseItem[]): ReleaseItem[] =>
  [...items].sort((a, b) => a.sortOrder - b.sortOrder || a.title.localeCompare(b.title));

// A hosted recording already plays on its card, so only its YouTube copy is worth a button.
const externalUrl = (item: RecordingItem) => item.media ? item.youtubeUrl : item.url;

const RecordingsGrid = ({ items, selection }: { items: RecordingItem[]; selection: PublicationSelection }) => (
  <LazyPaginatedList
    items={items}
    pagination={{ itemLabel: 'grabaciones', initialRowsPerPage: 6, selectedIndex: selection.index, resetKey: selection.requested }}
    renderItems={(visibleItems) => (
      <Grid container spacing={3}>
        {visibleItems.map((item) => (
      <Grid item key={`${item.sortOrder}-${item.title}`} xs={12} md={4}>
        <Card component={PublicationAnchor} selected={selection.requested === item.id}
          sx={{
            height: '100%',
            bgcolor: 'rgba(255,255,255,0.03)',
            border: '1px solid rgba(255,255,255,0.08)',
            borderRadius: 3,
            overflow: 'hidden',
            display: 'flex',
            flexDirection: 'column',
          }}
        >
          {item.media ? <NativeRecordingPlayer media={item.media} title={item.title} poster={item.resource.thumbnailUrl} /> : <Box
            component={item.url ? MuiLink : 'div'}
            aria-label={item.url ? `${item.resource.availability === 'unavailable' ? 'Consultar fuente de' : 'Reproducir'} ${item.title}` : undefined}
            href={item.url}
            target={item.url ? '_blank' : undefined}
            rel={item.url ? 'noopener noreferrer' : undefined}
            sx={{ height: 220, display: 'block', textDecoration: 'none' }}
          >
            <RecordThumbnail resource={item.resource} title={item.title} />
          </Box>}
          <CardContent sx={{ flexGrow: 1, display: 'flex', flexDirection: 'column', gap: 1.5 }}>
            {!item.media && item.url && item.resource.availability !== 'unavailable' && item.resource.providerMetadata?.['embeddable'] !== false && <SessionVideoPreview url={item.url} title={item.title} />}
            <Stack direction="row" spacing={1} alignItems="center">
              <Chip label={item.vibe} size="small" sx={{ bgcolor: 'rgba(255,255,255,0.08)' }} />
              {(item.duration ?? item.recordedAt) && (
                <Typography variant="caption" sx={{ color: 'text.secondary' }}>
                  {item.duration ?? item.recordedAt}
                </Typography>
              )}
            </Stack>
            <Typography variant="h6" sx={{ fontWeight: 800, letterSpacing: '-0.01em' }}>
              {item.url ? (
                <MuiLink
                  href={item.url}
                  target="_blank"
                  rel="noopener noreferrer"
                  underline="hover"
                  color="inherit"
                >
                  {item.title}
                </MuiLink>
              ) : (
                item.title
              )}
            </Typography>
            <Typography variant="subtitle2" sx={{ color: 'text.secondary', fontWeight: 700 }}>
              {item.artist}
            </Typography>
            <RecordDescription text={item.description} title={item.title} />
            {externalUrl(item) && (
              <Box sx={{ mt: 'auto' }}>
                <Button
                  component={MuiLink}
                  href={externalUrl(item)}
                  target="_blank"
                  rel="noopener noreferrer"
                  variant="outlined"
                  size="small"
                  startIcon={<PlayCircleOutlineIcon />}
                  sx={{ textTransform: 'none' }}
                >
                  {item.resource.availability === 'unavailable' ? 'Consultar en YouTube' : item.media ? 'Ver en YouTube' : 'Ver video'}
                </Button>
              </Box>
            )}
            <InteractionPanel kind="recording" entityKey={item.id} />
          </CardContent>
        </Card>
      </Grid>
        ))}
      </Grid>
    )}
  />
);

const ReleasesGrid = ({ items, selection }: { items: ReleaseItem[]; selection: PublicationSelection }) => (
  <LazyPaginatedList
    items={items}
    pagination={{ itemLabel: 'releases', initialRowsPerPage: 6, selectedIndex: selection.index, resetKey: selection.requested }}
    renderItems={(visibleItems) => (
      <Grid container spacing={3}>
        {visibleItems.map((release) => {
      const releaseHref = release.primaryUrl ?? release.links?.[0]?.url;
      const releaseMeta = release.duration ?? release.releasedOn;
      return (
        <Grid item xs={12} md={6} key={`${release.sortOrder}-${release.title}`}>
          <Card component={PublicationAnchor} selected={selection.requested === release.id}
            sx={{
              display: 'flex',
              flexDirection: { xs: 'column', sm: 'row' },
              gap: 2,
              bgcolor: 'rgba(255,255,255,0.03)',
              border: '1px solid rgba(255,255,255,0.08)',
              borderRadius: 3,
              overflow: 'hidden',
            }}
          >
            <Box
              sx={{
                width: { xs: '100%', sm: 200 },
                minHeight: 200,
                background: release.cover
                  ? `linear-gradient(180deg, rgba(0,0,0,0.1), rgba(0,0,0,0.35)), url(${release.cover})`
                  : 'linear-gradient(135deg, rgba(29,185,84,0.28), rgba(59,130,246,0.2))',
                backgroundSize: 'cover',
                backgroundPosition: 'center',
                borderRight: { sm: '1px solid rgba(255,255,255,0.06)' },
              }}
            />
            <CardContent sx={{ flex: 1, display: 'flex', flexDirection: 'column', gap: 1.5 }}>
              <Stack direction="row" spacing={1} alignItems="center">
                <Chip label="Canción" size="small" sx={{ bgcolor: 'rgba(255,255,255,0.08)' }} />
                {releaseMeta && (
                  <Typography variant="caption" sx={{ color: 'text.secondary' }}>
                    {releaseMeta}
                  </Typography>
                )}
              </Stack>
              <Typography variant="h6" sx={{ fontWeight: 800 }}>
                {releaseHref ? (
                  <MuiLink
                    href={releaseHref}
                    target="_blank"
                    rel="noopener noreferrer"
                    underline="hover"
                    color="inherit"
                  >
                    {release.title}
                  </MuiLink>
                ) : (
                  release.title
                )}
              </Typography>
              <Typography variant="subtitle2" sx={{ color: 'text.secondary', fontWeight: 700 }}>
                {release.artist}
              </Typography>
              {release.blurb && (
                <RecordDescription text={release.blurb} title={release.title} plain />
              )}
              <Stack direction="row" spacing={1} flexWrap="wrap">
                {release.links.map((link) => (
                  <Button
                    key={link.platform}
                    component={MuiLink}
                    href={link.url}
                    target="_blank"
                    rel="noopener noreferrer"
                    variant="contained"
                    size="small"
                    sx={{
                      textTransform: 'none',
                      bgcolor: link.accent,
                      color: '#0b0d12',
                      fontWeight: 700,
                      '&:hover': { opacity: 0.9, bgcolor: link.accent },
                    }}
                  >
                    {link.platform}
                  </Button>
                ))}
              </Stack>
              <InteractionPanel kind="record_release" entityKey={release.id} />
            </CardContent>
          </Card>
        </Grid>
      );
        })}
      </Grid>
    )}
  />
);

// A contest premiere counts the fan's return and listen on its canonical Records link too.
const SessionCard = ({ video, selected, signedIn }: { video: SessionItem; selected: boolean; signedIn: boolean }) => {
  const sessionHref = video.url;
  const engagement = usePremiereEngagement(video.premiere, signedIn, selected && !!video.media);
  const handlers = video.premiere ? engagement : {};
  return (
        <Grid item xs={12} md={4}>
          <Card component={PublicationAnchor} selected={selected}
            sx={{
              height: '100%',
              bgcolor: 'rgba(255,255,255,0.03)',
              border: '1px solid rgba(255,255,255,0.08)',
              borderRadius: 3,
              overflow: 'hidden',
              display: 'flex',
              flexDirection: 'column',
            }}
          >
            <Box sx={{ position: 'relative', pt: '56.25%', backgroundColor: '#0f1117' }}>
              {video.media ? <Box component="video" controls preload="metadata" src={video.media.video} {...handlers}
                aria-label={video.title} sx={{ position: 'absolute', inset: 0, width: '100%', height: '100%' }} />
                : video.embedUrl ? <MediaFrame
                src={video.embedUrl}
                title={video.title}
                allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture"
                allowFullScreen
                sx={{
                  position: 'absolute',
                  inset: 0,
                  width: '100%',
                  height: '100%',
                  border: 0,
                }}
              /> : <Box component="a" href={sessionHref} target="_blank" rel="noopener noreferrer"
                aria-label={`Consultar en YouTube: ${video.title}`} sx={{ position: 'absolute', inset: 0 }}>
                <RecordThumbnail resource={video.resource} title={video.title} />
              </Box>}
            </Box>
            <CardContent sx={{ flexGrow: 1, display: 'flex', flexDirection: 'column', gap: 1 }}>
              <Stack direction="row" spacing={1} alignItems="center">
                <Chip label="Sesión en vivo" size="small" sx={{ bgcolor: 'rgba(255,255,255,0.08)' }} />
                <Typography variant="caption" sx={{ color: 'text.secondary' }}>
                  {video.duration}
                </Typography>
              </Stack>
              <Typography variant="h6" sx={{ fontWeight: 800 }}>
                <MuiLink
                  href={sessionHref}
                  target="_blank"
                  rel="noopener noreferrer"
                  underline="hover"
                  color="inherit"
                >
                  {video.title}
                </MuiLink>
              </Typography>
              <Typography variant="subtitle2" sx={{ color: 'text.secondary', fontWeight: 700 }}>
                {video.guests}
              </Typography>
              {video.media && <Box component="audio" controls preload="none" src={video.media.audio} {...handlers}
                aria-label={`Audio · ${video.title}`} sx={{ width: '100%' }} />}
              <RecordDescription text={video.description} title={video.title} />
              <InteractionPanel kind="recording_session" entityKey={video.id} />
            </CardContent>
          </Card>
        </Grid>
  );
};

const SessionsGrid = ({ items, selection, signedIn }: { items: SessionItem[]; selection: PublicationSelection; signedIn: boolean }) => (
  <LazyPaginatedList
    items={items}
    pagination={{ itemLabel: 'sesiones', initialRowsPerPage: 6, selectedIndex: selection.index, resetKey: selection.requested }}
    renderItems={(visibleItems) => (
      <Grid container spacing={3}>
        {visibleItems.map((video) => (
          <SessionCard key={video.id} video={video} selected={selection.requested === video.id} signedIn={signedIn} />
        ))}
      </Grid>
    )}
  />
);

export default function RecordsPublicPage() {
  useDocumentTitle('Lanzamientos y sesiones');
  const { t } = useTranslation();
  const recordsFeedQuery = useQuery({
    queryKey: ['records-feed', 'es'],
    queryFn: () => Records.getFeed('es'),
    staleTime: 5 * 60 * 1000,
  });
  const { session } = useSession();
  const canManageReleases = useMemo(
    () => canAccessPath('/label/releases', session?.roles, session?.modules),
    [session?.modules, session?.roles],
  );

  const sessions = useMemo(
    () => sortSessions((recordsFeedQuery.data?.sessions ?? []).map(mapRecordsSession).filter((item): item is SessionItem => item != null)),
    [recordsFeedQuery.data?.sessions],
  );
  const releases = useMemo(
    () => sortReleases((recordsFeedQuery.data?.releases ?? []).map(mapRecordsRelease)),
    [recordsFeedQuery.data?.releases],
  );
  const recordings = useMemo(
    () => sortRecordings((recordsFeedQuery.data?.recordings ?? []).map(mapRecordsRecording).filter((item): item is RecordingItem => item != null)),
    [recordsFeedQuery.data?.recordings],
  );
  const recordingSelection = usePublicationSelection('recording', recordings.map((item) => item.id), recordsFeedQuery.isLoading);
  const releaseSelection = usePublicationSelection('release', releases.map((item) => item.id), recordsFeedQuery.isLoading);
  const sessionSelection = usePublicationSelection('session', sessions.map((item) => item.id), recordsFeedQuery.isLoading);
  const sessionsLoading = recordsFeedQuery.isLoading;
  const releasesLoading = recordsFeedQuery.isLoading;
  const recordingsLoading = recordsFeedQuery.isLoading;
  const sessionsError = recordsFeedQuery.isError;
  const releasesError = recordsFeedQuery.isError;
  const recordingsError = recordsFeedQuery.isError;

  const heroTitle = 'Historias desde el estudio, lanzamientos y sesiones en vivo de TDF en un solo lugar.';
  const heroEyebrow = 'TDF Records · Estudio y lanzamientos';
  const heroSubtitle =
    'Descubre lo que suena y se graba en TDF: sesiones recientes, lanzamientos oficiales y videos en vivo desde un solo lugar.';
  const heroSupportText =
    'Cuéntanos qué quieres grabar mediante el formulario público seguro. El equipo confirmará disponibilidad antes de cualquier pago.';
  const heroCta = 'Reservar sesión';
  const heroSecondaryCta = 'Ver lanzamientos';
  const recordingsIntro =
    'Videos recientes del canal TDF Records que muestran el ambiente, el sonido y la energía del estudio.';
  const releasesIntro =
    'Escucha canciones del playlist RELEASES by TDF y salta directo a Spotify.';
  const sessionsIntro =
    'Sesiones en vivo, tomas especiales y performances para descubrir el catálogo en movimiento.';

  return (
    <Box
      sx={{
        minHeight: '100vh',
        bgcolor: '#07090f',
        color: '#e5e7eb',
        background:
          'radial-gradient(circle at 20% 20%, rgba(120,119,198,0.18), transparent 25%), radial-gradient(circle at 80% 0%, rgba(45,212,191,0.16), transparent 25%)',
      }}
    >
      <Box
        sx={{
          position: 'relative',
          overflow: 'hidden',
          borderBottom: '1px solid rgba(255,255,255,0.06)',
          background:
            'linear-gradient(135deg, rgba(12,18,28,0.9), rgba(12,18,28,0.6)), url(https://images.unsplash.com/photo-1483412033650-1015ddeb83d1?auto=format&fit=crop&w=1800&q=80) center/cover',
        }}
      >
        <Container maxWidth="lg" sx={{ py: { xs: 8, md: 12 } }}>
          <Box sx={{ display: 'flex', justifyContent: 'center', mb: 3 }}>
            <PublicBrandBar tagline="TDF Records · Estudio · Lanzamientos · Sesiones" />
          </Box>
          <Stack spacing={3} maxWidth="md">
            <Chip
              label={heroEyebrow}
              sx={{
                width: 'fit-content',
                bgcolor: 'rgba(255,255,255,0.08)',
                color: '#e5e7eb',
                fontWeight: 700,
              }}
            />
            {canManageReleases && (
              <Stack direction="row" spacing={1}>
                <Tooltip title="Ir a CRUD de lanzamientos">
                  <Button
                    component={RouterLink}
                    to="/label/releases"
                    variant="outlined"
                    size="small"
                    sx={{ borderColor: 'rgba(255,255,255,0.2)', color: '#e5e7eb' }}
                  >
                    Gestionar lanzamientos
                  </Button>
                </Tooltip>
              </Stack>
            )}
            <Typography component="h1" variant="h2" sx={{ fontWeight: 900, letterSpacing: '-0.03em', lineHeight: 1.05 }}>
              {heroTitle}
            </Typography>
            <Typography variant="h6" sx={{ color: 'rgba(226,232,240,0.82)', maxWidth: 640 }}>
              {heroSubtitle}
            </Typography>
            <Stack spacing={1.5}>
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
                <Button
                  variant="contained"
                  size="large"
                  component={RouterLink}
                  to="/reservar"
                  sx={{
                    bgcolor: '#7c3aed',
                    color: '#f8fafc',
                    fontWeight: 800,
                    px: 3,
                    textTransform: 'none',
                    '&:hover': { bgcolor: '#6d28d9' },
                  }}
                >
                  {heroCta}
                </Button>
                <Button
                  variant="outlined"
                  size="large"
                  href="#releases"
                  sx={{
                    borderColor: 'rgba(255,255,255,0.3)',
                    color: '#e5e7eb',
                    textTransform: 'none',
                  }}
                >
                  {heroSecondaryCta}
                </Button>
                <Button
                  component={RouterLink}
                  to="/fans"
                  variant="text"
                  size="large"
                  sx={{ color: '#e5e7eb', textTransform: 'none' }}
                >
                  Comunidad
                </Button>
              </Stack>
              <Typography variant="body2" color="rgba(226,232,240,0.8)">
                {heroSupportText}
              </Typography>
            </Stack>
          </Stack>
          <Stack
            direction={{ xs: 'column', md: 'row' }}
            spacing={3}
            sx={{ mt: 6, flexWrap: 'wrap' }}
          >
            <GradientCard
              title="Videos recientes"
              actions={null}
            >
              <Stack spacing={0.75} sx={{ mb: 1 }}>
                <Typography variant="body2" sx={{ color: 'rgba(226,232,240,0.82)' }}>
                  Explora sesiones, DJ sets y momentos del canal TDF Records sin repetir videos ya destacados.
                </Typography>
              </Stack>
              <Stack direction="row" spacing={1} alignItems="center">
                {recordings.slice(0, 3).map((item) => (
                  <Box key={item.title} sx={{ width: 40, height: 40, borderRadius: 1, overflow: 'hidden' }}>
                    <RecordThumbnail resource={item.resource} title={item.title} compact />
                  </Box>
                ))}
              </Stack>
            </GradientCard>
            <GradientCard
              title="Sesiones en vivo TDF"
              actions={null}
            >
              <Stack spacing={1}>
                {sessions.slice(0, 2).map((video) => {
                  const sessionHref = video.url;
                  return (
                    <Stack key={video.id} direction="row" spacing={1} alignItems="center">
                      <Chip label="Sesión" size="small" sx={{ bgcolor: 'rgba(255,255,255,0.08)' }} />
                      <Typography variant="body2" sx={{ fontWeight: 700 }}>
                        <MuiLink
                          href={sessionHref}
                          target="_blank"
                          rel="noopener noreferrer"
                          underline="hover"
                          color="inherit"
                        >
                          {video.title}
                        </MuiLink>
                      </Typography>
                    </Stack>
                  );
                })}
              </Stack>
            </GradientCard>
            <GradientCard
              title="Lanzamientos"
              actions={
                canManageReleases ? (
                  <Stack direction="row" spacing={0.5}>
                    <Tooltip title="Ir a CRUD de lanzamientos">
                      <IconButton
                        component={RouterLink}
                        to="/label/releases"
                        aria-label="Ir al CRUD de lanzamientos"
                        size="small"
                        sx={{ color: 'rgba(229,231,235,0.9)' }}
                      >
                        <EditIcon fontSize="small" />
                      </IconButton>
                    </Tooltip>
                  </Stack>
                ) : null
              }
            >
              <Stack spacing={1}>
                {releases.slice(0, 4).map((release) => {
                  const releaseHref = release.primaryUrl ?? release.links?.[0]?.url;
                  return (
                    <Typography key={`${release.sortOrder}-${release.title}`} variant="body2" sx={{ fontWeight: 700 }}>
                      {releaseHref ? (
                        <MuiLink
                          href={releaseHref}
                          target="_blank"
                          rel="noopener noreferrer"
                          underline="hover"
                          color="inherit"
                        >
                          {release.title}
                        </MuiLink>
                      ) : (
                        release.title
                      )}{' '}
                      · {release.artist}
                    </Typography>
                  );
                })}
                {releases.length === 0 && (
                  <Typography variant="body2" sx={{ color: 'rgba(226,232,240,0.82)' }}>
                    Publica lanzamientos aprobados para activar este resumen.
                  </Typography>
                )}
              </Stack>
            </GradientCard>
          </Stack>
        </Container>
      </Box>

      <Container maxWidth="lg" sx={{ py: { xs: 6, md: 10 } }}>
        <Box sx={{ mb: 6 }}>
          <SectionTitle
            title="Grabaciones recientes"
            kicker="Estudio"
            actions={null}
          />
          <Stack spacing={0.75} sx={{ maxWidth: 760, mb: 3 }}>
            <Typography variant="body1" sx={{ color: 'text.secondary' }}>
              {recordingsIntro}
            </Typography>
          </Stack>
          <SelectedRecordPublication kind="recording" selection={recordingSelection} loading={recordingsLoading} />
          {recordingsLoading ? (
            <Stack direction="row" spacing={1.5} alignItems="center" sx={{ color: 'text.secondary' }}>
              <CircularProgress size={20} color="inherit" aria-label={t('auditAccessibility.loadingPublishedRecordings')} />
              <Typography variant="body2">Cargando grabaciones publicadas…</Typography>
            </Stack>
          ) : recordingsError ? (
            <Alert severity="warning">No pudimos cargar las grabaciones publicadas.</Alert>
          ) : recordings.length > 0 ? (
            <RecordingsGrid items={recordings} selection={recordingSelection} />
          ) : (
            <Alert severity="info">
              No hay grabaciones publicadas en esta colección todavía.
            </Alert>
          )}
        </Box>

        <Box id="releases" sx={{ mb: 6 }}>
          <SectionTitle
            title="Lanzamientos TDF Records"
            kicker="Sello"
            actions={
              canManageReleases && (
                <Stack direction="row" spacing={1}>
                  <Button
                    component={RouterLink}
                    to="/label/releases"
                    size="small"
                    variant="outlined"
                  >
                    Gestionar lanzamientos
                  </Button>
                </Stack>
              )
            }
          />
          <Stack spacing={0.75} sx={{ maxWidth: 760, mb: 3 }}>
            <Typography variant="body1" sx={{ color: 'text.secondary' }}>
              {releasesIntro}
            </Typography>
          </Stack>
          <SelectedRecordPublication kind="record_release" selection={releaseSelection} loading={releasesLoading} />
          {releasesLoading ? (
            <Stack direction="row" spacing={1.5} alignItems="center" sx={{ color: 'text.secondary' }}>
              <CircularProgress size={20} color="inherit" aria-label={t('auditAccessibility.loadingPublishedReleases')} />
              <Typography variant="body2">Cargando lanzamientos publicados…</Typography>
            </Stack>
          ) : releasesError ? (
            <Alert severity="warning">No pudimos cargar los lanzamientos publicados.</Alert>
          ) : releases.length > 0 ? (
            <ReleasesGrid items={releases} selection={releaseSelection} />
          ) : (
            <Alert
              severity={canManageReleases ? 'info' : 'warning'}
              action={
                canManageReleases ? (
                  <Button
                    component={RouterLink}
                    to="/label/releases"
                    size="small"
                    color="inherit"
                  >
                    Gestionar lanzamientos
                  </Button>
                ) : undefined
              }
            >
              No hay lanzamientos publicados todavía.
            </Alert>
          )}
        </Box>

        <Box sx={{ mb: 6 }}>
          <SectionTitle
            title="Sesiones en vivo TDF"
            kicker="YouTube"
            actions={null}
          />
          <Stack spacing={0.75} sx={{ maxWidth: 760, mb: 3 }}>
            <Typography variant="body1" sx={{ color: 'text.secondary' }}>
              {sessionsIntro}
            </Typography>
          </Stack>
          <SelectedRecordPublication kind="recording_session" selection={sessionSelection} loading={sessionsLoading} />
          {sessionsLoading ? (
            <Stack direction="row" spacing={1.5} alignItems="center" sx={{ color: 'text.secondary' }}>
              <CircularProgress size={20} color="inherit" aria-label={t('auditAccessibility.loadingPublishedSessions')} />
              <Typography variant="body2">Cargando sesiones publicadas…</Typography>
            </Stack>
          ) : sessionsError ? (
            <Alert severity="warning">No pudimos cargar las sesiones publicadas.</Alert>
          ) : sessions.length > 0 ? (
            <SessionsGrid items={sessions} selection={sessionSelection} signedIn={!!session} />
          ) : (
            <Alert severity="info">
              No hay sesiones publicadas en esta colección todavía.
            </Alert>
          )}
        </Box>

      </Container>
    </Box>
  );
}
