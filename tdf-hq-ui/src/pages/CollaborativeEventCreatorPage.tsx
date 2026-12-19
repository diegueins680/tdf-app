import { useEffect, useMemo, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import {
  Accordion,
  AccordionDetails,
  AccordionSummary,
  Alert,
  Autocomplete,
  Avatar,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  FormControlLabel,
  Grid,
  MenuItem,
  Stack,
  Switch,
  TextField,
  ToggleButton,
  ToggleButtonGroup,
  Typography,
} from '@mui/material';
import AddPhotoAlternateOutlinedIcon from '@mui/icons-material/AddPhotoAlternateOutlined';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import CalendarMonthIcon from '@mui/icons-material/CalendarMonth';
import CheckCircleOutlineIcon from '@mui/icons-material/CheckCircleOutline';
import ExpandMoreIcon from '@mui/icons-material/ExpandMore';
import GroupsOutlinedIcon from '@mui/icons-material/GroupsOutlined';
import MicExternalOnOutlinedIcon from '@mui/icons-material/MicExternalOnOutlined';
import LockOutlinedIcon from '@mui/icons-material/LockOutlined';
import PublicIcon from '@mui/icons-material/Public';
import RocketLaunchOutlinedIcon from '@mui/icons-material/RocketLaunchOutlined';
import { DateTime } from 'luxon';
import { Link as RouterLink, useSearchParams } from 'react-router-dom';

import { Catalogs } from '../api/catalogs';
import {
  SocialEventsAPI,
  type SocialVenueDTO,
} from '../api/socialEvents';
import type { PartySelectorOption } from '../api/partySelector';
import PageShell from '../components/PageShell';
import EventLineupPicker from '../components/events/EventLineupPicker';
import EventPublishControl, { publishEvents, sessionGuard } from '../components/events/EventPublishControl';
import TicketPricePreview from '../components/events/TicketPricePreview';
import { UserSelector } from '../components/party-selector/PartySelector';
import { useSession } from '../session/SessionContext';
import { jamCircuitName, jamEventTypeCode, mentionsJamCircuit } from '../utils/jamCircuit';
import { canAccessPath } from '../utils/accessControl';
import { useLocalePreferences, wasTimezoneChosenOnThisDevice } from '../contexts/LocalePreferencesContext';
import { friendlyErrorMessage } from '../api/errorMessage';
import {
  MAX_REPEAT_DATES,
  MAX_REPEAT_SPAN_DAYS,
  REPEAT_LABELS,
  defaultRepeatUntil,
  describeRepeat,
  isEventRepeatFrequency,
  repeatFrequencies,
  repeatStarts,
  shortRepeatDate,
  type EventRepeatDraft,
} from '../utils/eventRecurrence';
import {
  EVENT_ART_ACCEPT,
  buildInitialCollaborativeEventDraft,
  createCollaborativeEvent,
  normalizeLineup,
  repeatClockProblem,
  repeatCollaborativeEvent,
  repeatWaitsForEvent,
  resolveEventCreatorTimezone,
  saveNamedLineup,
  validateEventArtFile,
  type CollaborativeEventCreationResult,
  type CollaborativeEventDraft,
  type EventCollaboratorDraft,
} from './collaborativeEventCreation';

const EVENT_CREATOR_DRAFT_KEY = 'tdf-event-creator:draft:v1';
const LOCAL_DATE_TIME_FORMAT = "yyyy-LL-dd'T'HH:mm";
const DURATION_OPTIONS = [
  { value: 60, label: '1 hora' },
  { value: 90, label: '1 h 30 min' },
  { value: 120, label: '2 horas' },
  { value: 180, label: '3 horas' },
  { value: 240, label: '4 horas' },
  { value: 360, label: '6 horas' },
  { value: 480, label: '8 horas' },
];

// The unlisted place copied into the public address is kept beside the draft,
// so a later correction still replaces that copy after a reload.
const copiedPlaceKey = (draftKey: string) => `${draftKey}:copied-place`;

const loadCopiedPlace = (draftKey: string, publicAddress: string | undefined): string => {
  if (typeof window === 'undefined') return '';
  try {
    const stored = window.localStorage.getItem(copiedPlaceKey(draftKey)) ?? '';
    return stored && stored === (publicAddress ?? '').trim() ? stored : '';
  } catch {
    return '';
  }
};

// Whether the organiser picked the event type, kept beside the draft so a jam
// draft starts as a Jam without overriding a type chosen before a reload.
const typeChosenKey = (draftKey: string) => `${draftKey}:type-chosen`;

const loadTypeChosen = (draftKey: string): boolean => {
  if (typeof window === 'undefined') return false;
  try {
    return window.localStorage.getItem(typeChosenKey(draftKey)) === '1';
  } catch {
    return false;
  }
};

const loadRepeat = (stored: unknown): EventRepeatDraft | null => {
  if (!stored || typeof stored !== 'object') return null;
  const { frequency, until } = stored as Partial<EventRepeatDraft>;
  return isEventRepeatFrequency(frequency) && typeof until === 'string' && /^\d{4}-\d{2}-\d{2}$/.test(until)
    ? { frequency, until }
    : null;
};

/** The later dates the draft would create, for the form's preview. */
const repeatPreview = (draft: CollaborativeEventDraft) => {
  const start = DateTime.fromFormat(draft.startAt, LOCAL_DATE_TIME_FORMAT, { zone: draft.timezone });
  if (!draft.repeat || !start.isValid) return null;
  return { start, ...repeatStarts(start, draft.repeat) };
};

const repeatSummary = (draft: CollaborativeEventDraft): string => {
  const preview = repeatPreview(draft);
  if (!preview || !draft.repeat) return '';
  const { starts, truncated } = preview;
  if (starts.length === 0) return 'No hay fechas antes del día final. Elige un día final posterior.';
  const clockProblem = repeatClockProblem(draft);
  if (clockProblem) return clockProblem;
  const listed = starts.length <= 4
    ? starts.map(shortRepeatDate).join(', ')
    : `${starts.slice(0, 3).map(shortRepeatDate).join(', ')} … ${shortRepeatDate(starts[starts.length - 1]!)}`;
  const count = `${starts.length} fecha${starts.length === 1 ? '' : 's'} más`;
  return `${describeRepeat(preview.start, draft.repeat.frequency)}: ${count} (${listed}).${
    truncated
      ? ` Se crean como máximo ${MAX_REPEAT_DATES} fechas, hasta ${MAX_REPEAT_SPAN_DAYS} días después del evento; para más, repite el evento después.`
      : ''
  }`;
};

const loadDraft = (timezone: string, draftKey: string): CollaborativeEventDraft => {
  const initial = buildInitialCollaborativeEventDraft(DateTime.now().setZone(timezone));
  if (typeof window === 'undefined') return initial;
  try {
    const stored = JSON.parse(
      window.localStorage.getItem(draftKey) ?? 'null',
    ) as Partial<CollaborativeEventDraft> | null;
    if (!stored || typeof stored !== 'object') return initial;
    return {
      ...initial,
      ...stored,
      publicAddress: typeof stored.publicAddress === 'string' ? stored.publicAddress : '',
      repeat: loadRepeat(stored.repeat),
      timezone: typeof stored.timezone === 'string' && stored.timezone.trim()
        ? stored.timezone : initial.timezone,
      durationMinutes: stored.durationMinutes === null
        ? null
        : DURATION_OPTIONS.some(({ value }) => value === stored.durationMinutes)
          ? stored.durationMinutes ?? initial.durationMinutes
          : initial.durationMinutes,
      collaborators: Array.isArray(stored.collaborators)
        ? stored.collaborators.filter(
            (collaborator): collaborator is EventCollaboratorDraft =>
              Boolean(
                collaborator
                && typeof collaborator.partyId === 'string'
                && typeof collaborator.displayName === 'string'
                && (collaborator.role === 'editor' || collaborator.role === 'viewer'),
              ),
          )
        : [],
      artists: Array.isArray(stored.artists)
        ? normalizeLineup(stored.artists.filter((artist) => Boolean(
            artist
            && typeof artist.artistName === 'string'
            && (artist.artistId === null || typeof artist.artistId === 'string'),
          )))
        : [],
    };
  } catch {
    return initial;
  }
};

const artistCountLabel = (count: number) => `${count} artista${count === 1 ? '' : 's'}`;

const eventDateLabel = (draft: CollaborativeEventDraft) => {
  const start = DateTime.fromFormat(draft.startAt, LOCAL_DATE_TIME_FORMAT, { zone: draft.timezone });
  if (!start.isValid) return 'Fecha por definir';
  if (draft.durationMinutes === null) {
    return `${start.setLocale('es').toFormat("ccc d LLL · HH:mm")} · fin por confirmar`;
  }
  const end = start.plus({ minutes: draft.durationMinutes });
  return `${start.setLocale('es').toFormat("ccc d LLL · HH:mm")}–${end.toFormat('HH:mm')}`;
};

const roleLabel = (role: EventCollaboratorDraft['role']) =>
  role === 'editor' ? 'Puede editar' : 'Solo lectura';

export default function CollaborativeEventCreatorPage() {
  const [search] = useSearchParams();
  const jam = search.get('circuito') === 'jams';
  return <EventCreator key={String(jam)} jam={jam} />;
}

function EventCreator({ jam }: { jam: boolean }) {
  const draftKey = jam ? `${EVENT_CREATOR_DRAFT_KEY}:jams` : EVENT_CREATOR_DRAFT_KEY;
  const { session } = useSession();
  const { locale, timezone: preferredTimezone, currency } = useLocalePreferences();
  const timezone = useMemo(
    () => resolveEventCreatorTimezone(
      preferredTimezone,
      Intl.DateTimeFormat().resolvedOptions().timeZone,
      wasTimezoneChosenOnThisDevice(preferredTimezone),
    ),
    [preferredTimezone],
  );
  const canPlanLogistics = canAccessPath('/social/eventos/0/logistica', session?.roles, session?.modules, session?.featureFlags);
  const qc = useQueryClient();
  const [draft, setDraft] = useState<CollaborativeEventDraft>(() => loadDraft(timezone, draftKey));
  const [creationResult, setCreationResult] =
    useState<CollaborativeEventCreationResult | null>(null);
  const [collaboratorCandidate, setCollaboratorCandidate] = useState<PartySelectorOption | null>(null);
  const sessionPartyId = session?.partyId != null ? String(session.partyId) : '';
  // The art lives only in memory: a File cannot be restored from the saved draft.
  const [artFile, setArtFile] = useState<File | null>(null);
  const [artProblem, setArtProblem] = useState('');
  const [artPreviewUrl, setArtPreviewUrl] = useState('');
  const artInputRef = useRef<HTMLInputElement>(null);
  useEffect(() => {
    if (!artFile || typeof URL.createObjectURL !== 'function') {
      setArtPreviewUrl('');
      return undefined;
    }
    const url = URL.createObjectURL(artFile);
    setArtPreviewUrl(url);
    return () => URL.revokeObjectURL(url);
  }, [artFile]);
  const chooseArt = (file: File | undefined) => {
    if (!file) return;
    const problem = validateEventArtFile(file);
    setArtProblem(problem ?? '');
    if (!problem) setArtFile(file);
  };

  const venuesQuery = useQuery({
    queryKey: ['social-venues'],
    queryFn: () => SocialEventsAPI.listVenues(),
  });
  const eventTypesQuery = useQuery({
    queryKey: ['catalogs', 'event-types', locale],
    queryFn: () => Catalogs.listPublicBatch(['event-types'], { locale, page: 1, pageSize: 200 }),
    staleTime: 5 * 60 * 1000,
  });
  // A place typed that is not in the venue list would otherwise be dropped on
  // blur. It is kept as the event's public address, where the organiser can see
  // and edit it, unless they already wrote an address.
  const [placeKeptAsAddress, setPlaceKeptAsAddress] = useState(
    () => loadCopiedPlace(draftKey, draft.publicAddress),
  );
  const [venueInput, setVenueInput] = useState(placeKeptAsAddress);
  const selectedVenue = useMemo(
    () => (venuesQuery.data ?? []).find(
      (venue) => String(venue.venueId ?? '') === draft.venueId,
    ) ?? null,
    [draft.venueId, venuesQuery.data],
  );
  const eventTypePage = eventTypesQuery.data?.catalogs.find(
    (catalog) => catalog.catalog.code === 'event-types',
  );
  const eventTypeOptions = eventTypePage?.items ?? [];
  const defaultEventTypeId = eventTypePage?.defaults.find(
    (entry) => entry.scopeKind === 'social-event' && entry.scopeId === 'global',
  )?.entityId;
  const selectedEventTypeIsAvailable = eventTypeOptions.some(
    (item) => item.id === draft.eventTypeId,
  );

  useEffect(() => {
    if (draft.eventTypeId || !defaultEventTypeId) return;
    setDraft((current) => current.eventTypeId ? current : { ...current, eventTypeId: defaultEventTypeId });
  }, [defaultEventTypeId, draft.eventTypeId]);

  // A circuit jam starts as a Jam once the catalog offers that type, until the
  // organiser picks a type themselves.
  const [typeChosen, setTypeChosen] = useState(() => loadTypeChosen(draftKey));
  const jamEventTypeId = jam
    ? eventTypeOptions.find((item) => item.code === jamEventTypeCode)?.id
    : undefined;
  useEffect(() => {
    if (!jamEventTypeId || typeChosen) return;
    setDraft((current) => current.eventTypeId === jamEventTypeId ? current : { ...current, eventTypeId: jamEventTypeId });
  }, [jamEventTypeId, typeChosen]);

  useEffect(() => {
    if (typeof window === 'undefined' || creationResult) return;
    try {
      window.localStorage.setItem(draftKey, JSON.stringify(draft));
      if (placeKeptAsAddress) window.localStorage.setItem(copiedPlaceKey(draftKey), placeKeptAsAddress);
      else window.localStorage.removeItem(copiedPlaceKey(draftKey));
      if (typeChosen) window.localStorage.setItem(typeChosenKey(draftKey), '1');
      else window.localStorage.removeItem(typeChosenKey(draftKey));
    } catch {
      // Draft persistence is a convenience; storage restrictions must not block creation.
    }
  }, [creationResult, draft, draftKey, placeKeptAsAddress, typeChosen]);

  const eventDraft = jam && !mentionsJamCircuit(draft.description)
    ? { ...draft, description: [draft.description.trim(), jamCircuitName].filter(Boolean).join('\n\n') }
    : draft;
  const creationMutation = useMutation({
    mutationFn: () => createCollaborativeEvent(eventDraft, {
      createEvent: SocialEventsAPI.createEvent,
      addCollaborator: (eventId, collaborator) =>
        SocialEventsAPI.createLogisticsMember(eventId, {
          elmPartyId: collaborator.partyId,
          elmRole: collaborator.role,
        }),
      saveLineup: SocialEventsAPI.updateEvent,
      uploadArt: (eventId, file) => SocialEventsAPI.uploadEventImage(eventId, file, file.name),
      repeatEvent: SocialEventsAPI.repeatEvent,
    }, artFile),
    onSuccess: (result) => {
      setCreationResult(result);
      try {
        window.localStorage.removeItem(draftKey);
        window.localStorage.removeItem(copiedPlaceKey(draftKey));
        window.localStorage.removeItem(typeChosenKey(draftKey));
      } catch {
        // Ignore storage restrictions after the server has accepted the event.
      }
      void qc.invalidateQueries({ queryKey: ['social-events'] });
      // The home panel lists the organizer's upcoming events.
      void qc.invalidateQueries({ queryKey: ['dashboard-my-events'] });
      void qc.invalidateQueries({ queryKey: ['event-logistics', result.event.eventId] });
    },
  });

  const retryCollaboratorsMutation = useMutation({
    mutationFn: async () => {
      const eventId = creationResult?.event.eventId?.trim();
      if (!eventId || !creationResult) return [];
      return Promise.allSettled(
        creationResult.failedCollaborators.map(({ collaborator }) =>
          SocialEventsAPI.createLogisticsMember(eventId, {
            elmPartyId: collaborator.partyId,
            elmRole: collaborator.role,
          }),
        ),
      );
    },
    onSuccess: (results) => {
      if (!creationResult) return;
      const recovered: EventCollaboratorDraft[] = [];
      const stillFailed: CollaborativeEventCreationResult['failedCollaborators'] = [];
      results.forEach((result, index) => {
        const previous = creationResult.failedCollaborators[index];
        if (!previous) return;
        if (result.status === 'fulfilled') {
          recovered.push(previous.collaborator);
        } else {
          stillFailed.push({
            collaborator: previous.collaborator,
            reason: friendlyErrorMessage(result.reason, 'No se pudo conceder acceso.'),
          });
        }
      });
      setCreationResult({
        ...creationResult,
        addedCollaborators: [...creationResult.addedCollaborators, ...recovered],
        failedCollaborators: stillFailed,
      });
      void qc.invalidateQueries({
        queryKey: ['event-logistics', creationResult.event.eventId],
      });
    },
  });

  const retryArtMutation = useMutation({
    mutationFn: ({ eventId, file }: { eventId: string; file: File }) =>
      SocialEventsAPI.uploadEventImage(eventId, file, file.name),
    onSuccess: (_result, { eventId }) => {
      setCreationResult((current) => current?.event.eventId === eventId
        ? { ...current, artUploaded: true, artError: null }
        : current);
      void qc.invalidateQueries({ queryKey: ['social-events'] });
      void qc.invalidateQueries({ queryKey: ['social-event', eventId] });
      void qc.invalidateQueries({ queryKey: ['public-upcoming-events'] });
      void qc.invalidateQueries({ queryKey: ['upcoming-events-carousel'] });
      void qc.invalidateQueries({ queryKey: ['public-event-ticket-storefront', eventId] });
      void qc.invalidateQueries({ queryKey: ['public-event-ticket-storefront', Number(eventId)] });
    },
    onError: (reason, { eventId }) => setCreationResult((current) => current?.event.eventId === eventId
      ? { ...current, artError: friendlyErrorMessage(reason, 'No se pudo subir el arte.') }
      : current),
  });

  const retryLineupMutation = useMutation({
    mutationFn: async () => {
      const eventId = creationResult?.event.eventId?.trim();
      if (!eventId) throw new Error('El evento no tiene un identificador válido.');
      return saveNamedLineup(eventId, eventDraft, SocialEventsAPI.updateEvent);
    },
    onSuccess: () => {
      setCreationResult((current) => current && { ...current, pendingArtists: [], lineupError: null });
      void qc.invalidateQueries({ queryKey: ['social-events'] });
    },
    onError: (reason) => setCreationResult((current) => current && {
      ...current,
      lineupError: friendlyErrorMessage(reason, 'No se pudo guardar a los artistas nuevos.'),
    }),
  });

  // The later dates copy the event as it is and are created once, so they wait
  // for the art, lineup and collaborators, and for any publication under way.
  const [publishBusy, setPublishBusy] = useState(false);
  const repeatWaits = !creationResult
    || repeatWaitsForEvent(creationResult)
    || retryArtMutation.isPending
    || retryLineupMutation.isPending
    || retryCollaboratorsMutation.isPending
    || publishBusy;
  const pageMounted = useRef(true);
  useEffect(() => { pageMounted.current = true; return () => { pageMounted.current = false; }; }, []);
  const repeatMutation = useMutation({
    mutationFn: async () => {
      const eventId = creationResult?.event.eventId?.trim();
      if (!eventId) throw new Error('El evento no tiene un identificador válido.');
      if (repeatWaits) throw new Error('Completa lo que falta del evento antes de crear las demás fechas.');
      const ensureSameSession = sessionGuard(pageMounted);
      const series = await repeatCollaborativeEvent(eventId, eventDraft, SocialEventsAPI.repeatEvent);
      // The dates exist now and cannot be created again, whatever happens below.
      setCreationResult((current) => current?.event.eventId === eventId
        ? { ...current, series, repeatPending: false, repeatError: null }
        : current);
      // A copy starts in planning. When this event is published by now, the
      // new dates follow it; a date that cannot be published stays in planning.
      const copies = series.esDates.slice(1).map((date) => date.esdEventId);
      let unpublished: string[] = [];
      try {
        ensureSameSession();
        const latest = await SocialEventsAPI.getEvent(eventId);
        if (latest.eventIsPublic && latest.eventPublicListable) {
          unpublished = await publishEvents(copies, undefined, ensureSameSession);
        }
      } catch {
        unpublished = copies;
      }
      return { eventId, unpublished };
    },
    onSuccess: ({ eventId, unpublished }) => {
      setCreationResult((current) => current?.event.eventId === eventId
        ? {
          ...current,
          repeatError: unpublished.length > 0
            ? `${unpublished.length} de las fechas quedaron en planificación; publícalas desde cada evento.`
            : null,
        }
        : current);
      void qc.invalidateQueries({ queryKey: ['social-events'] });
      void qc.invalidateQueries({ queryKey: ['dashboard-my-events'] });
    },
    onError: (reason) => setCreationResult((current) => current && {
      ...current,
      repeatError: friendlyErrorMessage(reason, 'No se pudieron crear las demás fechas.'),
    }),
  });

  const updateDraft = <Key extends keyof CollaborativeEventDraft>(
    key: Key,
    value: CollaborativeEventDraft[Key],
  ) => setDraft((current) => ({ ...current, [key]: value }));

  const addCollaborator = (party: PartySelectorOption) => {
    setDraft((current) => {
      if (String(party.partyId) === sessionPartyId || current.collaborators.some((item) => item.partyId === String(party.partyId))) return current;
      return {
        ...current,
        collaborators: [
          ...current.collaborators,
          {
            partyId: String(party.partyId),
            displayName: party.displayName,
            role: 'editor',
          },
        ],
      };
    });
    setCollaboratorCandidate(null);
  };

  const removeCollaborator = (partyId: string) => setDraft((current) => ({
    ...current,
    collaborators: current.collaborators.filter((collaborator) => collaborator.partyId !== partyId),
  }));

  const updateCollaboratorRole = (
    partyId: string,
    role: EventCollaboratorDraft['role'],
  ) => {
    setDraft((current) => ({
      ...current,
      collaborators: current.collaborators.map((collaborator) =>
        collaborator.partyId === partyId ? { ...collaborator, role } : collaborator
      ),
    }));
  };

  const startAnotherEvent = () => {
    // The next circuit jam starts as a Jam again, like the first one.
    const next = buildInitialCollaborativeEventDraft(DateTime.now().setZone(timezone));
    setDraft(jamEventTypeId ? { ...next, eventTypeId: jamEventTypeId } : next);
    setArtFile(null);
    setArtProblem('');
    setVenueInput('');
    setPlaceKeptAsAddress('');
    setTypeChosen(false);
    setCreationResult(null);
  };

  const artInput = (
    <input
      ref={artInputRef}
      type="file"
      accept={EVENT_ART_ACCEPT}
      hidden
      aria-label="Arte del evento"
      data-testid="event-art-input"
      onChange={(event) => {
        chooseArt(event.target.files?.[0]);
        event.target.value = '';
      }}
    />
  );

  if (creationResult) {
    const eventId = String(creationResult.event.eventId);
    const published = creationResult.event.eventIsPublic === true && creationResult.event.eventPublicListable === true;
    return (
      <PageShell
        title="Evento creado"
        subtitle={published ? 'Tu evento ya tiene una página pública.' : 'Tu borrador ya está listo para que el equipo lo desarrolle.'}
        maxWidth="md"
        actions={(
          <Button
            component={RouterLink}
            to="/social/eventos"
            startIcon={<ArrowBackIcon />}
          >
            Todos los eventos
          </Button>
        )}
      >
        <Card variant="outlined">
          <CardContent>
            <Stack spacing={2.5} alignItems="flex-start">
              <Avatar sx={{ width: 56, height: 56, bgcolor: 'success.main' }}>
                <CheckCircleOutlineIcon />
              </Avatar>
              <Box>
                <Typography variant="h4" fontWeight={800}>
                  {creationResult.event.eventTitle}
                </Typography>
                <Typography color="text.secondary">
                  {eventDateLabel(draft)} · {published ? 'publicado' : 'guardado como planificación'}
                </Typography>
              </Box>
              <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
                <Chip
                  icon={<GroupsOutlinedIcon />}
                  label={`${creationResult.addedCollaborators.length} colaborador${
                    creationResult.addedCollaborators.length === 1 ? '' : 'es'
                  } con acceso`}
                  color="success"
                  variant="outlined"
                />
                <Chip
                  icon={published ? <PublicIcon /> : <LockOutlinedIcon />}
                  label={published ? 'Visible públicamente' : draft.isPublic ? 'Pendiente de publicar' : 'Borrador privado'}
                  color={published ? 'success' : 'default'}
                  variant="outlined"
                />
                {creationResult.artUploaded && (
                  <Chip icon={<AddPhotoAlternateOutlinedIcon />} label="Arte cargado" color="success" variant="outlined" />
                )}
                {creationResult.series && (
                  <Chip
                    icon={<CalendarMonthIcon />}
                    label={`${creationResult.series.esDates.length} fechas`}
                    color="success"
                    variant="outlined"
                  />
                )}
                {draft.artists.length > creationResult.pendingArtists.length && (
                  <Chip
                    icon={<MicExternalOnOutlinedIcon />}
                    label={artistCountLabel(draft.artists.length - creationResult.pendingArtists.length)}
                    color="success"
                    variant="outlined"
                  />
                )}
              </Stack>

              {creationResult.artError && (
                <Stack spacing={1} sx={{ width: '100%' }}>
                  <Alert severity="warning">
                    El evento se creó, pero no se pudo subir el arte: {creationResult.artError}
                  </Alert>
                  {artInput}
                  {artFile && <Typography variant="body2" sx={{ overflowWrap: 'anywhere' }}>{artFile.name}</Typography>}
                  {artProblem && <Alert severity="error">{artProblem}</Alert>}
                  <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
                    <Button
                      onClick={() => {
                        if (creationResult.event.eventId && artFile) {
                          retryArtMutation.mutate({ eventId: creationResult.event.eventId, file: artFile });
                        }
                      }}
                      disabled={retryArtMutation.isPending || !creationResult.event.eventId || !artFile || Boolean(artProblem)}
                    >
                      {retryArtMutation.isPending ? 'Subiendo arte…' : 'Reintentar'}
                    </Button>
                    <Button
                      onClick={() => artInputRef.current?.click()}
                      disabled={retryArtMutation.isPending}
                    >
                      Elegir otro archivo
                    </Button>
                  </Stack>
                </Stack>
              )}
              {creationResult.pendingArtists.length > 0 && (
                <Alert
                  severity="warning"
                  action={(
                    <Button
                      color="inherit"
                      size="small"
                      onClick={() => retryLineupMutation.mutate()}
                      disabled={retryLineupMutation.isPending}
                    >
                      Reintentar
                    </Button>
                  )}
                  sx={{ width: '100%' }}
                >
                  El evento se creó, pero falta agregar a{' '}
                  {creationResult.pendingArtists.map((artist) => artist.artistName).join(', ')}
                  {creationResult.lineupError ? `: ${creationResult.lineupError}` : '.'}
                </Alert>
              )}

              {creationResult.failedCollaborators.length > 0 && (
                <Alert
                  severity="warning"
                  action={(
                    <Button
                      color="inherit"
                      size="small"
                      onClick={() => retryCollaboratorsMutation.mutate()}
                      disabled={retryCollaboratorsMutation.isPending}
                    >
                      Reintentar
                    </Button>
                  )}
                  sx={{ width: '100%' }}
                >
                  El evento se creó, pero falta dar acceso a{' '}
                  {creationResult.failedCollaborators
                    .map(({ collaborator }) => collaborator.displayName)
                    .join(', ')}.
                </Alert>
              )}

              {creationResult.series && (
                <Alert severity="success" sx={{ width: '100%' }}>
                  También se crearon {creationResult.series.esDates.length - 1} fechas más:{' '}
                  {creationResult.series.esDates.slice(1)
                    .map((date) => shortRepeatDate(DateTime.fromISO(date.esdStart, { zone: draft.timezone })))
                    .join(', ')}.
                </Alert>
              )}
              {creationResult.series && creationResult.repeatError && (
                <Alert severity="warning" sx={{ width: '100%' }}>{creationResult.repeatError}</Alert>
              )}
              {creationResult.repeatPending && (
                <Alert
                  severity={creationResult.repeatError ? 'warning' : 'info'}
                  action={(
                    <Button
                      color="inherit"
                      size="small"
                      onClick={() => repeatMutation.mutate()}
                      disabled={repeatMutation.isPending || repeatWaits}
                    >
                      {repeatMutation.isPending ? 'Creando…' : 'Crear las demás fechas'}
                    </Button>
                  )}
                  sx={{ width: '100%' }}
                >
                  {creationResult.repeatError
                    ? `No se pudieron crear las demás fechas: ${creationResult.repeatError}`
                    : 'Las demás fechas copiarán este evento tal como está. Completa lo que falta arriba y luego créalas.'}
                </Alert>
              )}

              {creationResult.event.eventId && (
                <EventPublishControl
                  key={eventId}
                  event={creationResult.event}
                  promptAfterSave
                  alsoPublish={creationResult.series?.esDates.slice(1).map((date) => date.esdEventId) ?? []}
                  blocked={repeatMutation.isPending}
                  onBusyChange={setPublishBusy}
                  artUploadFailed={Boolean(creationResult.artError)}
                  onPublished={(event) => setCreationResult((current) =>
                    current?.event.eventId === eventId ? { ...current, event } : current
                  )}
                />
              )}
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
                {canPlanLogistics && (
                  <Button
                    component={RouterLink}
                    to={`/social/eventos/${encodeURIComponent(eventId)}/logistica`}
                    variant="outlined"
                    startIcon={<RocketLaunchOutlinedIcon />}
                  >
                    Planificar con el equipo
                  </Button>
                )}
                <Button
                  component={RouterLink}
                  to={`/social/eventos/${encodeURIComponent(eventId)}`}
                  variant="outlined"
                >
                  Ver evento
                </Button>
                <Button onClick={startAnotherEvent} disabled={retryArtMutation.isPending}>Crear otro</Button>
              </Stack>
            </Stack>
          </CardContent>
        </Card>
      </PageShell>
    );
  }

  const mutationError = creationMutation.error
    ? friendlyErrorMessage(creationMutation.error, 'No se pudo crear el evento.')
    : '';

  return (
    <PageShell
      title={jam ? 'Registrar una jam' : 'Crear evento'}
      subtitle={jam ? 'Registra el lugar y la fecha de tu evento en el Circuito de Jams.' : 'Empieza con lo esencial, suma al equipo y completa los detalles después.'}
      actions={(
        <Button
          component={RouterLink}
          to="/social/eventos"
          startIcon={<ArrowBackIcon />}
        >
          Volver
        </Button>
      )}
    >
      <Grid container spacing={3}>
        <Grid item xs={12} lg={8}>
          <Stack spacing={2}>
            {!sessionPartyId && (
              <Alert severity="warning">
                Tu sesión no está vinculada a una persona. Vuelve a iniciar sesión antes de
                crear el evento.
              </Alert>
            )}
            {mutationError && <Alert severity="error">{mutationError}</Alert>}

            <Card variant="outlined" component="section" aria-labelledby="event-art-heading">
              <CardContent>
                <Stack spacing={2}>
                  <Box>
                    <Chip label="1 · El arte" size="small" color="primary" />
                    <Typography id="event-art-heading" variant="h5" fontWeight={800} sx={{ mt: 1 }}>
                      Empieza por el arte del evento
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      Sube el afiche o flyer. Es lo primero que verá el público. JPG, PNG, WebP o GIF de hasta 10 MB.
                    </Typography>
                  </Box>
                  {artInput}
                  {artFile ? (
                    <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2} alignItems={{ sm: 'center' }}>
                      {artPreviewUrl && (
                        <Box
                          component="img"
                          src={artPreviewUrl}
                          alt="Vista previa del arte del evento"
                          sx={{ width: { xs: '100%', sm: 200 }, maxHeight: 260, objectFit: 'contain', borderRadius: 2, bgcolor: 'action.hover' }}
                        />
                      )}
                      <Stack spacing={1} sx={{ minWidth: 0 }}>
                        <Typography fontWeight={700} sx={{ overflowWrap: 'anywhere' }}>{artFile.name}</Typography>
                        <Stack direction="row" spacing={1}>
                          <Button variant="outlined" onClick={() => artInputRef.current?.click()}>Cambiar arte</Button>
                          <Button color="inherit" onClick={() => { setArtFile(null); setArtProblem(''); }}>Quitar</Button>
                        </Stack>
                      </Stack>
                    </Stack>
                  ) : (
                    <Button
                      variant="outlined"
                      size="large"
                      startIcon={<AddPhotoAlternateOutlinedIcon />}
                      onClick={() => artInputRef.current?.click()}
                      onDragOver={(event) => event.preventDefault()}
                      onDrop={(event) => {
                        event.preventDefault();
                        chooseArt(event.dataTransfer.files?.[0]);
                      }}
                      sx={{ py: 4, borderStyle: 'dashed', borderWidth: 2, '&:hover': { borderStyle: 'dashed', borderWidth: 2 } }}
                    >
                      Subir el arte del evento
                    </Button>
                  )}
                  {artProblem && <Alert severity="error">{artProblem}</Alert>}
                  {!artFile && (
                    <Typography variant="caption" color="text.secondary">
                      ¿Aún no lo tienes? Puedes continuar y subirlo después desde el evento.
                    </Typography>
                  )}
                </Stack>
              </CardContent>
            </Card>

            <Card variant="outlined">
              <CardContent>
                <Stack spacing={2}>
                  <Box>
                    <Chip label="2 · Lo esencial" size="small" color="primary" />
                    <Typography variant="h5" fontWeight={800} sx={{ mt: 1 }}>
                      ¿Qué vamos a crear?
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      Solo el nombre y la fecha son imprescindibles.
                    </Typography>
                  </Box>
                  {eventTypesQuery.isError && (
                    <Alert severity="error">No se pudieron cargar los tipos de evento publicados.</Alert>
                  )}
                  {draft.eventTypeId && !eventTypesQuery.isLoading && !selectedEventTypeIsAvailable && (
                    <Alert severity="warning">
                      El tipo guardado en este borrador ya no está disponible. Selecciona uno vigente antes de crear el evento.
                    </Alert>
                  )}
                  <ToggleButtonGroup
                    value={draft.eventTypeId}
                    exclusive
                    onChange={(_, value: string | null) => {
                      if (!value) return;
                      setTypeChosen(true);
                      updateDraft('eventTypeId', value);
                    }}
                    size="small"
                    sx={{ flexWrap: 'wrap', gap: 0.5 }}
                    disabled={eventTypesQuery.isLoading || eventTypesQuery.isError}
                  >
                    {eventTypeOptions.map((type) => (
                      <ToggleButton
                        key={type.id}
                        value={type.id}
                        sx={{ border: '1px solid !important', borderRadius: '8px !important' }}
                      >
                        {type.name}
                      </ToggleButton>
                    ))}
                  </ToggleButtonGroup>
                  <TextField
                    label="Nombre del evento"
                    value={draft.title}
                    onChange={(event) => updateDraft('title', event.target.value)}
                    placeholder="Ej. TDF Sunset Sessions"
                    required
                    fullWidth
                    inputProps={{ maxLength: 200 }}
                  />
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5}>
                    <TextField
                      label="Fecha y hora de inicio"
                      type="datetime-local"
                      value={draft.startAt}
                      onChange={(event) => updateDraft('startAt', event.target.value)}
                      InputLabelProps={{ shrink: true }}
                      required
                      sx={{ flex: 2 }}
                    />
                    <TextField
                      select
                      label="Duración (opcional)"
                      value={draft.durationMinutes ?? ''}
                      onChange={(event) => updateDraft(
                        'durationMinutes',
                        event.target.value === '' ? null : Number(event.target.value),
                      )}
                      sx={{ flex: 1, minWidth: 150 }}
                    >
                      <MenuItem value="">Fin por confirmar</MenuItem>
                      {DURATION_OPTIONS.map((option) => (
                        <MenuItem key={option.value} value={option.value}>
                          {option.label}
                        </MenuItem>
                      ))}
                    </TextField>
                  </Stack>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5}>
                    <TextField
                      select
                      label="Se repite"
                      value={draft.repeat?.frequency ?? ''}
                      onChange={(event) => {
                        const frequency = event.target.value;
                        const start = DateTime.fromFormat(draft.startAt, LOCAL_DATE_TIME_FORMAT, { zone: draft.timezone });
                        updateDraft('repeat', isEventRepeatFrequency(frequency)
                          ? {
                              frequency,
                              until: draft.repeat?.until
                                ?? defaultRepeatUntil(start.isValid ? start : DateTime.now().setZone(draft.timezone)),
                            }
                          : null);
                      }}
                      sx={{ flex: 2 }}
                    >
                      <MenuItem value="">No se repite</MenuItem>
                      {repeatFrequencies().map((frequency) => (
                        <MenuItem key={frequency} value={frequency}>{REPEAT_LABELS[frequency]}</MenuItem>
                      ))}
                    </TextField>
                    {draft.repeat && (
                      <TextField
                        label="Hasta"
                        type="date"
                        value={draft.repeat.until}
                        onChange={(event) => updateDraft('repeat', draft.repeat && {
                          ...draft.repeat,
                          until: event.target.value,
                        })}
                        InputLabelProps={{ shrink: true }}
                        required
                        sx={{ flex: 1, minWidth: 150 }}
                      />
                    )}
                  </Stack>
                  {draft.repeat && (
                    <Typography variant="body2" color="text.secondary">
                      {repeatSummary(draft)} Cada fecha tendrá su propia página, con la misma información,
                      alineación, arte y colaboradores.
                    </Typography>
                  )}
                  <TextField
                    label="Zona horaria del evento"
                    value={draft.timezone}
                    onChange={(event) => updateDraft('timezone', event.target.value)}
                    helperText="La fecha y el cronograma usarán esta zona. Ejemplo: America/Guayaquil."
                    required
                  />
                  <Autocomplete<SocialVenueDTO, false, false, false>
                    options={venuesQuery.data ?? []}
                    loading={venuesQuery.isLoading}
                    value={selectedVenue}
                    onChange={(_, venue) => {
                      updateDraft('venueId', String(venue?.venueId ?? ''));
                      if (venue && placeKeptAsAddress) {
                        if ((draft.publicAddress ?? '').trim() === placeKeptAsAddress) {
                          updateDraft('publicAddress', '');
                        }
                        setPlaceKeptAsAddress('');
                      }
                    }}
                    inputValue={venueInput}
                    onInputChange={(_, value) => setVenueInput(value)}
                    onBlur={() => {
                      if (selectedVenue) return;
                      const typed = venueInput.trim();
                      const currentAddress = (draft.publicAddress ?? '').trim();
                      // Only overwrite an address we copied ourselves, never one
                      // the organiser typed under «Detalles opcionales».
                      const addressIsOurs = !currentAddress || currentAddress === placeKeptAsAddress;
                      if (!typed) {
                        if (placeKeptAsAddress && addressIsOurs) updateDraft('publicAddress', '');
                        setPlaceKeptAsAddress('');
                        return;
                      }
                      if (addressIsOurs) {
                        updateDraft('publicAddress', typed);
                        setPlaceKeptAsAddress(typed);
                      }
                    }}
                    clearOnBlur={false}
                    getOptionLabel={(venue) =>
                      `${venue.venueName}${venue.venueCity ? ` · ${venue.venueCity}` : ''}`
                    }
                    isOptionEqualToValue={(option, value) =>
                      option.venueId === value.venueId
                    }
                    renderInput={(params) => (
                      <TextField
                        {...params}
                        label="Lugar (opcional)"
                        placeholder="Busca un venue"
                        helperText={placeKeptAsAddress
                          ? `«${placeKeptAsAddress}» no está en la lista de lugares; lo guardamos como dirección pública en «Detalles opcionales».`
                          : 'Puedes definirlo o cambiarlo más tarde.'}
                      />
                    )}
                    noOptionsText="No está en la lista. Escríbelo igual y lo guardamos como dirección pública."
                  />
                </Stack>
              </CardContent>
            </Card>

            <Card variant="outlined">
              <CardContent>
                <Stack spacing={2}>
                  <Box>
                    <Chip label="3 · Los artistas" size="small" color="primary" />
                    <Typography variant="h5" fontWeight={800} sx={{ mt: 1 }}>
                      ¿Quién se presenta?
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      Busca artistas de la plataforma. Si alguien todavía no está, escribe su
                      nombre y lo creamos por ti.
                    </Typography>
                  </Box>
                  <EventLineupPicker
                    value={draft.artists}
                    onChange={(artists) => updateDraft('artists', artists)}
                  />
                </Stack>
              </CardContent>
            </Card>

            <Card variant="outlined">
              <CardContent>
                <Stack spacing={2}>
                  <Box>
                    <Chip label="4 · El equipo" size="small" color="primary" />
                    <Typography variant="h5" fontWeight={800} sx={{ mt: 1 }}>
                      ¿Quién lo va a construir contigo?
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      Busca por nombre o usuario. Los editores podrán trabajar en la
                      planificación desde el primer momento.
                    </Typography>
                  </Box>
                  <UserSelector
                    value={collaboratorCandidate}
                    onChange={(party) => {
                      setCollaboratorCandidate(party);
                      if (party) addCollaborator(party);
                    }}
                    field={{ label: 'Añadir colaboradores', helperText: 'Selecciona una cuenta TDF; el ID se conserva internamente.' }}
                    search={{ context: 'event_invitation', excludedPartyIds: [Number(sessionPartyId), ...draft.collaborators.map((collaborator) => Number(collaborator.partyId)).filter(Number.isInteger)] }}
                  />
                  {draft.collaborators.length > 0 && (
                    <Stack spacing={1}>
                      {draft.collaborators.map((collaborator) => (
                        <Stack
                          key={collaborator.partyId}
                          direction={{ xs: 'column', sm: 'row' }}
                          spacing={1.5}
                          alignItems={{ sm: 'center' }}
                          sx={{
                            border: '1px solid',
                            borderColor: 'divider',
                            borderRadius: 2,
                            p: 1.25,
                          }}
                        >
                          <Avatar sx={{ width: 36, height: 36 }}>
                            {collaborator.displayName.slice(0, 1).toUpperCase()}
                          </Avatar>
                          <Box sx={{ flex: 1, minWidth: 0 }}>
                            <Typography fontWeight={700}>
                              {collaborator.displayName}
                            </Typography>
                            {collaborator.email && (
                              <Typography
                                variant="caption"
                                color="text.secondary"
                                noWrap
                                display="block"
                              >
                                {collaborator.email}
                              </Typography>
                            )}
                          </Box>
                          <TextField
                            select
                            size="small"
                            label="Acceso"
                            value={collaborator.role}
                            onChange={(event) => updateCollaboratorRole(
                              collaborator.partyId,
                              event.target.value as EventCollaboratorDraft['role'],
                            )}
                            sx={{ minWidth: 160 }}
                          >
                            <MenuItem value="editor">Puede editar</MenuItem>
                            <MenuItem value="viewer">Solo lectura</MenuItem>
                          </TextField>
                          <Button color="inherit" onClick={() => removeCollaborator(collaborator.partyId)}>Quitar</Button>
                        </Stack>
                      ))}
                    </Stack>
                  )}
                </Stack>
              </CardContent>
            </Card>

            <Accordion variant="outlined">
              <AccordionSummary expandIcon={<ExpandMoreIcon />}>
                <Box>
                  <Typography fontWeight={800}>Detalles opcionales</Typography>
                  <Typography variant="body2" color="text.secondary">
                    Descripción, capacidad, precio y visibilidad
                  </Typography>
                </Box>
              </AccordionSummary>
              <AccordionDetails>
                <Stack spacing={2}>
                  <TextField
                    label="Dirección pública del evento"
                    value={draft.publicAddress ?? ''}
                    onChange={(event) => updateDraft('publicAddress', event.target.value)}
                    helperText="Opcional. Puedes indicar una vivienda si tienes autorización para publicar su dirección exacta."
                  />
                  <TextField
                    label="Descripción"
                    value={draft.description}
                    onChange={(event) => updateDraft('description', event.target.value)}
                    multiline
                    minRows={3}
                    placeholder="¿Qué necesita saber el equipo o el público?"
                  />
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5}>
                    <TextField
                      label="Capacidad"
                      type="number"
                      value={draft.capacity}
                      onChange={(event) => updateDraft('capacity', event.target.value)}
                      inputProps={{ min: 1, step: 1 }}
                      sx={{ flex: 1 }}
                    />
                    <TextField
                      label="Precio"
                      type="number"
                      value={draft.price}
                      onChange={(event) => updateDraft('price', event.target.value)}
                      inputProps={{ min: 0, step: 0.01 }}
                      InputProps={{ startAdornment: <Typography sx={{ mr: 1 }}>$</Typography> }}
                      helperText="Precio base, antes de comisiones. Déjalo vacío si todavía no está definido."
                      sx={{ flex: 1 }}
                    />
                  </Stack>
                  <TicketPricePreview price={draft.price} currency={currency} locale={locale} />
                  <FormControlLabel
                    control={(
                      <Switch
                        checked={draft.isPublic}
                        onChange={(_, checked) => updateDraft('isPublic', checked)}
                      />
                    )}
                    label="Incluir en el catálogo al publicar"
                  />
                  <Alert severity={draft.isPublic ? 'info' : 'success'}>
                    {draft.isPublic
                      ? 'El evento aparecerá en el catálogo cuando lo publiques desde su página.'
                      : 'Recomendado: el evento empieza como borrador privado para que el equipo lo prepare.'}
                  </Alert>
                  <Accordion variant="outlined" disableGutters slotProps={{ transition: { unmountOnExit: true } }}>
                    <AccordionSummary
                      id="external-ticketing-toggle"
                      aria-controls="external-ticketing-details"
                      expandIcon={<ExpandMoreIcon />}
                    >
                      Venta externa de entradas
                    </AccordionSummary>
                    <AccordionDetails>
                      <TextField
                        fullWidth
                        label="Enlace externo de entradas"
                        value={draft.ticketUrl}
                        onChange={(event) => updateDraft('ticketUrl', event.target.value)}
                        placeholder="https://…"
                        helperText="Agrega el enlace si usas una boletería externa."
                      />
                    </AccordionDetails>
                  </Accordion>
                </Stack>
              </AccordionDetails>
            </Accordion>
          </Stack>
        </Grid>

        <Grid item xs={12} lg={4}>
          <Card
            variant="outlined"
            sx={{ position: { lg: 'sticky' }, top: { lg: 120 } }}
          >
            <CardContent>
              <Stack spacing={2}>
                {artPreviewUrl && (
                  <Box
                    component="img"
                    src={artPreviewUrl}
                    alt=""
                    sx={{ width: '100%', maxHeight: 220, objectFit: 'cover', borderRadius: 2 }}
                  />
                )}
                <Box>
                  <Typography variant="overline" color="text.secondary">
                    Vista previa
                  </Typography>
                  <Typography variant="h5" fontWeight={800}>
                    {draft.title.trim() || 'Tu próximo evento'}
                  </Typography>
                </Box>
                <Stack spacing={1}>
                  <Stack direction="row" spacing={1} alignItems="center">
                    <CalendarMonthIcon color="action" fontSize="small" />
                    <Typography variant="body2">{eventDateLabel(draft)}</Typography>
                  </Stack>
                  <Stack direction="row" spacing={1} alignItems="center">
                    <MicExternalOnOutlinedIcon color="action" fontSize="small" />
                    <Typography variant="body2">
                      {draft.artists.length === 0 ? 'Artistas por definir' : artistCountLabel(draft.artists.length)}
                    </Typography>
                  </Stack>
                  <Stack direction="row" spacing={1} alignItems="center">
                    <GroupsOutlinedIcon color="action" fontSize="small" />
                    <Typography variant="body2">
                      {draft.collaborators.length === 0
                        ? 'Solo tú por ahora'
                        : `${draft.collaborators.length} colaborador${
                          draft.collaborators.length === 1 ? '' : 'es'
                        }`}
                    </Typography>
                  </Stack>
                  <Stack direction="row" spacing={1} alignItems="center">
                    {draft.isPublic
                      ? <PublicIcon color="action" fontSize="small" />
                      : <LockOutlinedIcon color="action" fontSize="small" />}
                    <Typography variant="body2">
                      {draft.isPublic ? 'Pendiente de publicar' : 'Borrador privado'}
                    </Typography>
                  </Stack>
                </Stack>
                {draft.collaborators.length > 0 && (
                  <Stack direction="row" spacing={0.75} useFlexGap flexWrap="wrap">
                    {draft.collaborators.map((collaborator) => (
                      <Chip
                        key={collaborator.partyId}
                        size="small"
                        label={`${collaborator.displayName} · ${roleLabel(collaborator.role)}`}
                      />
                    ))}
                  </Stack>
                )}
                <Alert severity="info" icon={false}>
                  Guardaremos el evento como <strong>planificación</strong>. Luego podrán
                  completar cronograma, lugares, responsables, tickets y presupuesto.
                </Alert>
                <Button
                  variant="contained"
                  size="large"
                  startIcon={creationMutation.isPending
                    ? <CircularProgress size={18} color="inherit" />
                    : <RocketLaunchOutlinedIcon />}
                  onClick={() => creationMutation.mutate()}
                  disabled={
                    creationMutation.isPending
                    || !sessionPartyId
                    || !draft.title.trim()
                    || !draft.startAt
                  }
                  fullWidth
                >
                  {creationMutation.isPending
                    ? 'Creando…'
                    : draft.collaborators.length > 0
                      ? `Crear con ${draft.collaborators.length} colaborador${
                        draft.collaborators.length === 1 ? '' : 'es'
                      }`
                      : 'Crear evento'}
                </Button>
                <Typography variant="caption" color="text.secondary" textAlign="center">
                  Tu avance se guarda automáticamente en este navegador.
                </Typography>
              </Stack>
            </CardContent>
          </Card>
        </Grid>
      </Grid>
    </PageShell>
  );
}
