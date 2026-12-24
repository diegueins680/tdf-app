import { useEffect, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, CircularProgress, Dialog, DialogActions, DialogContent, DialogContentText, DialogTitle, Stack } from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { Catalogs, type WorkflowState } from '../../api/catalogs';
import { SocialEventsAPI, type SocialEventDTO } from '../../api/socialEvents';
import { captureGrowthEvent } from '../../analytics/growthAttribution';
import { getAnalyticsClient } from '../../analytics/posthog';
import { getAuthSessionEpoch } from '../../auth/authEvents';
import { friendlyErrorMessage } from '../../api/errorMessage';

const PUBLIC_LISTABLE = 'public-listable';

/**
 * What publishing has to change for this event, or null when the organizer
 * cannot publish it from its current state (cancelled, finished, under review).
 * An empty object means the state is already public and only visibility is off.
 */
export function resolvePublishTarget(
  event: Pick<SocialEventDTO, 'eventWorkflowStateId'>,
  states: readonly WorkflowState[],
  now: number = Date.now(),
): { workflowStateId?: string } | null {
  const current = states.find((state) => state.id === event.eventWorkflowStateId);
  if (!current?.active) return null;
  if (current.capabilities.includes(PUBLIC_LISTABLE)) return {};
  // The server only accepts a transition inside its effective window, so one
  // that has not started or has already ended is not a way to publish.
  const inEffect = (transition: WorkflowState['transitions'][number]) =>
    (!transition.effectiveFrom || Date.parse(transition.effectiveFrom) <= now)
    && (!transition.effectiveUntil || Date.parse(transition.effectiveUntil) > now);
  const target = current.transitions
    .filter((transition) => transition.directExecutionAllowed && !transition.requiresReview && inEffect(transition))
    .flatMap((transition) => states.filter((state) => state.id === transition.toStateId))
    .filter((state) => state.active && state.code !== 'editorially_announced' && state.capabilities.includes(PUBLIC_LISTABLE))
    .sort((a, b) => a.sortOrder - b.sortOrder)[0];
  return target ? { workflowStateId: target.id } : null;
}

/**
 * Publishes one event from its latest server copy. Reading current fields
 * immediately before the existing full-event PUT means publishing never writes
 * back a title, date or lineup that someone else changed.
 */
async function publishEvent(
  eventId: string,
  states: readonly WorkflowState[],
  ensureSameSession: () => void,
): Promise<SocialEventDTO> {
  ensureSameSession();
  const latest = await SocialEventsAPI.getEvent(eventId);
  ensureSameSession();
  if (latest.eventIsPublic && latest.eventPublicListable) return latest;
  const latestTarget = resolvePublishTarget(latest, states);
  if (!latestTarget) throw new Error('El estado del evento cambió. Recarga la página antes de publicar.');
  const updated = await SocialEventsAPI.updateEvent(eventId, {
    eventTitle: latest.eventTitle,
    eventStart: latest.eventStart,
    eventEnd: latest.eventEnd,
    eventDescription: latest.eventDescription,
    eventTimezone: latest.eventTimezone,
    eventVenueId: latest.eventVenueId,
    eventPriceCents: latest.eventPriceCents,
    eventCapacity: latest.eventCapacity,
    eventTypeId: latest.eventTypeId,
    eventArtists: latest.eventArtists.flatMap((artist) => artist.artistId ? [{ artistId: artist.artistId, artistName: '' }] : []),
    eventIsPublic: true,
    ...(latestTarget.workflowStateId ? { eventWorkflowStateId: latestTarget.workflowStateId } : {}),
  });
  ensureSameSession();
  if (!updated.eventIsPublic || !updated.eventPublicListable) {
    throw new Error('No se pudo confirmar la publicación. Revisa el evento e inténtalo de nuevo.');
  }
  return updated;
}

/**
 * Each request is authorized with whichever account is signed in when it is
 * sent, so a publication must stay with the account that asked for it, and
 * with the page it was asked from. Call this when the person confirms.
 */
export function sessionGuard(mounted: { readonly current: boolean }): () => void {
  const session = getAuthSessionEpoch();
  return () => {
    if (!mounted.current || session !== getAuthSessionEpoch()) {
      throw new Error('Tu sesión cambió. Vuelve al evento antes de publicar.');
    }
  };
}

/**
 * EVT-SERIES-001: publishes the other dates of a series one by one and
 * answers the ids that could not be published. `ensureSameSession` comes from
 * {@link sessionGuard}; a date whose session changed counts as unpublished.
 */
export async function publishEvents(
  eventIds: readonly string[],
  states: readonly WorkflowState[] | undefined,
  ensureSameSession: () => void,
): Promise<string[]> {
  if (eventIds.length === 0) return [];
  const known = states ?? (await Catalogs.getPublicWorkflowStates('social-event-lifecycle')).states;
  const failed: string[] = [];
  for (const eventId of eventIds) {
    try {
      await publishEvent(eventId, known, ensureSameSession);
    } catch {
      failed.push(eventId);
    }
  }
  return failed;
}

interface EventPublishControlProps {
  event: SocialEventDTO;
  promptAfterSave?: boolean;
  artUploadFailed?: boolean;
  /** Other dates of the same series, published together with this event. */
  alsoPublish?: readonly string[];
  /** Publication waits, e.g. while the other dates are being created. */
  blocked?: boolean;
  /** Says when a publication starts and ends, so the page can hold other work. */
  onBusyChange?: (busy: boolean) => void;
  onPublished?: (event: SocialEventDTO) => void;
}

export default function EventPublishControl({
  event, promptAfterSave = false, artUploadFailed = false, alsoPublish = [], blocked = false, onBusyChange, onPublished,
}: EventPublishControlProps) {
  const eventId = event.eventId!;
  const queryClient = useQueryClient();
  const mounted = useRef(true);
  useEffect(() => { mounted.current = true; return () => { mounted.current = false; }; }, []);
  const [confirming, setConfirming] = useState(promptAfterSave);
  const [unpublishedDates, setUnpublishedDates] = useState<string[]>([]);
  const published = event.eventIsPublic === true && event.eventPublicListable === true;
  const statesQuery = useQuery({
    // Only ids, capabilities and transitions are read: no localized names.
    queryKey: ['catalog', 'workflow-states', 'social-event-lifecycle', 'transitions'],
    queryFn: () => Catalogs.getPublicWorkflowStates('social-event-lifecycle'),
    staleTime: 5 * 60 * 1000,
    enabled: !published,
  });
  const states = statesQuery.data?.states ?? [];
  const target = published ? null : resolvePublishTarget(event, states);
  const mutation = useMutation({
    mutationFn: async () => {
      const ensureSameSession = sessionGuard(mounted);
      const updated = await publishEvent(eventId, states, ensureSameSession);
      // This event is public already; a date that fails is offered again below.
      const failed = await publishEvents(alsoPublish, states, ensureSameSession);
      if (mounted.current) setUnpublishedDates(failed);
      return updated;
    },
    onSuccess: (updated) => {
      try {
        captureGrowthEvent(getAnalyticsClient(), 'event_published', { platform: 'web', event_id: eventId });
      } catch {
        // Optional measurement must not interrupt publishing.
      }
      void queryClient.invalidateQueries({ queryKey: ['social-event', eventId] });
      void queryClient.invalidateQueries({ queryKey: ['social-events'] });
      void queryClient.invalidateQueries({ queryKey: ['public-upcoming-events'] });
      void queryClient.invalidateQueries({ queryKey: ['upcoming-events-carousel'] });
      void queryClient.invalidateQueries({ queryKey: ['dashboard-my-events'] });
      if (mounted.current) {
        setConfirming(false);
        onPublished?.(updated);
      }
    },
  });
  const retryDates = useMutation({
    mutationFn: (eventIds: string[]) => publishEvents(eventIds, statesQuery.data?.states, sessionGuard(mounted)),
    onSuccess: (failed) => {
      if (mounted.current) setUnpublishedDates(failed);
      void queryClient.invalidateQueries({ queryKey: ['social-events'] });
      void queryClient.invalidateQueries({ queryKey: ['public-upcoming-events'] });
    },
  });

  const busy = mutation.isPending || retryDates.isPending;
  useEffect(() => { onBusyChange?.(busy); }, [busy, onBusyChange]);
  useEffect(() => () => onBusyChange?.(false), [onBusyChange]);

  const datesWarning = unpublishedDates.length > 0 && (
    <Alert
      severity="warning"
      action={(
        <Button
          color="inherit"
          size="small"
          disabled={retryDates.isPending || blocked}
          onClick={() => retryDates.mutate(unpublishedDates)}
        >
          Reintentar
        </Button>
      )}
    >
      {unpublishedDates.length === 1
        ? 'Una de las demás fechas no se pudo publicar.'
        : `${unpublishedDates.length} de las demás fechas no se pudieron publicar.`}
    </Alert>
  );

  if (published) {
    return (
      <Stack spacing={1} sx={{ width: '100%' }}>
        <Alert
          severity="success"
          action={<Button component={RouterLink} to={`/eventos/${encodeURIComponent(eventId)}`} color="inherit" size="small">Ver página pública</Button>}
        >
          {alsoPublish.length > 0
            ? 'Tus fechas son públicas: cualquier persona puede verlas y confirmar asistencia.'
            : 'Tu evento es público: cualquier persona puede verlo y confirmar asistencia.'}
        </Alert>
        {datesWarning}
      </Stack>
    );
  }
  if (!target && !confirming) return datesWarning || null;
  const dateCount = alsoPublish.length + 1;
  const dismiss = () => {
    if (mutation.isPending) return;
    mutation.reset();
    setConfirming(false);
  };
  return (
    <>
      {datesWarning}
      {target && (
        <Button variant="contained" color="primary" sx={{ alignSelf: 'flex-start' }} disabled={blocked} onClick={() => setConfirming(true)}>
          Publicar evento
        </Button>
      )}
      <Dialog
        open={confirming}
        onClose={dismiss}
        disableEscapeKeyDown={mutation.isPending}
        aria-labelledby="event-publish-title"
        aria-describedby="event-publish-description"
        fullWidth
        maxWidth="xs"
      >
        <DialogTitle id="event-publish-title">{dateCount > 1 ? `¿Publicar las ${dateCount} fechas?` : '¿Publicar el evento?'}</DialogTitle>
        <DialogContent>
          <Stack spacing={2}>
            {promptAfterSave && <DialogContentText>El evento se guardó en planificación.</DialogContentText>}
            <DialogContentText id="event-publish-description">
              Cualquier persona podrá ver el nombre, la fecha, el lugar y el afiche. El evento aparecerá en el catálogo y podrá recibir confirmaciones de asistencia.
            </DialogContentText>
            {artUploadFailed && <Alert severity="warning">El afiche aún no se ha subido. Puedes agregarlo desde el evento.</Alert>}
            {statesQuery.isPending && <CircularProgress size={20} aria-label="Comprobando si el evento se puede publicar" />}
            {statesQuery.isError && (
              <Alert severity="error" action={<Button color="inherit" onClick={() => { void statesQuery.refetch(); }}>Reintentar</Button>}>
                No se pudo comprobar si el evento se puede publicar.
              </Alert>
            )}
            {statesQuery.isSuccess && !target && <Alert severity="info">La publicación no está disponible para el estado actual del evento.</Alert>}
            {blocked && <Alert severity="info">Espera a que se creen las demás fechas para publicarlas juntas.</Alert>}
            {mutation.isError && (
              <Alert severity="error">{friendlyErrorMessage(mutation.error, 'No se pudo publicar. Inténtalo de nuevo.')}</Alert>
            )}
          </Stack>
        </DialogContent>
        <DialogActions sx={{ flexWrap: 'wrap' }}>
          <Button disabled={mutation.isPending} onClick={dismiss}>
            {promptAfterSave ? 'Seguir en planificación' : 'Cancelar'}
          </Button>
          <Button
            variant="contained"
            disabled={!target || mutation.isPending || blocked}
            onClick={() => mutation.mutate()}
          >
            {mutation.isPending ? <><CircularProgress size={14} sx={{ mr: 1 }} color="inherit" />Publicando…</> : 'Publicar ahora'}
          </Button>
        </DialogActions>
      </Dialog>
    </>
  );
}
