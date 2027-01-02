import EventActions from './EventActions';
import EventIncentiveSection from '../components/events/EventIncentiveSection';
import { currencyAmountError } from '../utils/priceInput';
import { formatEventMoney } from '../utils/eventFinanceMoney';
import { PLAYER_LOAD_TRACK_EVENT, type LoadPlayerTrackDetail } from '../player/types';
import EditorialPublication from '../components/events/EditorialPublication';
import { buildArtistPublicPath } from '../utils/artistIdentity';
import MarkdownText from '../components/MarkdownText';
import { InteractionPanel } from '../features/interactions/InteractionPanel';
import { EventMemoryModerationPanel } from '../components/events/EventMemoryModeration';
import { useEffect, useRef, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import ArrowForwardIcon from '@mui/icons-material/ArrowForward';
import ExpandMoreIcon from '@mui/icons-material/ExpandMore';
import ImageIcon from '@mui/icons-material/Image';
import LinkIcon from '@mui/icons-material/Link';
import RouteIcon from '@mui/icons-material/Route';
import ShareIcon from '@mui/icons-material/Share';
import { Accordion, AccordionDetails, AccordionSummary, Alert, Avatar, Box, Button, ButtonBase, Card, CardContent, Chip, CircularProgress, Divider, Dialog, DialogActions, DialogContent, DialogTitle, FormControlLabel, MenuItem, Stack, Switch, TextField, Typography } from '@mui/material';
import { Link as RouterLink, useLocation, useNavigate, useParams } from 'react-router-dom';
import PageShell, { EmptyState } from '../components/PageShell';
import { ApiError } from '../api/client';
import { friendlyErrorMessage } from '../api/errorMessage';
import { SocialEventsAPI, type SocialEventMomentCreateDTO, type SocialTicketTierDTO } from '../api/socialEvents';
import { EventTickets } from '../api/eventTickets';
import { getEventCrm } from '../api/eventCrm';
import { Catalogs } from '../api/catalogs';
import { useSession } from '../session/SessionContext';
import { isEventAgreementsEnabled } from '../config/eventAgreementsRollout';
import { canAccessPath, hasStrictAdminAccess } from '../utils/accessControl';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { formatCurrency } from '../utils/formatters';
import ExperienceReviews from '../components/reviews/ExperienceReviews';
import EventRsvpControls from '../components/events/EventRsvpControls';
import EventMemoryInvitationControls from '../components/events/EventMemoryInvitations';
import { EventMemoryInvitations } from '../api/eventMemoryInvitations';
import { getAuthSessionEpoch } from '../auth/authEvents';
import { useOwnedSessionDraft } from '../session/useOwnedSessionDraft';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import { formatInEventTimeZone } from '../utils/dateTime';
import TicketPricePreview from '../components/events/TicketPricePreview';
import EventPreparationPanel from '../components/events/EventPreparationPanel';
import EventScheduleEditor from '../components/events/EventScheduleEditor';
import EventLineupEditor from '../components/events/EventLineupEditor';
import EventAdminsCard from '../components/events/EventAdminsCard';
import EventOrganizerClaimCard from '../components/events/EventOrganizerClaimCard';
import EventCourtesyTicketsCard from '../components/events/EventCourtesyTicketsCard';
import { useSaveTicketTier } from '../components/events/useSaveTicketTier';
import EventTicketSaleCard from '../components/events/EventTicketSaleCard';
import { estimateTicketFees, parseOptionalPriceCents } from '../utils/eventTicketPricing';

const formatDate = (value: string | null | undefined, locale: string, timezone: string) => {
  if (!value) return '';
  const date = new Date(value);
  return Number.isNaN(date.getTime())
    ? value
    : formatInEventTimeZone(date, locale, timezone, { dateStyle: 'medium', timeStyle: 'short' });
};

const inferredMediaType = (url: string): 'image' | 'video' => /\.(mp4|mov|webm|m4v)(?:$|[?#])/i.test(url) ? 'video' : 'image';

interface MomentDraft { caption: string; mediaKind: 'media' | 'audio' | 'text'; mediaUrl: string; file: File | null }
const emptyMomentDraft: MomentDraft = { caption: '', mediaKind: 'media', mediaUrl: '', file: null };
const MUSICIAN_TIER_CODE = 'MUSICO';
const isMusicianTierCode = (code: string) => code.trim().toUpperCase() === MUSICIAN_TIER_CODE;
const emptyTicketDraft = {
  code: '', currency: null as string | null, name: 'General', price: '', quantity: '100', editing: null as SocialTicketTierDTO | null, active: true,
  participant: false,
  recordingConsent: false,
};
interface PublicationAttempt { eventId: string; scope: string; draft: MomentDraft; extended: boolean; ready: boolean; isCurrentOwner: () => boolean }
interface OwnMomentAction { id: string; mode: 'edit' | 'delete'; caption: string; updatedAt: string }
interface OwnMomentAttempt { eventId: string; action: OwnMomentAction; isCurrentOwner: () => boolean }
const sessionChanged = () => new Error('Tu sesión cambió. Vuelve al evento antes de publicar.');
const memoriesUnavailable = (error: unknown) =>
  error instanceof ApiError && (error.status === 403 || error.status === 404);

export default function SocialEventDetailPage() {
  const { eventId = '' } = useParams();
  const { search, pathname, hash, state, key: routeEntryKey } = useLocation();
  const filters = (state as { eventFilters?: unknown } | null)?.eventFilters;
  const listPath = typeof filters === 'string' && filters ? `/social/eventos?${filters}` : '/social/eventos';
  const navigate = useNavigate();
  const momentCards = useRef(new Map<number, HTMLDivElement>());
  const captionInput = useRef<HTMLInputElement>(null);
  const lastComposerFocus = useRef<string | null>(null);
  const requestedMoment = new URLSearchParams(search).get('moment');
  const lastFocusedMoment = useRef<string | null>(null);
  const { session } = useSession();
  const accountScope = session ? `account:${session.partyId ?? session.username}` : 'anonymous';
  const { currency: preferredCurrency, locale, timezone } = useLocalePreferences();
  const queryClient = useQueryClient();
  const fileInputRef = useRef<HTMLInputElement>(null);
  const editorScope = `${eventId}:${accountScope}:${getAuthSessionEpoch()}`;
  const composer = useOwnedSessionDraft({ ownerId: session?.partyId ?? null, scope: eventId,
    baseline: emptyMomentDraft, empty: emptyMomentDraft });
  const { caption, mediaKind, mediaUrl, file } = composer.draft;
  const setCaption = (value: string) => composer.setDraft((previous) => ({ ...previous, caption: value }));
  const setMediaKind = (value: MomentDraft['mediaKind']) => composer.setDraft((previous) => ({ ...previous, mediaKind: value }));
  const setMediaUrl = (value: string) => composer.setDraft((previous) => ({ ...previous, mediaUrl: value }));
  const setFile = (value: File | null) => composer.setDraft((previous) => ({ ...previous, file: value }));
  const [storedAction, setStoredAction] = useState<(OwnMomentAction & { scope: string }) | null>(null);
  const ownAction = storedAction?.scope === editorScope ? storedAction : null;
  const setOwnAction = (action: OwnMomentAction | null) => setStoredAction(action ? { ...action, scope: editorScope } : null);
  const uploadedFile = useRef<{ scope: string; file: File; url: string } | null>(null);
  const [publishingPhase, setPublishingPhase] = useState('');
  useEffect(() => { uploadedFile.current = null; if (fileInputRef.current) fileInputRef.current.value = ''; }, [editorScope]);
  const { draft: ticketDraft, setDraft: setTicketDraft, ready: ticketFormReady } = useOwnedSessionDraft({
    ownerId: session?.partyId ?? null, scope: eventId,
    baseline: emptyTicketDraft, empty: emptyTicketDraft,
  });
  const { name: ticketName, price: ticketPrice, quantity: ticketQuantity, editing } = ticketDraft;
  const [shareFeedback, setShareFeedback] = useState<{ severity: 'success' | 'error'; message: string } | null>(null);
  const eventQuery = useQuery({
    queryKey: ['social-event', eventId, accountScope],
    queryFn: () => SocialEventsAPI.getEvent(eventId),
    enabled: Boolean(eventId),
  });
  const venueId = eventQuery.data?.eventVenueId;
  const venueQuery = useQuery({
    queryKey: ['social-venue', session?.partyId != null ? String(session.partyId) : null, venueId],
    queryFn: ({ signal }) => SocialEventsAPI.getVenue(venueId!, signal),
    enabled: Boolean(venueId),
    staleTime: 5 * 60 * 1000,
    retry: false,
  });
  const defaultCurrency = eventQuery.data?.eventCurrency ?? preferredCurrency;
  const requestedCurrency = (ticketDraft.currency ?? '').trim().toUpperCase();
  const ticketCurrency = editing?.ticketTierCurrency ?? (requestedCurrency || defaultCurrency);
  const ticketPriceError = currencyAmountError(ticketPrice);
  const eventTypeQuery = useQuery({
    queryKey: ['catalog', 'event-types', eventQuery.data?.eventTypeId, locale],
    queryFn: () => Catalogs.getItem('event-types', eventQuery.data!.eventTypeId!, locale),
    enabled: Boolean(eventQuery.data?.eventTypeId),
  });
  const momentsQuery = useQuery({
    queryKey: ['social-event-moments', eventId, accountScope],
    queryFn: () => SocialEventsAPI.listMoments(eventId),
    enabled: eventQuery.isSuccess,
    retry: false,
  });
  const focusMoment = (index: number) => {
    const card = momentCards.current.get(index);
    if (!card) return;
    card.scrollIntoView({ block: 'center' });
    card.focus({ preventScroll: true });
  };

  useEffect(() => {
    const index = requestedMoment ? momentsQuery.data?.findIndex((moment) => moment.emId === requestedMoment) : -1;
    if (index == null || index < 0 || !momentCards.current.has(index)) {
      lastFocusedMoment.current = null;
      return;
    }
    const key = `${eventId}:${requestedMoment}`;
    if (lastFocusedMoment.current === key) return;
    lastFocusedMoment.current = key;
    focusMoment(index);
  }, [eventId, eventQuery.data, requestedMoment, momentsQuery.data]);

  const browseMoment = (from: number, to: number) => {
    const target = momentsQuery.data?.[to];
    if (!target) return;
    momentCards.current.get(from)?.querySelectorAll<HTMLMediaElement>('video, audio').forEach((media) => {
      if (!media.paused) media.pause();
    });
    const params = new URLSearchParams(search);
    params.delete('compose');
    if (target.emId) params.set('moment', target.emId);
    else params.delete('moment');
    if (!target.emId || target.emId === requestedMoment) focusMoment(to);
    navigate({ pathname, search: params.toString(), hash }, { replace: true, preventScrollReset: true, state });
  };
  const tiersQuery = useQuery({
    queryKey: ['social-event-ticket-tiers', eventId],
    queryFn: () => SocialEventsAPI.listTicketTiers(eventId),
    enabled: Boolean(eventId),
  });
  // Delegated administration is granted per event by its organizer, so it is
  // asked of the server instead of being derived from the session roles.
  const adminAccessQuery = useQuery({
    queryKey: ['social-event-admin-access', eventId, accountScope],
    queryFn: () => SocialEventsAPI.getEventAdminAccess(eventId),
    enabled: Boolean(eventId && session),
    retry: false,
  });
  const numericEventId = Number(eventId);
  const ticketStorefrontPrerequisitesMet = Number.isSafeInteger(numericEventId)
    && numericEventId > 0
    && Boolean(tiersQuery.data?.length)
    && eventQuery.data?.eventPublicListable === true
    && eventQuery.data?.eventTicketPurchaseEnabled === true
    && !(eventQuery.data?.eventEnd && Date.parse(eventQuery.data.eventEnd) <= Date.now());
  const storefrontQuery = useQuery({
    queryKey: ['public-event-ticket-storefront', eventId],
    queryFn: () => EventTickets.getStorefront(numericEventId),
    enabled: ticketStorefrontPrerequisitesMet,
    retry: false,
  });
  const capabilities = useQuery({ queryKey: ['event-memory-preferences', session?.partyId], queryFn: EventMemoryInvitations.preferences, enabled: Boolean(session?.partyId), retry: false });
  const supportsExtended = capabilities.data?.supportsExtendedMoments === true;
  const ownMutation = useMutation({
    mutationFn: async (attempt: OwnMomentAttempt) => {
      if (!attempt.isCurrentOwner()) throw sessionChanged();
      const action = attempt.action;
      if (action.mode === 'delete') await SocialEventsAPI.deleteMoment(attempt.eventId, action.id);
      else await SocialEventsAPI.editMoment(attempt.eventId, action.id, action.caption, action.updatedAt);
    },
    onSuccess: (_value, attempt) => { if (attempt.isCurrentOwner()) { setOwnAction(null); void queryClient.invalidateQueries({ queryKey: ['social-event-moments', attempt.eventId] }); } },
  });
  const postMutation = useMutation({
    mutationFn: async (attempt: PublicationAttempt) => {
      if (!attempt.ready || !attempt.isCurrentOwner()) throw sessionChanged();
      const { caption: submittedCaption, mediaKind: kind, mediaUrl: submittedUrl, file: submittedFile } = attempt.draft;
      let url = submittedUrl.trim();
      if (submittedFile) {
        const maxBytes = submittedFile.type.startsWith('image/') ? 10 * 1024 * 1024 : 25 * 1024 * 1024;
        if (!submittedFile.size || submittedFile.size > maxBytes) throw new Error('El archivo supera el límite: 10 MB para imágenes y 25 MB para audio o video.');
        if (!attempt.extended && !submittedFile.type.startsWith('image/')) throw new Error('Este servidor todavía solo permite subir imágenes.');
        setPublishingPhase('Subiendo archivo…');
        if (uploadedFile.current?.scope === attempt.scope && uploadedFile.current.file === submittedFile) url = uploadedFile.current.url;
        else {
          const uploaded = await (attempt.extended ? SocialEventsAPI.uploadMomentMedia(attempt.eventId, submittedFile) : SocialEventsAPI.uploadMomentImage(attempt.eventId, submittedFile));
          if (!attempt.isCurrentOwner()) throw sessionChanged();
          if (!uploaded || typeof uploaded.eiuPublicUrl !== 'string' || !uploaded.eiuPublicUrl.trim()) {
            throw new Error('No se pudo confirmar la carga. Conservamos el archivo para reintentar.');
          }
          url = uploaded.eiuPublicUrl;
          uploadedFile.current = { scope: attempt.scope, file: submittedFile, url };
        }
      }
      if (kind !== 'text' && !url) throw new Error('Selecciona una imagen o pega un enlace al archivo.');
      if (kind === 'text' && !submittedCaption.trim()) throw new Error('Escribe tu recuerdo antes de publicar.');
      if (submittedCaption.trim().length > 280) throw new Error('La descripción debe tener como máximo 280 caracteres.');
      const payload: SocialEventMomentCreateDTO = {
        emCreateCaption: submittedCaption.trim() || undefined,
        emCreateMediaUrl: kind === 'text' ? '' : url,
        emCreateMediaType: kind === 'text' ? 'text' : kind === 'audio' ? 'audio' : inferredMediaType(url),
      };
      if (!attempt.isCurrentOwner()) throw sessionChanged();
      setPublishingPhase('Publicando recuerdo…');
      return SocialEventsAPI.createMoment(attempt.eventId, payload);
    },
    onSuccess: (_value, attempt) => {
      if (!attempt.isCurrentOwner()) return;
      uploadedFile.current = null;
      composer.setDraft({ ...emptyMomentDraft, mediaKind: attempt.draft.mediaKind });
      if (fileInputRef.current) fileInputRef.current.value = '';
      void queryClient.invalidateQueries({ queryKey: ['social-event-moments', attempt.eventId] });
      // EVT-INCENTIVE-001: a first moment can earn a voucher; read the account's vouchers again.
      void queryClient.invalidateQueries({ queryKey: ['event-incentive-mine'] });
    },
    onSettled: (_value, _error, attempt) => { if (attempt.isCurrentOwner()) setPublishingPhase(''); },
  });
  const publicationPending = postMutation.variables?.scope === editorScope && postMutation.isPending;
  const resetTicketForm = () => setTicketDraft({
    ...emptyTicketDraft, quantity: editing ? emptyTicketDraft.quantity : ticketQuantity,
  });
  const editTicketTier = (tier: SocialTicketTierDTO) => {
    ticketTierMutation.reset();
    setTicketDraft({
      code: tier.ticketTierCode,
      currency: tier.ticketTierCurrency,
      name: tier.ticketTierName,
      price: (tier.ticketTierPriceCents / 100).toFixed(2),
      quantity: String(tier.ticketTierQuantityTotal),
      editing: tier,
      active: tier.ticketTierActive,
      participant: isMusicianTierCode(tier.ticketTierCode),
      recordingConsent: tier.ticketTierRequiresRecordingConsent === true,
    });
  };
  const ticketTierMutation = useSaveTicketTier(
    ({ tierId }) => {
      const original = tierId ? tiersQuery.data?.find((tier) => tier.ticketTierId === tierId) : undefined;
      if (tierId && !original) throw new Error('La categoría ya no está disponible.');
      const priceCents = parseOptionalPriceCents(ticketPrice);
      const quantity = Number(ticketQuantity);
      if (priceCents === null) throw new Error('Ingresa un precio o usa 0 para una entrada gratis.');
      estimateTicketFees(priceCents);
      if (!Number.isSafeInteger(quantity) || quantity <= 0) throw new Error('Ingresa una cantidad válida.');
      const name = ticketName.trim();
      if (!name) throw new Error('El nombre del ticket es obligatorio.');
      const nameCode = name.toUpperCase().replace(/[^A-Z0-9]+/g, '-').replace(/^-|-$/g, '') || 'GENERAL';
      const requestedCode = ticketDraft.code.trim() || nameCode;
      return {
        ...original,
        // The backend lists buyers of the MUSICO tier as event artists.
        ticketTierCode: original?.ticketTierCode
          ?? (ticketDraft.participant === true ? MUSICIAN_TIER_CODE : undefined)
          // With the switch off, a typed code or a name that is merely "Musico" must not take the reserved code.
          ?? (isMusicianTierCode(requestedCode) ? `${requestedCode}-GENERAL` : requestedCode),
        ticketTierName: name,
        ticketTierPriceCents: priceCents,
        ticketTierCurrency: original?.ticketTierCurrency ?? ticketCurrency,
        ticketTierQuantityTotal: quantity,
        ticketTierQuantitySold: original?.ticketTierQuantitySold ?? 0,
        ticketTierActive: ticketDraft.active,
        // Drafts saved before this option existed have no value: keep it off.
        ticketTierRequiresRecordingConsent: ticketDraft.recordingConsent === true,
      };
    },
    {
      onSuccess: (_, target) => { if (target.eventId === eventId) resetTicketForm(); },
    },
  );

  const event = eventQuery.data;
  const eventEnded = Boolean(event?.eventEnd && Date.parse(event.eventEnd) <= Date.now());
  const composeFocusKey = eventQuery.isSuccess && momentsQuery.isSuccess && session && new URLSearchParams(search).get('compose') === '1'
    ? `${routeEntryKey}:${eventId}:${accountScope}` : null;
  useEffect(() => {
    if (!composeFocusKey) { lastComposerFocus.current = null; return; }
    const input = captionInput.current;
    if (!composer.ready || !input || input.disabled || lastComposerFocus.current === composeFocusKey) return;
    // A return intent focuses once for this account and navigation entry.
    // Later session/event snapshots must not interrupt a menu or move a reader.
    lastComposerFocus.current = composeFocusKey;
    input.scrollIntoView?.({ block: 'center' });
    input.focus();
  }, [composeFocusKey, composer.ready]);
  const isOrganizer = Boolean(session?.partyId && event?.eventOrganizerPartyId && String(session.partyId) === String(event.eventOrganizerPartyId));
  const adminAccess = session ? adminAccessQuery.data?.eaaAccess ?? 'none' : 'none';
  // Organizer or delegated administrator: event editing, poster, ticket tiers
  // and courtesies. Memory campaigns and moderation stay with `isOrganizer`.
  const canManageEvent = isOrganizer || adminAccess === 'admin';
  // The CRM is enabled event by event and older API versions lack it: offer the
  // link only once the server has admitted this manager.
  const crmQuery = useQuery({
    queryKey: ['event-crm-access', session?.partyId, eventId],
    queryFn: () => getEventCrm(eventId ?? '').then(() => true),
    enabled: Boolean(session && eventId && canManageEvent),
    retry: false,
  });
  // The planning workspace is a separate, access-controlled section: without
  // access its links only lead to a 403 page.
  const canPlanLogistics = canAccessPath(`/social/eventos/${eventId ?? ''}/logistica`, session?.roles, session?.modules, session?.featureFlags);
  // The server admits the organizer, delegated administrators and the logistics
  // team. Offer the link to those this page can recognise (managers, and staff
  // with scheduling access, as before), not to every signed-in visitor.
  const showPlanningLink = canPlanLogistics
    && (canManageEvent || (session?.modules ?? []).some((module) => module.toLowerCase() === 'scheduling'));
  // An event without an organizer can be claimed; the server reviews the claim
  // before assigning it (EVT-ORGANIZER-CLAIM-001).
  const eventLacksOrganizer = Boolean(event) && !event?.eventOrganizerPartyId?.trim();
  const canShareTickets = ticketStorefrontPrerequisitesMet
    && storefrontQuery.data?.checkoutAvailable === true;
  const ticketPurchaseUrl = typeof window === 'undefined'
    ? ''
    : new URL(`/eventos/${encodeURIComponent(eventId)}/entradas`, window.location.origin).toString();
  const sessionBoundaryError = postMutation.error instanceof Error && postMutation.error.message === sessionChanged().message;
  const publicationError = postMutation.variables?.scope === editorScope || sessionBoundaryError
    ? postMutation.error : null;

  const shareTicketPurchaseLink = async () => {
    if (!event || !ticketPurchaseUrl) return;
    setShareFeedback(null);

    if (navigator.share) {
      try {
        await navigator.share({
          title: `Entradas para ${event.eventTitle}`,
          text: `Compra tus entradas para ${event.eventTitle}.`,
          url: ticketPurchaseUrl,
        });
        setShareFeedback({ severity: 'success', message: 'Enlace de compra compartido.' });
        return;
      } catch (shareError) {
        if (shareError instanceof Error && shareError.name === 'AbortError') return;
      }
    }

    try {
      if (!navigator.clipboard?.writeText) throw new Error('Este navegador no permite compartir ni copiar el enlace.');
      await navigator.clipboard.writeText(ticketPurchaseUrl);
      setShareFeedback({ severity: 'success', message: 'Enlace de compra copiado al portapapeles.' });
    } catch (clipboardError) {
      setShareFeedback({
        severity: 'error',
        message: friendlyErrorMessage(clipboardError, 'No se pudo compartir el enlace de compra.'),
      });
    }
  };

  const memories = eventQuery.isSuccess && (
    <Stack id="momentos" spacing={1.5}>
      {momentsQuery.isError && (
        <>
          <Typography variant="h5">Recuerdos de la comunidad</Typography>
          {memoriesUnavailable(momentsQuery.error) ? (
            <Alert severity="info" role="status">Los recuerdos de este evento no están disponibles para tu cuenta.</Alert>
          ) : (
            <Alert severity="error" action={
              <Button color="inherit" size="small" disabled={momentsQuery.isFetching}
                onClick={() => { void momentsQuery.refetch(); }}>Reintentar</Button>
            }>No se pudieron cargar los recuerdos del evento.</Alert>
          )}
        </>
      )}
      {momentsQuery.isPending && <CircularProgress size={24} aria-label="Cargando recuerdos del evento" />}
      {momentsQuery.isSuccess && (
        <Card variant="outlined">
          <CardContent>
            <Stack spacing={1.5}>
              <Typography variant="h6">Compartir un recuerdo</Typography>
              {publicationError && (
                <Alert severity="error">{friendlyErrorMessage(publicationError)}</Alert>
              )}
              {!session ? (
                <Stack spacing={1}><Typography>Comparte imágenes o enlaces de video con la comunidad de este evento.</Typography><Button component={RouterLink} to={buildLoginRedirectPath(`${pathname}${search}${hash}`)} variant="contained">Iniciar sesión o crear una cuenta</Button></Stack>
              ) : (
                <>
                  <Alert severity="info">Los archivos y enlaces compartidos aquí son públicos. Publica solo contenido que tengas permiso de compartir. No incluyas información privada de otras personas.</Alert>
                  {supportsExtended && <TextField select label="Tipo de recuerdo" value={mediaKind} disabled={!composer.ready || publicationPending} onChange={(event) => { setMediaKind(event.target.value as typeof mediaKind); setFile(null); setMediaUrl(''); }}><MenuItem value="media">Foto o video</MenuItem><MenuItem value="audio">Audio</MenuItem><MenuItem value="text">Solo texto</MenuItem></TextField>}
                  <TextField disabled={!composer.ready || publicationPending} inputRef={captionInput} label="Describe tu publicación" value={caption} onChange={(event) => setCaption(event.target.value)} multiline minRows={2} inputProps={{ maxLength: 280 }} helperText={`${caption.length}/280`} />
                  <TextField sx={{ display: mediaKind === 'text' ? 'none' : undefined }} label={mediaKind === 'audio' ? 'Enlace público de audio' : 'Enlace de imagen o video'} value={mediaUrl} onChange={(event) => setMediaUrl(event.target.value)} disabled={Boolean(file) || !composer.ready || publicationPending} placeholder="https://…" InputProps={{ startAdornment: <LinkIcon sx={{ mr: 1, color: 'text.secondary' }} /> }} />
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'center' }}>
                    <Button disabled={!composer.ready || publicationPending} sx={{ display: mediaKind === 'text' ? 'none' : undefined }} component="label" variant="outlined" startIcon={<ImageIcon />}>
                      {supportsExtended ? 'Seleccionar archivo' : 'Seleccionar imagen'}
                      <input ref={fileInputRef} hidden type="file" accept={supportsExtended ? "image/jpeg,image/png,image/webp,image/gif,image/bmp,video/mp4,video/webm,video/quicktime,audio/mpeg,audio/mp4,audio/wav,audio/x-wav,audio/ogg,audio/flac" : "image/jpeg,image/png,image/webp,image/gif,image/bmp"} onChange={(event) => { const next = event.target.files?.[0] ?? null; setFile(next); uploadedFile.current = null; if (next) setMediaKind(next.type.startsWith('audio/') ? 'audio' : 'media'); }} />
                    </Button>
                    <Typography variant="caption" color="text.secondary" sx={{ flex: 1 }}>{file ? file.name : supportsExtended ? 'Fotos: hasta 10 MB. Video y audio: hasta 25 MB.' : 'Imágenes de hasta 10 MB. Para video, pega un enlace público.'}</Typography>
                    <Button variant="contained" onClick={() => postMutation.mutate({ eventId, scope: editorScope, draft: composer.draft, extended: supportsExtended, ready: composer.ready, isCurrentOwner: composer.isCurrentOwner })} disabled={!composer.ready || publicationPending || (mediaKind === 'text' ? !caption.trim() : !file && !mediaUrl.trim())}>
                      {publicationPending ? <><CircularProgress size={20} color="inherit" sx={{ mr: 1 }} /><span role="status">{publishingPhase || 'Preparando…'}</span></> : 'Publicar'}
                    </Button>
                  </Stack>
                </>
              )}
            </Stack>
          </CardContent>
        </Card>
      )}
      {momentsQuery.isSuccess && (
        <Stack spacing={1.5}>
          <Typography variant="h5">Recuerdos de la comunidad</Typography>
          <InteractionPanel kind="event" entityKey={eventId} />
          {requestedMoment && !momentsQuery.data.some((moment) => moment.emId === requestedMoment) && (
            <Alert severity="info" role="status">Esta publicación ya no está disponible o no tienes acceso.</Alert>
          )}
          {momentsQuery.data.length === 0 ? (
            <EmptyState icon={<ImageIcon fontSize="inherit" />} title="Todavía no hay publicaciones" description="Sé la primera persona en compartir un momento de este evento." />
          ) : momentsQuery.data.map((moment, index, moments) => (
            <Card key={moment.emId ?? `${moment.emAuthorPartyId}-${moment.emCreatedAt}`} variant="outlined"
              ref={(card: HTMLDivElement | null) => {
                if (card) momentCards.current.set(index, card);
                else momentCards.current.delete(index);
              }}
              tabIndex={-1}
              role="region" aria-label={`Publicación de ${moment.emAuthorName}`}
              aria-describedby={moments.length > 1 ? `moment-position-${index}` : undefined}
              sx={{ '&:focus': { outline: '3px solid', outlineColor: 'primary.main', outlineOffset: 2 } }}
            >
              <CardContent>
                <Stack spacing={1.25}>
                  {moment.emAuthorPartyId ? (
                    <ButtonBase
                      component={RouterLink}
                      to={`/perfil/${encodeURIComponent(moment.emAuthorPartyId)}`}
                      sx={{ alignSelf: 'flex-start', borderRadius: 2, textAlign: 'left' }}
                    >
                      <Stack direction="row" spacing={1} alignItems="center">
                        <Avatar>{moment.emAuthorName.slice(0, 1).toUpperCase()}</Avatar>
                        <Box>
                          <Typography fontWeight={700}>{moment.emAuthorName}</Typography>
                          <Typography variant="caption" color="text.secondary">Publicado {formatDate(moment.emCreatedAt, locale, timezone)}</Typography>
                        </Box>
                      </Stack>
                    </ButtonBase>
                  ) : (
                    <Stack direction="row" spacing={1} alignItems="center">
                      <Avatar>{moment.emAuthorName.slice(0, 1).toUpperCase()}</Avatar>
                      <Box>
                        <Typography fontWeight={700}>{moment.emAuthorName}</Typography>
                        <Typography variant="caption" color="text.secondary">Publicado {formatDate(moment.emCreatedAt, locale, timezone)}</Typography>
                      </Box>
                    </Stack>
                  )}
                  {moment.emMediaType === 'text' ? null : moment.emMediaType === 'audio' ? <Button onClick={() => {
                    const detail: LoadPlayerTrackDetail = {
                      track: {
                        id: `event-moment-${moment.emId}`,
                        title: moment.emCaption?.trim() ? moment.emCaption.trim() : 'Audio del evento',
                        artist: moment.emAuthorName,
                        sources: [{ url: moment.emMediaUrl, quality: 'high', mediaType: 'audio/*' }],
                      },
                      autoplay: true,
                    };
                    window.dispatchEvent(new CustomEvent(PLAYER_LOAD_TRACK_EVENT, { detail }));
                  }}>Reproducir audio de {moment.emAuthorName}</Button> : moment.emMediaType === 'video' ? <Box component="video" src={moment.emMediaUrl} controls preload="metadata" playsInline sx={{ width: '100%', maxHeight: 520, borderRadius: 2, bgcolor: 'black' }} /> : <Box component="img" loading="lazy" src={moment.emMediaUrl} alt={moment.emCaption ?? `Publicación de ${moment.emAuthorName}`} sx={{ width: '100%', maxHeight: 520, objectFit: 'contain', borderRadius: 2, bgcolor: 'action.hover' }} />}
                  {moments.length > 1 && (
                    <Stack direction="row" alignItems="center" justifyContent="space-between" flexWrap="wrap" gap={0.5}
                      role="group" aria-label="Navegar por los momentos">
                      <Button startIcon={<ArrowBackIcon />} disabled={index === 0} sx={{ minHeight: 44 }}
                        onClick={() => browseMoment(index, index - 1)}>Anterior</Button>
                      <Typography id={`moment-position-${index}`} variant="body2" color="text.secondary">{index + 1} de {moments.length}</Typography>
                      <Button endIcon={<ArrowForwardIcon />} disabled={index === moments.length - 1} sx={{ minHeight: 44 }}
                        onClick={() => browseMoment(index, index + 1)}>Siguiente</Button>
                    </Stack>
                  )}
                  {moment.emCaption && <><Divider /><MarkdownText>{moment.emCaption}</MarkdownText></>}
                  {event?.eventPublicListable === true && moment.emId && <Button component={RouterLink} to={`/eventos/${encodeURIComponent(eventId)}?moment=${encodeURIComponent(moment.emId)}`} startIcon={<LinkIcon />}>Enlace a esta publicación</Button>}
                  {supportsExtended && moment.emId && String(session?.partyId) === moment.emAuthorPartyId && moment.emUpdatedAt && <Stack direction="row" spacing={1}>
                    <Button onClick={() => { ownMutation.reset(); setOwnAction({ id: moment.emId!, mode: 'edit', caption: moment.emCaption ?? '', updatedAt: moment.emUpdatedAt! }); }}>Editar mi recuerdo</Button>
                    <Button color="error" onClick={() => { ownMutation.reset(); setOwnAction({ id: moment.emId!, mode: 'delete', caption: moment.emCaption ?? '', updatedAt: moment.emUpdatedAt! }); }}>Eliminar mi publicación</Button>
                  </Stack>}
                  {moment.emId && <InteractionPanel kind="event_moment" entityKey={moment.emId} />}
                </Stack>
              </CardContent>
            </Card>
          ))}
        </Stack>
      )}
    </Stack>
  );

  return (
    <PageShell
      title={event?.eventTitle ?? 'Evento'}
      subtitle={event ? `${formatDate(event.eventStart, locale, event.eventTimezone ?? timezone)} · ${eventTypeQuery.data?.name ?? 'Evento'}` : undefined}
      loading={eventQuery.isLoading}
      actions={<Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
        <Button component={RouterLink} to={listPath} startIcon={<ArrowBackIcon />}>Eventos</Button>
        {session && isEventAgreementsEnabled() && <Button component={RouterLink} to={`/social/eventos/${eventId}/acuerdos`} variant="outlined">Acuerdos y plan</Button>}
        {canShareTickets && (
          <Button
            onClick={() => { void shareTicketPurchaseLink(); }}
            startIcon={<ShareIcon />}
            variant="outlined"
          >
            Compartir entradas
          </Button>
        )}
        {canManageEvent && crmQuery.isSuccess && <Button component={RouterLink} to={`/social/eventos/${eventId}/crm`}>Equipo y CRM</Button>}
        {session && showPlanningLink && <Button component={RouterLink} to={`/social/eventos/${eventId}/logistica`} startIcon={<RouteIcon />} variant="contained">Logística</Button>}
      </Stack>}
    >
      <Stack spacing={2.5}>
        {eventEnded && <Alert severity="info">Este evento ya terminó. Comparte tus recuerdos, conversa con la comunidad y descubre próximas experiencias.</Alert>}
        {eventQuery.isError && (
          <Alert severity="error">
            {eventQuery.error instanceof ApiError && eventQuery.error.status === 404
              ? 'No se encontró el evento.'
              : friendlyErrorMessage(eventQuery.error, 'No se pudo cargar el evento.')}
          </Alert>
        )}
        {shareFeedback && (
          <Alert severity={shareFeedback.severity} onClose={() => setShareFeedback(null)}>
            {shareFeedback.message}
          </Alert>
        )}
        {event && (
          <Card variant="outlined">
            <CardContent>
              <Stack spacing={1.5}>
                {event.eventImageUrl && <Box component="img" src={event.eventImageUrl} alt={`Afiche de ${event.eventTitle}`} sx={{ width: '100%', maxHeight: 540, objectFit: 'contain', borderRadius: 2 }} />}
                <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                  <Chip label={formatDate(event.eventStart, locale, event.eventTimezone ?? timezone)} color="primary" />
                  {event.eventWorkflowStateId && (
                    <Chip
                      label={locale.toLowerCase().startsWith('en') ? event.eventWorkflowStateNameEn : event.eventWorkflowStateNameEs}
                      variant="outlined"
                    />
                  )}
                  {event.eventCapacity && <Chip label={`${event.eventCapacity} personas`} variant="outlined" />}
                </Stack>
                {event.eventEnd && <Typography>Termina {formatDate(event.eventEnd, locale, event.eventTimezone ?? timezone)}</Typography>}
                {venueId && <Typography>{venueQuery.data
                  ? [venueQuery.data.venueName, venueQuery.data.venueAddress, venueQuery.data.venueCity].filter(Boolean).join(' · ')
                  : venueQuery.isError ? 'No se pudo cargar la sede' : 'Cargando sede…'}</Typography>}
                {typeof event.eventPriceCents === 'number' && (
                  <Typography>Cover referencial: {formatEventMoney(event.eventPriceCents, event.eventCurrency ?? preferredCurrency, locale)}</Typography>
                )}
                {event.eventDescription && <MarkdownText>{event.eventDescription}</MarkdownText>}
                {event.eventArtists.length > 0 && <>
                  <Typography component="h2" variant="h6">Artistas participantes</Typography>
                  <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                    {event.eventArtists.map((artist, index) => buildArtistPublicPath(artist.artistPartyId)
                      ? <Button key={artist.artistId ?? index} component={RouterLink} to={buildArtistPublicPath(artist.artistPartyId)!} variant="outlined">{artist.artistName}</Button>
                      : <Chip key={artist.artistId ?? index} label={artist.artistName} />)}
                  </Stack>
                  <Typography variant="caption" color="text.secondary">Visita sus perfiles para descubrir su música y decidir a quién seguir.</Typography>
                </>}
                <Button component={RouterLink} to="/social/eventos" sx={{ alignSelf: 'flex-start' }}>Descubrir próximos eventos</Button>
              </Stack>
            </CardContent>
          </Card>
        )}

        {event && canManageEvent && session?.partyId && <EventPreparationPanel key={editorScope} event={event} ownerId={session.partyId} canPlanLogistics={canPlanLogistics} />}
        {event && canManageEvent && session?.partyId && <EventScheduleEditor key={`schedule:${editorScope}`} event={event} ownerId={session.partyId} fallbackTimezone={timezone} />}
        {event && canManageEvent && session?.partyId && <EventLineupEditor key={`lineup:${editorScope}`} event={event} ownerId={session.partyId} />}
        {event && event.eventWorkflowStateCode !== 'cancelled' && (
          <EventIncentiveSection key={`incentive:${editorScope}`} eventId={eventId} eventTitle={event.eventTitle} timeZone={event.eventTimezone ?? timezone}
            accountId={session?.partyId ?? null} canManage={canManageEvent} momentPath={`/social/eventos/${eventId}?compose=1#momentos`} />
        )}
        {eventEnded && memories}
        {event && <Card variant="outlined">
          <CardContent>
            <EventRsvpControls
              eventId={eventId}
              title={event.eventTitle}
              start={event.eventStart}
              timezone={event.eventTimezone ?? timezone}
              locale={locale}
              eligible={event.eventRsvpEligible === true && !eventEnded}
              cancelled={event.eventWorkflowStateCode === 'cancelled'}
              publicShareEligible={event.eventIsPublic === true && event.eventPublicListable === true}
              origin="internal_event_detail"
            />
          </CardContent>
        </Card>}

        <Card variant="outlined">
          <CardContent>
            <Stack spacing={1.5}>
              <Typography variant="h6">Tickets</Typography>
              <Alert severity="info">Tarifa estándar estimada: 4%, repartido entre comprador y organizador. Confirma el total vigente en el checkout.</Alert>
              {tiersQuery.isError ? <Alert severity="warning">No se pudieron cargar los tipos de entrada.</Alert> : tiersQuery.isLoading ? <CircularProgress size={22} /> : tiersQuery.data?.length ? (
                <Stack spacing={1}>
                  {tiersQuery.data.map((tier) => {
                    let fee: ReturnType<typeof estimateTicketFees> | null = null;
                    try { fee = estimateTicketFees(tier.ticketTierPriceCents); } catch { /* Do not invent a quote for unsafe server data. */ }
                    return <Stack key={tier.ticketTierId ?? tier.ticketTierCode} direction={{ xs: 'column', sm: 'row' }} spacing={1} justifyContent="space-between" sx={{ p: 1.25, border: '1px solid', borderColor: 'divider', borderRadius: 2 }}>
                      <Box><Typography fontWeight={700}>{tier.ticketTierName}</Typography><Typography variant="body2" color="text.secondary">{Math.max(0, tier.ticketTierQuantityTotal - tier.ticketTierQuantitySold)} disponibles</Typography></Box>
                      <Box sx={{ textAlign: { sm: 'right' } }}><Typography>{formatCurrency(tier.ticketTierPriceCents / 100, tier.ticketTierCurrency, locale)}</Typography><Typography variant="caption" color="text.secondary">{fee ? `Checkout estimado: ${formatCurrency(fee.checkout / 100, tier.ticketTierCurrency, locale)} (incluye ${formatCurrency(fee.buyer / 100, tier.ticketTierCurrency, locale)} de tarifa)` : 'No se pudo estimar el total. Consulta el checkout.'}</Typography></Box>
                      {canManageEvent && tier.ticketTierId && <Button
                        size="small"
                        aria-label={`Editar ${tier.ticketTierName}`}
                        disabled={!ticketFormReady || ticketTierMutation.isPending}
                        onClick={() => editTicketTier(tier)}
                      >Editar</Button>}
                    </Stack>;
                  })}
                </Stack>
              ) : <Typography color="text.secondary">Aún no hay tickets para este evento.</Typography>}
              {canManageEvent && <>
                <Divider />
                <Typography variant="subtitle1" fontWeight={700}>{editing ? `Editar ${editing.ticketTierName}` : 'Crear tipo de ticket'}</Typography>
                {ticketTierMutation.isSuccess && !ticketTierMutation.variables?.tierId && <Alert severity="success" role="status">Tipo de entrada creado.</Alert>}
                {ticketTierMutation.error && <Alert severity="error">{friendlyErrorMessage(ticketTierMutation.error, 'No se pudo guardar el ticket.')}</Alert>}
                <Stack direction={{ xs: 'column', md: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                  <TextField label="Nombre" value={ticketName} onChange={(event) => setTicketDraft({ ...ticketDraft, name: event.target.value })} sx={{ flex: 1, minWidth: 140 }} />
                  {!editing && <TextField label="Código" value={ticketDraft.code} onChange={(e) => setTicketDraft({ ...ticketDraft, code: e.target.value })} sx={{ width: { md: 130 } }} />}
                  <TextField label={`Precio (${ticketCurrency})`} value={ticketPrice} onChange={(e) => setTicketDraft({ ...ticketDraft, price: e.target.value })}
                    inputProps={{ inputMode: 'decimal', maxLength: 32 }} error={Boolean(ticketPriceError)} helperText={ticketPriceError ?? 'Precio base, antes de comisiones.'} />
                  {!editing && <TextField label="Moneda de la entrada" value={ticketDraft.currency ?? defaultCurrency}
                    onChange={(e) => setTicketDraft({ ...ticketDraft, currency: e.target.value.toUpperCase() })} sx={{ width: { md: 160 } }} />}
                  <TextField label="Cantidad" type="number" value={ticketQuantity} onChange={(event) => setTicketDraft({ ...ticketDraft, quantity: event.target.value })} inputProps={{ min: 1, step: 1 }} />
                  <Button
                    variant="contained"
                    onClick={() => ticketTierMutation.mutate({ eventId, tierId: editing?.ticketTierId ?? undefined })}
                    disabled={!ticketFormReady || ticketTierMutation.isPending}
                  >{ticketTierMutation.isPending ? <CircularProgress size={20} color="inherit" /> : editing ? 'Guardar cambios' : 'Crear tipo de entrada'}</Button>
                  {editing && <Button onClick={() => {
                    ticketTierMutation.reset();
                    resetTicketForm();
                  }} disabled={!ticketFormReady || ticketTierMutation.isPending}>Cancelar edición</Button>}
                </Stack>
                <FormControlLabel
                  label="Entrada de músico: quien la paga aparece como artista del evento"
                  control={<Switch
                    checked={ticketDraft.participant === true}
                    disabled={Boolean(editing)}
                    onChange={(_, participant) => setTicketDraft({ ...ticketDraft, participant })}
                  />}
                />
                {editing && <FormControlLabel label="Categoría activa" control={<Switch
                  checked={ticketDraft.active}
                  onChange={(_, active) => setTicketDraft({ ...ticketDraft, active })}
                />} />}
                <FormControlLabel
                  label="Requiere autorización de grabación (p. ej. entrada de músico en una jam)"
                  control={<Switch
                    checked={ticketDraft.recordingConsent === true}
                    onChange={(_, recordingConsent) => setTicketDraft({ ...ticketDraft, recordingConsent })}
                  />}
                />
                {!ticketPriceError && <TicketPricePreview price={ticketPrice} currency={ticketCurrency} locale={locale} />}
              </>}
            </Stack>
          </CardContent>
        </Card>

        {event && eventId && session?.partyId && (
          <EventActions key={`actions:${editorScope}`} event={event} eventId={eventId} sessionPartyId={String(session.partyId)}
            isOrganizer={isOrganizer} hasAdminAccess={hasStrictAdminAccess(session.roles, session.modules)}
            tiers={tiersQuery.data ?? []} listPath={listPath} ticketSaleOpen={canShareTickets} />
        )}

        {event && session && (canManageEvent || hasStrictAdminAccess(session.roles, session.modules)) && (
          <Accordion variant="outlined" slotProps={{ transition: { unmountOnExit: true } }}>
            <AccordionSummary expandIcon={<ExpandMoreIcon />} id="event-extras-heading" aria-controls="event-extras-content">
              <Typography variant="h6">{locale.startsWith('en') ? 'Event extras' : 'Extras del evento'}</Typography>
            </AccordionSummary>
            <AccordionDetails>
              <Button component={RouterLink} to={`/social/eventos/${eventId}?torneo=1`} variant="outlined">Torneo por parejas</Button>
            </AccordionDetails>
          </Accordion>
        )}

        {event && (adminAccess !== 'none' || hasStrictAdminAccess(session?.roles, session?.modules)) && <EventTicketSaleCard key={`ticket-sale:${editorScope}`} eventId={eventId} />}
        {event && adminAccess !== 'none' && <EventCourtesyTicketsCard key={`courtesy:${editorScope}`} eventId={eventId} tiers={tiersQuery.data ?? []} tiersLoading={tiersQuery.isLoading} />}
        {event && adminAccess !== 'none' && <EventAdminsCard
          key={`admins:${editorScope}`}
          eventId={eventId}
          access={adminAccess}
          accountScope={accountScope}
          formatDate={(value) => formatDate(value, locale, event.eventTimezone ?? timezone)}
        />}

        {event && session?.partyId && eventLacksOrganizer && <EventOrganizerClaimCard
          key={`organizer-claim:${editorScope}`}
          eventId={eventId}
          accountScope={accountScope}
          formatDate={(value) => formatDate(value, locale, event.eventTimezone ?? timezone)}
        />}

        {event && <ExperienceReviews targetKind="event" targetId={eventId} title="Reseñas del evento" />}

        {!eventEnded && memories}
        {event?.eventOrganizerPartyId === 'system:event-discovery' && !event.eventIsPublic && hasStrictAdminAccess(session?.roles, session?.modules) &&
          <EditorialPublication key={editorScope} id={eventId} scope={editorScope} onPublished={() => { void eventQuery.refetch(); }} />}
        <EventMemoryInvitationControls eventId={eventId} organizer={isOrganizer} />
        <EventMemoryModerationPanel eventId={eventId} organizer={isOrganizer} />
        <Dialog open={ownAction !== null} onClose={() => { if (!ownMutation.isPending) setOwnAction(null); }} aria-labelledby="own-memory-action">
          <DialogTitle id="own-memory-action">{ownAction?.mode === 'delete' ? 'Eliminar mi publicación' : 'Editar mi recuerdo'}</DialogTitle>
          <DialogContent>
            {ownAction?.mode === 'edit' ? <TextField fullWidth multiline label="Descripción del recuerdo" value={ownAction.caption} inputProps={{ maxLength: 280 }} onChange={(event) => setOwnAction({ ...ownAction, caption: event.target.value })} />
              : <Typography>La publicación dejará de estar disponible en el evento. Los archivos públicos y las copias externas pueden seguir existiendo.</Typography>}
            {ownMutation.isError && <Alert severity="error">No se pudo completar la acción. Actualiza el evento antes de reintentar.</Alert>}
          </DialogContent>
          <DialogActions><Button disabled={ownMutation.isPending} onClick={() => setOwnAction(null)}>Cancelar</Button><Button disabled={ownMutation.isPending} onClick={() => { if (ownAction) ownMutation.mutate({ eventId, action: ownAction, isCurrentOwner: composer.isCurrentOwner }); }}>{ownMutation.isPending ? 'Guardando…' : 'Confirmar'}</Button></DialogActions>
        </Dialog>
      </Stack>
    </PageShell>
  );
}
