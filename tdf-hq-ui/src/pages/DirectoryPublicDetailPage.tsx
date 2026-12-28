import { StudioFeed } from '../components/directory/StudioFeed';
import { isPastEvent } from './eventDiscoveryFilters';
import MarkdownText from '../components/MarkdownText';
import { InteractionPanel } from '../features/interactions/InteractionPanel';
import {
  Alert,
  Box,
  Button,
  Chip,
  CircularProgress,
  Container,
  Divider,
  FormControl,
  InputLabel,
  Link,
  MenuItem,
  Paper,
  Rating,
  Select,
  Skeleton,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import ArrowBackIcon from '@mui/icons-material/ArrowBack';
import OpenInNewIcon from '@mui/icons-material/OpenInNew';
import LoginIcon from '@mui/icons-material/Login';
import PersonAddAltIcon from '@mui/icons-material/PersonAddAlt';
import ShareIcon from '@mui/icons-material/Share';
import VerifiedIcon from '@mui/icons-material/Verified';
import WhatsAppIcon from '@mui/icons-material/WhatsApp';
import { useInfiniteQuery, useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useEffect, useRef, useState } from 'react';
import { useTranslation } from 'react-i18next';
import { Link as RouterLink, Navigate, useLocation, useParams } from 'react-router-dom';

import { Directory, type DirectoryEntityType, type DirectoryReviewEligibility, type DirectoryReviewPage } from '../api/directory';
import { describeTerms } from '../features/marketplace/offers';
import { SocialEventsAPI } from '../api/socialEvents';
import { Merch } from '../api/merch';
import { friendlyErrorMessage } from '../api/errorMessage';
import { EventTickets } from '../api/eventTickets';
import { findExternalTicketLink, localizeTicketUnavailableReason } from '../utils/externalTicketing';
import { useMetaTags } from '../hooks/useMetaTags';
import { useSession } from '../session/SessionContext';
import { ApiError } from '../api/client';
import { buildEventSignupPath, buildLoginRedirectPath } from '../utils/loginRouting';
import {
  buildDirectoryContactLoginPath,
  shouldResumeDirectoryContact,
} from '../utils/directoryContactRouting';
import EventRsvpControls from '../components/events/EventRsvpControls';
import VenueEventAgenda from '../components/events/VenueEventAgenda';
import EventRsvpFeed from '../components/events/EventRsvpFeed';
import EventTournamentSection from '../components/events/EventTournamentSection';
import EventIncentiveSection from '../components/events/EventIncentiveSection';
import { jamCircuitPath, jamRegistrationPath, mentionsJamCircuit } from '../utils/jamCircuit';
import { canonicalEventUrl } from '../utils/eventSharing';
import { resolveDirectoryPreviewImage } from '../services/directoryPreviewImage';
import ExpandablePreviewImage from '../components/directory/ExpandablePreviewImage';
import appI18n from '../i18n';
import { useAnalytics } from '../analytics/useAnalytics';
import { useTicketFunnel } from '../analytics/useTicketFunnel';
import { captureGrowthEvent } from '../analytics/growthAttribution';
import { BOTTOM_DOCK_OFFSET } from '../utils/bottomDock';
import { useQuietPublicShell } from '../utils/publicShellQuiet';

type DetailKind = Exclude<DirectoryEntityType, never>;

const text = (value: unknown): string | undefined => typeof value === 'string' ? value : undefined;
const number = (value: unknown): number | undefined => typeof value === 'number' ? value : undefined;
const record = (value: unknown): Record<string, unknown> | undefined =>
  typeof value === 'object' && value !== null && !Array.isArray(value) ? value as Record<string, unknown> : undefined;
const rows = (value: unknown): Record<string, unknown>[] =>
  Array.isArray(value) ? value.filter((item): item is Record<string, unknown> => Boolean(record(item))) : [];
const formatEventDate = (value: unknown, locale: string, timezone?: string): string | undefined => {
  const raw = text(value);
  if (!raw) return undefined;
  const parsed = new Date(raw);
  if (Number.isNaN(parsed.getTime())) return undefined;
  try {
    return parsed.toLocaleString(locale, { dateStyle: 'full', timeStyle: 'short', ...(timezone ? { timeZone: timezone } : {}) });
  } catch {
    return parsed.toLocaleString(locale, { dateStyle: 'full', timeStyle: 'short' });
  }
};
// "Verificado por TDF" states only that TDF checked the profile holder's
// identity. Show the day it happened in Quito, whatever the visitor's zone.
const formatVerifiedDate = (value: unknown, locale: string): string | undefined => {
  const raw = text(value);
  if (!raw) return undefined;
  const parsed = new Date(raw);
  if (Number.isNaN(parsed.getTime())) return undefined;
  try {
    return parsed.toLocaleDateString(locale, { dateStyle: 'long', timeZone: 'America/Guayaquil' });
  } catch {
    return undefined;
  }
};
const PUBLIC_EVENT_ID = /^[1-9]\d{0,17}$/;
// Lowest price among tiers that still have stock, as "desde $X" for the buy block.
const lowestTicketPrice = (tiers: readonly unknown[] | undefined, locale: string): string | undefined => {
  let best: { minor: number; currency: string } | undefined;
  for (const tier of rows(tiers)) {
    const minor = number(tier['unitPriceMinor']);
    const currency = text(tier['currency']);
    if (minor === undefined || !currency || (number(tier['remaining']) ?? 1) <= 0) continue;
    if (!best || (currency === best.currency && minor < best.minor)) best = { minor, currency };
  }
  if (!best) return undefined;
  try {
    return new Intl.NumberFormat(locale, { style: 'currency', currency: best.currency }).format(best.minor / 100);
  } catch {
    return undefined;
  }
};
export default function DirectoryPublicDetailPage({ kind, authenticationFallback }: { kind: DetailKind; authenticationFallback?: string }) {
  const params = useParams();
  const location = useLocation();
  const { session } = useSession();
  const analytics = useAnalytics();
  const trackFunnel = useTicketFunnel();
  const trackedEventView = useRef<string | null>(null);
  const identifier = params['slug'] ?? params['eventId'] ?? params['venueId'] ?? '';
  const detail = useQuery({
    queryKey: ['directory', kind, identifier],
    queryFn: async (): Promise<Record<string, unknown>> => {
      if (kind === 'profile') return await Directory.profile(identifier) as unknown as Record<string, unknown>;
      if (kind === 'classified') return await Directory.classified(identifier) as unknown as Record<string, unknown>;
      if (kind === 'event') return await Directory.event(identifier) as unknown as Record<string, unknown>;
      return await Directory.venue(identifier) as unknown as Record<string, unknown>;
    },
    enabled: Boolean(identifier),
    ...(authenticationFallback ? { retry: false } : {}),
  });
  const accountScope = session ? `account:${session.partyId ?? session.username}` : 'anonymous';
  const adminAccess = useQuery({
    queryKey: ['social-event-admin-access', identifier, accountScope],
    queryFn: () => SocialEventsAPI.getEventAdminAccess(identifier),
    enabled: kind === 'event' && Boolean(session) && PUBLIC_EVENT_ID.test(identifier),
    retry: false,
  });
  const canManageEvent = kind === 'event' && session && adminAccess.isSuccess
    && (adminAccess.data.eaaAccess === 'owner' || adminAccess.data.eaaAccess === 'admin');
  // Whether the TDF checkout actually sells this event. Imported events
  // (Eventbrite and similar) have no storefront, so the ticket card must
  // point at the external vendor instead of an empty order form.
  const storefront = useQuery({
    queryKey: ['public-event-ticket-storefront', Number(identifier)],
    queryFn: () => EventTickets.getStorefront(Number(identifier)),
    enabled: kind === 'event' && PUBLIC_EVENT_ID.test(identifier),
    retry: false,
    staleTime: 60_000,
  });
  const value = detail.data ?? {};
  // A brand's storefront (MKT-STORE-LISTING-001). Only an internal store path
  // is ever linked, and only while the public catalog is switched on.
  const storefrontCandidate = text(record(value['sourceProfile'])?.['storefrontUrl']) ?? text(value['storefrontUrl']);
  const merchCapabilities = useQuery({
    queryKey: ['merch-capabilities'],
    queryFn: Merch.capabilities,
    enabled: Boolean(storefrontCandidate),
    retry: false,
    staleTime: 60_000,
  });
  const merchCatalogOpen = merchCapabilities.data?.features.storefronts === true
    && merchCapabilities.data.features.publicCatalog === true;
  // The app's own language (Spanish unless the visitor chose another), never the browser's.
  const { i18n } = useTranslation(undefined, { i18n: appI18n });
  const displayLocale = i18n.resolvedLanguage ?? i18n.language ?? 'es';
  const english = displayLocale.toLowerCase().startsWith('en');
  // Other verification types (venue, ownership, credits) mean something else
  // and must not appear under the identity badge.
  const identityVerification = kind === 'profile'
    ? rows(value['verification']).find((item) => item['type'] === 'identity' && item['status'] === 'verified')
    : undefined;
  let identityVerifiedNote: string | undefined;
  if (identityVerification) {
    const verifiedOn = formatVerifiedDate(identityVerification['verifiedAt'], displayLocale);
    if (english) {
      identityVerifiedNote = verifiedOn
        ? `TDF checked the identity of the holder of this profile on ${verifiedOn}.`
        : 'TDF checked the identity of the holder of this profile.';
    } else {
      identityVerifiedNote = verifiedOn
        ? `TDF comprobó la identidad del titular de este perfil el ${verifiedOn}.`
        : 'TDF comprobó la identidad del titular de este perfil.';
    }
  }
  const title = text(value['name']) ?? text(value['title']) ?? 'Directorio musical';
  const description = text(value['bio']) ?? text(value['description']) ?? text(value['creditsSummary']) ?? 'Perfil público en TDF.';
  const pastEvent = kind === 'event' && (value['workflowStateCode'] === 'completed' || isPastEvent({
    eventStart: text(value['startTime']) ?? '',
    eventEnd: text(value['endTime']),
  }, Date.now()));
  const externalTickets = kind === 'event' && !pastEvent ? findExternalTicketLink(text(value['description'])) : null;
  const checkoutOpen = storefront.data?.checkoutAvailable === true;
  // The backend resolves the canonical preview image for every entity kind.
  const absolutePreviewImage = resolveDirectoryPreviewImage(
    kind === 'profile' ? value['previewImageUrl'] : value['imageUrl'],
  );
  const sourceProfile = kind === 'classified' ? record(value['sourceProfile']) : undefined;
  const storefrontUrl = merchCatalogOpen && storefrontCandidate?.startsWith('/tienda/') ? storefrontCandidate : undefined;
  const eventDate = kind === 'event' ? formatEventDate(value['startTime'], displayLocale, text(value['timezone'])) : undefined;
  const eventCancelled = kind === 'event' && text(value['workflowStateCode']) === 'cancelled';
  const canonicalPath = text(value['canonicalUrl']) ?? location.pathname;
  const canonical = kind === 'event'
    ? (() => {
        try { return canonicalEventUrl(window.location.origin, identifier); } catch { return `${window.location.origin}${canonicalPath}`; }
      })()
    : `${window.location.origin}${canonicalPath}`;
  const categoryCode = text(record(value['category'])?.['code']);
  const profileKind = text(value['kind']);
  const reputation = record(value['reputation']);
  const reviewAverage = number(reputation?.['reviewAverage']);
  const reviewCount = number(reputation?.['reviewCount']) ?? 0;
  const schemaType = kind === 'event' ? 'Event'
    : kind === 'venue' ? 'MusicVenue'
      : kind === 'classified' && categoryCode === 'paid-work' ? 'JobPosting'
        : kind === 'classified' && ['offering-services', 'equipment-sale-rental', 'room-studio-available', 'classes'].includes(categoryCode ?? '') ? 'Offer'
          : kind === 'classified' ? 'CreativeWork'
            : ['organization', 'company', 'venue', 'studio', 'agency', 'label', 'distributor', 'school', 'band', 'project', 'brand'].includes(profileKind ?? '') ? 'Organization'
              : 'Person';

  useEffect(() => {
    if (kind !== 'event' || !identifier || detail.isLoading || detail.isError || trackedEventView.current === identifier) return;
    trackedEventView.current = identifier;
    const params = new URLSearchParams(location.search);
    const source = params.get('utm_source');
    if (params.get('utm_campaign') !== 'event_rsvp' || !['tdf_web', 'tdf_mobile'].includes(source ?? '')) return;
    captureGrowthEvent(analytics, 'event_shared_viewed', {
      platform: 'web',
      event_id: identifier,
      attributed: true,
      source,
    });
  }, [analytics, detail.isError, detail.isLoading, identifier, kind, location.search]);

  useEffect(() => {
    if (kind === 'event' && detail.data && !detail.isError) trackFunnel('event_view', { eventId: Number(identifier) });
  }, [detail.data, detail.isError, identifier, kind, trackFunnel]);

  // Events created here keep their street address as a first description line.
  // A preview that opens with "Dirección del evento: …" says nothing about
  // what or when: lead with the date and the place instead.
  const eventAddressLine = kind === 'event' ? /^Dirección del evento:[ \t]*(\S[^\r\n]*)/iu.exec(description) : null;
  const eventPlace = text(record(value['venue'])?.['name']) ?? eventAddressLine?.[1]?.trim();
  const eventLead = eventDate && eventPlace ? `${eventDate} · ${eventPlace}` : eventDate ?? eventPlace ?? '';
  const eventBody = (eventAddressLine ? description.slice(eventAddressLine[0].length) : description).trim();
  const eventSummary = kind === 'event' && detail.data
    ? (eventLead && eventBody ? `${eventLead}. ${eventBody}` : eventLead || eventBody)
    : undefined;
  const failed = Boolean(identifier) && detail.isError;
  const missing = failed && detail.error instanceof ApiError && (detail.error.status === 404 || detail.error.status === 403);
  // The shell stops promoting TDF Mobile beside "this is not here".
  useQuietPublicShell(failed);

  const metaLocation = record(value['location']);
  const city = text(metaLocation?.['city']);
  const venueName = text(record(value['venue'])?.['name']);
  const countryCode = text(metaLocation?.['countryCode']);
  const address = city
    ? { address: { '@type': 'PostalAddress', addressLocality: city, ...(countryCode ? { addressCountry: countryCode } : {}) } }
    : {};
  const namesCity = Boolean(city && title.toLocaleLowerCase('es').includes(city.toLocaleLowerCase('es')));
  const metaTitle = kind === 'venue' && city && !namesCity ? `${title}, ${city}` : title;
  const metaDescription = kind === 'venue' && detail.data
    ? `Próximos conciertos y eventos en ${city ? `${title}, ${city}` : title}. Consulta fechas y entradas en TDF Records.`
    : description;

  useMetaTags({
    pending: detail.isLoading,
    title: failed ? (kind === 'event' ? 'Evento no encontrado' : 'Contenido no disponible') : metaTitle,
    description: eventSummary ?? metaDescription,
    ...(failed ? { robots: 'noindex,follow' } : {}),
    canonical,
    ogImage: absolutePreviewImage,
    ogType: kind === 'profile' ? 'profile' : 'website',
    structuredData: detail.data && !failed ? {
      '@context': 'https://schema.org',
      '@type': schemaType,
      name: title,
      description: metaDescription,
      url: canonical,
      ...(kind === 'event' ? {
        startDate: text(value['startTime']),
        ...(text(value['endTime']) ? { endDate: text(value['endTime']) } : {}),
        eventStatus: `https://schema.org/${eventCancelled ? 'EventCancelled' : 'EventScheduled'}`,
        eventAttendanceMode: 'https://schema.org/OfflineEventAttendanceMode',
        ...(venueName || city ? { location: { '@type': 'Place', name: venueName ?? city, ...address } } : {}),
      } : kind === 'venue' ? address : {}),
      ...(absolutePreviewImage ? { image: absolutePreviewImage } : {}),
      ...(reviewAverage && reviewCount > 0 ? { aggregateRating: { '@type': 'AggregateRating', ratingValue: reviewAverage, reviewCount } } : {}),
    } : undefined,
  });

  const share = async () => {
    if (navigator.share) await navigator.share({ title, text: description, url: canonical });
    else await navigator.clipboard.writeText(canonical);
  };
  const whatsapp = `https://wa.me/?text=${encodeURIComponent(`${title} · ${canonical}`)}`;

  // On phones the buy button stays reachable: once the block under the title
  // scrolls away, a bar pinned to the bottom repeats it. Never both at once.
  const [buyBlock, setBuyBlock] = useState<HTMLElement | null>(null);
  const [buyBlockOffscreen, setBuyBlockOffscreen] = useState(false);
  useEffect(() => {
    if (!buyBlock || typeof IntersectionObserver === 'undefined') {
      setBuyBlockOffscreen(false);
      return;
    }
    const observer = new IntersectionObserver(([entry]) => setBuyBlockOffscreen(entry ? !entry.isIntersecting : false));
    observer.observe(buyBlock);
    return () => observer.disconnect();
  }, [buyBlock]);

  // As tall as the first screen, so the footer is not drawn under a spinner and then pushed away.
  if (detail.isLoading) return <Stack minHeight="100vh" alignItems="center" justifyContent="center"><CircularProgress aria-label="Cargando perfil del directorio" /></Stack>;
  if (detail.isError) {
    const status = detail.error instanceof ApiError ? detail.error.status : undefined;
    if (authenticationFallback && (status === 401 || status === 403 || status === 404)) {
      return <Navigate to={authenticationFallback} replace />;
    }
    // A wrong or withdrawn event link is the commonest dead end (shared links
    // outlive events): say so plainly and point at the events that are on.
    if (kind === 'event' && missing) {
      return <Container maxWidth="sm" sx={{ py: 8 }}>
        <Stack spacing={2} alignItems="flex-start">
          <Typography component="h1" variant="h4" fontWeight={800}>{english ? 'We couldn’t find this event' : 'No encontramos este evento'}</Typography>
          <Typography color="text.secondary">
            {english
              ? 'The link may be wrong, or the event is no longer published.'
              : 'Puede que el enlace esté mal escrito o que el evento ya no esté publicado.'}
          </Typography>
          <Button component={RouterLink} to="/social/eventos" variant="contained">{english ? 'See events' : 'Ver eventos'}</Button>
        </Stack>
      </Container>;
    }
    return <Container maxWidth="md" sx={{ py: 8 }}>
      <Alert severity="error">Este contenido no está publicado, vigente o disponible.</Alert>
      {authenticationFallback && <Stack direction="row" spacing={2} sx={{ mt: 2 }}>
        <Button onClick={() => { void detail.refetch(); }} disabled={detail.isFetching}>Reintentar</Button>
        <Button component={RouterLink} to={authenticationFallback}>Iniciar sesión</Button>
      </Stack>}
    </Container>;
  }

  // Moment media uses the existing authenticated event endpoint. Preserve old
  // public discussion URLs while sending them through the normal login route.
  const requestedMoment = new URLSearchParams(location.search).get('moment');
  if (kind === 'event' && requestedMoment && /^[1-9][0-9]{0,17}$/.test(requestedMoment)) {
    return <Navigate replace to={`/social/eventos/${encodeURIComponent(identifier)}?moment=${requestedMoment}`} />;
  }

  // A shareable invitation link (`/eventos/:id?signup=1`) sends a visitor
  // without a session straight to account creation and back to this event.
  // Signed-in visitors just see the event.
  if (kind === 'event' && !session && new URLSearchParams(location.search).get('signup') === '1') {
    return <Navigate replace to={buildEventSignupPath(identifier)} />;
  }

  const composeSearch = new URLSearchParams(location.search);
  composeSearch.set('compose', '1');
  const composePath = `/social/eventos/${encodeURIComponent(identifier)}?${composeSearch.toString()}#momentos`;

  const locationValue = record(value['location']) ?? rows(value['locations'])[0];
  const addressLine = kind === 'event' ? /^Dirección del evento:[ \t]*(\S[^\r\n]*)/iu.exec(description) : null;
  const publicLocation = addressLine?.[1]?.trim() ?? [text(locationValue?.['city']), text(locationValue?.['countryCode'])].filter(Boolean).join(', ');
  const detailDescription = addressLine ? description.slice(addressLine[0].length).trim() : description;
  const professions = rows(value['professions']);
  const instruments = rows(value['instruments']);
  const genres = rows(value['genres']);
  const author = record(value['author']);
  const category = record(value['category']);
  const venue = record(value['venue']);
  const targetId = text(value['id']) ?? identifier;
  const classifiedSlug = kind === 'classified' ? text(value['slug']) ?? identifier : undefined;
  const authenticatedAction = kind === 'classified'
    ? `/mis-clasificados?apply=${encodeURIComponent(targetId)}&slug=${encodeURIComponent(classifiedSlug ?? identifier)}`
    : `/mis-clasificados?contact=${encodeURIComponent(targetId)}&contextKind=profile`;
  // ADR 0134: marketplace signals of a classified (intent, price mode, slots, anonymous offer stats).
  const intent = kind === 'classified' ? text(value['intent']) : undefined;
  const priceMode = kind === 'classified' ? text(value['priceMode']) : undefined;
  const slotsRemaining = kind === 'classified' ? number(value['slotsRemaining']) : undefined;
  const slots = kind === 'classified' ? number(value['slots']) : undefined;
  const offerStats = kind === 'classified' ? record(value['offerStats']) : undefined;
  const offerDeadline = kind === 'classified' ? text(value['offerDeadlineAt']) : undefined;
  const offersClosed = kind === 'classified' && (slotsRemaining === 0 || (offerDeadline ? new Date(offerDeadline) < new Date() : false));
  // ADR 0134: conditions attached by the publisher (duration, capacity, equipment…).
  const listingTerms = kind === 'classified'
    ? describeTerms(record(value['terms']), (key, options) => {
        switch (key) {
          case 'marketplace.offer.termsDuration': return english ? `Duration: ${String(options?.['minutes'])} min` : `Duración: ${String(options?.['minutes'])} min`;
          case 'marketplace.offer.termsEquipment': return english ? `Equipment: ${String(options?.['equipment'])}` : `Equipo: ${String(options?.['equipment'])}`;
          case 'marketplace.offer.termsCapacity': return english ? `Capacity: ${String(options?.['capacity'])}` : `Aforo o tamaño: ${String(options?.['capacity'])}`;
          default: return key;
        }
      })
    : [];
  const invitationAction = `/mis-clasificados?invite=${encodeURIComponent(targetId)}`;
  const ticketsPath = `/eventos/${encodeURIComponent(identifier)}/entradas`;
  const ticketPrice = checkoutOpen ? lowestTicketPrice(storefront.data?.tiers, displayLocale) : undefined;
  const ticketPriceLabel = ticketPrice ? (english ? `From ${ticketPrice}` : `Desde ${ticketPrice}`) : undefined;
  const stickyBuyBar = kind === 'event' && checkoutOpen && !eventCancelled && buyBlockOffscreen;
  const shouldResumeContact = kind === 'profile'
    && Boolean(session)
    && shouldResumeDirectoryContact(location.search, targetId);
  const unauthenticatedAction = kind === 'profile'
    ? buildDirectoryContactLoginPath(location.pathname, targetId)
    : buildLoginRedirectPath(location.pathname);

  return (
    <Box sx={{ py: { xs: 1, md: 7 }, ...(stickyBuyBar ? { pb: { xs: 14, md: 7 } } : {}) }}>
      {/* The public shell already pads the page: a second gutter on phones only narrows the text. */}
      <Container maxWidth="lg" sx={{ px: { xs: 0, sm: 3 } }}>
        <Stack spacing={{ xs: 2, md: 3 }}>
          {/* Events are mostly opened from a shared link, so "back" leads to more events, not to a search the visitor never made. */}
          <Button component={RouterLink} to={kind === 'event' ? '/social/eventos' : '/buscar'} startIcon={<ArrowBackIcon />} sx={{ alignSelf: 'flex-start' }}>
            {kind === 'event' ? (english ? 'More events' : 'Más eventos') : 'Volver a buscar'}
          </Button>
          <Paper variant="outlined" sx={{ p: { xs: 2, sm: 3, md: 5 }, borderRadius: 4 }}>
            <Stack spacing={{ xs: 2, md: 3 }}>
              <Stack direction={{ xs: 'column', md: 'row' }} justifyContent="space-between" gap={{ xs: 2, md: 3 }}>
                <Stack direction={{ xs: 'column', sm: 'row' }} gap={{ xs: 2, md: 3 }} sx={{ minWidth: 0 }}>
                  {/* Always mounted: without media it shows the kind's placeholder. */}
                  <ExpandablePreviewImage
                    kind={kind === 'profile' || kind === 'classified' || kind === 'event' ? kind : 'venue'}
                    imageUrl={absolutePreviewImage}
                    alt={kind === 'event' ? `Afiche de ${title}` : `Foto de ${title}`}
                    fallbackAlt={`Imagen de referencia de ${title}`}
                    expandLabel={english ? 'View the full image' : kind === 'event' ? 'Ver el afiche completo' : 'Ver la imagen completa'}
                    closeLabel={english ? 'Close' : 'Cerrar'}
                    width={440}
                    height={440}
                    sizes="(min-width: 600px) 220px, 100vw"
                    eager
                    sx={{
                      width: { xs: '100%', sm: 220 },
                      // A shorter poster on phones keeps an event's buy button in the first screen.
                      height: { xs: kind === 'event' ? 180 : 300, sm: 220 },
                      aspectRatio: 'auto',
                      ...(kind === 'event' && { objectFit: 'contain' }),
                      borderRadius: 3,
                    }}
                  />
                  <Box>
                    <Stack direction="row" gap={1} flexWrap="wrap" mb={1}>
                      <Chip color="primary" label={kind === 'profile' ? 'Perfil profesional' : kind === 'classified' ? (intent === 'offering' ? 'Ofrece' : intent === 'seeking' ? 'Busca' : 'Anuncio musical') : kind === 'event' ? 'Evento' : 'Venue'} />
                      {category && <Chip label={text(category['name']) ?? 'Oportunidad'} />}
                      {priceMode && <Chip variant="outlined" label={priceMode === 'fixed' ? 'Precio fijo' : priceMode === 'suggested' ? 'Precio sugerido, negociable' : 'Precio abierto a ofertas'} />}
                      {typeof slotsRemaining === 'number' && typeof slots === 'number' && <Chip variant="outlined" color={slotsRemaining === 0 ? 'default' : 'success'} label={slotsRemaining === 0 ? 'Cupos cubiertos' : `${slotsRemaining} de ${slots} cupo${slots === 1 ? '' : 's'} disponible${slotsRemaining === 1 ? '' : 's'}`} />}
                      {offerStats && number(offerStats['count']) ? <Chip variant="outlined" label={`${number(offerStats['count'])} oferta${number(offerStats['count']) === 1 ? '' : 's'} recibida${number(offerStats['count']) === 1 ? '' : 's'}`} /> : null}
                      {eventCancelled && <Chip color="error" label={english ? 'Cancelled' : 'Cancelado'} />}
                      {identityVerification && <Chip color="success" variant="outlined" icon={<VerifiedIcon />} label={english ? 'Verified by TDF' : 'Verificado por TDF'} />}
                    </Stack>
                    <Typography component="h1" variant="h2" fontWeight={900} sx={{ fontSize: { xs: '1.75rem', sm: '2.2rem', md: '3.7rem' }, lineHeight: { xs: 1.15, md: 1.3 } }}>{title}</Typography>
                    {identityVerifiedNote && <Typography variant="body2" color="text.secondary" mt={0.5}>{identityVerifiedNote}</Typography>}
                    {canManageEvent && (
                      <Button component={RouterLink} to={`/social/eventos/${identifier}`} variant="outlined" sx={{ mt: 1 }}>
                        {english ? 'Manage event' : 'Gestionar evento'}
                      </Button>
                    )}
                    {eventDate && <Typography variant="h6" component="p" color="text.secondary" mt={1}>{eventDate}</Typography>}
                    {author && <Typography variant="h6" color="text.secondary" mt={1}>Publicado por {text(author['name'])}</Typography>}
                    {sourceProfile && text(sourceProfile['canonicalUrl']) && (
                      <Button
                        component={RouterLink}
                        to={text(sourceProfile['canonicalUrl']) ?? '/buscar'}
                        variant="contained"
                        sx={{ mt: 2 }}
                      >
                        Ver perfil
                      </Button>
                    )}
                    {storefrontUrl && (
                      <Button component={RouterLink} to={storefrontUrl} variant="contained" sx={{ mt: 2, ml: sourceProfile ? 1 : 0 }}>
                        Ver tienda
                      </Button>
                    )}
                    {venue && <Typography variant="h6" component="p" color="text.secondary" mt={{ xs: 0.5, md: 1 }}>{text(venue['name'])}</Typography>}
                  </Box>
                </Stack>
                {kind !== 'event' && <Stack direction="row" gap={1} flexWrap="wrap" alignSelf={{ md: 'flex-start' }}>
                  <Button onClick={() => { void share(); }} startIcon={<ShareIcon />}>Compartir</Button>
                  <Button component="a" href={whatsapp} target="_blank" rel="noreferrer" startIcon={<WhatsAppIcon />}>WhatsApp</Button>
                </Stack>}
              </Stack>

              {kind === 'event' && (checkoutOpen ? (
                <Paper ref={setBuyBlock} sx={{ p: { xs: 2, md: 3 }, bgcolor: 'action.hover', borderRadius: 3 }} elevation={0}>
                  <Stack direction="row" alignItems="center" justifyContent="space-between" gap={2} flexWrap="wrap">
                    <Box>
                      <Typography variant="h5" component="h2" fontWeight={800}>{english ? 'Tickets' : 'Entradas'}</Typography>
                      {ticketPriceLabel && <Typography color="text.secondary">{ticketPriceLabel}</Typography>}
                    </Box>
                    <Button component={RouterLink} to={ticketsPath} variant="contained" size="large" sx={{ minHeight: 48, px: 4 }}>
                      Ver entradas
                    </Button>
                  </Stack>
                </Paper>
              ) : externalTickets ? (
                <Paper sx={{ p: { xs: 2, md: 3 }, bgcolor: 'action.hover', borderRadius: 3 }} elevation={0}>
                  <Typography variant="h5" component="h2" fontWeight={800}>Entradas</Typography>
                  <Typography color="text.secondary" mt={1}>
                    {`Las entradas de este evento se venden en ${externalTickets.vendor ?? 'la página del organizador'}.`}
                  </Typography>
                  <Button
                    href={externalTickets.url}
                    target="_blank"
                    rel="noopener noreferrer"
                    variant="contained"
                    endIcon={<OpenInNewIcon />}
                    sx={{ mt: 2 }}
                  >
                    {`Comprar entradas en ${externalTickets.vendor ?? 'la venta oficial'}`}
                  </Button>
                </Paper>
              ) : storefront.data ? (
                <Paper sx={{ p: { xs: 2, md: 3 }, bgcolor: 'action.hover', borderRadius: 3 }} elevation={0}>
                  <Typography variant="h5" component="h2" fontWeight={800}>Entradas</Typography>
                  <Typography color="text.secondary" mt={1}>{localizeTicketUnavailableReason(storefront.data.unavailableReason, english)}</Typography>
                </Paper>
              ) : storefront.isLoading ? (
                // Holds the place of the ticket block, so the description below does not jump when it arrives.
                <Skeleton variant="rounded" aria-hidden sx={{ height: { xs: 88, md: 104 }, borderRadius: 3 }} />
              ) : null)}

              {kind === 'event' && !eventCancelled && (
                <EventIncentiveSection key={`incentive:${identifier}:${accountScope}`} eventId={identifier} eventTitle={title} timeZone={text(value['timezone'])}
                  accountId={session?.partyId ?? null} canManage={Boolean(canManageEvent)} momentPath={composePath} />
              )}

              {kind === 'event' && !eventCancelled && (
                <EventTournamentSection key={identifier} english={english} eventId={identifier} timeZone={text(value['timezone'])} canManage={Boolean(canManageEvent)} />
              )}

              {kind === 'event' && publicLocation && (
                <Typography color="text.secondary">{publicLocation}</Typography>
              )}
              {locationValue && kind !== 'event' && (
                <Alert severity="info">
                  {text(locationValue['city']) ?? 'Ubicación amplia'}{text(locationValue['countryCode']) ? `, ${text(locationValue['countryCode'])}` : ''}. La ubicación pública es aproximada; no incluye direcciones residenciales.
                </Alert>
              )}
              <Divider />
              <MarkdownText siteNameLinks={kind === 'event'} sx={{ fontSize: '1.08rem', lineHeight: 1.75 }}>{detailDescription}</MarkdownText>
              {kind === 'venue' && (
                <VenueEventAgenda venueId={identifier} locale={displayLocale} heading={english ? 'Upcoming events' : 'Próximos eventos'} />
              )}
              {kind === 'event' && mentionsJamCircuit(detailDescription) && (
                <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap">
                  <Button component={RouterLink} variant="outlined"
                    to={session ? jamRegistrationPath : buildLoginRedirectPath(jamRegistrationPath)}>
                    {english ? 'Register a jam' : 'Registrar una jam'}
                  </Button>
                  <Button component={RouterLink} to={jamCircuitPath}>
                    {english ? 'See all jams' : 'Ver todas las jams'}
                  </Button>
                </Stack>
              )}

              {kind === 'event' && (
                <Stack spacing={2}>
                  <Paper variant="outlined" sx={{ p: { xs: 2, sm: 3 }, borderRadius: 3 }}>
                    <EventRsvpControls
                      eventId={identifier}
                      title={title}
                      start={text(value['startTime'])}
                      timezone={text(value['timezone'])}
                      venue={text(venue?.['name']) ?? text(record(value['location'])?.['city'])}
                      locale={displayLocale}
                      eligible={value['rsvpEligible'] === true}
                      cancelled={eventCancelled}
                      publicShareEligible={value['publicShareEligible'] === true}
                      initialSummary={{
                        rsvpAcceptedCount: number(record(value['rsvpSummary'])?.['acceptedCount']) ?? 0,
                        rsvpMaybeCount: number(record(value['rsvpSummary'])?.['maybeCount']) ?? 0,
                      }}
                      origin="public_event_detail"
                    />
                  </Paper>
                  <Typography color="text.secondary">
                    {english ? 'Were you there? ' : '¿Estuviste ahí? '}
                    <Link component={RouterLink} to={composePath}>Compartir mis momentos</Link>
                  </Typography>
                </Stack>
              )}

              {kind === 'profile' && profileKind === 'person' && session && (
                <Box component="section" aria-labelledby="directory-profile-rsvp-activity">
                  <Typography id="directory-profile-rsvp-activity" variant="h5" fontWeight={800} mb={1.5}>
                    {english ? 'Activity' : 'Actividad'}
                  </Typography>
                  <EventRsvpFeed directorySlug={identifier} isSelf={false} viewerId={session?.partyId} locale={displayLocale} />
                </Box>
              )}

              {(professions.length > 0 || instruments.length > 0 || genres.length > 0) && (
                <Stack spacing={2}>
                  {professions.length > 0 && <TagSection title="Profesiones" values={professions.map((item) => text(item['name']) ?? text(item['code']) ?? '').filter(Boolean)} />}
                  {instruments.length > 0 && <TagSection title="Instrumentos" values={instruments.map((item) => text(item['name']) ?? text(item['code']) ?? '').filter(Boolean)} />}
                  {genres.length > 0 && <TagSection title="Géneros" values={genres.map((item) => text(item['name']) ?? text(item['code']) ?? '').filter(Boolean)} />}
                </Stack>
              )}

              {kind === 'profile' && profileKind === 'studio' && Array.isArray(value['feed']) && targetId && <StudioFeed key={targetId} profile={targetId} slug={identifier} name={title} signedIn={Boolean(session)}
                posts={rows(value['feed']).flatMap(p => typeof p['id'] === 'string' && typeof p['caption'] === 'string' && Array.isArray(p['images']) && p['images'].every((id): id is string => typeof id === 'string') ? [{ id: p['id'], caption: p['caption'], images: p['images'] }] : [])}
                refresh={() => detail.refetch()} />}
              {kind !== 'venue' && targetId && <InteractionPanel kind={kind === 'profile' ? 'directory_profile' : kind} entityKey={targetId} />}
              {kind === 'profile' && <ProfileReviews slug={identifier} profileId={targetId} authenticated={Boolean(session)} />}

              {shouldResumeContact ? (
                <Alert severity="info">
                  <Stack spacing={1.5}>
                    <Box>
                      <Typography variant="h5" fontWeight={800}>
                        {english ? `Continue your contact with ${title}` : `Continúa tu contacto con ${title}`}
                      </Typography>
                      <Typography color="text.secondary" mt={0.5}>
                        {english
                          ? 'Review the sender profile and write your message before sending it. Nothing will be sent automatically.'
                          : 'Revisa el perfil remitente y escribe tu mensaje antes de enviarlo. Nada se enviará automáticamente.'}
                      </Typography>
                    </Box>
                    <Stack direction="row" gap={1} flexWrap="wrap">
                      <Button component={RouterLink} to={authenticatedAction} variant="contained">
                        {english ? 'Review and write a message' : 'Revisar y escribir mensaje'}
                      </Button>
                      <Button component={RouterLink} to={location.pathname} variant="text">
                        {english ? 'Not now' : 'Ahora no'}
                      </Button>
                    </Stack>
                  </Stack>
                </Alert>
              ) : kind === 'event' ? null : (
                <Paper sx={{ p: 3, bgcolor: 'action.hover', borderRadius: 3 }} elevation={0}>
                  <Typography variant="h5" fontWeight={800}>{kind === 'classified' ? (intent === 'offering' ? '¿Te interesa lo que ofrece?' : '¿Puedes cubrir lo que busca? Envía tu oferta') : '¿Quieres contactar este perfil?'}</Typography>
                  <Typography color="text.secondary" mt={1}>{kind === 'classified' && !offersClosed ? 'Propón tu precio y condiciones; el autor compara las ofertas y elige. TDF mantiene tu correo y teléfono ocultos hasta que decidas compartirlos.' : 'TDF mantiene tu correo y teléfono ocultos hasta que decidas compartirlos.'}</Typography>
                  {listingTerms.length > 0 && (
                    <Alert severity="info" icon={false} sx={{ mt: 2 }} data-testid="listing-terms">
                      <Typography variant="subtitle2" fontWeight={700}>{english ? 'Listing conditions' : 'Condiciones del anuncio'}</Typography>
                      {listingTerms.map((line) => <Typography key={line} variant="body2">{line}</Typography>)}
                    </Alert>
                  )}
                  {offersClosed && <Alert severity="info" sx={{ mt: 2 }}>Este anuncio ya no recibe ofertas{slotsRemaining === 0 ? ': cubrió sus cupos.' : ': cerró su fecha límite.'}</Alert>}
                  <Stack direction="row" gap={1} flexWrap="wrap" mt={2}>
                    <Button
                      component={RouterLink}
                      to={session ? authenticatedAction : unauthenticatedAction}
                      variant="contained"
                      startIcon={<LoginIcon />}
                    >
                      {kind === 'classified' ? (session ? 'Enviar oferta desde uno de mis perfiles' : 'Ingresar para ofertar') : (session ? 'Contactar desde uno de mis perfiles' : 'Ingresar para contactar')}
                    </Button>
                    {kind === 'profile' && session && <Button component={RouterLink} to={invitationAction} variant="outlined" startIcon={<PersonAddAltIcon />}>Invitar a una oportunidad</Button>}
                  </Stack>
                </Paper>
              )}
            </Stack>
          </Paper>
        </Stack>
      </Container>
      {stickyBuyBar && (
        <Box
          role="region"
          aria-label={english ? 'Buy tickets' : 'Comprar entradas'}
          data-testid="event-sticky-buy"
          sx={{
            display: { xs: 'flex', md: 'none' },
            position: 'fixed',
            left: 0,
            right: 0,
            bottom: BOTTOM_DOCK_OFFSET,
            zIndex: (theme) => theme.zIndex.appBar,
            alignItems: 'center',
            gap: 2,
            px: 2,
            pt: 1.5,
            pb: 'calc(12px + env(safe-area-inset-bottom, 0px))',
            bgcolor: 'background.paper',
            borderTop: '1px solid',
            borderColor: 'divider',
            boxShadow: '0 -8px 28px rgba(0,0,0,0.22)',
          }}
        >
          <Box sx={{ minWidth: 0, flex: 1 }}>
            <Typography variant="subtitle2" noWrap fontWeight={800}>{title}</Typography>
            {ticketPriceLabel && <Typography variant="body2" color="text.secondary" noWrap>{ticketPriceLabel}</Typography>}
          </Box>
          <Button component={RouterLink} to={ticketsPath} variant="contained" sx={{ minHeight: 48, px: 3, flexShrink: 0 }}>
            Ver entradas
          </Button>
        </Box>
      )}
    </Box>
  );
}

function TagSection({ title, values }: { title: string; values: string[] }) {
  return <Box><Typography variant="subtitle2" gutterBottom>{title}</Typography><Stack direction="row" gap={1} flexWrap="wrap">{values.map((value) => <Chip key={value} label={value} />)}</Stack></Box>;
}

function ProfileReviews({ slug, profileId, authenticated }: { slug: string; profileId: string; authenticated: boolean }) {
  const queryClient = useQueryClient();
  const [interactionId, setInteractionId] = useState('');
  const [rating, setRating] = useState<number | null>(5);
  const [body, setBody] = useState('');
  const reviews = useInfiniteQuery({
    queryKey: ['directory-profile-reviews', slug],
    queryFn: ({ pageParam }) => Directory.profileReviews(slug, pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: (page) => page.nextCursor ?? undefined,
  });
  const eligibility = useQuery({
    queryKey: ['directory-review-eligibility'],
    queryFn: () => Directory.reviewEligibility(),
    enabled: authenticated,
  });
  const eligible = (eligibility.data ?? []).filter((item) => item.subjectProfile.id === profileId);
  const selected = eligible.find((item) => item.interactionId === interactionId);
  const create = useMutation({
    mutationFn: () => {
      if (!selected || !rating) throw new Error('Selecciona una interacción y una calificación.');
      return Directory.createReview({
        interactionId: selected.interactionId,
        authorProfileId: selected.authorProfile.id,
        subjectProfileId: selected.subjectProfile.id,
        rating,
        body: body.trim() || null,
      });
    },
    onSuccess: async () => {
      setInteractionId('');
      setRating(5);
      setBody('');
      await Promise.all([
        queryClient.invalidateQueries({ queryKey: ['directory-profile-reviews', slug] }),
        queryClient.invalidateQueries({ queryKey: ['directory-review-eligibility'] }),
        queryClient.invalidateQueries({ queryKey: ['directory', 'profile', slug] }),
      ]);
    },
  });
  const items = reviews.data?.pages.flatMap((page) => page.items) ?? [];
  const summary = reviews.data?.pages[0]?.summary;
  const validBody = body.trim().length === 0 || (body.trim().length >= 10 && body.length <= 2000);

  return <Paper component="section" aria-labelledby="directory-reviews-title" variant="outlined" sx={{ p: { xs: 2.5, md: 3 }, borderRadius: 3 }}>
    <Stack spacing={2.5}>
      <Box>
        <Typography id="directory-reviews-title" variant="h4" fontWeight={850}>Reseñas verificadas</Typography>
        <Typography color="text.secondary">
          {summary?.count ? `${summary.average?.toFixed(1) ?? '—'} de 5 · ${summary.count} reseña${summary.count === 1 ? '' : 's'}` : 'Todavía no hay reseñas públicas.'}
        </Typography>
      </Box>
      {reviews.isLoading && <CircularProgress size={24} aria-label="Cargando reseñas" />}
      {reviews.isError && <Alert severity="error">No pudimos cargar las reseñas.</Alert>}
      {items.map((review) => <ReviewCard key={review.id} review={review} authenticated={authenticated} />)}
      {reviews.hasNextPage && <Button onClick={() => { void reviews.fetchNextPage(); }} disabled={reviews.isFetchingNextPage}>{reviews.isFetchingNextPage ? 'Cargando…' : 'Ver más reseñas'}</Button>}
      <Divider />
      {!authenticated ? (
        <Alert severity="info">Inicia sesión para reseñar después de una reserva, orden o colaboración completada y verificada.</Alert>
      ) : eligibility.isLoading ? <CircularProgress size={24} aria-label="Comprobando interacciones elegibles" /> : eligibility.isError ? (
        <Alert severity="error">No pudimos comprobar tus interacciones elegibles.</Alert>
      ) : eligible.length === 0 ? (
        <Alert severity="info">No tienes una interacción completada y verificada pendiente de reseña con este perfil.</Alert>
      ) : (
        <Stack component="form" spacing={2} onSubmit={(event) => { event.preventDefault(); create.mutate(); }}>
          <Typography variant="h5" fontWeight={800}>Escribir una reseña</Typography>
          <FormControl required>
            <InputLabel>Interacción verificada</InputLabel>
            <Select label="Interacción verificada" value={interactionId} onChange={(event) => setInteractionId(event.target.value)}>
              <MenuItem value="" disabled>Selecciona el perfil con el que actuaste</MenuItem>
              {eligible.map((item) => <MenuItem key={item.interactionId} value={item.interactionId}>{reviewEligibilityLabel(item)}</MenuItem>)}
            </Select>
          </FormControl>
          <Box><Typography component="legend">Calificación</Typography><Rating value={rating} onChange={(_event, value) => setRating(value)} /></Box>
          <TextField label="Comentario opcional" multiline minRows={3} value={body} onChange={(event) => setBody(event.target.value)} inputProps={{ minLength: 10, maxLength: 2000 }} helperText="Si escribes un comentario, usa entre 10 y 2.000 caracteres." error={!validBody} />
          {create.error && <Alert severity="error">{friendlyErrorMessage(create.error)}</Alert>}
          {create.isSuccess && <Alert severity="success">Reseña publicada y vinculada a la interacción verificada.</Alert>}
          <Button type="submit" variant="contained" disabled={!selected || !rating || !validBody || create.isPending}>{create.isPending ? 'Publicando…' : 'Publicar reseña'}</Button>
        </Stack>
      )}
    </Stack>
  </Paper>;
}

function ReviewCard({ review, authenticated }: { review: DirectoryReviewPage['items'][number]; authenticated: boolean }) {
  const report = useMutation({ mutationFn: () => Directory.report({ targetKind: 'review', targetId: review.id, reasonCode: 'community-report' }) });
  return <Paper variant="outlined" sx={{ p: 2, borderRadius: 2 }}>
    <Stack spacing={1}>
      <Stack direction={{ xs: 'column', sm: 'row' }} justifyContent="space-between" gap={1}>
        <Box><Typography component={RouterLink} to={`/directorio/${review.authorProfile.slug}`} color="text.primary" fontWeight={800} sx={{ textDecoration: 'none' }}>{review.authorProfile.name}</Typography><Typography variant="body2" color="text.secondary">Interacción completada verificada</Typography></Box>
        <Rating value={review.rating} readOnly size="small" aria-label={`${review.rating} de 5 estrellas`} />
      </Stack>
      {review.body && <MarkdownText>{review.body}</MarkdownText>}
      <Typography variant="caption" color="text.secondary">{new Date(review.createdAt).toLocaleDateString()}</Typography>
      {authenticated && <Button size="small" color="inherit" sx={{ alignSelf: 'flex-start' }} disabled={report.isPending || report.isSuccess} onClick={() => report.mutate()}>{report.isSuccess ? 'Reportada' : 'Reportar reseña'}</Button>}
    </Stack>
  </Paper>;
}

function reviewEligibilityLabel(item: DirectoryReviewEligibility): string {
  return `${item.authorProfile.name} · ${item.interactionKind.replace(/_/g, ' ')}`;
}
