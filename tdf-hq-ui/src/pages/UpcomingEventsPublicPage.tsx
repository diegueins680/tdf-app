import RecentEventMoments from '../components/events/RecentEventMoments';
import { QuitoStadiumAgendaLink } from './QuitoStadiumAgendaLink';
import MarkdownText from '../components/MarkdownText';
import { useEffect, useMemo, useRef, useState } from 'react';
import { useQuery } from '@tanstack/react-query';
import CalendarMonthIcon from '@mui/icons-material/CalendarMonth';
import SearchIcon from '@mui/icons-material/Search';
import {
  Alert,
  Box,
  Card,
  CardContent,
  CardMedia,
  CircularProgress,
  InputAdornment,
  Link,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { DateTime } from 'luxon';
import { API_BASE_URL } from '../api/client';
import { SocialEventsAPI, type PublicUpcomingEventDTO } from '../api/socialEvents';
import { useMetaTags } from '../hooks/useMetaTags';
import { citiesWithEvents, cityEventsPath } from '../utils/cityEvents';
import { useTicketFunnel } from '../analytics/useTicketFunnel';

const EVENT_IMAGE_FALLBACK = '/event-fallback.svg';

const resolveEventImageUrl = (value: string | null | undefined): string | undefined => {
  if (!value) return undefined;
  try { return new URL(value, API_BASE_URL || window.location.origin).toString(); } catch { return undefined; }
};

// The hour on the poster is the hour at the venue, wherever the visitor is.
const formatEventDate = (value?: string | null, timeZone?: string | null) => {
  if (!value) return 'Fecha por confirmar';
  const instant = DateTime.fromISO(value).setLocale('es');
  const local = timeZone ? instant.setZone(timeZone) : instant;
  const parsed = local.isValid ? local : instant;
  return parsed.isValid ? parsed.toFormat("cccc d 'de' LLLL, HH:mm") : 'Fecha por confirmar';
};

// Says only what the ticket tiers support: a starting price while something is
// on sale, or that it sold out. No tier data means no line, never "free".
const ticketLine = (event: PublicUpcomingEventDTO): string | null => {
  if (event.publicUpcomingEventTicketsSoldOut === true) return 'Agotado';
  const cents = event.publicUpcomingEventTicketFromPriceCents;
  const currency = event.publicUpcomingEventTicketCurrency?.trim().toUpperCase();
  if (typeof cents !== 'number' || !Number.isSafeInteger(cents) || cents <= 0 || !currency) return null;
  try {
    const price = new Intl.NumberFormat('es-EC', { style: 'currency', currency }).format(cents / 100);
    return `Entradas desde ${price}`;
  } catch {
    return null;
  }
};

const placeLine = (event: PublicUpcomingEventDTO): string => {
  const venue = event.publicUpcomingEventVenueName?.trim();
  const city = event.publicUpcomingEventCity?.trim();
  return [venue, city && city.toLocaleLowerCase('es') !== venue?.toLocaleLowerCase('es') ? city : null]
    .filter(Boolean)
    .join(' · ');
};

const eventPath = (event: PublicUpcomingEventDTO) => `/eventos/${encodeURIComponent(event.publicUpcomingEventId)}`;

export default function UpcomingEventsPublicPage() {
  useMetaTags({
    title: 'Próximos eventos',
    description: 'Agenda de conciertos, jams y eventos en Ecuador, con fechas, lugares y entradas. Sin necesidad de crear una cuenta.',
    canonical: `${window.location.origin}/social/eventos`,
  });
  const [city, setCity] = useState('');
  const [cityFilter, setCityFilter] = useState('');
  const startAfter = useMemo(() => new Date().toISOString(), []);

  useEffect(() => {
    const timeoutId = window.setTimeout(() => setCityFilter(city.trim()), 350);
    return () => window.clearTimeout(timeoutId);
  }, [city]);

  const eventsQuery = useQuery({
    queryKey: ['public-upcoming-events', startAfter, cityFilter],
    queryFn: ({ signal }) => SocialEventsAPI.listPublicUpcomingEvents({
      city: cityFilter || undefined,
      startAfter,
      limit: 50,
      signal,
    }),
    staleTime: 60_000,
  });

  const events = useMemo(() => {
    return (eventsQuery.data ?? [])
      .sort((a, b) => a.publicUpcomingEventStart.localeCompare(b.publicUpcomingEventStart));
  }, [eventsQuery.data]);
  const cities = useMemo(() => citiesWithEvents(events), [events]);

  return (
    <Box sx={{ maxWidth: 1100, mx: 'auto', px: { xs: 0, md: 4 }, py: { xs: 2, md: 7 } }}>
      <Stack spacing={1} sx={{ mb: 4 }}>
        <Stack direction="row" spacing={1} alignItems="center">
          <CalendarMonthIcon color="primary" />
          <Typography variant="overline" color="primary" fontWeight={800}>Agenda TDF</Typography>
        </Stack>
        <Typography variant="h2" component="h1" sx={{ fontSize: { xs: '2rem', md: '3rem' }, fontWeight: 800 }}>
          Próximos eventos
        </Typography>
        <Typography color="text.secondary" sx={{ maxWidth: 720 }}>
          Descubre eventos que vienen en tu ciudad. No necesitas iniciar sesión para consultar la agenda.
        </Typography>
      </Stack>

      <RecentEventMoments />

      <TextField
        fullWidth
        label="Filtrar por ciudad"
        value={city}
        onChange={(event) => setCity(event.target.value)}
        placeholder="Quito, Guayaquil…"
        inputProps={{ 'aria-label': 'Filtrar próximos eventos por ciudad' }}
        InputProps={{ startAdornment: <InputAdornment position="start"><SearchIcon /></InputAdornment> }}
        sx={{ mb: 4, maxWidth: 520 }}
      />

      <QuitoStadiumAgendaLink city={cityFilter} />
      {/* The list is long: hold a screen of space so the page does not jump when it arrives. */}
      {eventsQuery.isLoading && <Box sx={{ minHeight: '60vh' }}><CircularProgress aria-label="Cargando próximos eventos" /></Box>}
      {eventsQuery.isError && <Alert severity="error">No pudimos cargar los próximos eventos. Intenta de nuevo.</Alert>}
      {eventsQuery.isSuccess && events.length === 0 && <Alert severity="info">No hay eventos próximos publicados en la agenda TDF para esa ciudad.</Alert>}
      <Stack spacing={2}>
        {events.map((event) => <EventCard key={event.publicUpcomingEventId} event={event} />)}
      </Stack>
      {cities.length > 0 && (
        <Stack component="nav" aria-label="Eventos por ciudad" direction="row" spacing={1} useFlexGap flexWrap="wrap" sx={{ mt: 4 }}>
          {cities.map((place) => (
            <Link key={place.slug} component={RouterLink} to={cityEventsPath(place.slug)} sx={{ py: 1.5, pr: 1 }}>
              Conciertos y eventos en {place.name}
            </Link>
          ))}
        </Stack>
      )}
    </Box>
  );
}

export function EventCard({ event, headingLevel = 'h2' }: { event: PublicUpcomingEventDTO; headingLevel?: 'h2' | 'h3' }) {
  const cardRef = useRef<HTMLAnchorElement>(null);
  const trackFunnel = useTicketFunnel();
  useEffect(() => {
    const card = cardRef.current;
    if (!card || typeof IntersectionObserver === 'undefined') return;
    const observer = new IntersectionObserver((entries) => {
      if (!entries.some((entry) => entry.isIntersecting && entry.intersectionRatio >= 0.5)) return;
      trackFunnel('event_impression', { eventId: Number(event.publicUpcomingEventId) });
      observer.disconnect();
    }, { threshold: 0.5 });
    observer.observe(card);
    return () => observer.disconnect();
  }, [event.publicUpcomingEventId, trackFunnel]);
  const fallbackImageUrl = new URL(EVENT_IMAGE_FALLBACK, window.location.origin).toString();
  const imageUrl = resolveEventImageUrl(event.publicUpcomingEventImageUrl) ?? fallbackImageUrl;
  const place = placeLine(event);
  const tickets = ticketLine(event);

  return (
    <Card
      ref={cardRef}
      component={RouterLink}
      to={eventPath(event)}
      sx={{
        display: 'flex',
        flexDirection: { xs: 'column', sm: 'row' },
        overflow: 'hidden',
        textDecoration: 'none',
        color: 'inherit',
        '&:hover': { boxShadow: 5 },
      }}
    >
      <CardMedia
        component="img"
        image={imageUrl}
        alt={event.publicUpcomingEventImageUrl
          ? `Afiche de ${event.publicUpcomingEventTitle}`
          : `Imagen de referencia para ${event.publicUpcomingEventTitle}`}
        loading="lazy"
        onError={(loadEvent) => {
          if (loadEvent.currentTarget.src !== fallbackImageUrl) loadEvent.currentTarget.src = fallbackImageUrl;
        }}
        sx={{
          width: { xs: '100%', sm: 240 },
          height: { xs: 220, sm: 'auto' },
          minHeight: { sm: 220 },
          objectFit: 'cover',
          objectPosition: 'center',
          flexShrink: 0,
        }}
      />
      <CardContent sx={{ minWidth: 0, alignSelf: 'center' }}>
        <Typography variant="h6" component={headingLevel} fontWeight={750}>{event.publicUpcomingEventTitle}</Typography>
        <Typography color="primary" sx={{ mt: 0.75 }}>{formatEventDate(event.publicUpcomingEventStart, event.publicUpcomingEventTimezone)}</Typography>
        {place && <Typography color="text.secondary" sx={{ mt: 0.5 }}>{place}</Typography>}
        {tickets && <Typography fontWeight={700} sx={{ mt: 0.5 }}>{tickets}</Typography>}
        {event.publicUpcomingEventDescription && (
          <MarkdownText disableLinks inline
            color="text.secondary"
            sx={{ mt: 1, display: '-webkit-box', WebkitLineClamp: 4, WebkitBoxOrient: 'vertical', overflow: 'hidden' }}
          >
            {event.publicUpcomingEventDescription}
          </MarkdownText>
        )}
      </CardContent>
    </Card>
  );
}
