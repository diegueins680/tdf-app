import { useMemo } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Alert, Box, Button, CircularProgress, Stack, Typography } from '@mui/material';
import { Link as RouterLink, useParams } from 'react-router-dom';
import { SocialEventsAPI } from '../api/socialEvents';
import { useMetaTags } from '../hooks/useMetaTags';
import { citiesWithEvents, cityEventsPath } from '../utils/cityEvents';
import { EventCard } from './UpcomingEventsPublicPage';

// The public listing returns at most 200 upcoming events. Cities are matched
// here, by address, so /conciertos/samborondon finds "Samborondón".
const PUBLIC_UPCOMING_LIMIT = 200;

export default function CityEventsPage() {
  const slug = (useParams<{ city: string }>().city ?? '').toLowerCase();
  const startAfter = useMemo(() => new Date().toISOString(), []);
  const eventsQuery = useQuery({
    queryKey: ['public-upcoming-events', 'by-city', startAfter],
    queryFn: ({ signal }) => SocialEventsAPI.listPublicUpcomingEvents({ startAfter, limit: PUBLIC_UPCOMING_LIMIT, signal }),
    staleTime: 60_000,
  });
  const cities = useMemo(() => citiesWithEvents(eventsQuery.data ?? []), [eventsQuery.data]);
  const city = cities.find((candidate) => candidate.slug === slug);
  const events = useMemo(() => [...(city?.events ?? [])].sort((a, b) =>
    Date.parse(a.publicUpcomingEventStart) - Date.parse(b.publicUpcomingEventStart)), [city]);
  const otherCities = cities.filter((candidate) => candidate.slug !== slug);
  const title = city ? `Conciertos y eventos en ${city.name}` : 'Conciertos y eventos';
  const structuredData = useMemo(() => (city ? {
    '@context': 'https://schema.org',
    '@type': 'ItemList',
    name: `Conciertos y eventos en ${city.name}`,
    numberOfItems: events.length,
    itemListElement: events.map((event, index) => ({
      '@type': 'ListItem',
      position: index + 1,
      url: `${window.location.origin}/eventos/${event.publicUpcomingEventId}`,
    })),
  } : undefined), [city, events]);

  useMetaTags({
    pending: !eventsQuery.isSuccess,
    title,
    description: city ? `Agenda de conciertos y eventos en ${city.name}, con fechas, lugares y entradas.` : undefined,
    canonical: `${window.location.origin}${cityEventsPath(slug)}`,
    structuredData,
    ...(!city ? { robots: 'noindex,follow' } : {}),
  });

  return (
    <Box sx={{ maxWidth: 1100, mx: 'auto', px: { xs: 0, md: 4 }, py: { xs: 2, md: 7 } }}>
      <Stack spacing={1.5} sx={{ mb: 4 }}>
        <Typography variant="h2" component="h1" sx={{ fontSize: { xs: '2rem', md: '3rem' }, fontWeight: 800 }}>
          {title}
        </Typography>
        <Typography color="text.secondary" sx={{ maxWidth: 720 }}>
          Fechas, lugares y entradas de lo que viene. No necesitas iniciar sesión para consultar la agenda.
        </Typography>
      </Stack>

      {eventsQuery.isLoading && <Box sx={{ minHeight: '60vh' }}><CircularProgress aria-label="Cargando eventos" /></Box>}
      {eventsQuery.isError && (
        <Alert
          severity="error"
          action={<Button color="inherit" size="small" onClick={() => void eventsQuery.refetch()}>Reintentar</Button>}
        >
          No pudimos cargar los eventos.
        </Alert>
      )}
      {eventsQuery.isSuccess && !city && (
        <Alert severity="info">Todavía no hay eventos próximos en esta ciudad.</Alert>
      )}
      <Stack spacing={2}>
        {events.map((event) => <EventCard key={event.publicUpcomingEventId} event={event} />)}
      </Stack>

      <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap" sx={{ mt: 4 }}>
        <Button component={RouterLink} to="/social/eventos" variant="outlined">Ver toda la agenda</Button>
        {otherCities.map((other) => (
          <Button key={other.slug} component={RouterLink} to={cityEventsPath(other.slug)}>
            Eventos en {other.name}
          </Button>
        ))}
      </Stack>
    </Box>
  );
}
