import { useMemo } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Alert, Box, Button, CircularProgress, Stack, Typography } from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { SocialEventsAPI } from '../api/socialEvents';
import { useMetaTags } from '../hooks/useMetaTags';
import { useSession } from '../session/SessionContext';
import { jamCircuitName, jamRegistrationPath, mentionsJamCircuit } from '../utils/jamCircuit';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import { EventCard } from './UpcomingEventsPublicPage';

// The public upcoming listing returns at most 200 events and has no circuit
// filter, so the circuit's jams are picked here from the whole page.
const PUBLIC_UPCOMING_LIMIT = 200;

export default function JamCircuitPage() {
  useMetaTags({
    title: jamCircuitName,
    description: 'Próximas jams abiertas a músicos y público. ¿Tienes un espacio? Registra tu jam.',
    canonical: `${window.location.origin}/jams`,
  });
  const { session } = useSession();
  const startAfter = useMemo(() => new Date().toISOString(), []);
  const jamsQuery = useQuery({
    queryKey: ['public-upcoming-events', 'jam-circuit', startAfter],
    queryFn: ({ signal }) => SocialEventsAPI.listPublicUpcomingEvents({
      startAfter,
      limit: PUBLIC_UPCOMING_LIMIT,
      signal,
    }),
    select: (events) => events
      .filter((event) => mentionsJamCircuit(event.publicUpcomingEventDescription ?? ''))
      .sort((a, b) => Date.parse(a.publicUpcomingEventStart) - Date.parse(b.publicUpcomingEventStart)),
    staleTime: 60_000,
  });
  const jams = jamsQuery.data ?? [];

  return (
    <Box sx={{ maxWidth: 1100, mx: 'auto', px: { xs: 0, md: 4 }, py: { xs: 2, md: 7 } }}>
      <Stack spacing={2} alignItems="flex-start" sx={{ mb: 5 }}>
        <Typography variant="h2" component="h1" sx={{ fontSize: { xs: '2rem', md: '3rem' }, fontWeight: 800 }}>
          {jamCircuitName}
        </Typography>
        <Typography color="text.secondary" sx={{ maxWidth: 720 }}>
          ¿Tienes un bar, café, estudio o centro cultural? Registra la jam que ya organizas o crea la primera.
          Tú eliges el día, el formato y las condiciones. Al publicarla, aparece en esta página.
        </Typography>
        <Button
          component={RouterLink}
          variant="contained"
          size="large"
          to={session ? jamRegistrationPath : buildLoginRedirectPath(jamRegistrationPath)}
        >
          Registrar una jam
        </Button>
        {!session && (
          <Typography variant="body2" color="text.secondary">
            Necesitas una cuenta TDF. Si no la tienes, puedes crearla en el siguiente paso.
          </Typography>
        )}
      </Stack>

      <Typography variant="h5" component="h2" fontWeight={800} sx={{ mb: 2 }}>Próximas jams</Typography>
      {jamsQuery.isLoading && <Box sx={{ minHeight: '60vh' }}><CircularProgress aria-label="Cargando próximas jams" /></Box>}
      {jamsQuery.isError && (
        <Alert
          severity="error"
          action={<Button color="inherit" size="small" onClick={() => void jamsQuery.refetch()}>Reintentar</Button>}
        >
          No pudimos cargar las próximas jams.
        </Alert>
      )}
      {jamsQuery.isSuccess && jams.length === 0 && (
        <Alert severity="info">Todavía no hay jams programadas. La tuya puede ser la primera.</Alert>
      )}
      <Stack spacing={2}>
        {jams.map((event) => <EventCard key={event.publicUpcomingEventId} event={event} headingLevel="h3" />)}
      </Stack>
    </Box>
  );
}
