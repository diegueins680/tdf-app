import { useQuery } from '@tanstack/react-query';
import { Box, Button, Card, CardActionArea, Stack, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
import { ApiError } from '../../api/client';
import { Directory } from '../../api/directory';
import { formatInEventTimeZone } from '../../utils/dateTime';

interface VenueEventAgendaProps {
  venueId: string;
  heading: string;
  locale?: string;
  timeZone?: string;
}

export default function VenueEventAgenda({ venueId, heading, locale = 'es-EC', timeZone }: VenueEventAgendaProps) {
  const english = locale.toLowerCase().startsWith('en');
  const agenda = useQuery({
    queryKey: ['directory', 'venue-upcoming-events', venueId],
    // A server without the agenda route, or a venue it does not publish, has
    // no agenda to show. That is an answer, not a failure to retry.
    queryFn: async ({ signal }) => {
      try {
        return await Directory.venueUpcomingEvents(venueId, signal);
      } catch (error) {
        if (error instanceof ApiError && error.status === 404) return null;
        throw error;
      }
    },
    refetchInterval: 60_000,
  });
  const events = agenda.data ?? null;
  // Nothing to list and nothing the visitor can do about it: leave the block out.
  if (agenda.isSuccess && events === null) return null;

  return (
    <Stack component="section" id="agenda" aria-labelledby="venue-agenda-title" spacing={2} sx={{ maxWidth: 1200, mx: 'auto' }}>
      <Typography id="venue-agenda-title" component="h2" variant="h4" fontWeight={800}>
        {heading}
      </Typography>
      {agenda.isPending && <Typography role="status">{english ? 'Loading events…' : 'Cargando eventos…'}</Typography>}
      {agenda.isError && (
        <Box role="status">
          {english ? 'We couldn’t update the event list.' : 'No pudimos actualizar la agenda.'}{' '}
          <Button onClick={() => void agenda.refetch()}>{english ? 'Retry' : 'Reintentar'}</Button>
        </Box>
      )}
      {events?.length === 0 && (
        <Typography>{english ? 'No public events are scheduled yet.' : 'Por ahora no hay eventos públicos programados.'}</Typography>
      )}
      {events && events.length > 0 && (
        <Box component="ul" sx={{ display: 'grid', gridTemplateColumns: { xs: '1fr', md: 'repeat(3, 1fr)' }, gap: 2, p: 0, m: 0, listStyle: 'none' }}>
          {events.map((event) => (
            <Card key={event.id} component="li" variant="outlined">
              <CardActionArea component={Link} to={`/eventos/${encodeURIComponent(event.id)}`} sx={{ height: '100%', p: 2.5 }}>
                <Typography component="h3" variant="h6" fontWeight={700}>{event.title}</Typography>
                <Typography component="time" dateTime={event.startTime} variant="body2" color="text.secondary">
                  {formatInEventTimeZone(new Date(event.startTime), locale, timeZone ?? event.timezone, {
                    weekday: 'long', day: 'numeric', month: 'long', year: 'numeric',
                    hour: '2-digit', minute: '2-digit', hourCycle: 'h23', timeZoneName: 'short',
                  })}
                </Typography>
              </CardActionArea>
            </Card>
          ))}
        </Box>
      )}
    </Stack>
  );
}
