import { useQuery } from '@tanstack/react-query';
import { Box, Button, Card, CardActionArea, Stack, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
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
    queryFn: ({ signal }) => Directory.venueUpcomingEvents(venueId, signal),
    refetchInterval: 60_000,
  });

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
      {agenda.isSuccess && agenda.data.length === 0 && (
        <Typography>{english ? 'No public events are scheduled yet.' : 'Por ahora no hay eventos públicos programados.'}</Typography>
      )}
      {agenda.isSuccess && agenda.data.length > 0 && (
        <Box component="ul" sx={{ display: 'grid', gridTemplateColumns: { xs: '1fr', md: 'repeat(3, 1fr)' }, gap: 2, p: 0, m: 0, listStyle: 'none' }}>
          {agenda.data.map((event) => (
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
