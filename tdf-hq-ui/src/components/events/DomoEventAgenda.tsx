import { useQuery } from '@tanstack/react-query';
import { Box, Button, Card, CardActionArea, Stack, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
import { Directory } from '../../api/directory';

// Canonical venue in the TDF public directory (/venues/7).
const DOMO_VENUE_ID = '7';

export default function DomoEventAgenda({ timeZone }: { timeZone: string }) {
  const agenda = useQuery({
    queryKey: ['directory', 'venue-upcoming-events', DOMO_VENUE_ID],
    queryFn: ({ signal }) => Directory.venueUpcomingEvents(DOMO_VENUE_ID, signal),
    refetchInterval: 60_000,
  });
  const dateFormat = new Intl.DateTimeFormat('es-EC', { dateStyle: 'full', timeStyle: 'short', hourCycle: 'h23', timeZone });

  return (
    <Box component="section" id="agenda" aria-labelledby="domo-agenda-title"
      sx={{ bgcolor: '#f7f4ed', color: '#1a1a1a', px: { xs: 2, md: 6 }, py: { xs: 4, md: 6 } }}>
      <Stack spacing={2} sx={{ maxWidth: 1200, mx: 'auto' }}>
        <Typography id="domo-agenda-title" component="h2" variant="h4" fontWeight={800}>
          Agenda del Domo
        </Typography>
        {agenda.isPending && <Typography role="status">Cargando eventos…</Typography>}
        {agenda.isError && (
          <Box role="status">
            No pudimos actualizar la agenda.{' '}
            <Button onClick={() => void agenda.refetch()}>Reintentar</Button>
          </Box>
        )}
        {agenda.isSuccess && agenda.data.length === 0 && (
          <Typography>Por ahora no hay eventos públicos programados.</Typography>
        )}
        {Boolean(agenda.data?.length) && (
          <Box component="ul" sx={{ display: 'grid', gridTemplateColumns: { xs: '1fr', md: 'repeat(3, 1fr)' }, gap: 2, p: 0, m: 0, listStyle: 'none' }}>
            {agenda.data?.map((event) => (
              <Card key={event.id} component="li" variant="outlined">
                <CardActionArea component={Link} to={`/eventos/${encodeURIComponent(event.id)}`} sx={{ height: '100%', p: 2.5 }}>
                  <Typography component="h3" variant="h6" fontWeight={700}>{event.title}</Typography>
                  <Typography component="time" dateTime={event.startTime} variant="body2" color="text.secondary">
                    {dateFormat.format(new Date(event.startTime))}
                  </Typography>
                </CardActionArea>
              </Card>
            ))}
          </Box>
        )}
      </Stack>
    </Box>
  );
}
