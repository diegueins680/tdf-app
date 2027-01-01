import { Link as RouterLink, useLocation, useParams } from 'react-router-dom';
import { useQuery } from '@tanstack/react-query';
import { Alert, Button, Card, CardContent, Container, Stack, Typography } from '@mui/material';
import { EventTickets } from '../api/eventTickets';
import TicketCodeQR from '../components/TicketCodeQR';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { useMetaTags } from '../hooks/useMetaTags';
import { ticketCodeFromHash } from '../utils/ticketPassLink';

/**
 * Shows the admission QR of the ticket a link carries, for a guest who has no
 * account and no order page (a courtesy ticket, for example). The code is read
 * from the link's fragment and drawn in the browser; this page does not ask the
 * server about it, so it cannot say whether the ticket is still valid. The door
 * scan decides that.
 */
export default function TicketPassPage() {
  const { eventId: rawEventId } = useParams();
  const { hash } = useLocation();
  const { locale, timezone } = useLocalePreferences();
  const english = locale.toLowerCase().startsWith('en');
  const parsedId = Number(rawEventId);
  const eventId = Number.isSafeInteger(parsedId) && parsedId > 0 ? parsedId : null;
  const code = ticketCodeFromHash(hash);

  useMetaTags({
    title: english ? 'Your ticket' : 'Tu entrada',
    description: english ? 'Admission QR for a TDF Records event.' : 'QR de ingreso para un evento de TDF Records.',
    robots: 'noindex,nofollow',
  });

  // Event details are decoration: the QR is shown with or without them.
  const event = useQuery({
    queryKey: ['public-event-ticket-storefront', String(eventId)],
    queryFn: () => EventTickets.getStorefront(eventId!),
    enabled: eventId !== null && code !== null,
    retry: false,
  });
  const starts = event.data?.startsAt ? new Date(event.data.startsAt) : null;
  const when = starts && !Number.isNaN(starts.getTime())
    ? new Intl.DateTimeFormat(locale, {
      dateStyle: 'full', timeStyle: 'short', timeZone: event.data?.timezone ?? timezone,
    }).format(starts)
    : null;
  const venue = [event.data?.venueName, event.data?.venueAddress].filter(Boolean).join(' · ');

  return (
    <Container maxWidth="sm" sx={{ py: { xs: 3, md: 5 } }}>
      <Card variant="outlined">
        <CardContent>
          <Stack spacing={2} alignItems="center" textAlign="center">
            <Typography component="h1" variant="h5" fontWeight={800}>{english ? 'Your ticket' : 'Tu entrada'}</Typography>
            {code === null ? (
              <Alert severity="warning" sx={{ width: '100%', textAlign: 'left' }}>
                {english
                  ? 'This link does not carry a ticket. Ask whoever sent it to share it again.'
                  : 'Este enlace no trae una entrada. Pide a quien te lo envió que lo comparta de nuevo.'}
              </Alert>
            ) : (
              <>
                {event.data && (
                  <Stack spacing={0.5}>
                    <Typography component="h2" variant="h6">{event.data.title}</Typography>
                    {when && <Typography variant="body2">{when}</Typography>}
                    {venue && <Typography variant="body2" color="text.secondary">{venue}</Typography>}
                  </Stack>
                )}
                <TicketCodeQR code={code} english={english} />
                <Typography variant="body2">
                  {english
                    ? 'Show this QR at the door. It is valid for one admission and is checked when it is scanned.'
                    : 'Presenta este QR al ingresar. Vale para un solo acceso y se comprueba al escanearlo en la puerta.'}
                </Typography>
                <Typography variant="caption" color="text.secondary">
                  {english
                    ? 'Keep this link private: anyone who has it can use the ticket.'
                    : 'Mantén este enlace en privado: quien lo tenga puede usar la entrada.'}
                </Typography>
              </>
            )}
            {eventId !== null && (
              <Button component={RouterLink} to={`/eventos/${eventId}`} size="small">
                {english ? 'See the event' : 'Ver el evento'}
              </Button>
            )}
          </Stack>
        </CardContent>
      </Card>
    </Container>
  );
}
