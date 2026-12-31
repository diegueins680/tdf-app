import { useQueries } from '@tanstack/react-query';
import { Alert, Box, Card, CardContent, Chip, Stack, Typography } from '@mui/material';
import { listProviderPaymentSessions, type ProviderPaymentSession } from '../../api/providerPaymentSessions';
import { formatPaymentAmount, paymentStatusLabel } from '../../utils/paymentSessionDisplay';

export interface PaymentHistoryOrder {
  key: string;
  checkoutId: string;
  lookupToken: string;
}

const statusColor = (state: ProviderPaymentSession['state']): 'success' | 'error' | 'warning' => {
  if (state === 'succeeded') return 'success';
  if (state === 'confirmed_no_charge' || state === 'failed') return 'error';
  return 'warning';
};

const columns = { xs: '1fr', md: 'minmax(0, 2.4fr) minmax(0, 1.6fr) auto minmax(0, 1fr) minmax(0, 1fr)' };

// Payment times read in Ecuador time, as on the payment summary after the
// return, whatever zone the browser or the account prefers.
const PAYMENT_TIME_ZONE = 'America/Guayaquil';

/**
 * Payment history of the purchases saved in this browser (Placetopay
 * certification): approved, pending and rejected transactions, newest first,
 * with reference, date and time, status, amount with currency and
 * authorization. Each row is the stored state the payment summary shows.
 */
export default function PaymentHistory({ orders, scope, english, locale }: {
  orders: PaymentHistoryOrder[];
  scope: string;
  english: boolean;
  locale: string;
}) {
  const results = useQueries({
    queries: orders.map((order) => ({
      queryKey: ['payment-history', scope, order.key, order.checkoutId],
      queryFn: () => listProviderPaymentSessions(order.checkoutId, order.lookupToken),
      retry: false,
    })),
  });
  if (orders.length === 0) return null;

  const loading = results.some((result) => result.isLoading);
  const failed = results.filter((result) => result.isError).length;
  const sessions = results
    .flatMap((result) => (result.isSuccess ? result.data : []))
    .sort((left, right) => Date.parse(right.updatedAt ?? '') - Date.parse(left.updatedAt ?? '')
      || right.attemptId.localeCompare(left.attemptId));
  if (!loading && failed === 0 && sessions.length === 0) return null;

  const when = (value: string | null | undefined): string => {
    const parsed = value ? new Date(value) : null;
    if (!parsed || Number.isNaN(parsed.getTime())) return '—';
    return new Intl.DateTimeFormat(locale, { dateStyle: 'medium', timeStyle: 'medium', timeZone: PAYMENT_TIME_ZONE })
      .format(parsed);
  };
  const labels = english
    ? ['Reference', 'Date and time', 'Status', 'Amount', 'Authorization']
    : ['Referencia', 'Fecha y hora', 'Estado', 'Valor', 'Autorización'];
  const cell = (label: string, value: React.ReactNode, mono = false) => (
    <Box sx={{ minWidth: 0 }}>
      <Typography variant="caption" color="text.secondary" sx={{ display: { xs: 'block', md: 'none' } }}>
        {label}
      </Typography>
      <Typography
        variant="body2"
        component="div"
        sx={{ overflowWrap: 'anywhere', ...(mono ? { fontFamily: 'monospace' } : {}) }}
      >
        {value}
      </Typography>
    </Box>
  );

  return (
    <Card variant="outlined" component="section" aria-label={english ? 'Payment history' : 'Historial de pagos'}>
      <CardContent>
        <Stack spacing={1.5}>
          <Box>
            <Typography variant="h6" component="h2">
              {english ? 'Payment history' : 'Historial de pagos'}
            </Typography>
            <Typography variant="body2" color="text.secondary">
              {english
                ? 'Payments started from this browser, newest first.'
                : 'Pagos iniciados desde este navegador, del más reciente al más antiguo.'}
            </Typography>
          </Box>
          {failed > 0 && (
            <Alert severity="info">
              {english
                ? 'Some payments could not be read. Reload the page to try again.'
                : 'No pudimos leer algunos pagos. Recarga la página para intentarlo de nuevo.'}
            </Alert>
          )}
          {loading && sessions.length === 0 && (
            <Typography variant="body2" color="text.secondary">
              {english ? 'Loading payments…' : 'Cargando pagos…'}
            </Typography>
          )}
          {sessions.length > 0 && (
            <Box role="table" aria-label={english ? 'Payment history' : 'Historial de pagos'}>
              <Box
                role="row"
                sx={{ display: { xs: 'none', md: 'grid' }, gridTemplateColumns: columns, gap: 2, pb: 1 }}
              >
                {labels.map((label) => (
                  <Typography key={label} role="columnheader" variant="caption" color="text.secondary">
                    {label}
                  </Typography>
                ))}
              </Box>
              {sessions.map((session) => (
                <Box
                  key={session.attemptId}
                  role="row"
                  data-testid="payment-history-row"
                  sx={{
                    display: 'grid', gridTemplateColumns: columns, gap: { xs: 0.75, md: 2 },
                    alignItems: 'center', py: 1.25, borderTop: 1, borderColor: 'divider',
                  }}
                >
                  {cell(labels[0]!, session.reference ?? '—', true)}
                  {cell(labels[1]!, when(session.updatedAt))}
                  {cell(labels[2]!, (
                    <Chip
                      size="small"
                      color={statusColor(session.state)}
                      label={paymentStatusLabel(session.state, english)}
                    />
                  ))}
                  {cell(labels[3]!, typeof session.amountMinor === 'number' && session.currency
                    ? formatPaymentAmount(session.amountMinor, session.currency, locale)
                    : '—')}
                  {cell(labels[4]!, session.authorization ?? '—', true)}
                </Box>
              ))}
            </Box>
          )}
        </Stack>
      </CardContent>
    </Card>
  );
}
