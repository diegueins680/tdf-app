import { Alert, Box, Button, Card, CardContent, CircularProgress, Container, Stack, Typography } from '@mui/material';
import { useQuery } from '@tanstack/react-query';
import { useEffect, useState } from 'react';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import { loadCheckoutPaymentAlternatives } from '../api/checkoutPaymentAlternatives';
import PaymentAlternativesNotice from '../components/payments/PaymentAlternativesNotice';

import {
  getProviderPaymentSession,
  safeProviderRedirect,
  submitPayPhoneButtonReturn,
  type ProviderPaymentSession,
} from '../api/providerPaymentSessions';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { env } from '../utils/env';
import {
  clearPaymentIdempotencyKey,
  clearProviderPaymentResume,
  loadProviderPaymentResume,
  markProviderPaymentResumeCompleted,
  paymentAttemptCanBeReleased,
} from '../utils/providerPaymentResume';

const POLLABLE_STATES = new Set([
  'prepared',
  'in_flight',
  'requires_customer_action',
  'processing',
  'ambiguous',
]);

// A buyer who returns from Placetopay has usually just paid, but the server
// learns that from its next check of the session, which each read of this page
// brings forward (to about 15 s after the previous check). Until then, offering
// "Continue with the payment" would invite a second payment.
export const PLACETOPAY_RETURN_CHECK_MS = 25_000;

// Placetopay certification 7.3: the buyer sees reference, final status, date and
// time, and amount with its ISO 4217 currency after returning from the provider.
export const paymentStatusLabel = (state: ProviderPaymentSession['state'], english: boolean): string => {
  switch (state) {
    case 'succeeded': return english ? 'Approved' : 'Aprobada';
    case 'confirmed_no_charge': return english ? 'Rejected' : 'Rechazada';
    case 'failed': return english ? 'Failed' : 'Fallida';
    default: return english ? 'Pending' : 'Pendiente';
  }
};

// The heading states the outcome once it is known; until then it says the
// payment is being verified.
export const paymentHeading = (state: ProviderPaymentSession['state'] | undefined, english: boolean): string => {
  if (state === 'succeeded') return english ? 'Payment approved' : 'Pago aprobado';
  // Neutral on purpose: no charge may be the buyer's own cancellation.
  if (state === 'confirmed_no_charge') return english ? 'No payment made' : 'Pago no realizado';
  if (state === 'failed') return english ? 'Payment not completed' : 'Pago no completado';
  return english ? 'Verifying payment' : 'Verificando el pago';
};

const formatAmount = (amountMinor: number, currency: string, locale: string): string =>
  `${currency} ${new Intl.NumberFormat(locale, { minimumFractionDigits: 2, maximumFractionDigits: 2 })
    .format(amountMinor / 100)}`;

function PaymentSummary({ session, english, locale }: {
  session: ProviderPaymentSession;
  english: boolean;
  locale: string;
}) {
  const rows: [string, string][] = [];
  if (session.reference) rows.push([english ? 'Reference' : 'Referencia', session.reference]);
  rows.push([english ? 'Status' : 'Estado', paymentStatusLabel(session.state, english)]);
  if (session.updatedAt) {
    rows.push([english ? 'Date and time' : 'Fecha y hora', new Intl.DateTimeFormat(locale, {
      dateStyle: 'long', timeStyle: 'short', timeZone: 'America/Guayaquil',
    }).format(new Date(session.updatedAt))]);
  }
  if (typeof session.amountMinor === 'number' && session.currency) {
    rows.push([english ? 'Total' : 'Valor total', formatAmount(session.amountMinor, session.currency, locale)]);
  }
  return (
    <Box component="dl" aria-label={english ? 'Payment summary' : 'Resumen del pago'}
      sx={{ display: 'grid', gridTemplateColumns: 'max-content 1fr', columnGap: 2, rowGap: 0.75, m: 0 }}>
      {rows.map(([label, value]) => (
        <Box key={label} sx={{ display: 'contents' }}>
          <Typography component="dt" color="text.secondary">{label}</Typography>
          <Typography component="dd" sx={{ m: 0, fontWeight: 700, wordBreak: 'break-all' }}>{value}</Typography>
        </Box>
      ))}
    </Box>
  );
}

export default function ProviderPaymentReturnPage() {
  const { locale } = useLocalePreferences();
  const english = locale.toLowerCase().startsWith('en');
  const { search } = useLocation();
  // The redirect can append its parameters with '?' after the checkout ID.
  const params = new URLSearchParams(search.replace(/([?&]tdf_checkout=[0-9a-f-]{36})\?/i, '$1&'));
  const checkoutId = params.get('tdf_checkout');
  const ids = params.getAll('id');
  const refs = params.getAll('clientTransactionId');
  const transactionId = Number(ids[0]);
  const clientReference = refs[0] ?? '';
  const hasButtonReturn = ids.length === 1 && /^[1-9]\d*$/.test(ids[0] ?? '')
    && Number.isSafeInteger(transactionId) && refs.length === 1 && /^TDFC-[A-Za-z0-9._-]{1,45}$/.test(clientReference);
  // The inbox deduplicates these hints. Only the server's confirmation can
  // change the order, including when the buyer returns in another browser.
  const buttonReturn = useQuery({
    queryKey: ['payphone-button-return', transactionId, clientReference],
    queryFn: () => submitPayPhoneButtonReturn(transactionId, clientReference),
    enabled: hasButtonReturn,
    staleTime: Infinity,
  });
  const resume = loadProviderPaymentResume(checkoutId ?? undefined);
  const status = useQuery({
    queryKey: ['provider-payment-session-return', resume?.checkoutId, resume?.attemptId],
    queryFn: () => getProviderPaymentSession(
      resume!.checkoutId,
      resume!.attemptId,
      resume!.lookupToken,
    ),
    enabled: Boolean(resume),
    // Each return needs fresh evidence. The session query client retries
    // transient read failures and stops on client errors.
    staleTime: 0,
    refetchOnWindowFocus: true,
    refetchInterval: (query) => {
      const state = query.state.data?.state;
      return state && POLLABLE_STATES.has(state) ? 4_000 : false;
    },
  });

  const placeToPayReturn = resume?.provider === 'placetopay';
  const [checkingReturn, setCheckingReturn] = useState(placeToPayReturn);
  useEffect(() => {
    if (!checkingReturn) return undefined;
    const timer = window.setTimeout(() => setCheckingReturn(false), PLACETOPAY_RETURN_CHECK_MS);
    return () => window.clearTimeout(timer);
  }, [checkingReturn]);

  const resumedCheckoutId = resume?.checkoutId;
  const session = status.isSuccess && status.fetchStatus === 'idle' ? status.data : undefined;
  const knownNoCharge = paymentAttemptCanBeReleased(session?.state, session?.canRetryOrFallback);
  const alternatives = useQuery({
    queryKey: ['payment-return-alternatives', resumedCheckoutId, resume?.attemptId, resume?.returnPath],
    queryFn: () => loadCheckoutPaymentAlternatives(resume!),
    enabled: Boolean(resume && knownNoCharge),
    retry: false,
  });
  useEffect(() => {
    if (resumedCheckoutId && session?.state === 'succeeded') {
      markProviderPaymentResumeCompleted(resumedCheckoutId);
    }
  }, [resumedCheckoutId, session?.state]);

  const returnDeliveryError = hasButtonReturn && buttonReturn.isError && (
    <Alert severity="warning" action={
      <Button onClick={() => void buttonReturn.refetch()} disabled={buttonReturn.isFetching}>
        {english ? 'Retry' : 'Reintentar'}
      </Button>
    }>
      {english
        ? 'TDF could not receive the PayPhone reference. Retry sending it so TDF can verify the payment.'
        : 'TDF no pudo recibir la referencia de PayPhone. Reintenta el envío para que TDF pueda verificar el pago.'}
    </Alert>
  );

  if (!resume) {
    return (
      <Container maxWidth="sm" sx={{ py: 8 }}>
        {returnDeliveryError}
        <Alert severity="warning">
          {english
            ? 'This tab does not have the private payment recovery capability. Return to the original order or contact support.'
            : 'Desde esta pestaña no podemos consultar el pago. Vuelve a la orden original o contacta a soporte.'}
        </Alert>
      </Container>
    );
  }

  const succeeded = session?.state === 'succeeded';
  const ambiguous = Boolean(session && !knownNoCharge && !succeeded);
  const redirect = safeProviderRedirect(session?.provider, session?.redirectUrl);
  const paypalConfigured = Boolean(env.read('VITE_PAYPAL_CLIENT_ID'));
  const paypalAvailable = paypalConfigured
    && typeof window !== 'undefined' && Boolean(window.paypal?.Buttons);

  const releaseAttemptIfAuthoritative = () => {
    if (!knownNoCharge) return;
    clearProviderPaymentResume(resume.checkoutId);
    clearPaymentIdempotencyKey(resume.checkoutId, resume.provider, resume.paymentMethod);
  };

  return (
    <Box component="main" sx={{ minHeight: '70vh', py: { xs: 5, md: 9 } }}>
      <Container maxWidth="sm">
        <Card variant="outlined" sx={{ borderRadius: 4 }}>
          <CardContent sx={{ p: { xs: 3, md: 5 } }}>
            <Stack spacing={2.5}>
              {returnDeliveryError}
              <Typography component="h1" variant="h4" fontWeight={900}>
                {paymentHeading(session?.state, english)}
              </Typography>
              {(status.isLoading || status.isFetching) && !session && (
                <Stack direction="row" spacing={1.5} alignItems="center">
                  <CircularProgress size={24} />
                  <Typography>{english ? 'Confirming your payment…' : 'Confirmando tu pago…'}</Typography>
                </Stack>
              )}
              {status.fetchStatus === 'paused' && (
                <Alert severity="info">{english
                  ? 'We’ll check this payment when your connection returns.'
                  : 'Consultaremos este pago cuando vuelva la conexión.'}</Alert>
              )}
              {status.isError && (
                <>
                  <Alert severity="warning">
                    {english
                      ? 'The verified status is temporarily unavailable. This attempt stays locked and no payment is shown as successful.'
                      : 'No pudimos consultar el estado del pago en este momento. Este intento sigue en espera y todavía no lo damos por pagado.'}
                  </Alert>
                  <Button variant="outlined" onClick={() => void status.refetch()} disabled={status.isFetching}>
                    {english ? 'Retry verified status' : 'Volver a consultar'}
                  </Button>
                </>
              )}
              {session && <PaymentSummary session={session} english={english} locale={english ? 'en-US' : 'es-EC'} />}
              {succeeded && (
                <Alert severity="success">
                  {english
                    ? 'The server verified the provider payment. Return to the order for its current fulfillment status.'
                    : 'Pago confirmado. Vuelve a la orden para ver el siguiente paso.'}
                </Alert>
              )}
              {knownNoCharge && (
                <Alert severity="info">
                  {english
                    ? 'The server confirmed that no charge completed. Return to the order to choose an available method.'
                    : 'No se realizó ningún cobro. Vuelve a la orden para elegir un método disponible.'}
                </Alert>
              )}
              {knownNoCharge && alternatives.isSuccess && (
                <PaymentAlternativesNotice
                  methods={alternatives.data.filter((method) => method !== 'paypal' || paypalAvailable)}
                  availabilityUnknown={status.isError || status.isFetching}
                  methodsToCheck={paypalConfigured && !paypalAvailable
                    ? alternatives.data.filter((method) => method === 'paypal') : []}
                  failedMethod={resume.paymentMethod === 'payphone_wallet'
                    ? 'payphone_wallet' : `${resume.provider}_${resume.paymentMethod}`}
                  blocked={status.isError || status.isFetching}
                  english={english}
                />
              )}
              {knownNoCharge && alternatives.isError && (
                <Alert severity="info">{english
                  ? 'Return to the original order to refresh its available payment methods.'
                  : 'Vuelve a la orden original para consultar sus medios de pago disponibles.'}</Alert>
              )}
              {ambiguous && (
                <Alert severity="warning">
                  {english
                    ? 'The result is pending or ambiguous. Do not pay again or use another provider while TDF reconciles it.'
                    : 'Todavía no sabemos si el pago se completó. No pagues otra vez ni uses otro método mientras lo revisamos.'}
                </Alert>
              )}
              {session?.state === 'requires_customer_action' && checkingReturn && (
                <Stack direction="row" spacing={1.5} alignItems="center" role="status">
                  <CircularProgress size={20} />
                  <Typography>{english
                    ? 'Checking the payment with Placetopay…'
                    : 'Verificando el pago con Placetopay…'}</Typography>
                </Stack>
              )}
              {session?.state === 'requires_customer_action' && !hasButtonReturn && !checkingReturn && redirect && (
                <Button component="a" href={redirect} variant="contained"
                  referrerPolicy={session.provider === 'payphone' ? 'origin' : 'no-referrer'}>
                  {english ? 'Continue secure provider checkout' : 'Continuar con el pago'}
                </Button>
              )}
              {session && POLLABLE_STATES.has(session.state) && (
                <Button variant="outlined" onClick={() => void status.refetch()} disabled={status.isFetching}>
                  {english ? 'Refresh verified status' : 'Actualizar estado del pago'}
                </Button>
              )}
              <Button
                component={RouterLink}
                to={resume.returnPath}
                onClick={releaseAttemptIfAuthoritative}
              >
                {english ? 'Return to order' : 'Volver a la orden'}
              </Button>
              <Typography variant="caption" color="text.secondary">
                {english
                  ? 'Returning from a provider never proves payment by itself. TDF trusts only verified server-side evidence.'
                  : 'Un pago solo cuenta cuando lo confirmamos aquí, no por haber vuelto desde el procesador.'}
              </Typography>
            </Stack>
          </CardContent>
        </Card>
      </Container>
    </Box>
  );
}
