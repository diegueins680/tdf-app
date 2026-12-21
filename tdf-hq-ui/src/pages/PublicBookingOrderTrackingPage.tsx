import { useTranslation } from 'react-i18next';
import appI18n from '../i18n';
import en from '../i18n/locales/bookingOrder.en';
import es from '../i18n/locales/bookingOrder.es';
import { env } from '../utils/env';
import { lazy, Suspense, useCallback, useEffect, useMemo, useRef, useState } from 'react';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { Link as RouterLink, useLocation, useParams } from 'react-router-dom';
import { DateTime } from 'luxon';
import {
  Bookings,
  loadPublicBookingLookupToken,
  type PublicBookingCheckoutDTO,
} from '../api/bookings';
import { useMetaTags } from '../hooks/useMetaTags';
import ExperienceReviews from '../components/reviews/ExperienceReviews';
import HostedProviderCheckout from '../components/payments/HostedProviderCheckout';

import { bookingTrackingMethods, bookingTransferAction } from '../utils/bookingTransferAction';

const PublicBookingPage = lazy(() => import('./PublicBookingPage'));

const paidStatuses = new Set(['paid', 'partially_refunded', 'refunded']);

appI18n.addResourceBundle('en', 'bookingOrder', en);
appI18n.addResourceBundle('es', 'bookingOrder', es);

function paymentMessage(status: string) {
  switch (status) {
    case 'chargeback':
    case 'disputed':
      return { key: 'disputed', severity: 'warning' } as const;
    case 'cancelled':
    case 'expired':
      return { key: 'expired', severity: 'warning' } as const;
    case 'failed':
      return { key: status, severity: 'warning' } as const;
    case 'paid':
      return { key: status, severity: 'success' } as const;
    case 'partially_refunded':
    case 'refunded':
    case 'processing':
      return { key: status, severity: 'info' } as const;
    default:
      return { key: 'pending', severity: 'info' } as const;
  }
}

export default function PublicBookingOrderTrackingPage() {
  const location = useLocation();
  return <BookingOrderTracking key={location.key} />;
}

function BookingOrderTracking() {
  const { t, i18n } = useTranslation('bookingOrder', { i18n: appI18n });
  const locale = i18n.resolvedLanguage?.startsWith('es') ? 'es' : 'en';
  useMetaTags({
    title: t('meta'),
    description: t('description'),
  });
  const { bookingId: rawBookingId } = useParams<{ bookingId: string }>();
  const location = useLocation();
  const bookingId = Number(rawBookingId);
  const validBookingId = Number.isSafeInteger(bookingId) && bookingId > 0;
  const lookupToken = validBookingId ? loadPublicBookingLookupToken(bookingId) : null;
  const resourcePath = useMemo(
    () => new URLSearchParams(location.search).get('resourcePath'),
    [location.search],
  );
  const [order, setOrder] = useState<PublicBookingCheckoutDTO | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  const [hostedPaymentLocked, setHostedPaymentLocked] = useState(false);

  const [reference, setReference] = useState('');
  const [sending, setSending] = useState(false);
  const inFlight = useRef(false);
  const transferAction = order && !loading && !error && !hostedPaymentLocked
    ? bookingTransferAction(order, Date.now()) : null;

  async function handleTransfer() {
    if (!order || !lookupToken || inFlight.current || !transferAction) return;
    if (bookingTransferAction(order, Date.now()) !== transferAction) {
      await refresh();
      return;
    }
    const clean = reference.trim();
    if (transferAction === 'submit' && (clean.length < 3 || clean.length > 120)) return;
    inFlight.current = true;
    setSending(true);
    try {
      const next = transferAction === 'select'
        ? await Bookings.selectPublicManualPayment(bookingId, lookupToken)
        : await Bookings.submitPublicManualEvidence(bookingId, clean, lookupToken);
      if (next.booking.bookingId !== bookingId || next.checkoutId !== order.checkoutId) throw new Error('Unexpected order');
      setOrder(next);
      setReference('');
    } catch {
      setError('transferUnverified');
    } finally {
      inFlight.current = false;
      setSending(false);
    }
  }

  const refresh = useCallback(async () => {
    if (!validBookingId || !lookupToken) {
      setError('missing');
      setLoading(false);
      return;
    }
    setLoading(true);
    setError(null);
    try {
      const next = resourcePath
        ? await Bookings.confirmPublicDatafastStatus(bookingId, resourcePath, lookupToken)
        : await Bookings.getPublicCheckout(bookingId, lookupToken);
      if (next.booking.bookingId !== bookingId) throw new Error('Unexpected booking');
      setOrder(next);
    } catch {
      setError('unavailable');
    } finally {
      setLoading(false);
    }
  }, [bookingId, lookupToken, resourcePath, validBookingId]);

  useEffect(() => {
    void refresh();
  }, [refresh]);

  const methods = order ? bookingTrackingMethods(order, Date.now(), Boolean(env.read('VITE_PAYPAL_CLIENT_ID'))) : [];
  const canResumeOnline = !loading && !error && !sending && !hostedPaymentLocked
    && (methods.includes('datafast') || methods.includes('paypal'));
  if (order && lookupToken && canResumeOnline && new URLSearchParams(location.search).get('pago') === '1') {
    return <Suspense fallback={<CircularProgress aria-label={t('loadingMethods')} />}>
      <PublicBookingPage recoveredOrder={{ ...order, paymentMethods: methods, lookupToken }} />
    </Suspense>;
  }

  const paymentCopy = order ? paymentMessage(order.paymentStatus) : null;
  const holdLabel = order
    ? DateTime.fromISO(order.holdExpiresAt).setLocale(locale).toLocaleString(DateTime.DATETIME_MED)
    : null;
  const showHold = order?.fulfillmentStatus === 'on_hold' && !paidStatuses.has(order.paymentStatus)
    && paymentCopy?.key !== 'expired';

  return (
    <Box sx={{ minHeight: '70vh', display: 'flex', alignItems: 'center', justifyContent: 'center', py: 5 }}>
      <Stack sx={{ width: '100%', maxWidth: 720 }} spacing={3}>
        <Card sx={{ borderRadius: 3 }}>
          <CardContent sx={{ p: { xs: 3, md: 5 } }}>
            <Stack spacing={2.5}>
            <Stack spacing={0.5}>
              <Typography variant="overline" color="text.secondary">{t('booking')}</Typography>
              <Typography variant="h4" fontWeight={800}>{t('heading')}</Typography>
              <Typography color="text.secondary">
                {t('intro')}
              </Typography>
            </Stack>

            {loading && (
              <Stack direction="row" spacing={1.5} alignItems="center" role="status">
                <CircularProgress size={22} />
                <Typography>{t('loading')}</Typography>
              </Stack>
            )}

            {error && <Alert severity="warning">{t(error)}</Alert>}

            {order && paymentCopy && (
              <>
                <Alert severity={paymentCopy.severity}>
                  <Typography fontWeight={800}>{t(`${paymentCopy.key}.title`)}</Typography>
                  <Typography variant="body2">{t(`${paymentCopy.key}.detail`)}</Typography>
                </Alert>
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                  <Chip label={t('order', { id: order.booking.bookingId })} />
                  {/* The alert above already states the payment status in words. */}
                  <Chip label={t('service', { status: t(`fulfillment.${order.fulfillmentStatus}`, { defaultValue: order.fulfillmentStatus }) })} />
                  {showHold && <Chip label={t('heldUntil', { time: holdLabel })} />}
                </Stack>
                <Typography>
                  {t('deposit')} <strong>{order.quote.currency} {(order.quote.depositMinor / 100).toFixed(2)}</strong>
                  {' '}· {t('balance')} <strong>{order.quote.currency} {(order.quote.balanceMinor / 100).toFixed(2)}</strong>
                </Typography>
                {order.manualPayment?.status === 'awaiting_evidence' && (
                  <Alert severity="info" variant="outlined">
                    {t('awaitingEvidence')}
                  </Alert>
                )}
                {order.manualPayment?.status === 'submitted' && (
                  <Alert severity="info" variant="outlined">
                    {t('submitted')}
                  </Alert>
                )}
                {order.manualPayment?.status === 'under_review' && (
                  <Alert severity="info" variant="outlined">
                    {t('underReview')}
                  </Alert>
                )}
                {order.manualPayment?.status === 'rejected' && (
                  <Alert severity="warning" variant="outlined">
                    {t('rejected')}
                  </Alert>
                )}
                {canResumeOnline && (
                  <Button component={RouterLink} to={`/reservas/orden/${bookingId}?pago=1`} variant="outlined">
                    {t('continueWith', { methods: [
                      methods.includes('datafast') && 'Datafast',
                      methods.includes('paypal') && 'PayPal',
                    ].filter(Boolean).join(t('or')) })}
                  </Button>
                )}
                {transferAction === 'submit' && (
                  <TextField label={t('transferReference')} value={reference} disabled={sending}
                    onChange={(event) => setReference(event.target.value)} autoComplete="off"
                    inputProps={{ maxLength: 120 }} helperText={t('transferReferenceHelp')} />
                )}
                {transferAction && (
                  <Button variant="outlined" onClick={() => void handleTransfer()}
                    disabled={sending || (transferAction === 'submit' && reference.trim().length < 3)}>
                    {transferAction === 'select' ? t('chooseTransfer') : t('submitReference')}
                  </Button>
                )}
                {lookupToken && (
                  <HostedProviderCheckout
                    english={locale === 'en'}
                    checkout={{
                      checkoutId: order.checkoutId,
                      lookupToken,
                      returnPath: `/reservas/orden/${order.booking.bookingId}`,
                    }}
                    offeredMethods={methods}
                    alternativeMethods={methods}
                    availabilityUnknown={loading || Boolean(error)}
                    paymentFailure={!paidStatuses.has(order.paymentStatus) && (error || order.paymentStatus === 'failed')
                      ? { needsVerification: Boolean(error) || order.paymentStatus !== 'failed' } : null}
                    disabled={loading || sending || Boolean(error) || paidStatuses.has(order.paymentStatus)}
                    onSafetyLockChange={setHostedPaymentLocked}
                    onPaymentConfirmed={refresh}
                  />
                )}
              </>
            )}

            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
              <Button variant="contained" onClick={() => void refresh()} disabled={loading || sending || !lookupToken}>
                {t('retry')}
              </Button>
              <Button variant="outlined" component={RouterLink} to="/reservar" disabled={sending || hostedPaymentLocked}>
                {t('newBooking')}
              </Button>
            </Stack>
            </Stack>
          </CardContent>
        </Card>
        {order?.booking.serviceOfferingId ? (
          <ExperienceReviews
            targetKind="service_offering"
            targetId={order.booking.serviceOfferingId}
            title={t('reviews', { title: order.booking.title })}
          />
        ) : null}
      </Stack>
    </Box>
  );
}
