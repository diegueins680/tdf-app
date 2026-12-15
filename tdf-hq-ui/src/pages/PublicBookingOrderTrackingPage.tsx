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

const FULFILLMENT_LABELS: Record<string, string> = {
  pending: 'pendiente',
  scheduled: 'agendado',
  confirmed: 'confirmado',
  in_progress: 'en curso',
  completed: 'completado',
  fulfilled: 'completado',
  cancelled: 'cancelado',
  no_show: 'no asistió',
};

const statusCopy = (status: string): { title: string; detail: string; severity: 'success' | 'info' | 'warning' } => {
  if (status === 'paid') {
    return {
      title: 'Depósito verificado',
      detail: 'Pago confirmado. La reserva está confirmada; el saldo y la prestación siguen su propio flujo.',
      severity: 'success',
    };
  }
  if (status === 'partially_refunded') {
    return {
      title: 'Depósito parcialmente reembolsado',
      detail: 'El pago fue verificado y existe un reembolso parcial registrado. La prestación se muestra por separado.',
      severity: 'info',
    };
  }
  if (status === 'refunded') {
    return {
      title: 'Depósito reembolsado',
      detail: 'El pago fue verificado y después reembolsado. Esto no implica por sí solo que la reserva esté cancelada.',
      severity: 'info',
    };
  }
  if (status === 'disputed' || status === 'chargeback') {
    return {
      title: 'Pago en disputa',
      detail: 'El depósito tiene una disputa o contracargo registrado. Contacta a soporte y consulta por separado el estado de la reserva.',
      severity: 'warning',
    };
  }
  if (status === 'processing') {
    return {
      title: 'Pago en verificación',
      detail: 'Todavía no tenemos la confirmación del pago. Aún no lo damos por pagado.',
      severity: 'info',
    };
  }
  if (status === 'failed') {
    return {
      title: 'Intento no confirmado',
      detail: 'No pudimos confirmar ningún pago. Puedes volver a intentar mientras el horario siga reservado.',
      severity: 'warning',
    };
  }
  if (status === 'expired' || status === 'cancelled') {
    return {
      title: 'La reserva temporal terminó',
      detail: 'Este horario ya no está reservado. Si tu banco o tarjeta muestra un cobro, contacta a soporte para revisarlo.',
      severity: 'warning',
    };
  }
  return {
    title: 'Depósito pendiente',
    detail: 'La orden existe, pero aún no hay un pago confirmado por el servidor.',
    severity: 'info',
  };
};

export default function PublicBookingOrderTrackingPage() {
  const location = useLocation();
  return <BookingOrderTracking key={location.key} />;
}

function BookingOrderTracking() {
  useMetaTags({
    title: 'Estado de reserva',
    description: 'Consulta segura del pago y la prestación de una reserva TDF.',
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
      setError('No pudimos verificar el resultado. Consulta la orden antes de volver a intentarlo.');
    } finally {
      inFlight.current = false;
      setSending(false);
    }
  }

  const refresh = useCallback(async () => {
    if (!validBookingId || !lookupToken) {
      setError('No encontramos un acceso seguro para esta orden en este navegador.');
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
      setError('No pudimos verificar esta orden. Revisa el enlace o vuelve a intentar; no se confirmó ningún pago.');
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
    return <Suspense fallback={<CircularProgress aria-label="Cargando métodos de pago" />}>
      <PublicBookingPage recoveredOrder={{ ...order, paymentMethods: methods, lookupToken }} />
    </Suspense>;
  }

  const paymentCopy = order ? statusCopy(order.paymentStatus) : null;
  const holdLabel = order
    ? DateTime.fromISO(order.holdExpiresAt).toLocaleString(DateTime.DATETIME_MED)
    : null;

  return (
    <Box sx={{ minHeight: '70vh', display: 'flex', alignItems: 'center', justifyContent: 'center', py: 5 }}>
      <Stack sx={{ width: '100%', maxWidth: 720 }} spacing={3}>
        <Card sx={{ borderRadius: 3 }}>
          <CardContent sx={{ p: { xs: 3, md: 5 } }}>
            <Stack spacing={2.5}>
            <Stack spacing={0.5}>
              <Typography variant="overline" color="text.secondary">Reserva TDF</Typography>
              <Typography variant="h4" fontWeight={800}>Estado de tu orden</Typography>
              <Typography color="text.secondary">
                Pago y prestación se muestran por separado. Un retorno del navegador nunca confirma el depósito.
              </Typography>
            </Stack>

            {loading && (
              <Stack direction="row" spacing={1.5} alignItems="center" role="status">
                <CircularProgress size={22} />
                <Typography>Consultando evidencia del servidor…</Typography>
              </Stack>
            )}

            {error && <Alert severity="warning">{error}</Alert>}

            {order && paymentCopy && (
              <>
                <Alert severity={paymentCopy.severity}>
                  <Typography fontWeight={800}>{paymentCopy.title}</Typography>
                  <Typography variant="body2">{paymentCopy.detail}</Typography>
                </Alert>
                <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                  <Chip label={`Orden ${order.booking.bookingId}`} />
                  {/* The alert above already states the payment status in words. */}
                  <Chip label={`Servicio: ${FULFILLMENT_LABELS[order.fulfillmentStatus] ?? order.fulfillmentStatus}`} />
                  {!paidStatuses.has(order.paymentStatus) && <Chip label={`Reservado hasta: ${holdLabel}`} />}
                </Stack>
                <Typography>
                  Depósito: <strong>{order.quote.currency} {(order.quote.depositMinor / 100).toFixed(2)}</strong>
                  {' '}· Saldo posterior: <strong>{order.quote.currency} {(order.quote.balanceMinor / 100).toFixed(2)}</strong>
                </Typography>
                {order.manualPayment?.status === 'awaiting_evidence' && (
                  <Alert severity="info" variant="outlined">
                    Elegiste transferencia bancaria, pero todavía no enviaste una referencia para revisión. No existe un pago confirmado.
                  </Alert>
                )}
                {order.manualPayment?.status === 'submitted' && (
                  <Alert severity="info" variant="outlined">
                    La referencia bancaria fue recibida y espera revisión independiente. Esto todavía no confirma el depósito.
                  </Alert>
                )}
                {order.manualPayment?.status === 'under_review' && (
                  <Alert severity="info" variant="outlined">
                    La referencia bancaria está bajo revisión financiera. La reserva permanece pendiente hasta una aprobación verificada.
                  </Alert>
                )}
                {order.manualPayment?.status === 'rejected' && (
                  <Alert severity="warning" variant="outlined">
                    La evidencia bancaria fue rechazada. Consulta si aún puedes corregirla en esta orden; no se confirmó ningún pago.
                  </Alert>
                )}
                {canResumeOnline && (
                  <Button component={RouterLink} to={`/reservas/orden/${bookingId}?pago=1`} variant="outlined">
                    Continuar con {[
                      methods.includes('datafast') && 'Datafast',
                      methods.includes('paypal') && 'PayPal',
                    ].filter(Boolean).join(' o ')}
                  </Button>
                )}
                {transferAction === 'submit' && (
                  <TextField label="Referencia bancaria" value={reference} disabled={sending}
                    onChange={(event) => setReference(event.target.value)} autoComplete="off"
                    inputProps={{ maxLength: 120 }} helperText="Ingresa de 3 a 120 caracteres para revisión financiera." />
                )}
                {transferAction && (
                  <Button variant="outlined" onClick={() => void handleTransfer()}
                    disabled={sending || (transferAction === 'submit' && reference.trim().length < 3)}>
                    {transferAction === 'select' ? 'Elegir transferencia bancaria' : 'Enviar referencia para revisión'}
                  </Button>
                )}
                {lookupToken && (
                  <HostedProviderCheckout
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
                Verificar de nuevo
              </Button>
              <Button variant="outlined" component={RouterLink} to="/reservar" disabled={sending || hostedPaymentLocked}>
                Nueva reserva
              </Button>
            </Stack>
            </Stack>
          </CardContent>
        </Card>
        {order?.booking.serviceOfferingId ? (
          <ExperienceReviews
            targetKind="service_offering"
            targetId={order.booking.serviceOfferingId}
            title={`Reseñas de ${order.booking.title}`}
          />
        ) : null}
      </Stack>
    </Box>
  );
}
