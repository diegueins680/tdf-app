import { useEffect, useRef, useState } from 'react';
import { Alert, Box, Button, Dialog, DialogActions, DialogContent, DialogTitle, Stack } from '@mui/material';
import { Merch, type MerchDatafastCheckout, type MerchOrder } from '../../api/merch';
import { env } from '../../utils/env';
import { useDatafastBuyerPrompt } from '../payments/DatafastBuyerFields';
import { datafastWidgetOptions } from '../payments/datafastWidgetOptions';

type Payment = NonNullable<MerchOrder['payment']>;
/** The rails of this component: the order's rails other than the hosted provider page. */
export type MerchProviderRail = Exclude<NonNullable<Payment['rail']>, 'hosted'>;

/**
 * Which of PayPal and Datafast a store order can be paid with now, given
 * which of them are ready for store orders (for PayPal, on the server and
 * with its key in this browser). An order
 * with a payment under way is paid by that rail only, and none is offered once
 * the order can no longer start a payment. Datafast is left out for an order
 * its card form cannot describe.
 */
export const merchProviderRails = (
  payment: Pick<Payment, 'payable' | 'rail' | 'datafastEligible'> | null | undefined,
  paypalOffered: boolean,
  datafastOffered: boolean,
): MerchProviderRail[] => {
  if (!payment) return [];
  const rail = payment.rail ?? null;
  const open = (candidate: MerchProviderRail) => payment.payable && (rail === null || rail === candidate);
  const rails: MerchProviderRail[] = [];
  if (datafastOffered && open('datafast') && (payment.datafastEligible ?? false)) rails.push('datafast');
  if (paypalOffered && open('paypal')) rails.push('paypal');
  return rails;
};

/** Datafast sends the buyer back with the payment's resource path in the address. */
export const readDatafastReturn = (search: string): string | null => {
  const query = new URLSearchParams(search);
  const value = (query.get('resourcePath') ?? '').trim();
  return /^\/v1\/checkouts\/[A-Za-z0-9._-]+\/payment$/.test(value) ? value : null;
};

interface PaypalButtonActions { render: (target: HTMLElement) => Promise<void>; close?: () => void }
interface PaypalSdk {
  Buttons: (options: {
    createOrder: () => string;
    onApprove: (data: { orderID?: string }) => Promise<void>;
    onCancel: () => void;
    onError: () => void;
  }) => PaypalButtonActions;
}
const paypalSdk = (): PaypalSdk | undefined => (window as unknown as { paypal?: PaypalSdk }).paypal;

interface Props {
  orderId: string;
  token: string;
  order: MerchOrder;
  /** PayPal is ready for store orders, as the server reports. */
  paypalOffered: boolean;
  /** Datafast is ready for store orders, as the server reports. */
  datafastOffered: boolean;
  disabled: boolean;
  english: boolean;
  /** The resource path of a Datafast return in this page's address, if any. */
  datafastReturn: string | null;
  onDatafastReturnHandled: () => void;
  /** True while a payment may have been taken and the server has not confirmed it. */
  onSafetyLockChange: (locked: boolean) => void;
  onChanged: () => Promise<unknown>;
}

/**
 * Paying a store order with PayPal (MKT-MERCH-PAYPAL-001) or with the Datafast
 * card form (MKT-MERCH-DATAFAST-001). The browser only opens the provider's
 * form: the server takes the amount from the order, and the order is paid only
 * when the server has confirmed the payment with the provider.
 */
export default function MerchOrderProviderPayments({
  orderId, token, order, paypalOffered, datafastOffered, disabled, english: en, datafastReturn, onDatafastReturnHandled, onSafetyLockChange, onChanged,
}: Props) {
  const paypalClientId = env.read('VITE_PAYPAL_CLIENT_ID') ?? '';
  const payment = order.payment ?? null;
  const rails = merchProviderRails(payment, paypalOffered && Boolean(paypalClientId), datafastOffered);
  const buyerPrompt = useDatafastBuyerPrompt(en);
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState<{ severity: 'info' | 'warning' | 'error'; text: string } | null>(null);
  const [paypalOrderId, setPaypalOrderId] = useState<string | null>(null);
  const [paypalReady, setPaypalReady] = useState(false);
  const [paypalContainer, setPaypalContainer] = useState<HTMLDivElement | null>(null);
  const [datafast, setDatafast] = useState<MerchDatafastCheckout | null>(null);
  const [widgetKey, setWidgetKey] = useState(0);
  const confirmedReturn = useRef<string | null>(null);
  // The page's callbacks change on every render; the provider forms must not
  // be rebuilt for that.
  const page = useRef({ onChanged, onSafetyLockChange, onDatafastReturnHandled });
  useEffect(() => { page.current = { onChanged, onSafetyLockChange, onDatafastReturnHandled }; });
  const currency = order.currency;

  // A return from the card form is a question for the server, asked once.
  useEffect(() => {
    if (!datafastReturn || confirmedReturn.current === datafastReturn) return;
    confirmedReturn.current = datafastReturn;
    setBusy(true);
    Merch.confirmDatafastStatus(orderId, token, datafastReturn)
      .then(async (result) => {
        page.current.onSafetyLockChange(false);
        setNotice(result.paymentStatus === 'paid' ? null : {
          severity: 'warning',
          text: en
            ? 'Datafast did not confirm a payment. Your order is still unpaid; you can try the card again while your items are held.'
            : 'Datafast no confirmó ningún pago. Tu pedido sigue sin pagar; puedes intentar de nuevo con la tarjeta mientras tus productos sigan apartados.',
        });
        await page.current.onChanged();
      })
      .catch(() => {
        page.current.onSafetyLockChange(true);
        setNotice({
          severity: 'error',
          text: en
            ? 'We could not confirm your card payment. Do not pay again: report a problem below and we will check it.'
            : 'No pudimos confirmar tu pago con tarjeta. No pagues de nuevo: registra una incidencia abajo y lo revisamos.',
        });
      })
      .finally(() => { setBusy(false); page.current.onDatafastReturnHandled(); });
  }, [datafastReturn, en, orderId, token]);

  useEffect(() => {
    if (!paypalOrderId || !paypalClientId) return;
    if (paypalSdk()) { setPaypalReady(true); return; }
    const script = document.createElement('script');
    script.src = `https://www.paypal.com/sdk/js?client-id=${encodeURIComponent(paypalClientId)}&currency=${encodeURIComponent(currency)}`;
    script.async = true;
    script.onload = () => setPaypalReady(true);
    script.onerror = () => {
      setPaypalOrderId(null);
      setNotice({ severity: 'warning', text: en ? 'PayPal did not load. No payment was confirmed.' : 'PayPal no cargó. No se confirmó ningún pago.' });
    };
    document.body.appendChild(script);
    return () => script.remove();
  }, [currency, en, paypalClientId, paypalOrderId]);

  useEffect(() => {
    const sdk = paypalSdk();
    if (!paypalOrderId || !paypalReady || !paypalContainer || !sdk) return;
    paypalContainer.innerHTML = '';
    const buttons = sdk.Buttons({
      createOrder: () => paypalOrderId,
      onApprove: async (data) => {
        if (data.orderID !== paypalOrderId) {
          setNotice({ severity: 'warning', text: en ? 'PayPal returned a different reference. Nothing was captured.' : 'PayPal devolvió otra referencia. No se capturó ningún pago.' });
          return;
        }
        setBusy(true);
        try {
          const result = await Merch.capturePaypalOrder(orderId, token, paypalOrderId);
          page.current.onSafetyLockChange(false);
          setPaypalOrderId(null);
          setNotice(result.paymentStatus === 'paid' ? null : {
            severity: 'warning',
            text: result.paymentStatus === 'failed'
              ? (en ? 'PayPal declined the payment. This order was closed and its items were released; start a new order to try again.' : 'PayPal rechazó el pago. Este pedido se cerró y sus productos se liberaron; haz un pedido nuevo para intentarlo otra vez.')
              : (en ? 'PayPal answered, but the payment is not confirmed yet. We will show it here when it is.' : 'PayPal respondió, pero el pago todavía no está confirmado. Lo verás aquí cuando lo esté.'),
          });
          await page.current.onChanged();
        } catch {
          // PayPal may have taken the payment even though the server could not
          // confirm it: no other way to pay is offered until the order is read again.
          page.current.onSafetyLockChange(true);
          setPaypalOrderId(null);
          setNotice({
            severity: 'error',
            text: en
              ? 'We could not confirm your PayPal payment. Do not pay again: report a problem below and we will check it.'
              : 'No pudimos confirmar tu pago con PayPal. No pagues de nuevo: registra una incidencia abajo y lo revisamos.',
          });
        } finally {
          setBusy(false);
        }
      },
      onCancel: () => setNotice({ severity: 'info', text: en ? 'You cancelled PayPal. The order is still unpaid.' : 'Cancelaste PayPal. El pedido sigue sin pagar.' }),
      onError: () => setNotice({ severity: 'warning', text: en ? 'PayPal did not complete. No payment was confirmed.' : 'PayPal no completó la operación. No se confirmó ningún pago.' }),
    });
    void buttons.render(paypalContainer);
    return () => buttons.close?.();
  }, [en, orderId, paypalContainer, paypalOrderId, paypalReady, token]);

  useEffect(() => {
    if (!datafast) return;
    (window as unknown as { wpwlOptions?: Record<string, unknown> }).wpwlOptions = datafastWidgetOptions(en ? 'en' : 'es');
    const script = document.createElement('script');
    script.src = datafast.dcWidgetUrl;
    script.async = true;
    script.onerror = () => setNotice({
      severity: 'warning',
      text: en ? 'The Datafast card form did not load. No payment was confirmed.' : 'El formulario de tarjeta de Datafast no cargó. No se confirmó ningún pago.',
    });
    document.body.appendChild(script);
    return () => script.remove();
  }, [datafast, en, widgetKey]);

  const startPaypal = async () => {
    setBusy(true); setNotice(null);
    try {
      const created = await Merch.createPaypalOrder(orderId, token);
      setPaypalOrderId(created.pcPaypalOrderId);
      await onChanged();
    } catch {
      setNotice({ severity: 'warning', text: en ? 'PayPal could not be started. Nothing was charged.' : 'No pudimos iniciar PayPal. No se cobró nada.' });
      await onChanged();
    } finally {
      setBusy(false);
    }
  };

  const startDatafast = async () => {
    // A card form already bound to the order is reopened as it is; only a new
    // one needs the buyer's document and address.
    const buyer = payment?.rail === 'datafast' ? undefined : await buyerPrompt.requestBuyer();
    if (payment?.rail !== 'datafast' && !buyer) return;
    setBusy(true); setNotice(null);
    try {
      const created = await Merch.createDatafastCheckout(orderId, token, buyer ?? undefined);
      setDatafast(created);
      setWidgetKey((current) => current + 1);
      await onChanged();
    } catch {
      setNotice({ severity: 'warning', text: en ? 'The card form could not be started. Nothing was charged.' : 'No pudimos iniciar el pago con tarjeta. No se cobró nada.' });
      await onChanged();
    } finally {
      setBusy(false);
    }
  };

  const returnUrl = typeof window === 'undefined' ? '' : new URL(`/tienda/orden/${encodeURIComponent(orderId)}`, window.location.origin).toString();
  const blocked = disabled || busy;
  if (rails.length === 0 && !notice && !busy && !paypalOrderId && !datafast) return null;
  return (
    <Stack spacing={1.5}>
      {notice && <Alert severity={notice.severity} role={notice.severity === 'error' ? 'alert' : 'status'}>{notice.text}</Alert>}
      {busy && datafastReturn && <Alert severity="info" role="status">{en ? 'Confirming your card payment…' : 'Confirmando tu pago con tarjeta…'}</Alert>}
      {rails.length > 0 && (payment?.rail === 'paypal' || payment?.rail === 'datafast') && <Alert severity="info" role="status">
        {payment.rail === 'paypal'
          ? (en
            ? 'You chose PayPal for this order, so it can only be paid with PayPal. If you do not finish, the order expires and you can place a new one.'
            : 'Elegiste PayPal para este pedido, así que solo se puede pagar con PayPal. Si no terminas el pago, el pedido vence y puedes hacer uno nuevo.')
          : (en
            ? 'You chose to pay this order by card with Datafast, so it can only be paid that way. If you do not finish, the order expires and you can place a new one.'
            : 'Elegiste pagar este pedido con tarjeta por Datafast, así que solo se puede pagar así. Si no terminas el pago, el pedido vence y puedes hacer uno nuevo.')}
      </Alert>}
      {rails.length > 0 && <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        {rails.includes('datafast') && <Button variant="outlined" disabled={blocked} onClick={() => void startDatafast()}>
          {en ? 'Card · Datafast' : 'Tarjeta · Datafast'}
        </Button>}
        {rails.includes('paypal') && <Button variant="outlined" disabled={blocked} onClick={() => void startPaypal()}>
          {en ? 'Pay with PayPal' : 'Pagar con PayPal'}
        </Button>}
      </Stack>}
      {buyerPrompt.dialog}
      <Dialog open={Boolean(datafast)} onClose={() => setDatafast(null)} maxWidth="xs" fullWidth>
        <DialogTitle>{en ? 'Pay by card with Datafast' : 'Pagar con tarjeta por Datafast'}</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1.5}>
            <Alert severity="info">{en
              ? 'Complete the payment in the secure form. Your order is paid once we confirm it with Datafast.'
              : 'Completa el pago en el formulario seguro. Tu pedido queda pagado cuando lo confirmemos con Datafast.'}</Alert>
            {datafast && returnUrl && <Box key={widgetKey} sx={{ minHeight: 360 }}>
              <form action={returnUrl} className="paymentWidgets" data-brands="VISA MASTER DINERS AMEX DISCOVER" />
            </Box>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setWidgetKey((current) => current + 1)}>{en ? 'Reload' : 'Recargar'}</Button>
          <Button color="inherit" onClick={() => setDatafast(null)}>{en ? 'Close' : 'Cerrar'}</Button>
        </DialogActions>
      </Dialog>
      <Dialog open={Boolean(paypalOrderId)} onClose={() => setPaypalOrderId(null)} maxWidth="xs" fullWidth>
        <DialogTitle>{en ? 'Pay with PayPal' : 'Pagar con PayPal'}</DialogTitle>
        <DialogContent dividers>
          <Stack spacing={1.5}>
            <Alert severity="info">{en
              ? 'Complete the payment with PayPal. Your order is paid once we confirm it with PayPal.'
              : 'Completa el pago con PayPal. Tu pedido queda pagado cuando lo confirmemos con PayPal.'}</Alert>
            <Box ref={setPaypalContainer} sx={{ minHeight: 48 }} />
          </Stack>
        </DialogContent>
        <DialogActions><Button color="inherit" onClick={() => setPaypalOrderId(null)}>{en ? 'Close' : 'Cerrar'}</Button></DialogActions>
      </Dialog>
    </Stack>
  );
}
