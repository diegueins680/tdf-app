import { contests } from '../features/contests/contest';
import { isPastEvent } from './eventDiscoveryFilters';
import PaymentMethodChoices, { PaymentMethodButton } from '../components/payments/PaymentMethodChoices';
import PaymentAlternativesNotice from '../components/payments/PaymentAlternativesNotice';
import MarkdownText from '../components/MarkdownText';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Checkbox,
  Chip,
  IconButton,
  InputAdornment,
  CircularProgress,
  Container,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  FormControlLabel,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import OpenInNewIcon from '@mui/icons-material/OpenInNew';
import RemoveIcon from '@mui/icons-material/Remove';
import { useQuery, useQueryClient } from '@tanstack/react-query';
import { useEffect, useMemo, useRef, useState } from 'react';
import { Link as RouterLink, useLocation, useNavigate, useParams } from 'react-router-dom';

import {
  EventTickets,
  type PublicEventTicketCheckout,
  type PublicEventTicketCheckoutRequest,
} from '../api/eventTickets';
import type { DatafastCheckoutDTO } from '../api/types';
import HostedProviderCheckout from '../components/payments/HostedProviderCheckout';
import TicketBankTransferPanel from '../components/payments/TicketBankTransferPanel';
import TicketCredentialQR from '../components/TicketCredentialQR';
import { LegalDisclosure } from '../components/legal/LegalDisclosure';
import MobilePromo from '../mobile/MobilePromo';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { useMetaTags } from '../hooks/useMetaTags';
import { useSession } from '../session/SessionContext';
import { sessionContactDefaults } from '../session/sessionContactDefaults';
import { env } from '../utils/env';
import { useTicketFunnel } from '../analytics/useTicketFunnel';
import { findExternalTicketLink, localizeTicketUnavailableReason } from '../utils/externalTicketing';
import { useDatafastBuyerPrompt } from '../components/payments/DatafastBuyerFields';
import { datafastWidgetOptions } from '../components/payments/datafastWidgetOptions';

const makeIdempotencyKey = (): string => {
  if (typeof crypto !== 'undefined' && typeof crypto.randomUUID === 'function') {
    return `event-ticket-checkout-${crypto.randomUUID()}`;
  }
  return `event-ticket-checkout-${Date.now()}-${Math.random().toString(16).slice(2)}`;
};

const lookupStorageKey = (eventId: number, orderId: number) =>
  `tdf:event-ticket-checkout:${eventId}:${orderId}`;

const percentage = (basisPoints: number, locale: string): string =>
  new Intl.NumberFormat(locale, {
    style: 'percent',
    minimumFractionDigits: 0,
    maximumFractionDigits: 2,
  }).format(basisPoints / 10_000);

// Mirrors the server's order arithmetic (half-up basis points; additive tax
// applies to face value plus buyer fee) for a face-value order without a
// promotional discount. The server total shown before payment is authoritative.
const roundBasisPoints = (amountMinor: number, basisPoints: number): number =>
  Math.floor((amountMinor * basisPoints + 5000) / 10_000);
const estimateTicketTotal = (
  faceValueMinor: number,
  policy: { buyerFeeBps: number; taxBps: number; taxIncluded?: boolean | null },
): { buyerFeeMinor: number; taxMinor: number; totalMinor: number } | null => {
  if (!Number.isSafeInteger(faceValueMinor) || faceValueMinor <= 0) return null;
  const buyerFeeMinor = roundBasisPoints(faceValueMinor, policy.buyerFeeBps);
  const taxMinor = policy.taxIncluded ? 0 : roundBasisPoints(faceValueMinor + buyerFeeMinor, policy.taxBps);
  const totalMinor = faceValueMinor + buyerFeeMinor + taxMinor;
  return Number.isSafeInteger(totalMinor) ? { buyerFeeMinor, taxMinor, totalMinor } : null;
};

const saveLookupToken = (eventId: number, orderId: number, token: string) => {
  try {
    window.localStorage.setItem(lookupStorageKey(eventId, orderId), token);
  } catch {
    // The live response remains usable if browser storage is unavailable.
  }
};

// The confirmation email links to the order with its key after "#acceso=". A
// fragment is not sent with the page request, and analytics drops it; the page
// keeps the key like one from a purchase on this device and clears the address.
const emailedLookupToken = (hash: string): string | null =>
  /^#acceso=([0-9a-f]{64})$/.exec(hash)?.[1] ?? null;

const loadLookupToken = (eventId: number, orderId: number): string | null => {
  try {
    return window.localStorage.getItem(lookupStorageKey(eventId, orderId));
  } catch {
    return null;
  }
};

export default function PublicEventTicketsPage() {
  const params = useParams<{ eventId: string; orderId?: string }>();
  const eventId = Number(params.eventId);
  const routeOrderId = params.orderId ? Number(params.orderId) : null;
  const validEventId = Number.isSafeInteger(eventId) && eventId > 0;
  const validOrderId = routeOrderId == null
    || (Number.isSafeInteger(routeOrderId) && routeOrderId > 0);
  const location = useLocation();
  const trackFunnel = useTicketFunnel();
  const navigate = useNavigate();
  const { locale, timezone } = useLocalePreferences();
  const english = locale.toLowerCase().startsWith('en');
  const datafastBuyerPrompt = useDatafastBuyerPrompt(english);
  const checkoutPrefill = useMemo(() => new URLSearchParams(location.search), [location.search]);
  const prefilledTierId = checkoutPrefill.get('tierId') ?? '';
  const prefilledQuantity = checkoutPrefill.get('quantity') ?? '1';
  const [tierId, setTierId] = useState(() =>
    /^[1-9]\d*$/.test(prefilledTierId) ? prefilledTierId : '');
  const [quantity, setQuantity] = useState(() => {
    const parsed = Number(prefilledQuantity);
    return Number.isSafeInteger(parsed) && parsed >= 1 && parsed <= 10 ? String(parsed) : '1';
  });
  // A signed-in buyer does not retype what the account already knows; both
  // fields stay editable.
  const { session } = useSession();
  const [buyerName, setBuyerName] = useState(() => sessionContactDefaults(session).name);
  const [buyerEmail, setBuyerEmail] = useState(() => sessionContactDefaults(session).email);
  const [buyerPhone, setBuyerPhone] = useState('');
  const [promoCode, setPromoCode] = useState('');
  const [extrasOpen, setExtrasOpen] = useState(false);
  const [billingIdType, setBillingIdType] = useState<'consumidor_final' | 'cedula' | 'ruc' | 'pasaporte'>('consumidor_final');
  const [billingIdNumber, setBillingIdNumber] = useState('');
  const [billingName, setBillingName] = useState('');
  const [termsAccepted, setTermsAccepted] = useState(false);
  // Separate, unticked consent for tiers that require it (a jam's musician ticket).
  const [recordingConsentAccepted, setRecordingConsentAccepted] = useState(false);
  const [checkout, setCheckout] = useState<PublicEventTicketCheckout | null>(null);
  const [submitting, setSubmitting] = useState(false);
  const [paymentBusy, setPaymentBusy] = useState(false);
  const [hostedPaymentLocked, setHostedPaymentLocked] = useState(false);
  const [attemptedPaymentMethod, setAttemptedPaymentMethod] = useState<string | null>(null);
  // The order on screen could not be refreshed: its payment methods may be stale,
  // so none is offered until the server answers again.
  const [lookupFailed, setLookupFailed] = useState(false);
  // A provider may have taken a payment the server could not confirm. Reading
  // the order again does not ask the provider, so only a paid order clears this.
  const [paymentUnconfirmed, setPaymentUnconfirmed] = useState(false);
  const orderStale = lookupFailed || paymentUnconfirmed;
  const flaggedOrder = useRef<string | null>(null);
  const [message, setMessage] = useState<string | null>(null);
  // Quantity problems are shown on the quantity field, not in the general alert.
  const [quantityError, setQuantityError] = useState<string | null>(null);
  const [fieldErrors, setFieldErrors] = useState<Partial<Record<'name' | 'email' | 'billingId' | 'billingName', string>>>({});
  const checkoutForm = useRef<HTMLFormElement | null>(null);
  const [validationAttempt, setValidationAttempt] = useState(0);

  useEffect(() => {
    checkoutForm.current?.querySelector<HTMLInputElement>('[aria-invalid="true"]')?.focus();
  }, [validationAttempt]);
  const [lookupRevision, setLookupRevision] = useState(0);
  const idempotency = useRef<{ fingerprint: string; key: string } | null>(null);
  const liveLookup = useRef<{ eventId: number; orderId: number; token: string } | null>(null);
  const [datafastCheckout, setDatafastCheckout] = useState<DatafastCheckoutDTO | null>(null);
  const [datafastOpen, setDatafastOpen] = useState(false);
  const [datafastWidgetKey, setDatafastWidgetKey] = useState(0);
  const datafastFormRef = useRef<HTMLDivElement | null>(null);
  const [paypalReady, setPaypalReady] = useState(false);
  const [paypalOpen, setPaypalOpen] = useState(false);
  const [paypalOrderId, setPaypalOrderId] = useState<string | null>(null);
  const [paypalButtonContainer, setPaypalButtonContainer] = useState<HTMLDivElement | null>(null);
  const paypalClientId = env.read('VITE_PAYPAL_CLIENT_ID') ?? '';

  const queryClient = useQueryClient();
  const storefront = useQuery({
    queryKey: ['public-event-ticket-storefront', eventId],
    queryFn: () => EventTickets.getStorefront(eventId),
    enabled: validEventId,
    retry: false,
  });
  const pastEvent = storefront.data && isPastEvent({
    eventStart: storefront.data.startsAt, eventEnd: storefront.data.endsAt,
  }, Date.now());
  const externalTickets = useMemo(() => findExternalTicketLink(storefront.data?.description), [storefront.data?.description]);

  useEffect(() => {
    if (tierId && storefront.data?.tiers.some((tier) => String(tier.tierId) === tierId)) return;
    const firstTier = storefront.data?.tiers[0];
    if (firstTier) setTierId(String(firstTier.tierId));
  }, [storefront.data?.tiers, tierId]);

  // Consent belongs to the tier and wording it was given for; ask again if either changes.
  const recordingConsentVersion = storefront.data?.recordingConsent?.consentVersion;
  useEffect(() => {
    setRecordingConsentAccepted(false);
  }, [tierId, recordingConsentVersion]);

  useEffect(() => {
    const selected = storefront.data?.tiers.find((tier) => String(tier.tierId) === tierId);
    const count = Number(quantity);
    if (routeOrderId != null || checkout || !storefront.data?.checkoutAvailable || !selected || !Number.isSafeInteger(count)
        || count < 1 || count > selected.remaining || count > (storefront.data.policy?.maxTicketsPerOrder ?? 100)) return;
    trackFunnel('ticket_selected', { eventId, tierId: selected.tierId, quantity: count });
  }, [checkout, eventId, quantity, routeOrderId, storefront.data, tierId, trackFunnel]);

  useEffect(() => {
    if (checkout?.paymentStatus !== 'paid') return;
    const observation = { eventId: checkout.eventId, quantity: checkout.quote.quantity,
      privateScope: `order:${checkout.orderId}` };
    trackFunnel('payment_completed', observation);
    if (checkout.fulfillmentStatus === 'issued' && checkout.tickets.some((ticket) => ticket.status === 'issued')) {
      trackFunnel('ticket_issued', observation);
      trackFunnel('ticket_opened', observation);
    }
  }, [checkout, trackFunnel]);

  const checkoutLookupToken = useMemo(() => {
    if (!checkout) return null;
    const live = liveLookup.current;
    return checkout.lookupToken
      ?? (live?.eventId === checkout.eventId && live.orderId === checkout.orderId ? live.token : null)
      ?? loadLookupToken(checkout.eventId, checkout.orderId);
  }, [checkout]);

  useEffect(() => {
    if (!validEventId || !validOrderId || routeOrderId == null) return;
    let active = true;
    // A refresh of the same order keeps the receipt already on screen: a failed
    // request must not take an issued ticket away from a buyer at the door.
    setCheckout((current) => (
      current?.eventId === eventId && current.orderId === routeOrderId ? current : null));
    // Stale and unconfirmed-payment flags describe one order; another order
    // starts without them.
    const orderKey = `${eventId}:${routeOrderId}`;
    if (flaggedOrder.current !== orderKey) {
      flaggedOrder.current = orderKey;
      setLookupFailed(false);
      setPaymentUnconfirmed(false);
    }
    const emailed = emailedLookupToken(location.hash);
    if (emailed) {
      liveLookup.current = { eventId, orderId: routeOrderId, token: emailed };
      saveLookupToken(eventId, routeOrderId, emailed);
      navigate(`${location.pathname}${location.search}`, { replace: true });
    }
    const live = liveLookup.current;
    const token = live?.eventId === eventId && live.orderId === routeOrderId
      ? live.token : loadLookupToken(eventId, routeOrderId);
    if (!token) {
      setPaymentBusy(false);
      setMessage(english
        ? 'Open this order from the link in your confirmation email, or in the browser where you bought your tickets.'
        : 'Abre esta orden desde el enlace de tu correo de confirmación o en el navegador donde compraste tus entradas.');
      return;
    }
    const query = new URLSearchParams(location.search);
    const resourcePath = query.get('resourcePath') ?? query.get('id');
    setPaymentBusy(true);
    setMessage(null);
    const request = resourcePath
      ? EventTickets.confirmDatafastStatus(eventId, routeOrderId, resourcePath, token)
      : EventTickets.getCheckout(eventId, routeOrderId, token);
    request
      .then((response) => {
        if (!active) return;
        setCheckout(response);
        setLookupFailed(false);
        if (response.paymentStatus === 'paid') setPaymentUnconfirmed(false);
        if (resourcePath) navigate(location.pathname, { replace: true });
      })
      .catch(() => {
        if (active) setLookupFailed(true);
        // A provider return that could not be reconciled is not a plain read.
        if (active && resourcePath) setPaymentUnconfirmed(true);
        if (active) setMessage(english
          ? 'We could not load your order. Check your connection and try again. Do not buy or pay again.'
          : 'No pudimos cargar tu orden. Revisa tu conexión e inténtalo de nuevo. No vuelvas a comprar ni a pagar.');
      })
      .finally(() => { if (active) setPaymentBusy(false); });
    return () => { active = false; };
  }, [english, eventId, location.hash, location.pathname, location.search, lookupRevision, navigate, routeOrderId, validEventId, validOrderId]);

  const title = storefront.data?.title ?? (english ? 'Event tickets' : 'Entradas para eventos');
  const description = storefront.data?.description
    ?? (english ? 'Secure guest ticket checkout from TDF Records.' : 'Checkout seguro de entradas de TDF Records.');
  useMetaTags({
    title,
    description,
    canonical: validEventId && typeof window !== 'undefined'
      ? `${window.location.origin}/eventos/${eventId}` : undefined,
    ogType: 'website',
    // The event detail is the discovery page. Checkout/receipt routes must not
    // advertise face value as the final price or stock as verified payment access.
    robots: 'noindex,follow',
  });

  const money = (minor: number, currency: string) => new Intl.NumberFormat(locale, {
    style: 'currency',
    currency,
  }).format(minor / 100);
  const date = (value: string) => new Intl.DateTimeFormat(locale, {
    dateStyle: 'full',
    timeStyle: 'short',
    timeZone: storefront.data?.timezone ?? timezone,
  }).format(new Date(value));

  const handleCreateCheckout = async () => {
    if (!storefront.data?.checkoutAvailable) return;
    setValidationAttempt((attempt) => attempt + 1);
    if (!termsAccepted) {
      setMessage(english
        ? 'Accept the event terms to continue.'
        : 'Acepta los términos del evento para continuar.');
      return;
    }
    const selectedTierId = Number(tierId);
    const selectedQuantity = Number(quantity);
    if (!Number.isSafeInteger(selectedTierId) || selectedTierId <= 0
        || !Number.isSafeInteger(selectedQuantity) || selectedQuantity <= 0) {
      setQuantityError(english ? 'Choose a valid ticket and quantity.' : 'Elige una entrada y cantidad válidas.');
      return;
    }
    const maximumQuantity = storefront.data.policy?.maxTicketsPerOrder ?? 100;
    if (selectedQuantity > maximumQuantity) {
      setQuantityError(english
        ? `You can buy up to ${maximumQuantity} tickets per order.`
        : `Puedes comprar hasta ${maximumQuantity} entradas por orden.`);
      return;
    }
    const chosenTier = storefront.data.tiers.find((tier) => tier.tierId === selectedTierId);
    if (!chosenTier || selectedQuantity > chosenTier.remaining) {
      setQuantityError(english ? 'There are not enough tickets left. Choose a smaller quantity.' : 'No quedan suficientes entradas. Elige una cantidad menor.');
      return;
    }
    const consentRequired = chosenTier.recordingConsentRequired === true;
    const consent = storefront.data.recordingConsent;
    if (consentRequired && (!consent || !recordingConsentAccepted)) {
      setMessage(english
        ? 'Accept the recording authorization to buy this ticket.'
        : 'Acepta la autorización de grabación para comprar esta entrada.');
      return;
    }
    setQuantityError(null);
    const errors: typeof fieldErrors = {};
    if (!buyerName.trim()) errors.name = english ? 'Enter your full name.' : 'Ingresa tu nombre completo.';
    if (!/^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(buyerEmail.trim())) {
      errors.email = english ? 'Enter a valid email to receive your tickets.' : 'Ingresa un correo válido para recibir tus entradas.';
    }
    if (storefront.data.policy?.taxInvoiceIssued && billingIdType !== 'consumidor_final') {
      if (!billingIdNumber.trim()) errors.billingId = english ? 'Enter the invoice ID number.' : 'Ingresa la identificación para tu factura.';
      if (!billingName.trim()) errors.billingName = english ? 'Enter the name or business name for your invoice.' : 'Ingresa el nombre o razón social para tu factura.';
    }
    setFieldErrors(errors);
    if (Object.keys(errors).length > 0) return;
    const payload: PublicEventTicketCheckoutRequest = {
      tierId: selectedTierId,
      quantity: selectedQuantity,
      buyerName: buyerName.trim(),
      buyerEmail: buyerEmail.trim(),
      ...(buyerPhone.trim() ? { buyerPhone: buyerPhone.trim() } : {}),
      ...(promoCode.trim() ? { promoCode: promoCode.trim() } : {}),
      termsAccepted,
      ...(consentRequired && consent ? { recordingConsentVersion: consent.consentVersion } : {}),
      ...(storefront.data.policy?.taxInvoiceIssued
        ? {
          billingIdType,
          ...(billingIdType !== 'consumidor_final'
            ? { billingIdNumber: billingIdNumber.trim(), billingName: billingName.trim() }
            : {}),
        }
        : {}),
    };
    const fingerprint = JSON.stringify(payload);
    if (idempotency.current?.fingerprint !== fingerprint) {
      idempotency.current = { fingerprint, key: makeIdempotencyKey() };
    }
    trackFunnel('checkout_started', { eventId, tierId: selectedTierId, quantity: selectedQuantity,
      hasPromotion: Boolean(promoCode.trim()), privateScope: idempotency.current.key });
    setSubmitting(true);
    setMessage(null);
    try {
      let checkoutKey = idempotency.current.key;
      if (chosenTier.code.toLowerCase() === 'contest-registration') {
        const search = new URLSearchParams(location.search);
        const edition = search.get('concurso');
        if (!edition || selectedQuantity !== 1 || promoCode.trim()) {
          setMessage('Inicia la inscripción desde tu candidatura. Se admite una inscripción por proyecto.');
          return;
        }
        const entries = (await contests.desk(edition)).entries;
        const entry = entries.find(item => item.id === Number(search.get('candidatura')) && item.checkoutKey);
        if (!entry?.checkoutKey) { setMessage('Abre tu candidatura para continuar el pago.'); return; }
        checkoutKey = entry.checkoutKey;
      }
      const response = await EventTickets.createCheckout(
        eventId,
        payload,
        checkoutKey,
      );
      if (!response.lookupToken) throw new Error('Secure lookup token missing');
      liveLookup.current = { eventId: response.eventId, orderId: response.orderId, token: response.lookupToken };
      saveLookupToken(response.eventId, response.orderId, response.lookupToken);
      setCheckout(response);
      navigate(`/eventos/${response.eventId}/orden/${response.orderId}`, { replace: false });
    } catch {
      // The organizer can start requiring the recording authorization, or change
      // its wording, while this page is open. Reload the ticket details so the
      // buyer can review the current text instead of retrying the same request.
      // A failed reload keeps the form and everything the buyer typed.
      const latest = await EventTickets.getStorefront(eventId).catch(() => null);
      if (latest) queryClient.setQueryData(['public-event-ticket-storefront', eventId], latest);
      const latestTier = latest?.tiers.find((tier) => tier.tierId === selectedTierId);
      if (latestTier?.recordingConsentRequired === true
          && latest?.recordingConsent?.consentVersion !== payload.recordingConsentVersion) {
        setRecordingConsentAccepted(false);
        setMessage(english
          ? 'This ticket now requires a recording authorization. You have not been charged. Review it and accept it to continue.'
          : 'Esta entrada ahora requiere una autorización de grabación. No se te cobró nada. Revísala y acéptala para continuar.');
        return;
      }
      setMessage(english
        ? 'We could not reserve these tickets. You have not been charged. Try again.'
        : 'No pudimos reservar estas entradas. No se te cobró nada. Inténtalo de nuevo.');
    } finally {
      setSubmitting(false);
    }
  };

  const handleDatafast = async () => {
    setAttemptedPaymentMethod('datafast');
    if (!checkout || !checkoutLookupToken) return;
    const buyer = await datafastBuyerPrompt.requestBuyer();
    if (!buyer) return;
    setPaymentBusy(true);
    setMessage(null);
    try {
      const provider = await EventTickets.createDatafastCheckout(
        checkout.eventId,
        checkout.orderId,
        checkoutLookupToken,
        buyer,
      );
      trackFunnel('payment_initiated', { eventId: checkout.eventId, quantity: checkout.quote.quantity,
        provider: 'datafast', privateScope: `order:${checkout.orderId}` });
      setDatafastCheckout(provider);
      setDatafastOpen(true);
      setDatafastWidgetKey((current) => current + 1);
    } catch {
      setMessage(english
        ? 'Datafast could not be started. The order remains unpaid.'
        : 'No pudimos iniciar Datafast. La orden sigue sin pago confirmado.');
    } finally {
      setPaymentBusy(false);
    }
  };

  const handlePaypal = async () => {
    setAttemptedPaymentMethod('paypal');
    if (!checkout || !checkoutLookupToken || !paypalClientId) return;
    setPaymentBusy(true);
    setMessage(null);
    try {
      const provider = await EventTickets.createPaypalOrder(
        checkout.eventId,
        checkout.orderId,
        checkoutLookupToken,
      );
      trackFunnel('payment_initiated', { eventId: checkout.eventId, quantity: checkout.quote.quantity,
        provider: 'paypal', privateScope: `order:${checkout.orderId}` });
      setPaypalOrderId(provider.pcPaypalOrderId);
      setPaypalOpen(true);
    } catch {
      setMessage(english
        ? 'PayPal could not be started. The order remains unpaid.'
        : 'No pudimos iniciar PayPal. La orden sigue sin pago confirmado.');
    } finally {
      setPaymentBusy(false);
    }
  };

  const handleBankTransfer = async () => {
    setAttemptedPaymentMethod('bank_transfer');
    if (!checkout || !checkoutLookupToken) return;
    setPaymentBusy(true);
    setMessage(null);
    try {
      const response = await EventTickets.selectBankTransfer(
        checkout.eventId,
        checkout.orderId,
        checkoutLookupToken,
      );
      trackFunnel('payment_initiated', { eventId: checkout.eventId, quantity: checkout.quote.quantity,
        provider: 'bank_transfer', privateScope: `order:${checkout.orderId}` });
      setCheckout(response);
    } catch {
      setMessage(english
        ? 'Bank transfer could not be selected. The order remains unpaid.'
        : 'No pudimos seleccionar la transferencia bancaria. La orden sigue sin pago confirmado.');
    } finally {
      setPaymentBusy(false);
    }
  };

  const handleBankTransferEvidence = async (reference: string, receipt?: File) => {
    if (!checkout || !checkoutLookupToken) return;
    setPaymentBusy(true);
    setMessage(null);
    try {
      setCheckout(await EventTickets.submitBankTransferEvidence(
        checkout.eventId,
        checkout.orderId,
        reference,
        checkoutLookupToken,
        ...(receipt ? [receipt] as const : []),
      ));
    } catch {
      setMessage(english
        ? 'We could not record your transfer reference. Nothing is shown as paid.'
        : 'No pudimos registrar la referencia de tu transferencia. No mostramos nada como pagado.');
    } finally {
      setPaymentBusy(false);
    }
  };

  useEffect(() => {
    if (!datafastOpen || !datafastCheckout || typeof window === 'undefined') return;
    if (datafastFormRef.current) datafastFormRef.current.innerHTML = '';
    window.wpwlOptions = datafastWidgetOptions(english ? 'en' : 'es');
    const script = document.createElement('script');
    script.src = datafastCheckout.dcWidgetUrl;
    script.async = true;
    script.onerror = () => {
      setAttemptedPaymentMethod('datafast');
      setMessage(english
      ? 'The hosted Datafast form did not load. No payment was confirmed.'
      : 'El formulario alojado de Datafast no cargó. No se confirmó ningún pago.');
    };
    document.body.appendChild(script);
    return () => script.remove();
  }, [datafastCheckout, datafastOpen, datafastWidgetKey, english]);

  useEffect(() => {
    if (orderStale || !checkout?.paymentMethods.includes('paypal') || !paypalClientId || typeof window === 'undefined') return;
    if (window.paypal) {
      setPaypalReady(true);
      return;
    }
    const script = document.createElement('script');
    script.src = `https://www.paypal.com/sdk/js?client-id=${encodeURIComponent(paypalClientId)}&currency=${encodeURIComponent(checkout.quote.currency)}`;
    script.async = true;
    script.onload = () => setPaypalReady(true);
    script.onerror = () => {
      setAttemptedPaymentMethod('paypal');
      setMessage(english
      ? 'PayPal did not load. No payment was confirmed.'
      : 'PayPal no cargó. No se confirmó ningún pago.');
    };
    document.body.appendChild(script);
    return () => script.remove();
  }, [checkout?.paymentMethods, checkout?.quote.currency, english, orderStale, paypalClientId]);

  useEffect(() => {
    if (!paypalOpen || !paypalReady || !paypalOrderId || !checkout || !checkoutLookupToken
        || !paypalButtonContainer || typeof window === 'undefined' || !window.paypal) return;
    paypalButtonContainer.innerHTML = '';
    const buttons = window.paypal.Buttons({
      createOrder: () => paypalOrderId,
      onApprove: async (data) => {
        if (data.orderID !== paypalOrderId) {
          setMessage(english
            ? 'PayPal returned a different reference. Nothing was captured.'
            : 'PayPal devolvió otra referencia. No se capturó ningún pago.');
          return;
        }
        setPaymentBusy(true);
        try {
          const response = await EventTickets.capturePaypalOrder(
            checkout.eventId,
            checkout.orderId,
            paypalOrderId,
            checkoutLookupToken,
          );
          setCheckout(response);
          setPaypalOpen(false);
          setPaypalOrderId(null);
          setMessage(response.paymentStatus === 'paid' ? null : (english
            ? 'PayPal returned, but the server has not confirmed payment.'
            : 'PayPal respondió, pero el servidor todavía no confirmó el pago.'));
        } catch {
          // PayPal may have taken the payment even though the server could not
          // confirm it: offer no other rail until the order is read again.
          setPaymentUnconfirmed(true);
          setPaypalOpen(false);
          setPaypalOrderId(null);
          setMessage(english
            ? 'The server could not verify PayPal. The ticket is not shown as paid.'
            : 'El servidor no pudo verificar PayPal. No mostramos la entrada como pagada.');
        } finally {
          setPaymentBusy(false);
        }
      },
      onCancel: () => setMessage(english
        ? 'PayPal was cancelled. The order remains unpaid.'
        : 'Cancelaste PayPal. La orden sigue sin pago confirmado.'),
      onError: () => setMessage(english
        ? 'PayPal did not complete. No payment was confirmed.'
        : 'PayPal no completó la operación. No se confirmó ningún pago.'),
    });
    void buttons.render(paypalButtonContainer);
    return () => buttons.close?.();
  }, [checkout, checkoutLookupToken, english, paypalButtonContainer, paypalOpen, paypalOrderId, paypalReady]);

  if (!validEventId || !validOrderId) {
    return <Container sx={{ py: 8 }}><Alert severity="error">Invalid event or order.</Alert></Container>;
  }
  // Receipt access is authorized by the order capability, independently of the
  // public sales lifecycle. Closing sales must not hide an issued admission QR.
  if (routeOrderId != null && (checkout?.eventId !== eventId || checkout.orderId !== routeOrderId)) {
    return <Container maxWidth="md" sx={{ py: 8 }}>
      <Stack spacing={2}>
        <Typography component="h1" variant="h4">{english ? 'Your ticket order' : 'Tu orden de entradas'}</Typography>
        {message ? <>
          <Alert severity="warning">{message}</Alert>
          <Button onClick={() => setLookupRevision((revision) => revision + 1)}>{english ? 'Try again' : 'Intentar de nuevo'}</Button>
        </> : <CircularProgress aria-label={english ? 'Loading order' : 'Cargando orden'} />}
      </Stack>
    </Container>;
  }
  if (routeOrderId == null && storefront.isLoading) {
    return <Stack minHeight="60vh" alignItems="center" justifyContent="center"><CircularProgress /></Stack>;
  }
  if (routeOrderId == null && (storefront.isError || !storefront.data)) {
    return <Container sx={{ py: 8 }}><Alert severity="error">{english
      ? 'This event ticket storefront is not available.'
      : 'La boletería de este evento no está disponible.'}</Alert></Container>;
  }

  const selectedTier = storefront.data?.tiers.find((tier) => String(tier.tierId) === tierId);
  const selectedTierNeedsConsent = selectedTier?.recordingConsentRequired === true;
  const recordingConsent = storefront.data?.recordingConsent ?? null;
  const quantityLimit = Math.min(storefront.data?.policy?.maxTicketsPerOrder ?? 100, selectedTier?.remaining ?? 1);
  const stepQuantity = (delta: number) => {
    const current = Number(quantity);
    const next = (Number.isSafeInteger(current) ? current : 1) + delta;
    setQuantity(String(Math.max(1, Math.min(quantityLimit, next))));
  };
  // The hint states what this buyer can actually take: the order limit or the stock left, whichever is lower.
  const quantityHint = Math.max(1, quantityLimit);
  const chosenQuantity = Number(quantity);
  const estimate = selectedTier && storefront.data?.policy && Number.isSafeInteger(chosenQuantity) && chosenQuantity >= 1
    ? estimateTicketTotal(selectedTier.unitPriceMinor * chosenQuantity, storefront.data.policy)
    : null;
  const subtotalLabel = selectedTier && Number.isSafeInteger(chosenQuantity) && chosenQuantity >= 1
    ? `${chosenQuantity} × ${money(selectedTier.unitPriceMinor, selectedTier.currency)} = ${money(selectedTier.unitPriceMinor * chosenQuantity, selectedTier.currency)}`
    : null;
  const paid = checkout?.paymentStatus === 'paid';
  const offeredPaymentMethods = orderStale ? [] : (checkout?.paymentMethods ?? []);
  const legacyPaymentMethods = !paid && (offeredPaymentMethods.includes('datafast') || offeredPaymentMethods.includes('paypal') || (offeredPaymentMethods.includes('bank_transfer') && !checkout?.bankTransfer)) ? (<>
                        {offeredPaymentMethods.includes('datafast') && <PaymentMethodButton disabled={paymentBusy || hostedPaymentLocked} onClick={() => void handleDatafast()}>{english ? 'Card · Datafast' : 'Tarjeta · Datafast'}</PaymentMethodButton>}
                        {offeredPaymentMethods.includes('paypal') && <PaymentMethodButton disabled={paymentBusy || hostedPaymentLocked || !paypalClientId || !paypalReady} onClick={() => void handlePaypal()}>PayPal</PaymentMethodButton>}
                        {offeredPaymentMethods.includes('bank_transfer') && !checkout?.bankTransfer && <PaymentMethodButton disabled={paymentBusy || hostedPaymentLocked} onClick={() => void handleBankTransfer()}>{english ? 'Bank transfer' : 'Transferencia bancaria'}</PaymentMethodButton>}
                    </>) : null;
  const issued = checkout?.fulfillmentStatus === 'issued';
  const datafastReturnUrl = checkout && typeof window !== 'undefined'
    ? new URL(`/eventos/${checkout.eventId}/orden/${checkout.orderId}`, window.location.origin).toString()
    : '';

  return (
    <Box sx={{ bgcolor: 'background.default', minHeight: '100vh', py: { xs: 4, md: 7 } }}>
      <Container maxWidth="md">
        <Stack spacing={3}>
          <Button component={RouterLink} to={`/eventos/${eventId}`} sx={{ alignSelf: 'flex-start' }}>
            {english ? 'Back to event' : 'Volver al evento'}
          </Button>
          {storefront.data ? <Stack direction="row" spacing={2} alignItems="center">
            {storefront.data.imageUrl && (
              <Box
                component="img"
                src={storefront.data.imageUrl}
                alt={english ? `${storefront.data.title} artwork` : `Arte de ${storefront.data.title}`}
                loading="eager"
                sx={{ display: 'block', width: 72, height: 72, flexShrink: 0, objectFit: 'cover', borderRadius: 2, bgcolor: 'grey.900' }}
              />
            )}
            <Box sx={{ minWidth: 0 }}>
              <Typography component="h1" variant="h5" fontWeight={900}>{storefront.data.title}</Typography>
              <Typography color="text.secondary">
                {date(storefront.data.startsAt)}{storefront.data.venueName ? ` · ${storefront.data.venueName}` : ''}
              </Typography>
            </Box>
          </Stack> : <Typography component="h1" variant="h4">{english ? 'Your ticket order' : 'Tu orden de entradas'}</Typography>}

          {!checkout && storefront.data && !storefront.data.checkoutAvailable && !pastEvent && (
            <Card variant="outlined" data-testid="ticket-checkout-unavailable">
              <CardContent>
                <Stack spacing={2}>
                  <Typography variant="h5" fontWeight={800}>{english ? 'Tickets' : 'Entradas'}</Typography>
                  <Alert severity="info">{localizeTicketUnavailableReason(storefront.data.unavailableReason, english)}</Alert>
                  {externalTickets ? (
                    <>
                      <Typography color="text.secondary">{english
                        ? `Tickets for this event are sold by ${externalTickets.vendor ?? 'the organizer'}.`
                        : `Las entradas de este evento se venden en ${externalTickets.vendor ?? 'la página del organizador'}.`}</Typography>
                      <Button
                        variant="contained"
                        href={externalTickets.url}
                        target="_blank"
                        rel="noopener noreferrer"
                        endIcon={<OpenInNewIcon />}
                        sx={{ alignSelf: 'flex-start' }}
                      >
                        {english
                          ? `Buy tickets on ${externalTickets.vendor ?? 'the official site'}`
                          : `Comprar entradas en ${externalTickets.vendor ?? 'la venta oficial'}`}
                      </Button>
                    </>
                  ) : (
                    <Typography color="text.secondary">{english
                      ? 'Check the event description or the organizer for where tickets are sold.'
                      : 'Revisa la descripción del evento o consulta al organizador para saber dónde se venden.'}</Typography>
                  )}
                </Stack>
              </CardContent>
            </Card>
          )}

          {!checkout && storefront.data?.checkoutAvailable ? (
            <Card variant="outlined">
              <CardContent>
                <Stack spacing={2} component="form" ref={checkoutForm} noValidate onSubmit={(event) => { event.preventDefault(); void handleCreateCheckout(); }}>
                  <Typography variant="h5" fontWeight={800}>{english ? 'Choose tickets' : 'Elige tus entradas'}</Typography>
                  {storefront.data.tiers.length === 1 && selectedTier ? (
                    <Typography>
                      {selectedTier.name} · {money(selectedTier.unitPriceMinor, selectedTier.currency)} · {selectedTier.remaining} {english ? 'left' : 'disponibles'}
                    </Typography>
                  ) : (
                    <TextField select required label={english ? 'Ticket type' : 'Tipo de entrada'} value={tierId} onChange={(event) => setTierId(event.target.value)}>
                      {storefront.data.tiers.map((tier) => (
                        <MenuItem key={tier.tierId} value={String(tier.tierId)} disabled={tier.remaining <= 0}>
                          {tier.name} · {money(tier.unitPriceMinor, tier.currency)} · {tier.remaining} {english ? 'left' : 'disponibles'}
                        </MenuItem>
                      ))}
                    </TextField>
                  )}
                  <TextField required type="number" label={english ? 'Quantity' : 'Cantidad'} value={quantity} onChange={(event) => { setQuantity(event.target.value); setQuantityError(null); }}
                    error={Boolean(quantityError)}
                    inputProps={{ min: 1, max: quantityLimit, step: 1, style: { textAlign: 'center' } }}
                    sx={{ maxWidth: 220 }}
                    InputProps={{
                      startAdornment: (
                        <InputAdornment position="start">
                          <IconButton edge="start" aria-label={english ? 'One ticket fewer' : 'Una entrada menos'} disabled={!(Number(quantity) > 1)} onClick={() => stepQuantity(-1)}>
                            <RemoveIcon />
                          </IconButton>
                        </InputAdornment>
                      ),
                      endAdornment: (
                        <InputAdornment position="end">
                          <IconButton edge="end" aria-label={english ? 'One ticket more' : 'Una entrada más'} disabled={Number(quantity) >= quantityLimit} onClick={() => stepQuantity(1)}>
                            <AddIcon />
                          </IconButton>
                        </InputAdornment>
                      ),
                    }}
                    helperText={quantityError ?? (english
                      ? `Up to ${quantityHint} ${quantityHint === 1 ? 'ticket' : 'tickets'} per order.`
                      : `Hasta ${quantityHint} ${quantityHint === 1 ? 'entrada' : 'entradas'} por orden.`)}
                  />
                  {subtotalLabel && (
                    <Typography aria-live="polite" data-testid="ticket-subtotal">
                      <strong>{english ? 'Tickets' : 'Entradas'}: {subtotalLabel}</strong>
                      {storefront.data.policy && storefront.data.policy.buyerFeeBps > 0
                        ? ` + ${english ? 'buyer fee' : 'tarifa al comprador'} ${percentage(storefront.data.policy.buyerFeeBps, locale)}`
                        : ''}
                      {estimate && estimate.taxMinor > 0 && storefront.data.policy
                        ? ` + ${english ? 'tax' : 'impuesto'} ${percentage(storefront.data.policy.taxBps, locale)}`
                        : ''}
                      {'. '}
                      {estimate && selectedTier && (
                        <strong data-testid="ticket-estimated-total">
                          {english ? 'Estimated total' : 'Total estimado'}: {money(estimate.totalMinor, selectedTier.currency)}.{' '}
                        </strong>
                      )}
                      {english ? 'You will see the exact total before paying.' : 'Verás el total exacto antes de pagar.'}
                    </Typography>
                  )}
                  <TextField
                    required label={english ? 'Full name' : 'Nombre completo'} value={buyerName}
                    onChange={(event) => {
                      setBuyerName(event.target.value);
                      setFieldErrors((current) => ({ ...current, name: undefined }));
                    }}
                    error={Boolean(fieldErrors.name)} helperText={fieldErrors.name}
                    autoComplete="name" inputProps={{ maxLength: 160 }}
                  />
                  <TextField
                    required type="email" label={english ? 'Email' : 'Correo'} value={buyerEmail}
                    onChange={(event) => {
                      setBuyerEmail(event.target.value);
                      setFieldErrors((current) => ({ ...current, email: undefined }));
                    }}
                    error={Boolean(fieldErrors.email)} helperText={fieldErrors.email}
                    autoComplete="email" inputProps={{ maxLength: 254 }}
                  />
                  {extrasOpen || buyerPhone || promoCode ? (
                    <>
                      <TextField label={english ? 'Phone (optional)' : 'Teléfono (opcional)'} value={buyerPhone} onChange={(event) => setBuyerPhone(event.target.value)} inputProps={{ maxLength: 24 }} />
                      <TextField label={english ? 'Promo code (optional)' : 'Código promocional (opcional)'} value={promoCode} onChange={(event) => setPromoCode(event.target.value)} inputProps={{ maxLength: 50 }} />
                    </>
                  ) : (
                    <Button variant="text" onClick={() => setExtrasOpen(true)} sx={{ alignSelf: 'flex-start' }}>
                      {english ? 'Add a phone or promo code' : 'Agregar teléfono o código promocional'}
                    </Button>
                  )}
                  {storefront.data.policy?.taxInvoiceIssued && (
                    <Stack spacing={1.5} component="fieldset" sx={{ border: 0, p: 0, m: 0 }}>
                      <Typography component="legend" variant="subtitle2" fontWeight={800}>
                        {english ? 'Electronic invoice details' : 'Datos para tu factura electrónica'}
                      </Typography>
                      <TextField select label={english ? 'Invoice to' : 'Facturar a'} value={billingIdType}
                        onChange={(event) => {
                          setBillingIdType(event.target.value as typeof billingIdType);
                          setFieldErrors((current) => ({ ...current, billingId: undefined, billingName: undefined }));
                        }}
                        helperText={english
                          ? 'Final consumer is allowed up to USD 50. Above that, enter an ID.'
                          : 'Consumidor final se permite hasta USD 50. Sobre ese valor, ingresa una identificación.'}>
                        <MenuItem value="consumidor_final">{english ? 'Final consumer' : 'Consumidor final'}</MenuItem>
                        <MenuItem value="cedula">{english ? 'Ecuadorian ID (cédula)' : 'Cédula'}</MenuItem>
                        <MenuItem value="ruc">RUC</MenuItem>
                        <MenuItem value="pasaporte">{english ? 'Passport' : 'Pasaporte'}</MenuItem>
                      </TextField>
                      {billingIdType !== 'consumidor_final' && (
                        <>
                          <TextField required label={english ? 'ID number' : 'Número de identificación'} value={billingIdNumber}
                            onChange={(event) => {
                              setBillingIdNumber(event.target.value);
                              setFieldErrors((current) => ({ ...current, billingId: undefined }));
                            }}
                            error={Boolean(fieldErrors.billingId)} helperText={fieldErrors.billingId}
                            inputProps={{ maxLength: 20, inputMode: billingIdType === 'pasaporte' ? 'text' : 'numeric' }} />
                          <TextField required label={english ? 'Name or business name' : 'Nombre o razón social'} value={billingName}
                            onChange={(event) => {
                              setBillingName(event.target.value);
                              setFieldErrors((current) => ({ ...current, billingName: undefined }));
                            }}
                            error={Boolean(fieldErrors.billingName)} helperText={fieldErrors.billingName}
                            inputProps={{ maxLength: 300 }} />
                        </>
                      )}
                    </Stack>
                  )}
                  {storefront.data.policy ? (
                    <Alert severity="info">
                      <Stack spacing={0.75}>
                        <Typography variant="subtitle2" fontWeight={800}>
                          {english ? 'Ticket terms and fees' : 'Términos y tarifas de las entradas'}
                        </Typography>
                        <Typography variant="body2">
                          {english ? 'Buyer fee' : 'Tarifa al comprador'}: {percentage(storefront.data.policy.buyerFeeBps, locale)} ·{' '}
                          {storefront.data.policy.taxIncluded ? (english ? 'Included tax' : 'Impuesto incluido') : (english ? 'Additional tax' : 'Impuesto adicional')}: {percentage(storefront.data.policy.taxBps, locale)}
                        </Typography>
                        <Typography variant="body2">
                          {english ? 'Temporary inventory hold' : 'Reserva temporal de entradas'}: {storefront.data.policy.holdMinutes} {english ? 'minutes' : 'minutos'} ·{' '}
                          {english ? 'Transfers' : 'Transferencias'}: {storefront.data.policy.transferAllowed
                            ? (english ? 'allowed' : 'permitidas')
                            : (english ? 'not allowed' : 'no permitidas')}
                        </Typography>
                        {storefront.data.policy.bankTransferAvailableUntil && (
                          <Typography variant="body2">
                            {english
                              ? `Bank transfer available until ${date(storefront.data.policy.bankTransferAvailableUntil)}; tickets are issued after the deposit is confirmed.`
                              : `Transferencia bancaria disponible hasta el ${date(storefront.data.policy.bankTransferAvailableUntil)}; las entradas se emiten al confirmar el depósito.`}
                          </Typography>
                        )}
                      </Stack>
                    </Alert>
                  ) : (
                    <Alert severity="warning">
                      {english
                        ? 'Ticket terms are not available, so checkout cannot continue.'
                        : 'Los términos de las entradas no están disponibles, por lo que el checkout no puede continuar.'}
                    </Alert>
                  )}
                  {storefront.data.policy && (
                    <Stack spacing={1}>
                      <LegalDisclosure
                        id="ticket-terms"
                        language={english ? 'en' : 'es'}
                        title={english ? 'Ticket terms' : 'Términos de las entradas'}
                      >
                        <MarkdownText variant="body2">{storefront.data.policy.termsSummary}</MarkdownText>
                        <Typography variant="body2" color="text.secondary" sx={{ mt: 1 }}>
                          {english ? 'Terms version' : 'Versión de términos'}: {storefront.data.policy.termsVersion}
                        </Typography>
                      </LegalDisclosure>
                      <LegalDisclosure
                        id="ticket-refund-policy"
                        language={english ? 'en' : 'es'}
                        title={english ? 'Refund policy' : 'Política de reembolso'}
                      >
                        <MarkdownText variant="body2">{storefront.data.policy.refundPolicy}</MarkdownText>
                      </LegalDisclosure>
                    </Stack>
                  )}
                  <FormControlLabel control={<Checkbox disabled={!storefront.data.policy} checked={termsAccepted} onChange={(event) => setTermsAccepted(event.target.checked)} inputProps={{ 'aria-describedby': storefront.data.policy ? 'ticket-terms-button ticket-refund-policy-button' : undefined }} />} label={english
                    ? 'I accept the ticket terms, fees, and refund policy.'
                    : 'Acepto los términos, las tarifas y la política de reembolso.'} />
                  {selectedTierNeedsConsent && (recordingConsent ? (
                    <FormControlLabel
                      sx={{ alignItems: 'flex-start' }}
                      control={<Checkbox required checked={recordingConsentAccepted} onChange={(event) => setRecordingConsentAccepted(event.target.checked)} inputProps={{ 'aria-label': english ? 'Recording authorization (required)' : 'Autorización de grabación (obligatoria)' }} />}
                      label={<Typography variant="body2" sx={{ pt: 1 }}>{recordingConsent.consentText}</Typography>}
                    />
                  ) : (
                    <Alert severity="warning">
                      {english
                        ? 'The recording authorization for this ticket is not available, so checkout cannot continue.'
                        : 'La autorización de grabación de esta entrada no está disponible, por lo que el checkout no puede continuar.'}
                    </Alert>
                  ))}
                  {message && <Alert severity="warning">{message}</Alert>}
                  <Button type="submit" variant="contained" size="large" disabled={!storefront.data.checkoutAvailable || !termsAccepted || (selectedTierNeedsConsent && (!recordingConsent || !recordingConsentAccepted)) || submitting || !selectedTier || selectedTier.remaining <= 0}>
                    {submitting ? <CircularProgress size={22} color="inherit" /> : (english ? 'Continue to payment' : 'Continuar al pago')}
                  </Button>
                </Stack>
              </CardContent>
            </Card>
          ) : checkout ? (
            <Card variant="outlined">
              <CardContent>
                <Stack spacing={2}>
                  <Typography variant="h5" fontWeight={800}>{english ? 'Order status' : 'Estado de la orden'} #{checkout.orderId}</Typography>
                  {/* Reading the order again is safe while a hosted payment holds its lock: a
                      payment the provider confirmed may only need this to show its tickets. */}
                  <Button disabled={paymentBusy || datafastOpen || paypalOpen} onClick={() => setLookupRevision((revision) => revision + 1)}>
                    {english ? 'Refresh order status' : 'Actualizar estado de la orden'}
                  </Button>
                  {paid ? <Alert severity="success">{issued
                    ? (english ? 'Payment was verified by the server and the tickets were issued.' : 'Pago confirmado. Tus entradas ya fueron emitidas.')
                    : (english ? 'Payment was verified. Ticket fulfillment is still pending.' : 'Recibimos tu pago. La emisión de entradas todavía está pendiente.')}</Alert>
                    : <Alert severity="warning">{english
                      ? 'Tickets are held temporarily. The order is not paid and no ticket has been issued.'
                      : 'Tus entradas están reservadas por tiempo limitado. La orden no está pagada y aún no se emitió ninguna entrada.'}</Alert>}
                  {paid && (
                    <Button component={RouterLink} to="/mis-entradas" size="small" sx={{ alignSelf: 'flex-start' }}>
                      {english ? 'All my tickets' : 'Ver todas mis entradas'}
                    </Button>
                  )}
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                    <Chip label={`${english ? 'Face value' : 'Valor entradas'}: ${money(checkout.quote.netFaceValueMinor, checkout.quote.currency)}`} />
                    <Chip label={`${english ? 'Buyer fee' : 'Tarifa comprador'}: ${money(checkout.quote.buyerPlatformFeeMinor, checkout.quote.currency)}`} />
                    {checkout.quote.taxMinor > 0 && <Chip label={`${checkout.quote.taxIncluded ? (english ? 'Included tax' : 'Impuesto incluido') : (english ? 'Tax' : 'Impuesto')}: ${money(checkout.quote.taxMinor, checkout.quote.currency)}`} />}
                    <Chip color="primary" label={`${english ? 'Total' : 'Total'}: ${money(checkout.quote.checkoutTotalMinor, checkout.quote.currency)}`} />
                  </Stack>
                  {!paid && <Typography color="text.secondary">{english ? 'Hold expires' : 'La reserva vence'} {date(checkout.holdExpiresAt)}.</Typography>}
                  {message && <Alert severity="warning">{message}</Alert>}
                  {!paid && paymentUnconfirmed && <Alert severity="warning">{english
                    ? 'A payment for this order may have been taken but is not confirmed yet. Do not pay again; refresh the order status later or contact us.'
                    : 'Es posible que ya se haya cobrado un pago de esta orden, pero aún no está confirmado. No vuelvas a pagar; actualiza el estado más tarde o contáctanos.'}</Alert>}
                  {!paid && !orderStale && checkout.paymentMethods.length === 0 && <Alert severity="info">{english
                    ? 'No real payment provider is enabled for this order. The hold does not mean payment.'
                    : 'Todavía no hay un método de pago en línea para esta orden. La reserva no equivale a pago.'}</Alert>}
                  <Stack spacing={1.5}>
                    {!checkoutLookupToken && legacyPaymentMethods && <PaymentMethodChoices methods={legacyPaymentMethods} english={english} />}
                    {checkoutLookupToken && (
                        <HostedProviderCheckout
                          additionalMethods={legacyPaymentMethods}
                          checkout={{
                            checkoutId: checkout.checkoutId,
                            lookupToken: checkoutLookupToken,
                            returnPath: `/eventos/${checkout.eventId}/orden/${checkout.orderId}`,
                          }}
                          offeredMethods={paid ? [] : offeredPaymentMethods}
                          alternativeMethods={paid ? [] : offeredPaymentMethods.filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                          availabilityUnknown={orderStale}
                          paymentFailure={!paid && (message || checkout.paymentStatus === 'failed')
                            ? { method: attemptedPaymentMethod, needsVerification: paymentUnconfirmed || orderStale || checkout.paymentStatus !== 'failed' } : null}
                          disabled={paid || paymentBusy || datafastOpen || paypalOpen}
                          english={english}
                          initialBuyerPhone={buyerPhone}
                          onSafetyLockChange={setHostedPaymentLocked}
                          onSessionChange={(session) => {
                            trackFunnel('payment_initiated', { eventId: checkout.eventId,
                              quantity: checkout.quote.quantity, provider: session.provider,
                              privateScope: `order:${checkout.orderId}` });
                          }}
                          onPaymentConfirmed={async () => {
                            setCheckout(await EventTickets.getCheckout(
                              checkout.eventId,
                              checkout.orderId,
                              checkoutLookupToken,
                            ));
                          }}
                        />
                    )}
                    {/* A stale order may already be paid by another rail: no transfer
                        instructions or evidence form until it is read again. */}
                    {!paid && !orderStale && checkout.bankTransfer && (
                      <TicketBankTransferPanel
                        transfer={checkout.bankTransfer}
                        english={english}
                        amountLabel={money(checkout.bankTransfer.amountMinor, checkout.bankTransfer.currency)}
                        holdExpiresLabel={date(checkout.holdExpiresAt)}
                        busy={paymentBusy}
                        onSubmitReference={(reference, receipt) => void handleBankTransferEvidence(reference, receipt)}
                      />
                    )}
                  </Stack>
                  {paid && issued && checkout.tickets.length > 0 && (
                    <Stack spacing={1}>
                      <Typography variant="h6">{english ? 'Issued tickets' : 'Entradas emitidas'}</Typography>
                      {checkout.tickets.map((ticket) => ticket.status === 'issued' && ticket.ticketCode
                        ? <TicketCredentialQR key={ticket.ticketCode} ticket={ticket} orderId={checkout.orderId}
                            eventId={checkout.eventId} event={storefront.data} eventLoading={storefront.isLoading}
                            date={storefront.data ? date(storefront.data.startsAt) : undefined}
                            price={money(checkout.quote.unitPriceMinor, checkout.quote.currency)}
                            quote={checkout.quote} english={english} />
                        : <Card key={ticket.ticketId} variant="outlined"><CardContent>
                            <Typography gutterBottom>{ticket.holderName ?? title}</Typography>
                            <Alert severity="info">{ticket.status === 'checked_in'
                              ? (english ? 'Already used' : 'Entrada ya utilizada')
                              : (english ? 'Not available for entry' : 'No disponible para el acceso')}</Alert>
                          </CardContent></Card>)}
                      <MobilePromo surface="ticket_confirmation" />
                    </Stack>
                  )}
                </Stack>
              </CardContent>
            </Card>
          ) : null}
        </Stack>
      </Container>

      {datafastBuyerPrompt.dialog}
      <Dialog open={datafastOpen} onClose={() => setDatafastOpen(false)} maxWidth="xs" fullWidth>
        <DialogTitle>{english ? 'Pay with Datafast' : 'Pagar con Datafast'}</DialogTitle>
        <DialogContent dividers>
          {message && <Alert severity="warning">{message}</Alert>}
          {message && <PaymentAlternativesNotice availabilityUnknown={orderStale}
                methods={orderStale || paid ? [] : offeredPaymentMethods.filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                failedMethod={attemptedPaymentMethod}
                blocked english={english}
              />}
          <Stack spacing={1.5}>
            <Alert severity="info">{english
              ? 'Complete payment in the secure form. Your tickets will appear here once payment is confirmed.'
              : 'Completa el pago en el formulario seguro. Tus entradas aparecerán aquí cuando se confirme el pago.'}</Alert>
            {datafastCheckout && datafastReturnUrl && <Box ref={datafastFormRef} key={datafastWidgetKey} sx={{ minHeight: 360 }}>
              <form action={datafastReturnUrl} className="paymentWidgets" data-brands="VISA MASTER DINERS AMEX DISCOVER" />
            </Box>}
          </Stack>
        </DialogContent>
        <DialogActions>
          <Button onClick={() => setDatafastWidgetKey((current) => current + 1)}>{english ? 'Reload' : 'Recargar'}</Button>
          <Button color="inherit" onClick={() => setDatafastOpen(false)}>{english ? 'Close' : 'Cerrar'}</Button>
        </DialogActions>
      </Dialog>

      <Dialog open={paypalOpen} onClose={() => setPaypalOpen(false)} maxWidth="xs" fullWidth>
        <DialogTitle>{english ? 'Pay with PayPal' : 'Pagar con PayPal'}</DialogTitle>
        <DialogContent dividers>
          {message && <Alert severity="warning">{message}</Alert>}
          {message && <PaymentAlternativesNotice availabilityUnknown={orderStale}
                methods={orderStale || paid ? [] : offeredPaymentMethods.filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                failedMethod={attemptedPaymentMethod}
                blocked english={english}
              />}
          <Stack spacing={1.5}>
            <Alert severity="info">{english
              ? 'Complete payment with PayPal. Your tickets will appear here once payment is confirmed.'
              : 'Completa el pago con PayPal. Tus entradas aparecerán aquí cuando se confirme el pago.'}</Alert>
            <Box ref={setPaypalButtonContainer} sx={{ minHeight: 48 }} />
          </Stack>
        </DialogContent>
        <DialogActions><Button color="inherit" onClick={() => setPaypalOpen(false)}>{english ? 'Close' : 'Cerrar'}</Button></DialogActions>
      </Dialog>
    </Box>
  );
}
