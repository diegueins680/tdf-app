import {
  Alert,
  Box,
  Button,
  Checkbox,
  CircularProgress,
  FormControlLabel,
  Link,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import type { ReactNode } from 'react';
import PaymentMethodChoices, { PaymentMethodButton } from './PaymentMethodChoices';
import PaymentAlternativesNotice from './PaymentAlternativesNotice';

import { ApiError } from '../../api/client';
import {
  createProviderPaymentSession,
  getProviderPaymentSession,
  HOSTED_PAYMENT_METHODS,
  safeProviderRedirect,
  type HostedPaymentMethodDefinition,
  type HostedPaymentMethodLabel,
  type ProviderPaymentSession,
  type ProviderPaymentSessionCreate,
} from '../../api/providerPaymentSessions';
import {
  clearPaymentIdempotencyKey,
  clearProviderPaymentPending,
  clearProviderPaymentResume,
  loadOrCreatePaymentIdempotencyKey,
  loadExistingPaymentIdempotencyKey,
  loadProviderPaymentPending,
  loadProviderPaymentResume,
  markProviderPaymentResumeCompleted,
  paymentAttemptCanBeReleased,
  safePaymentReturnPath,
  saveProviderPaymentPending,
  saveProviderPaymentResume,
  type ProviderPaymentPending,
} from '../../utils/providerPaymentResume';

export interface HostedCheckoutContext {
  checkoutId: string;
  lookupToken: string;
  returnPath: string;
}

interface HostedProviderCheckoutProps {
  checkout?: HostedCheckoutContext | null;
  offeredMethods: readonly string[];
  /** Existing local payment buttons, with availability/handlers owned by the caller. */
  additionalMethods?: ReactNode;
  alternativeMethods?: readonly string[];
  availabilityUnknown?: boolean;
  paymentFailure?: { method?: string | null; needsVerification: boolean } | null;
  disabled?: boolean;
  /**
   * Lets the buyer return to a provider page they already opened while
   * `disabled` refuses new attempts. Starting or changing a payment stays off.
   */
  allowExistingSession?: boolean;
  english?: boolean;
  initialBuyerPhone?: string | null;
  /** Known buyer details used to prefill the Placetopay form. */
  initialBuyer?: Partial<Pick<PlaceToPayBuyerForm, 'givenName' | 'surname' | 'email'>> | null;
  prepareCheckout?: (
    method: HostedPaymentMethodDefinition,
  ) => Promise<HostedCheckoutContext>;
  pendingReturnPathPrefix?: string;
  onSafetyLockChange?: (locked: boolean) => void;
  onPaymentConfirmed?: () => void | Promise<void>;
  onSessionChange?: (session: ProviderPaymentSession) => void;
  navigateToProvider?: (url: string) => void;
}

const POLL_INTERVAL_MS = 4_000;
const POLLABLE_STATES = new Set<ProviderPaymentSession['state']>([
  'prepared',
  'in_flight',
  'requires_customer_action',
  'processing',
  'ambiguous',
]);

class PaymentStartNotSentError extends Error {}
class PaymentRecoveryUnavailableError extends Error {}

const methodCopy = (
  label: HostedPaymentMethodLabel,
  english: boolean,
): string => {
  const copy: Record<HostedPaymentMethodLabel, [string, string]> = {
    // One Placetopay choice: the buyer picks card, bank transfer or DeUna! on
    // Placetopay's page (no paymentMethod restriction is sent).
    placetopay_card: ['Card, bank transfer or DeUna! · Placetopay', 'Tarjeta, transferencia o DeUna! · Placetopay'],
    placetopay_bank_redirect: ['Online bank payment · Placetopay', 'Pago bancario en línea · Placetopay'],
    placetopay_deuna_qr: ['DeUna! QR · Placetopay', 'QR DeUna! · Placetopay'],
    payphone_card: ['Card · PayPhone', 'Tarjeta · PayPhone'],
    payphone_wallet: ['PayPhone wallet', 'Billetera PayPhone'],
  };
  return copy[label][english ? 0 : 1];
};

const digitsOnly = (value: string): string => value.replace(/\D/g, '');

// Methods whose details (wallet number, Placetopay buyer) are collected on the
// page before the payment starts.
const needsDetails = (method: HostedPaymentMethodDefinition): boolean =>
  method.paymentMethod === 'payphone_wallet' || method.provider === 'placetopay';

export type BuyerDocumentType = NonNullable<ProviderPaymentSessionCreate['buyerDocumentType']>;

export interface PlaceToPayBuyerForm {
  givenName: string;
  surname: string;
  email: string;
  documentType: BuyerDocumentType;
  document: string;
}

// One message per form field, the phone and each consent.
interface BuyerErrors {
  givenName?: string;
  surname?: string;
  email?: string;
  documentType?: string;
  document?: string;
  phone?: string;
  terms?: string;
  privacy?: string;
}

// Placetopay certification (guide 7.4): logo served from Placetopay's own host,
// linked to its information page, next to the accepted card networks.
const PLACETOPAY_LOGO_URL = 'https://static.placetopay.com/placetopay-logo.svg';
const PLACETOPAY_INFO_URL = 'https://www.placetopay.com/web/';
const PLACETOPAY_NETWORKS_IMAGE = '/payments/placetopay-franquicias.png';
// The documents the two acceptance checkboxes refer to (guide 7.5): the static
// pages in tdf-hq-ui/public that the public footer links as well.
const TERMS_URL = '/terminos-y-condiciones.html';
const PRIVACY_URL = '/politica-de-privacidad.html';
const FAQ_URL = '/seguridad#preguntas-frecuentes';

const checkDigitValid = (digits: number[]): boolean => {
  const sum = digits.slice(0, 9).reduce((total, digit, index) => {
    const product = digit * (index % 2 === 0 ? 2 : 1);
    return total + (product >= 10 ? product - 9 : product);
  }, 0);
  return (10 - (sum % 10)) % 10 === digits[9];
};

const provinceValid = (value: string): boolean => {
  const province = Number(value.slice(0, 2));
  return (province >= 1 && province <= 24) || province === 30;
};

/** Mirrors the server's Ecuadorian cédula check (TDF.Invoice.BuyerIdentity). */
export const validCedula = (value: string): boolean =>
  /^\d{10}$/.test(value) && provinceValid(value) && Number(value[2]) < 6
  && checkDigitValid(value.split('').map(Number));

export const validRuc = (value: string): boolean => {
  if (!/^\d{13}$/.test(value) || value.endsWith('000') || !provinceValid(value)) return false;
  const third = Number(value[2]);
  return (third < 6 && validCedula(value.slice(0, 10))) || third === 6 || third === 9;
};

const PERSON_NAME = /^[\p{L}' -]{1,60}$/u;
const COMPANY_NAME = /^[\p{L}\p{N} .,&'-]{1,120}$/u;
const EMAIL = /^[^\s@]+@[^\s@.][^\s@]*\.[^\s@.]+$/;

const normalizedDocument = (value: string): string => value.replace(/\s/g, '').toUpperCase();

export const placeToPayBuyerErrors = (
  buyer: PlaceToPayBuyerForm,
  phone: string,
  acceptedTerms: boolean,
  acceptedPrivacy: boolean,
  english: boolean,
): BuyerErrors => {
  const errors: BuyerErrors = {};
  const company = buyer.documentType === 'ruc';
  const given = buyer.givenName.trim();
  if (company ? !COMPANY_NAME.test(given) : !PERSON_NAME.test(given)) {
    errors.givenName = company
      ? (english ? 'Enter the legal or trade name.' : 'Ingresa la razón social o nombre comercial.')
      : (english ? 'Enter your first name, letters only.' : 'Ingresa tu nombre, solo con letras.');
  }
  if (!company && !PERSON_NAME.test(buyer.surname.trim())) {
    errors.surname = english ? 'Enter your last name, letters only.' : 'Ingresa tu apellido, solo con letras.';
  }
  const email = buyer.email.trim();
  if (email.length > 80 || !EMAIL.test(email)) {
    errors.email = english ? 'Enter a valid email address.' : 'Ingresa un correo electrónico válido.';
  }
  const document = normalizedDocument(buyer.document);
  const documentValid = buyer.documentType === 'cedula' ? validCedula(document)
    : buyer.documentType === 'ruc' ? validRuc(document)
      : /^[0-9A-Z]{4,20}$/.test(document);
  if (!documentValid) {
    errors.document = buyer.documentType === 'cedula'
      ? (english ? 'The ID number (cédula) is not valid.' : 'La cédula no es válida.')
      : buyer.documentType === 'ruc'
        ? (english ? 'The RUC is not valid.' : 'El RUC no es válido.')
        : (english ? 'Enter a passport number of 4 to 20 letters or digits.' : 'Ingresa un pasaporte de 4 a 20 letras o dígitos.');
  }
  const national = phone.replace(/^0+/, '');
  if (national.length < 7 || national.length > 12) {
    errors.phone = english ? 'Enter your mobile number, digits only.' : 'Ingresa tu número de celular, solo dígitos.';
  }
  if (!acceptedTerms) {
    errors.terms = english ? 'Accept the terms and conditions to pay.' : 'Acepta los términos y condiciones para pagar.';
  }
  if (!acceptedPrivacy) {
    errors.privacy = english ? 'Accept the privacy policy to pay.' : 'Acepta las políticas de privacidad para pagar.';
  }
  return errors;
};

// The country code has its own field (Ecuador's 593 by default), so a prefilled
// international number keeps only its national part.
export const nationalPrefillPhone = (raw: string | null | undefined): string => {
  const trimmed = (raw ?? '').trim();
  const digits = digitsOnly(trimmed);
  return trimmed.startsWith('+593') && digits.startsWith('593') ? digits.slice(3) : digits;
};

const isPotentiallyAmbiguous = (error: unknown): boolean =>
  !(error instanceof PaymentStartNotSentError)
  && !(error instanceof ApiError && (error.status === 400 || error.status === 404));

const publicError = (english: boolean, potentiallyAmbiguous: boolean): string => {
  if (potentiallyAmbiguous) {
    return english
      ? 'We do not know yet whether the payment went through. Do not use another payment method. Retry this same option to check its status.'
      : 'Todavía no sabemos si el pago se completó. No uses otro método. Vuelve a intentar con esta misma opción para consultar su estado.';
  }
  return english
    ? 'This payment method could not be started. No charge is shown as successful.'
    : 'No pudimos iniciar este método. No mostramos ningún cobro como exitoso.';
};

const stateCopy = (session: ProviderPaymentSession, english: boolean, redirect: string | null): {
  severity: 'success' | 'info' | 'warning' | 'error';
  message: string;
} => {
  switch (session.state) {
    case 'succeeded':
      return {
        severity: 'success',
        message: english
          ? 'The provider payment was verified by the server.'
          : 'Pago confirmado.',
      };
    case 'confirmed_no_charge':
      if (!session.canRetryOrFallback) {
        return { severity: 'warning', message: english
          ? 'Contact TDF before making another payment.'
          : 'Consulta con TDF antes de realizar otro pago.' };
      }
      return {
        severity: 'info',
        message: english
          ? 'The server confirmed that no charge was completed. You may try again or choose another available method.'
          : 'No se realizó ningún cobro. Puedes reintentar o elegir otro método disponible.',
      };
    case 'failed':
      return {
        severity: session.canRetryOrFallback ? 'warning' : 'error',
        message: session.canRetryOrFallback
          ? (english
            ? 'The payment was declined before a charge was created. You may choose another available method or try again.'
            : 'El pago fue rechazado antes de crear un cobro. Puedes elegir otro método disponible o reintentar.')
          : (english
            ? 'The result needs review. Do not use another payment method.'
            : 'El resultado necesita revisión. No uses otro método de pago.'),
      };
    case 'ambiguous':
      return {
        severity: 'warning',
        message: english
          ? 'The result is ambiguous and is being reconciled. Do not retry or use another provider.'
          : 'Todavía no sabemos si el pago se completó y lo estamos revisando. No vuelvas a intentar ni uses otro método.',
      };
    case 'requires_customer_action':
      if (!redirect) {
        return { severity: 'warning', message: english
          ? 'The payment link is unavailable. Refresh the status here. Do not pay again while confirmation is pending. Contact TDF if you need help.'
          : 'El enlace de pago ya no está disponible. Actualiza el estado aquí. No vuelvas a pagar mientras la confirmación esté pendiente. Si necesitas ayuda, contacta a TDF.' };
      }
      return {
        severity: 'info',
        message: english
          ? 'Complete the payment on the provider-hosted page. Returning to TDF is not proof of payment.'
          : 'Completa el pago en la página del procesador de pagos. El pago solo cuenta cuando lo confirmemos aquí.',
      };
    default:
      return {
        severity: 'info',
        message: session.provider === 'payphone'
          ? (english
            ? 'Complete or approve the payment in PayPhone. TDF is waiting for verified provider confirmation.'
            : 'Completa o aprueba el pago en PayPhone. TDF espera la confirmación verificada del proveedor.')
          : (english
            ? 'The payment is processing. TDF is waiting for verified provider confirmation.'
            : 'El pago está en proceso. Estamos esperando la confirmación.'),
      };
  }
};

export default function HostedProviderCheckout({
  checkout,
  offeredMethods,
  additionalMethods,
  alternativeMethods = offeredMethods,
  availabilityUnknown = false,
  paymentFailure,
  disabled = false,
  allowExistingSession = false,
  english = false,
  initialBuyerPhone,
  initialBuyer,
  prepareCheckout,
  pendingReturnPathPrefix,
  onSafetyLockChange,
  onPaymentConfirmed,
  onSessionChange,
  navigateToProvider,
}: HostedProviderCheckoutProps) {
  const offeredMethodKey = HOSTED_PAYMENT_METHODS
    .filter((method) => offeredMethods.includes(method.label))
    .map((method) => method.label)
    .join('|');
  const methods = useMemo(() => HOSTED_PAYMENT_METHODS.filter(
    (method) => offeredMethodKey.split('|').includes(method.label),
  ), [offeredMethodKey]);
  const onPaymentConfirmedRef = useRef(onPaymentConfirmed);
  const onSessionChangeRef = useRef(onSessionChange);
  const onSafetyLockChangeRef = useRef(onSafetyLockChange);
  const [activeContext, setActiveContext] = useState<HostedCheckoutContext | null>(checkout ?? null);
  const [selected, setSelected] = useState<HostedPaymentMethodDefinition | null>(null);
  const [session, setSession] = useState<ProviderPaymentSession | null>(null);
  const [pendingCreation, setPendingCreation] = useState<ProviderPaymentPending | null>(null);
  const [busy, setBusy] = useState(false);
  const [recoveryRevision, setRecoveryRevision] = useState(0);
  const [potentiallyAmbiguous, setPotentiallyAmbiguous] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [buyerCountryCode, setBuyerCountryCode] = useState('593');
  const [buyerPhone, setBuyerPhone] = useState(() => nationalPrefillPhone(initialBuyerPhone));
  // The method chosen in the list. Choosing only reveals its details; the
  // payment starts from the single action button below them.
  const [chosenLabel, setChosenLabel] = useState<string | null>(null);
  const chosen = methods.find((method) => method.label === chosenLabel) ?? null;
  const payphoneRequested = chosen?.paymentMethod === 'payphone_wallet';
  const placeToPayRequested = chosen?.provider === 'placetopay';
  const [countryCodeError, setCountryCodeError] = useState<string | null>(null);
  const [phoneError, setPhoneError] = useState<string | null>(null);
  const [ptpBuyer, setPtpBuyer] = useState<PlaceToPayBuyerForm>(() => ({
    givenName: initialBuyer?.givenName ?? '',
    surname: initialBuyer?.surname ?? '',
    email: initialBuyer?.email ?? '',
    documentType: 'cedula',
    document: '',
  }));
  const [acceptedTerms, setAcceptedTerms] = useState(false);
  // Set when the server refused a Placetopay recovery for missing buyer details.
  // It only does that for an operation it never sent to Placetopay, so the
  // buyer may enter them again and retry with the same idempotency key.
  const [recoveryNeedsBuyer, setRecoveryNeedsBuyer] = useState(false);
  const [acceptedPrivacy, setAcceptedPrivacy] = useState(false);
  const [buyerErrors, setBuyerErrors] = useState<BuyerErrors>({});
  const buyerFormRef = useRef<HTMLFieldSetElement | null>(null);
  useEffect(() => {
    if (placeToPayRequested) buyerFormRef.current?.querySelector('input')?.focus();
  }, [placeToPayRequested]);
  const countryInput = useRef<HTMLInputElement | null>(null);
  const phoneInput = useRef<HTMLInputElement | null>(null);
  useEffect(() => {
    if (payphoneRequested) phoneInput.current?.focus();
  }, [payphoneRequested]);
  const recoveryScope = checkout?.checkoutId ?? pendingReturnPathPrefix ?? '';
  const recoveryScopeRef = useRef(recoveryScope);
  recoveryScopeRef.current = recoveryScope;

  useEffect(() => {
    onPaymentConfirmedRef.current = onPaymentConfirmed;
    onSessionChangeRef.current = onSessionChange;
    onSafetyLockChangeRef.current = onSafetyLockChange;
  }, [onPaymentConfirmed, onSafetyLockChange, onSessionChange]);

  useEffect(() => {
    if (checkout) setActiveContext(checkout);
  }, [checkout]);

  const publishSession = useCallback((next: ProviderPaymentSession) => {
    setSession(next);
    setPotentiallyAmbiguous(false);
    onSessionChangeRef.current?.(next);
    if (next.state === 'succeeded') {
      markProviderPaymentResumeCompleted(next.checkoutId);
      try {
        const refresh = onPaymentConfirmedRef.current?.();
        if (refresh) void refresh.catch(() => undefined);
      } catch {
        // Payment truth remains the durable session; order refresh is recoverable.
      }
    }
  }, []);

  useEffect(() => {
    let cancelled = false;
    setSession(null);
    setSelected(null);
    setPendingCreation(null);
    setPotentiallyAmbiguous(false);
    setError(null);
    setCountryCodeError(null);
    setPhoneError(null);
    setBusy(false);
    const expectedCheckoutId = checkout?.checkoutId;
    const pending = loadProviderPaymentPending(expectedCheckoutId, pendingReturnPathPrefix);
    const resume = loadProviderPaymentResume(expectedCheckoutId, pendingReturnPathPrefix);
    const resumedMethod = resume && HOSTED_PAYMENT_METHODS.find((candidate) =>
      candidate.provider === resume.provider && candidate.paymentMethod === resume.paymentMethod);
    const resumeInScope = resume && (expectedCheckoutId !== undefined
      || (pendingReturnPathPrefix && resume.returnPath.startsWith(pendingReturnPathPrefix)));
    if (!pending && resume && resumedMethod && resumeInScope) {
      const context = {
        checkoutId: resume.checkoutId,
        lookupToken: resume.lookupToken,
        returnPath: resume.returnPath,
      };
      clearProviderPaymentPending(resume.checkoutId);
      setPendingCreation(null);
      setActiveContext(context);
      setSelected(resumedMethod);
      setBusy(true);
      getProviderPaymentSession(context.checkoutId, resume.attemptId, context.lookupToken)
        .then((next) => {
          if (cancelled) return;
          if (!expectedCheckoutId && next.state === 'succeeded') {
            if (markProviderPaymentResumeCompleted(context.checkoutId)) {
              setRecoveryRevision((revision) => revision + 1);
            }
            setActiveContext(null);
            setSelected(null);
            return;
          }
          publishSession(next);
        })
        .catch(() => {
          if (cancelled) return;
          setPotentiallyAmbiguous(true);
          setError(publicError(english, true));
        })
        .finally(() => { if (!cancelled) setBusy(false); });
      return () => { cancelled = true; };
    }
    // Another product's saved session must not hide this flow's transmitted request.

    if (!pending
        || (!expectedCheckoutId
          && (!pendingReturnPathPrefix
            || !pending.returnPath.startsWith(pendingReturnPathPrefix)))) return undefined;
    const pendingMethod = HOSTED_PAYMENT_METHODS.find((candidate) =>
      candidate.provider === pending.provider
      && candidate.paymentMethod === pending.paymentMethod);
    if (!pendingMethod) return undefined;
    setPendingCreation(pending);
    setActiveContext({
      checkoutId: pending.checkoutId,
      lookupToken: pending.lookupToken,
      returnPath: pending.returnPath,
    });
    setSelected(pendingMethod);
    if (pending.buyerPhone) setBuyerPhone(pending.buyerPhone);
    if (pending.buyerCountryCode) setBuyerCountryCode(pending.buyerCountryCode);
    setPotentiallyAmbiguous(true);
    setError(publicError(english, true));
    return undefined;
  }, [checkout?.checkoutId, english, pendingReturnPathPrefix, publishSession, recoveryRevision]);

  const refreshStatus = useRef<(() => void) | null>(null);
  const [statusCheck, setStatusCheck] = useState<'ready' | 'checking' | 'unavailable'>('ready');
  const pollAttemptId = session && POLLABLE_STATES.has(session.state) ? session.attemptId : null;
  const checkoutId = activeContext?.checkoutId;
  const lookupToken = activeContext?.lookupToken;
  useEffect(() => {
    setStatusCheck('ready');
    if (!pollAttemptId || !checkoutId || !lookupToken) return;
    let cancelled = false;
    let inFlight = false;
    const check = async () => {
      if (inFlight || cancelled) return;
      inFlight = true;
      window.clearTimeout(timer);
      setStatusCheck('checking');
      try {
        const next = await getProviderPaymentSession(checkoutId, pollAttemptId, lookupToken);
        if (cancelled || recoveryScopeRef.current !== recoveryScope) return;
        setStatusCheck('ready');
        publishSession(next);
        if (!POLLABLE_STATES.has(next.state)) return;
      } catch {
        if (cancelled || recoveryScopeRef.current !== recoveryScope) return;
        setStatusCheck('unavailable');
      } finally {
        inFlight = false;
      }
      timer = window.setTimeout(startCheck, POLL_INTERVAL_MS);
    };
    const startCheck = () => { void check(); };
    let timer = window.setTimeout(startCheck, POLL_INTERVAL_MS);
    refreshStatus.current = startCheck;
    return () => {
      cancelled = true;
      refreshStatus.current = null;
      window.clearTimeout(timer);
    };
  }, [checkoutId, lookupToken, pollAttemptId, publishSession, recoveryScope]);

  const canReleaseAttempt = paymentAttemptCanBeReleased(session?.state, session?.canRetryOrFallback);
  const safetyLocked = busy || potentiallyAmbiguous || Boolean(session && !canReleaseAttempt);

  useEffect(() => {
    onSafetyLockChangeRef.current?.(safetyLocked);
    return () => onSafetyLockChangeRef.current?.(false);
  }, [safetyLocked]);

  if (!additionalMethods && methods.length === 0 && !pendingCreation && !selected && !session && !error && !paymentFailure) return null;

  const navigate = (provider: ProviderPaymentSession['provider'], url: string) => {
    if (navigateToProvider) {
      navigateToProvider(url);
      return;
    }
    if (provider !== 'payphone') {
      window.location.assign(url);
      return;
    }
    // PayPhone checks the referring origin. Keep the ticket document's private
    // path and query under its existing referrer policy for all other requests.
    const link = document.createElement('a');
    link.href = url;
    link.referrerPolicy = 'origin';
    document.body.append(link);
    link.click();
    link.remove();
  };

  const startPayment = async (method: HostedPaymentMethodDefinition) => {
    if (busy) return;
    const requestScope = recoveryScopeRef.current;
    const original = pendingCreation?.provider === method.provider
      && pendingCreation.paymentMethod === method.paymentMethod ? pendingCreation : null;
    if (!original && (disabled || availabilityUnknown || !methods.some((candidate) => candidate.label === method.label))) return;
    if (safetyLocked && selected?.label !== method.label) {
      setError(publicError(english, true));
      return;
    }
    const phone = original?.buyerPhone ?? digitsOnly(buyerPhone);
    const countryCode = original?.buyerCountryCode ?? digitsOnly(buyerCountryCode);
    if (method.paymentMethod === 'payphone_wallet') {
      const invalidCountry = countryCode.length < 1 || countryCode.length > 3;
      const invalidPhone = phone.length < 6 || phone.length > 15;
      setCountryCodeError(invalidCountry
        ? (english ? 'Enter a country calling code of 1 to 3 digits.' : 'Ingresa un código de país de 1 a 3 dígitos.') : null);
      setPhoneError(invalidPhone
        ? (english ? 'Enter a phone number of 6 to 15 digits, without the country code.' : 'Ingresa un teléfono de 6 a 15 dígitos, sin el código de país.') : null);
      if (invalidCountry || invalidPhone) {
        (invalidCountry ? countryInput : phoneInput).current?.focus();
        return;
      }
    }
    const placeToPay = method.provider === 'placetopay';
    const buyerProblems = placeToPay
      ? placeToPayBuyerErrors(ptpBuyer, phone, acceptedTerms, acceptedPrivacy, english) : {};
    if (placeToPay && (!original || recoveryNeedsBuyer)) {
      const problems = buyerProblems;
      setBuyerErrors(problems);
      if (Object.keys(problems).length > 0) {
        setChosenLabel(method.label);
        const first = buyerFormRef.current?.querySelector<HTMLElement>('[aria-invalid="true"]');
        first?.focus();
        return;
      }
    }
    // A recovery replays the original request. Buyer identity is never stored in
    // the browser: a recovery sends it only while this page still holds a valid
    // form, which the server ignores for an operation it already sent.
    const sendsPhone = original
      ? original.buyerPhone !== undefined
      : method.paymentMethod === 'payphone_wallet' || placeToPay;
    const sendsBuyer = placeToPay && Object.keys(buyerProblems).length === 0;
    setCountryCodeError(null);
    setPhoneError(null);
    setBusy(true);
    setPotentiallyAmbiguous(true);
    setSelected(method);
    setError(null);
    let attemptedContext: HostedCheckoutContext | null = null;
    try {
      const recoveredContext = pendingCreation
        && pendingCreation.provider === method.provider
        && pendingCreation.paymentMethod === method.paymentMethod
        ? {
          checkoutId: pendingCreation.checkoutId,
          lookupToken: pendingCreation.lookupToken,
          returnPath: pendingCreation.returnPath,
        }
        : null;
      const context = recoveredContext ?? checkout ?? await prepareCheckout?.(method);
      if (!context || !safePaymentReturnPath(context.returnPath)) {
        throw new PaymentStartNotSentError('A secure canonical checkout is required.');
      }
      attemptedContext = context;
      setActiveContext(context);
      const idempotencyKey = (original
        ? loadExistingPaymentIdempotencyKey : loadOrCreatePaymentIdempotencyKey)(
        context.checkoutId,
        method.provider,
        method.paymentMethod,
      );
      if (!idempotencyKey) {
        throw new PaymentRecoveryUnavailableError();
      }
      const pending: ProviderPaymentPending = {
        version: 1,
        checkoutId: context.checkoutId,
        provider: method.provider,
        paymentMethod: method.paymentMethod,
        lookupToken: context.lookupToken,
        returnPath: context.returnPath,
        ...(sendsPhone ? {
          buyerPhone: phone,
          buyerCountryCode: countryCode,
        } : {}),
        createdAt: Date.now(),
      };
      if (!saveProviderPaymentPending(pending)) {
        if (!original) clearPaymentIdempotencyKey(context.checkoutId, method.provider, method.paymentMethod);
        throw new PaymentStartNotSentError('Durable browser recovery is unavailable.');
      }
      setPendingCreation(pending);
      const next = await createProviderPaymentSession(
        context.checkoutId,
        context.lookupToken,
        idempotencyKey,
        {
          provider: method.provider,
          paymentMethod: method.paymentMethod,
          ...(sendsPhone ? {
            buyerPhone: phone,
            buyerCountryCode: countryCode,
          } : {}),
          ...(sendsBuyer ? {
            buyerGivenName: ptpBuyer.givenName.trim(),
            ...(ptpBuyer.documentType === 'ruc' ? {} : { buyerSurname: ptpBuyer.surname.trim() }),
            buyerEmail: ptpBuyer.email.trim(),
            buyerDocumentType: ptpBuyer.documentType,
            buyerDocument: normalizedDocument(ptpBuyer.document),
          } : {}),
        },
      );
      // Leave the original pending marker intact if navigation changed the
      // checkout while this response was in flight. Never publish it to another order.
      if (recoveryScopeRef.current !== requestScope) return;
      publishSession(next);
      setRecoveryNeedsBuyer(false);
      const resumeSaved = saveProviderPaymentResume({
        version: 1,
        checkoutId: context.checkoutId,
        attemptId: next.attemptId,
        provider: method.provider,
        paymentMethod: method.paymentMethod,
        lookupToken: context.lookupToken,
        returnPath: context.returnPath,
        createdAt: Date.now(),
        ...(next.state === 'succeeded' ? { completedAt: Date.now() } : {}),
      });
      if (resumeSaved) {
        clearProviderPaymentPending(context.checkoutId);
        setPendingCreation(null);
      }
      if (next.state === 'requires_customer_action') {
        if (!resumeSaved) {
          setPotentiallyAmbiguous(true);
          setError(english
            ? 'Secure return recovery could not be stored. Stay on this page while TDF reconciles the attempt.'
            : 'No pudimos guardar los datos para retomar este pago. Quédate en esta página mientras lo revisamos.');
          return;
        }
        const redirect = safeProviderRedirect(next.provider, next.redirectUrl);
        if (redirect) navigate(next.provider, redirect);
      }
    } catch (startError) {
      if (recoveryScopeRef.current !== requestScope) return;
      // A failed lookup (including 404 after revocation/expiry) is not evidence
      // that an earlier transmitted request did not create a charge.
      const ambiguous = Boolean(original) || isPotentiallyAmbiguous(startError);
      setPotentiallyAmbiguous(ambiguous);
      const uncontactedRecovery = Boolean(original) && placeToPay && !sendsBuyer
        && startError instanceof ApiError && startError.status === 400;
      if (uncontactedRecovery) {
        setRecoveryNeedsBuyer(true);
        setChosenLabel(method.label);
        setError(english
          ? 'This payment was not sent to Placetopay. Enter your details again and retry this same option.'
          : 'Este pago no se envió a Placetopay. Ingresa otra vez tus datos y vuelve a intentar con esta misma opción.');
        return;
      }
      setError(startError instanceof PaymentRecoveryUnavailableError
        ? (english
          ? 'The original payment recovery key is unavailable. Do not pay again; contact support to reconcile this order.'
          : 'No podemos retomar el pago original desde aquí. No pagues otra vez; contacta a soporte para revisar esta orden.')
        : publicError(english, ambiguous));
      if (!ambiguous && attemptedContext) {
        clearProviderPaymentPending(attemptedContext.checkoutId);
        clearPaymentIdempotencyKey(
          attemptedContext.checkoutId,
          method.provider,
          method.paymentMethod,
        );
        setPendingCreation(null);
      }
    } finally {
      if (recoveryScopeRef.current === requestScope) setBusy(false);
    }
  };

  const resetKnownNoCharge = () => {
    if (!canReleaseAttempt || !selected || !activeContext) return;
    clearProviderPaymentResume(activeContext.checkoutId);
    clearProviderPaymentPending(activeContext.checkoutId);
    clearPaymentIdempotencyKey(
      activeContext.checkoutId,
      selected.provider,
      selected.paymentMethod,
    );
    setSession(null);
    setPendingCreation(null);
    setSelected(null);
    setPotentiallyAmbiguous(false);
    setError(null);
  };

  // PayPhone's number fields appear once that wallet is chosen, or when an
  // earlier PayPhone attempt is being recovered.
  const payphoneFieldsVisible = payphoneRequested || selected?.paymentMethod === 'payphone_wallet'
    || pendingCreation?.paymentMethod === 'payphone_wallet';
  const placeToPayOffered = methods.some((method) => method.provider === 'placetopay');
  // A recovery replays the stored request without buyer identity, so the form
  // stays hidden then: disabled fields would only push the recovery button around.
  // It returns, editable, when the server says it never sent that request.
  const placeToPayFieldsVisible = placeToPayOffered && (!pendingCreation || recoveryNeedsBuyer)
    && (placeToPayRequested || selected?.provider === 'placetopay');
  const startLabel = chosen
    ? chosen.provider === 'placetopay'
      ? (english ? 'Continue to Placetopay' : 'Continuar a Placetopay')
      : (english ? 'Pay with PayPhone' : 'Pagar con PayPhone')
    : null;
  const updateBuyer = (field: keyof PlaceToPayBuyerForm, value: string) => {
    setPtpBuyer((current) => ({ ...current, [field]: value }));
    setBuyerErrors((current) => ({ ...current, [field]: undefined }));
  };
  const buyerLocked = busy || Boolean(session)
    || (!recoveryNeedsBuyer && (safetyLocked || Boolean(pendingCreation)));
  const existingRedirect = safeProviderRedirect(session?.provider, session?.redirectUrl);
  const copy = session ? stateCopy(session, english, existingRedirect) : null;
  const showAlternatives = session?.state !== 'succeeded' && (
    (Boolean(error) || Boolean(paymentFailure))
    || session?.state === 'failed' || session?.state === 'confirmed_no_charge'
  );

  return (
    <Stack spacing={1.5} component="section" aria-label={english ? 'Additional secure payment methods' : 'Métodos de pago seguros adicionales'}>
      {showAlternatives && (
        <PaymentAlternativesNotice
          methods={alternativeMethods}
          availabilityUnknown={availabilityUnknown}
          failedMethod={selected?.label ?? paymentFailure?.method}
          blocked={safetyLocked || Boolean(paymentFailure?.needsVerification)}
          english={english}
        />
      )}
    <PaymentMethodChoices english={english} methods={<>
      {additionalMethods}
      {methods.map((method) => {
        const isSelected = selected?.label === method.label;
        return (
          <PaymentMethodButton
            key={method.label}
            busy={busy && isSelected}
            disabled={disabled || availabilityUnknown || busy || (safetyLocked && !isSelected) || (Boolean(session) && isSelected)}
            selected={isSelected || chosenLabel === method.label}
            onClick={() => {
              // A method that needs buyer details is only chosen here: its fields
              // appear below, followed by the button that starts the payment.
              // A recovery replays the stored request at once, without them.
              if (needsDetails(method) && !pendingCreation) {
                setChosenLabel(method.label);
                return;
              }
              void startPayment(method);
            }}
          >{methodCopy(method.label, english)}</PaymentMethodButton>
        );
      })}
    </>}>
      {payphoneFieldsVisible && methods.some((method) => method.paymentMethod === 'payphone_wallet') && (
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
          <TextField
            size="small"
            label={english ? 'Country code' : 'Código país'}
            disabled={safetyLocked}
            value={buyerCountryCode}
            inputRef={countryInput}
            error={Boolean(countryCodeError)}
            helperText={countryCodeError}
            autoComplete="tel-country-code"
            onChange={(event) => {
              setBuyerCountryCode(digitsOnly(event.target.value).slice(0, 3));
              setCountryCodeError(null);
            }}
            inputProps={{ inputMode: 'numeric', maxLength: 3 }}
            sx={{ maxWidth: { sm: 150 } }}
          />
          <TextField
            size="small"
            label={english ? 'PayPhone number' : 'Número PayPhone'}
            disabled={safetyLocked}
            value={buyerPhone}
            inputRef={phoneInput}
            error={Boolean(phoneError)}
            autoComplete="tel-national"
            onChange={(event) => {
              setBuyerPhone(digitsOnly(event.target.value).slice(0, 15));
              setPhoneError(null);
            }}
            inputProps={{ inputMode: 'tel', maxLength: 15 }}
            helperText={phoneError ?? (english ? 'Digits only, without the country code.' : 'Solo dígitos, sin el código de país.')}
          />
        </Stack>
      )}
      {placeToPayOffered && (
        <Stack direction="row" spacing={2} alignItems="center" flexWrap="wrap" useFlexGap>
          <Link href={PLACETOPAY_INFO_URL} target="_blank" rel="noopener noreferrer" aria-label="Placetopay">
            <Box component="img" src={PLACETOPAY_LOGO_URL} alt="Placetopay" sx={{ height: 28, display: 'block' }} />
          </Link>
          <Box
            component="img"
            src={PLACETOPAY_NETWORKS_IMAGE}
            alt={english
              ? 'Accepted cards: Mastercard, Visa, American Express, Discover, Diners Club'
              : 'Tarjetas aceptadas: Mastercard, Visa, American Express, Discover, Diners Club'}
            sx={{ height: 24, maxWidth: '100%', display: 'block' }}
          />
          {/* Placetopay certification (guide 7.5): the payment FAQ, reachable from checkout. */}
          <Link href={FAQ_URL} target="_blank" rel="noopener" variant="body2">
            {english ? 'Payment FAQ (in Spanish)' : 'Preguntas frecuentes sobre pagos'}
          </Link>
        </Stack>
      )}
      {placeToPayFieldsVisible && (
        <Stack spacing={1.25} ref={buyerFormRef} component="fieldset" sx={{ border: 0, p: 0, m: 0 }}>
          <Typography component="legend" variant="subtitle2">
            {english ? 'Buyer details for Placetopay' : 'Datos del comprador para Placetopay'}
          </Typography>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
            <TextField
              select
              size="small"
              required
              label={english ? 'ID type' : 'Tipo de documento'}
              value={ptpBuyer.documentType}
              disabled={buyerLocked}
              onChange={(event) => updateBuyer('documentType', event.target.value)}
              sx={{ minWidth: { sm: 170 } }}
            >
              <MenuItem value="cedula">{english ? 'Cédula' : 'Cédula'}</MenuItem>
              <MenuItem value="ruc">RUC</MenuItem>
              <MenuItem value="passport">{english ? 'Passport' : 'Pasaporte'}</MenuItem>
            </TextField>
            <TextField
              size="small"
              required
              fullWidth
              label={english ? 'ID number' : 'Número de documento'}
              value={ptpBuyer.document}
              disabled={buyerLocked}
              error={Boolean(buyerErrors.document)}
              helperText={buyerErrors.document}
              onChange={(event) => updateBuyer('document', ptpBuyer.documentType === 'passport'
                ? event.target.value.replace(/[^0-9A-Za-z]/g, '').slice(0, 20)
                : digitsOnly(event.target.value).slice(0, ptpBuyer.documentType === 'ruc' ? 13 : 10))}
              inputProps={{ inputMode: ptpBuyer.documentType === 'passport' ? 'text' : 'numeric' }}
            />
          </Stack>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
            <TextField
              size="small"
              required
              fullWidth
              label={ptpBuyer.documentType === 'ruc'
                ? (english ? 'Legal or trade name' : 'Razón social o nombre comercial')
                : (english ? 'First name' : 'Nombre')}
              value={ptpBuyer.givenName}
              disabled={buyerLocked}
              error={Boolean(buyerErrors.givenName)}
              helperText={buyerErrors.givenName}
              autoComplete={ptpBuyer.documentType === 'ruc' ? 'organization' : 'given-name'}
              onChange={(event) => updateBuyer('givenName', ptpBuyer.documentType === 'ruc'
                ? event.target.value.slice(0, 120)
                : event.target.value.replace(/[^\p{L}' -]/gu, '').slice(0, 60))}
            />
            {ptpBuyer.documentType !== 'ruc' && (
              <TextField
                size="small"
                required
                fullWidth
                label={english ? 'Last name' : 'Apellido'}
                value={ptpBuyer.surname}
                disabled={buyerLocked}
                error={Boolean(buyerErrors.surname)}
                helperText={buyerErrors.surname}
                autoComplete="family-name"
                onChange={(event) => updateBuyer('surname',
                  event.target.value.replace(/[^\p{L}' -]/gu, '').slice(0, 60))}
              />
            )}
          </Stack>
          <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
            <TextField
              size="small"
              required
              fullWidth
              type="email"
              label={english ? 'Email' : 'Correo electrónico'}
              value={ptpBuyer.email}
              disabled={buyerLocked}
              error={Boolean(buyerErrors.email)}
              helperText={buyerErrors.email}
              autoComplete="email"
              onChange={(event) => updateBuyer('email', event.target.value.slice(0, 80))}
            />
            <TextField
              size="small"
              required
              fullWidth
              label={english ? 'Mobile (Ecuador)' : 'Celular'}
              value={buyerPhone}
              disabled={buyerLocked}
              error={Boolean(buyerErrors.phone)}
              helperText={buyerErrors.phone ?? (english ? 'Digits only, e.g. 0991234567.' : 'Solo dígitos, por ejemplo 0991234567.')}
              autoComplete="tel-national"
              onChange={(event) => {
                setBuyerPhone(digitsOnly(event.target.value).slice(0, 15));
                setBuyerErrors((current) => ({ ...current, phone: undefined }));
              }}
              inputProps={{ inputMode: 'tel', maxLength: 15 }}
            />
          </Stack>
          <Box>
            <FormControlLabel
              disabled={buyerLocked}
              control={<Checkbox
                checked={acceptedTerms}
                onChange={(event) => {
                  setAcceptedTerms(event.target.checked);
                  setBuyerErrors((current) => ({ ...current, terms: undefined }));
                }}
                inputProps={{ 'aria-invalid': Boolean(buyerErrors.terms) }}
              />}
              label={<>{english ? 'Yes, I accept the ' : 'Sí, acepto los '}
                <Link href={TERMS_URL} target="_blank" rel="noopener">{english ? 'terms and conditions' : 'términos y condiciones'}</Link></>}
            />
            {buyerErrors.terms && <Typography variant="caption" color="error" display="block">{buyerErrors.terms}</Typography>}
            <FormControlLabel
              disabled={buyerLocked}
              control={<Checkbox
                checked={acceptedPrivacy}
                onChange={(event) => {
                  setAcceptedPrivacy(event.target.checked);
                  setBuyerErrors((current) => ({ ...current, privacy: undefined }));
                }}
                inputProps={{ 'aria-invalid': Boolean(buyerErrors.privacy) }}
              />}
              label={<>{english ? 'Yes, I accept the ' : 'Sí, acepto las '}
                <Link href={PRIVACY_URL} target="_blank" rel="noopener">{english ? 'privacy policy' : 'políticas de privacidad'}</Link></>}
            />
            {buyerErrors.privacy && <Typography variant="caption" color="error" display="block">{buyerErrors.privacy}</Typography>}
          </Box>
        </Stack>
      )}
      {chosen && startLabel && !pendingCreation && !(session && selected?.label === chosen.label) && (
        <Button
          variant="contained"
          size="large"
          fullWidth
          disabled={disabled || availabilityUnknown || busy || (safetyLocked && selected?.label !== chosen.label)}
          startIcon={busy && selected?.label === chosen.label ? <CircularProgress size={18} color="inherit" /> : undefined}
          onClick={() => void startPayment(chosen)}
          sx={{ minHeight: 52, fontWeight: 700 }}
        >{startLabel}</Button>
      )}
      {pendingCreation && selected && !session && (
        <Button variant="outlined" disabled={busy} onClick={() => void startPayment(selected)}>
          {english ? 'Recover original payment' : 'Recuperar pago original'}
        </Button>
      )}
      {copy && statusCheck !== 'unavailable' && <Alert severity={copy.severity}>{copy.message}</Alert>}
      {error && <Alert severity="warning">{error}</Alert>}
      {statusCheck === 'unavailable' && <Alert severity="warning">{english
        ? 'Status could not be refreshed. TDF will check this payment again.'
        : 'No pudimos actualizar el estado. Volveremos a consultar este pago.'}</Alert>}
      {statusCheck !== 'unavailable' && existingRedirect && session?.state === 'requires_customer_action' && (
        <Button variant="contained" onClick={() => navigate(session.provider, existingRedirect)} disabled={(disabled && !allowExistingSession) || busy || statusCheck === 'checking'}>
          {english ? 'Continue on the secure provider page' : 'Continuar con el pago'}
        </Button>
      )}
      {session && activeContext && POLLABLE_STATES.has(session.state) && (
        <Button
          variant="text"
          disabled={busy || statusCheck === 'checking'}
          onClick={() => refreshStatus.current?.()}
        >
          {english ? 'Refresh verified status' : 'Actualizar estado del pago'}
        </Button>
      )}
      {canReleaseAttempt && (
        <Button variant="outlined" onClick={resetKnownNoCharge} disabled={disabled || availabilityUnknown || busy}>
          {english ? 'Choose another payment method' : 'Elegir otro método de pago'}
        </Button>
      )}
      <Typography variant="caption" color="text.secondary">
        {english
          ? 'TDF never collects card numbers or security codes here. Payment success is shown only after server verification.'
          : 'TDF no pide aquí números de tarjeta ni códigos de seguridad. Un pago aparece como completado solo cuando está confirmado.'}
      </Typography>
    </PaymentMethodChoices>
    </Stack>
  );
}
