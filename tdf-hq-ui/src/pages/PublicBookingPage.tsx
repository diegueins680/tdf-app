import { bookingRecoveryLocale, rememberBookingRecoveryLocale } from '../utils/bookingRecoveryLocale';
import { Trans, useTranslation } from 'react-i18next';
import appI18n from '../i18n';
import en from '../i18n/locales/publicBooking.en';
import es from '../i18n/locales/publicBooking.es';
import PaymentMethodChoices, { PaymentMethodButton } from '../components/payments/PaymentMethodChoices';
import PaymentAlternativesNotice from '../components/payments/PaymentAlternativesNotice';
import { logger } from '../utils/logger';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { useQuery } from '@tanstack/react-query';
import { useMetaTags } from '../hooks/useMetaTags';
import {
  clearSessionPersonalData,
  readSessionPersonalData,
  writeSessionPersonalData,
} from '../utils/sessionPersonalData';
import {
  Alert,
  Autocomplete,
  Box,
  Button,
  Card,
  CardContent,
  Divider,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  Chip,
  Checkbox,
  CircularProgress,
  Grid,
  MenuItem,
  Step,
  StepLabel,
  Stepper,
  Tooltip,
  Snackbar,
  Stack,
  TextField,
  Typography,
  useMediaQuery,
} from '@mui/material';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import { DateTime } from 'luxon';
import {
  Bookings,
  getOrCreatePublicBookingIdempotency,
  loadPublicBookingLookupToken,
  storePublicBookingLookupToken,
  type PublicBookingCheckoutDTO,
  type PublicBookingQuoteDTO,
} from '../api/bookings';
import { API_BASE_URL } from '../api/client';
import { Meta } from '../api/meta';
import type { BookingDTO, DatafastCheckoutDTO, ServiceCatalogDTO } from '../api/types';
import { Engineers, type PublicEngineer } from '../api/engineers';
import { Services } from '../api/services';
import { STUDIO_MAP_URL, STUDIO_WHATSAPP_URL } from '../config/appConfig';
import { mergeServiceTypes, type ServiceType } from '../utils/serviceTypesStore';
import { bookingBillingUnitLabel } from '../utils/bookingBillingUnitLabel';
import { env } from '../utils/env';
import { useSession } from '../session/SessionContext';
import { formatCurrencyForUser, formatNumberForUser, resolveRuntimeCurrency } from '../utils/formatters';
import { buildLoginRedirectPath } from '../utils/loginRouting';
import ExperienceReviews from '../components/reviews/ExperienceReviews';
import HostedProviderCheckout from '../components/payments/HostedProviderCheckout';
import { friendlyErrorMessage } from '../api/errorMessage';
import { useDatafastBuyerPrompt } from '../components/payments/DatafastBuyerFields';
import { datafastWidgetOptions } from '../components/payments/datafastWidgetOptions';

appI18n.addResourceBundle('en', 'publicBooking', en);
appI18n.addResourceBundle('es', 'publicBooking', es);

interface FormState {
  fullName: string;
  email: string;
  phone: string;
  serviceOfferingId: string;
  serviceType: string;
  startsAt: string;
  durationMinutes: number;
  notes: string;
  engineerId: number | null;
  engineerName: string;
  resourceLabels: string[];
}


type BookingWithAliases = BookingDTO & {
  pbStartsAt?: string;
  cbStartsAt?: string;
  ubStartsAt?: string;
  pbDurationMinutes?: number;
  pbEngineerName?: string;
};

const toLocalInputValue = (date: Date) => {
  const pad = (val: number) => val.toString().padStart(2, '0');
  return `${date.getFullYear()}-${pad(date.getMonth() + 1)}-${pad(date.getDate())}T${pad(date.getHours())}:${pad(
    date.getMinutes(),
  )}`;
};

const PROFILE_STORAGE_KEY = 'tdf-public-booking-profile';
// The physical studio's opening hours use Quito time, independently of the
// visitor's timezone or the application's default display preference.
const STUDIO_TIME_ZONE = 'America/Guayaquil';
const OPEN_HOURS = { start: 8, end: 22 }; // 24h local time
const MAX_DURATION_MINUTES = (OPEN_HOURS.end - OPEN_HOURS.start) * 60;
const QUICK_SLOT_STEP_MINUTES = 30;
const BOOKING_STEPS = ['Contacto', 'Horario y confirmación'] as const;
const EMAIL_PATTERN = /^\S+@\S+\.\S+$/;

// Page column: the booking card and the service reviews stack vertically so a
// sibling can never squeeze the card into a ~120px column on phones.
const BOOKING_LAYOUT_SX = {
  minHeight: '80vh',
  display: 'flex',
  flexDirection: 'column',
  alignItems: 'center',
  justifyContent: 'center',
  gap: 3,
  py: 4,
  width: '100%',
  minWidth: 0,
} as const;
const BOOKING_COLUMN_SX = { width: '100%', maxWidth: 880, minWidth: 0 } as const;
// Informational chip rows: let long labels wrap by words instead of being
// clipped (MUI chips are single-line) or broken letter by letter.
const WRAPPING_CHIP_ROW_SX = {
  minWidth: 0,
  alignItems: { xs: 'flex-start', sm: 'center' },
  '& .MuiChip-root': { maxWidth: '100%', height: 'auto', minHeight: 24 },
  '& .MuiChip-label': {
    whiteSpace: 'normal',
    overflowWrap: 'break-word',
    wordBreak: 'normal',
    py: 0.25,
  },
} as const;

// One money format for every public price (tickets, courses, bookings).
const formatMinorAmount = (currency: string, amountMinor: number): string => {
  try {
    return formatCurrencyForUser(amountMinor / 100, currency);
  } catch {
    // A catalogue currency that is not an ISO code must not break the form.
    return `${currency} ${(amountMinor / 100).toFixed(2)}`;
  }
};

const zoneLabel = (zone: string, localStart?: string) => {
  try {
    const date = localStart ? DateTime.fromISO(localStart, { zone }) : DateTime.now().setZone(zone);
    return date.isValid ? date.toFormat('ZZZZ') : zone;
  } catch {
    return zone;
  }
};

const START_STEP_MINUTES = 15;

const normalizeServiceToken = (value: string) => {
  return value
    .trim()
    .toLowerCase()
    .normalize('NFD')
    .replace(/\p{Diacritic}/gu, '')
    .replace(/[^a-z0-9]+/g, ' ')
    .trim();
};

const resolveServiceFromToken = (raw: string, list: ServiceType[]): ServiceType | null => {
  const trimmed = raw.trim();
  if (!trimmed) return null;
  const matchByIdentity = list.find((svc) => svc.id === trimmed || svc.code === trimmed);
  if (matchByIdentity) return matchByIdentity;
  const token = normalizeServiceToken(trimmed);
  if (!token) return null;
  const exact = list.find((svc) => normalizeServiceToken(svc.name) === token);
  if (exact) return exact;
  const partial = list.find((svc) => {
    const svcToken = normalizeServiceToken(svc.name);
    return svcToken.includes(token) || token.includes(svcToken);
  });
  return partial ?? null;
};

const serviceResourceLabels = (service: ServiceType | null | undefined): string[] =>
  (service?.defaultResources ?? []).map((resource) => resource.sdrResourceName);

const ensureDiegoOption = (list: PublicEngineer[]): PublicEngineer[] => {
  return list;
};

const alignToStepMinutes = (dt: DateTime, stepMinutes = START_STEP_MINUTES) => {
  if (!dt.isValid) return dt;
  const normalized = dt.set({ second: 0, millisecond: 0 });
  const remainder = normalized.minute % stepMinutes;
  if (remainder === 0) return normalized;
  return normalized.plus({ minutes: stepMinutes - remainder });
};

const normalizeDurationMinutes = (value: number, fallback = 60): number => {
  if (!Number.isFinite(value)) return fallback;
  const rounded = Math.round(value);
  return Math.min(MAX_DURATION_MINUTES, Math.max(30, rounded));
};

export const resolveFirstAvailableShortcut = ({
  dayOffset,
  studioTimeZone,
  userTimeZone,
  now = DateTime.now(),
}: {
  dayOffset: number;
  studioTimeZone: string;
  userTimeZone: string;
  now?: DateTime;
}) => {
  const nowStudio = now
    .setZone(studioTimeZone)
    .plus({ minutes: 15 })
    .set({ second: 0, millisecond: 0 });
  const targetDayStudio = nowStudio.startOf('day').plus({ days: dayOffset });
  const openStudio = targetDayStudio.set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
  const closeStudio = targetDayStudio.set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
  const baselineStudio = dayOffset === 0 && nowStudio > openStudio ? nowStudio : openStudio;
  const roundedStudio = alignToStepMinutes(baselineStudio, QUICK_SLOT_STEP_MINUTES);
  const latestStartStudio = closeStudio.minus({ minutes: QUICK_SLOT_STEP_MINUTES });
  const limitedStudio = roundedStudio >= closeStudio ? latestStartStudio : roundedStudio;
  return limitedStudio.setZone(userTimeZone);
};

const buildInitialForm = () => {
  const start = alignToStepMinutes(DateTime.now().plus({ minutes: 90 }));
  return {
    fullName: '',
    email: '',
    phone: '',
    serviceOfferingId: '',
    serviceType: '',
    startsAt: toLocalInputValue(start.toJSDate()),
    durationMinutes: 60,
    notes: '',
    engineerId: null,
    engineerName: '',
    resourceLabels: [],
  };
};

const buildGoogleCalendarUrl = (title: string, startIso: string, durationMinutes: number, location?: string, description?: string) => {
  const start = DateTime.fromISO(startIso);
  const end = start.plus({ minutes: durationMinutes });
  const fmt = (dt: DateTime) => dt.toUTC().toFormat("yyyyLLdd'T'HHmm'00'Z");
  const params = new URLSearchParams({
    action: 'TEMPLATE',
    text: title,
    dates: `${fmt(start)}/${fmt(end)}`,
    location: location ?? 'TDF Records',
    details: description ?? '',
  });
  return `https://www.google.com/calendar/render?${params.toString()}`;
};

const escapeIcsValue = (value: string) => {
  return value
    .replace(/\\/g, '\\\\')
    .replace(/\r?\n/g, '\\n')
    .replace(/,/g, '\\,')
    .replace(/;/g, '\\;');
};

const buildIcsDataUrl = (title: string, startIso: string, durationMinutes: number, location?: string, description?: string, uid?: string) => {
  const startUtc = DateTime.fromISO(startIso).toUTC();
  const endUtc = startUtc.plus({ minutes: durationMinutes });
  const stamp = DateTime.utc();
  const fmt = (dt: DateTime) => dt.toFormat("yyyyLLdd'T'HHmmss'Z'");
  const lines = [
    'BEGIN:VCALENDAR',
    'VERSION:2.0',
    'PRODID:-//TDF//Booking//ES',
    'CALSCALE:GREGORIAN',
    'METHOD:PUBLISH',
    'BEGIN:VEVENT',
    `UID:${escapeIcsValue(uid ?? `tdf-${Date.now()}@tdf`)}`,
    `DTSTAMP:${fmt(stamp)}`,
    `DTSTART:${fmt(startUtc)}`,
    `DTEND:${fmt(endUtc)}`,
    `SUMMARY:${escapeIcsValue(title)}`,
    `LOCATION:${escapeIcsValue(location ?? 'TDF Records')}`,
    `DESCRIPTION:${escapeIcsValue(description ?? '')}`,
    'END:VEVENT',
    'END:VCALENDAR',
  ];
  const ics = lines.join('\r\n');
  return `data:text/calendar;charset=utf8,${encodeURIComponent(ics)}`;
};

const toFriendlyBookingError = (
  error: unknown,
  t: (key: 'createFailed' | 'connectionFailed') => string,
  locale: 'es' | 'en',
): string => {
  if (!(error instanceof Error)) return t('createFailed');
  const message = error.message.trim();
  if (message === '') return t('createFailed');
  const lowered = message.toLowerCase();
  if (
    lowered.includes('cors')
    || lowered.includes('v i t e')
    || lowered.includes('vite_api_base')
    || lowered.includes('origen app')
    || lowered.includes('network')
    || lowered.includes('fetch')
    || lowered.includes('conectar con el servicio')
  ) {
    return t('connectionFailed');
  }
  // friendlyErrorMessage only writes Spanish.
  return locale === 'es' ? friendlyErrorMessage(error, t('createFailed')) : message;
};

export default function PublicBookingPage({ recoveredOrder }: { recoveredOrder?: PublicBookingCheckoutDTO } = {}) {
  const { t, i18n } = useTranslation('publicBooking', { i18n: appI18n });
  const locale = i18n.resolvedLanguage?.startsWith('es') ? 'es' : 'en';
  const datafastBuyerPrompt = useDatafastBuyerPrompt(locale === 'en');
  useMetaTags({
    title: t('metaTitle'),
    description: t('metaDescription'),
  });

  const location = useLocation();
  const healthQuery = useQuery({
    queryKey: ['health'],
    queryFn: Meta.health,
    staleTime: 30_000,
    refetchInterval: 30_000,
  });
  const serviceCatalogQuery = useQuery<ServiceCatalogDTO[]>({
    queryKey: ['service-catalog', 'public'],
    queryFn: () => Services.listPublic(),
    staleTime: 5 * 60 * 1000,
  });
  const baseServices = useMemo<ServiceType[]>(() => {
    return mergeServiceTypes(serviceCatalogQuery.data, { sort: false });
  }, [serviceCatalogQuery.data]);
  const services = baseServices;
  const serviceLabels = useMemo(() => new Map(serviceCatalogQuery.data?.map(item => [
    String(item.scId), (locale === 'en' ? item.scNameEn : item.scNameEs)?.trim() || item.scName,
  ])), [locale, serviceCatalogQuery.data]);
  const bookingReturnPath = `${location.pathname}${location.search}${location.hash}`;
  const loginPath = buildLoginRedirectPath(bookingReturnPath);
  const signupPath = `${loginPath}&signup=1`;
  const { session } = useSession();
  const isMobile = useMediaQuery('(max-width:600px)');
  const appliedServiceQuery = useRef(false);
  const appliedStoredProfile = useRef(false);
  const userTimeZone = useMemo(() => {
    if (typeof Intl === 'undefined' || !Intl.DateTimeFormat) return 'UTC';
    return Intl.DateTimeFormat().resolvedOptions().timeZone ?? 'UTC';
  }, []);
  const studioTimeZone = STUDIO_TIME_ZONE;
  const studioZoneLabel = useMemo(() => zoneLabel(studioTimeZone), [studioTimeZone]);
  const studioCurrency = useMemo(() => services[0]?.currency ?? resolveRuntimeCurrency(), [services]);
  const serviceCatalogUnavailable =
    serviceCatalogQuery.isFetched && (serviceCatalogQuery.isError || (serviceCatalogQuery.data?.length ?? 0) === 0);
  const requiresManualConfirmation =
    serviceCatalogUnavailable ||
    healthQuery.isError ||
    (Boolean(healthQuery.data?.status) && String(healthQuery.data?.status).toLowerCase() !== 'ok');
  const bookingStatusChip = useMemo(() => {
    if (requiresManualConfirmation) {
      return <Chip label={t('requestStatus')} size="small" color="warning" variant="outlined" />;
    }
    if (healthQuery.isLoading && !healthQuery.data) {
      return <Chip label={t('loadingSchedule')} size="small" variant="outlined" />;
    }
    if (String(healthQuery.data?.status ?? '').toLowerCase() === 'ok') {
      return <Chip label={t('onlineBooking')} size="small" color="success" variant="outlined" />;
    }
    return <Chip label={t('guidedBooking')} size="small" variant="outlined" />;
  }, [healthQuery.data, healthQuery.isLoading, requiresManualConfirmation, t]);
  const bookingReadinessNote = useMemo(() => {
    if (!requiresManualConfirmation) return null;
    if (serviceCatalogUnavailable) {
      return t('catalogFailed');
    }
    return t('manualConfirmation');
  }, [requiresManualConfirmation, serviceCatalogUnavailable, t]);
  const pageEyebrow = t('eyebrow');
  const pageTitle = t('title');
  const pageDescription = t('intro');
  const notesPlaceholder = t('notesPlaceholder');
  const [form, setForm] = useState<FormState>(buildInitialForm);
  const serviceLabel = serviceLabels.get(form.serviceOfferingId) ?? form.serviceType;
  const userZoneLabel = useMemo(() => zoneLabel(userTimeZone, form.startsAt), [userTimeZone, form.startsAt]);
  const [submitting, setSubmitting] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [success, setSuccess] = useState<BookingDTO | null>(recoveredOrder?.booking ?? null);
  const [checkoutSuccess, setCheckoutSuccess] = useState<PublicBookingCheckoutDTO | null>(recoveredOrder ?? null);
  const [authoritativeQuote, setAuthoritativeQuote] = useState<PublicBookingQuoteDTO | null>(null);
  const [paymentBusy, setPaymentBusy] = useState(false);
  const [hostedPaymentLocked, setHostedPaymentLocked] = useState(false);
  const [attemptedPaymentMethod, setAttemptedPaymentMethod] = useState<string | null>(null);
  const [paymentError, setPaymentError] = useState<string | null>(null);
  const [datafastCheckout, setDatafastCheckout] = useState<DatafastCheckoutDTO | null>(null);
  const [datafastDialogOpen, setDatafastDialogOpen] = useState(false);
  const [datafastWidgetKey, setDatafastWidgetKey] = useState(0);
  const datafastFormRef = useRef<HTMLDivElement>(null);
  const [paypalReady, setPaypalReady] = useState(false);
  const [paypalDialogOpen, setPaypalDialogOpen] = useState(false);
  const [paypalOrderId, setPaypalOrderId] = useState<string | null>(null);
  const paypalButtonRef = useRef<HTMLDivElement>(null);
  const paypalClientId = useMemo(() => env.read('VITE_PAYPAL_CLIENT_ID') ?? '', []);
  const [manualDialogOpen, setManualDialogOpen] = useState(false);
  const [manualReference, setManualReference] = useState('');
  const [manualReferenceError, setManualReferenceError] = useState<string | null>(null);
  const manualReferenceInput = useRef<HTMLInputElement>(null);
  const [termsAccepted, setTermsAccepted] = useState(false);
  const bookingIdempotency = useRef<{ fingerprint: string; key: string } | null>(null);
  const [rememberProfile, setRememberProfile] = useState(false);
  const [editContact, setEditContact] = useState(false);
  const [contactAttempted, setContactAttempted] = useState(false);
  const contactEmailInput = useRef<HTMLInputElement>(null);
  const contactNameInput = useRef<HTMLInputElement>(null);
  const contactEditButton = useRef<HTMLButtonElement>(null);
  const contactFocusTarget = useRef<'fields' | 'summary' | 'email' | null>(null);
  const [engineers, setEngineers] = useState<PublicEngineer[]>([]);
  const [engineersLoading, setEngineersLoading] = useState(false);
  const [engineersError, setEngineersError] = useState<string | null>(null);
  const [durationNotice, setDurationNotice] = useState<string | null>(null);
  const [availabilityNonce, setAvailabilityNonce] = useState(0);
  const [availabilityStatus, setAvailabilityStatus] = useState<'idle' | 'checking' | 'available' | 'unavailable' | 'unknown'>('idle');
  const [availabilityFeedback, setAvailabilityFeedback] = useState<{ reason: string } | { key: string } | null>(null);
  const availabilityNote = availabilityFeedback && ('reason' in availabilityFeedback ? availabilityFeedback.reason : t(availabilityFeedback.key));
  const [assignEngineerLater, setAssignEngineerLater] = useState(false);
  const [snackbar, setSnackbar] = useState<{ open: boolean; message: string }>({ open: false, message: '' });
  const [activeStep, setActiveStep] = useState(0);

  useEffect(() => {
    if (!services.length) return;
    setForm((prev) => {
      const serviceStillValid = services.some((svc) => svc.id === prev.serviceOfferingId);
      if (serviceStillValid) return prev;
      const nextService = services[0];
      if (!nextService) return prev;
      return {
        ...prev,
        serviceOfferingId: nextService.id,
        serviceType: nextService.name,
        resourceLabels: serviceResourceLabels(nextService),
      };
    });
  }, [services]);

  useEffect(() => {
    if (appliedStoredProfile.current) return;
    if (typeof window === 'undefined') return;
    appliedStoredProfile.current = true;
    try {
      const raw = readSessionPersonalData(PROFILE_STORAGE_KEY);
      if (!raw) return;
      const stored = JSON.parse(raw) as Partial<FormState>;
      const nextService = services.find((service) => service.id === stored.serviceOfferingId) ?? services[0];
      setForm((prev) => ({
        ...prev,
        fullName: stored.fullName ?? prev.fullName,
        email: stored.email ?? prev.email,
        phone: stored.phone ?? prev.phone,
        serviceOfferingId: nextService?.id ?? '',
        serviceType: nextService?.name ?? '',
        resourceLabels: serviceResourceLabels(nextService),
      }));
      setRememberProfile(true);
    } catch {
      // ignore parsing issues
    }
  }, [services]);

  useEffect(() => {
    if (appliedServiceQuery.current) return;
    if (!services.length) return;
    const params = new URLSearchParams(location.search);
    const rawToken = params.get('service') ?? params.get('servicio');
    if (!rawToken) return;
    const match = resolveServiceFromToken(rawToken, services);
    if (!match) return;
    appliedServiceQuery.current = true;
    setForm((prev) => ({
      ...prev,
      serviceOfferingId: match.id,
      serviceType: match.name,
      resourceLabels: serviceResourceLabels(match),
    }));
  }, [location.search, services]);

  useEffect(() => {
    if (!session?.displayName) return;
    setForm((prev) => {
      if (prev.fullName.trim()) return prev;
      return { ...prev, fullName: session.displayName };
    });
  }, [session]);

  useEffect(() => {
    if (!session?.username) return;
    setForm((prev) => {
      const normalizedEmail = prev.email.trim() || (session.username.includes('@') ? session.username : '');
      if (!normalizedEmail || normalizedEmail === prev.email) return prev;
      return { ...prev, email: normalizedEmail };
    });
  }, [session]);

  useEffect(() => {
    if (typeof window === 'undefined') return;
    if (!rememberProfile) {
      clearSessionPersonalData(PROFILE_STORAGE_KEY);
      return;
    }
    const payload = {
      fullName: form.fullName.trim(),
      email: form.email.trim(),
      phone: form.phone.trim(),
      serviceOfferingId: form.serviceOfferingId,
    };
    writeSessionPersonalData(PROFILE_STORAGE_KEY, JSON.stringify(payload));
  }, [rememberProfile, form.fullName, form.email, form.phone, form.serviceOfferingId]);

  useEffect(() => {
    setEngineersLoading(true);
    Engineers.listPublic()
      .then((list) => {
        const withDiego = ensureDiegoOption(list);
        setEngineers(withDiego);
        setEngineersError(withDiego.length === 0 ? 'enterEngineer' : null);
      })
      .catch(() => {
        setEngineers([]);
        setEngineersError('engineerCatalogUnavailable');
      })
      .finally(() => setEngineersLoading(false));
  }, []);

  const formDisabled = submitting || Boolean(success) || serviceCatalogUnavailable;

  const sanitizeStart = useCallback(
    (candidate: DateTime, durationMinutes: number) => {
      if (!candidate.isValid) return candidate;
      const now = DateTime.now().setZone(userTimeZone).plus({ minutes: 15 });
      let next = candidate < now ? now : candidate;
      const openStudio = next.setZone(studioTimeZone).set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
      const closeStudio = next.setZone(studioTimeZone).set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });

      let startStudio = next.setZone(studioTimeZone);
      if (startStudio < openStudio) {
        next = openStudio.setZone(userTimeZone);
        startStudio = next.setZone(studioTimeZone);
      }
      const latestStartStudio = closeStudio.minus({ minutes: durationMinutes });
      if (startStudio > latestStartStudio) {
        const clamped = latestStartStudio < openStudio ? openStudio : latestStartStudio;
        next = clamped.setZone(userTimeZone);
      }
      return alignToStepMinutes(next);
    },
    [studioTimeZone, userTimeZone],
  );

  const resetForm = useCallback(() => {
    setSuccess(null);
    setCheckoutSuccess(null);
    setAuthoritativeQuote(null);
    setPaymentError(null);
    setDatafastCheckout(null);
    setDatafastDialogOpen(false);
    setPaypalOrderId(null);
    setPaypalDialogOpen(false);
    setManualDialogOpen(false);
    setManualReference('');
    setTermsAccepted(false);
    bookingIdempotency.current = null;
    setError(null);
    setSubmitting(false);
    setActiveStep(0);
    setContactAttempted(false);
    const nextService = services[0];
    setForm({
      ...buildInitialForm(),
      serviceOfferingId: nextService?.id ?? '',
      serviceType: nextService?.name ?? '',
      resourceLabels: serviceResourceLabels(nextService),
    });
    setAssignEngineerLater(false);
  }, [services]);

  useEffect(() => {
    const parsed = DateTime.fromISO(form.startsAt, { zone: userTimeZone });
    const duration = normalizeDurationMinutes(form.durationMinutes);
    if (!parsed.isValid) {
      setAvailabilityStatus('idle');
      setAvailabilityFeedback(null);
      setAuthoritativeQuote(null);
      return;
    }
    if (!form.serviceOfferingId) {
      setAvailabilityStatus('idle');
      setAvailabilityFeedback(null);
      setAuthoritativeQuote(null);
      return;
    }
    const controller = new AbortController();
    let didTimeout = false;
    const timeoutId = window.setTimeout(() => {
      didTimeout = true;
      controller.abort();
    }, 8000);
    const startsAtUtc = parsed.toUTC().toISO();
    if (!startsAtUtc) return () => window.clearTimeout(timeoutId);
    setAvailabilityStatus('checking');
    setAvailabilityFeedback(null);
    setAuthoritativeQuote(null);
    setTermsAccepted(false);
    bookingIdempotency.current = null;
    const url = `${API_BASE_URL}/bookings/public/availability?serviceOfferingId=${encodeURIComponent(form.serviceOfferingId)}&startsAt=${encodeURIComponent(startsAtUtc)}&durationMinutes=${duration}`;
    fetch(url, { signal: controller.signal })
      .then(async (res) => {
        if (!res.ok) throw new Error(`status ${res.status}`);
        const data = (await res.json()) as {
          available?: boolean;
          isAvailable?: boolean;
          reason?: string;
          quote?: PublicBookingQuoteDTO | null;
        } | null;
        if (controller.signal.aborted) return;
        setAuthoritativeQuote(data?.quote ?? null);
        const isAvailable = data?.available ?? data?.isAvailable;
        if (isAvailable === false) {
          setAvailabilityStatus('unavailable');
          setAvailabilityFeedback(data?.reason ? { reason: data.reason } : { key: 'alreadyBooked' });
        } else if (isAvailable === true) {
          setAvailabilityStatus('available');
          setAvailabilityFeedback(null);
        } else {
          setAvailabilityStatus('unknown');
          setAvailabilityFeedback({ key: 'availabilityUnknown' });
        }
      })
      .catch((err) => {
        if (controller.signal.aborted && !didTimeout) return;
        setAuthoritativeQuote(null);
        if (controller.signal.aborted) {
          setAvailabilityStatus('unknown');
          setAvailabilityFeedback({ key: 'availabilityTimeout' });
          return;
        }
        logger.warn('No se pudo verificar disponibilidad', err);
        setAvailabilityStatus('unknown');
        setAvailabilityFeedback({ key: 'availabilityUnknown' });
      });
    return () => {
      window.clearTimeout(timeoutId);
      controller.abort();
    };
  }, [availabilityNonce, form.durationMinutes, form.serviceOfferingId, form.startsAt, userTimeZone]);

  const nameError = form.fullName.trim() ? null : t('nameRequired');
  const emailError = !form.email.trim()
    ? t('emailRequired')
    : EMAIL_PATTERN.test(form.email.trim()) ? null : t('emailInvalid');
  const contactValid = !nameError && !emailError;
  const contactSummarized = Boolean(session) && !editContact && contactValid;
  useEffect(() => {
    if (activeStep !== 0) return;
    if (contactFocusTarget.current === 'email') {
      contactEmailInput.current?.focus();
    } else if (contactFocusTarget.current === 'fields' && !contactSummarized) {
      contactNameInput.current?.focus();
    } else if (contactFocusTarget.current === 'summary' && contactSummarized) {
      contactEditButton.current?.focus();
    }
    contactFocusTarget.current = null;
  }, [activeStep, contactSummarized]);

  const showContactErrors = () => {
    setContactAttempted(true);
    if (activeStep === 0) {
      (nameError ? contactNameInput : contactEmailInput).current?.focus();
    } else {
      contactFocusTarget.current = nameError ? 'fields' : 'email';
      setActiveStep(0);
    }
  };

  const validateScheduleStep = () => {
    const selectedService = services.find((service) => service.id === form.serviceOfferingId);
    if (!selectedService) return t('selectService');
    const parsedStartLocal = DateTime.fromISO(form.startsAt, { zone: userTimeZone });
    if (!parsedStartLocal.isValid) return t('validDate');
    const now = DateTime.now().setZone(userTimeZone);
    if (parsedStartLocal < now.plus({ minutes: 15 })) {
      return t('leadTime');
    }
    const durationMinutes = normalizeDurationMinutes(form.durationMinutes);
    const startStudio = parsedStartLocal.setZone(studioTimeZone);
    const openStudio = startStudio.set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
    const closeStudio = startStudio.set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
    const proposedEndStudio = startStudio.plus({ minutes: durationMinutes });
    const openUser = openStudio.setZone(userTimeZone);
    const closeUser = closeStudio.setZone(userTimeZone);
    if (startStudio < openStudio) {
      return t('outsideHours', { open: openStudio.toFormat('HH:mm'), close: closeStudio.toFormat('HH:mm'), studioZone: studioZoneLabel, userZone: userZoneLabel, localOpen: openUser.toFormat('HH:mm'), localClose: closeUser.toFormat('HH:mm') });
    }
    if (proposedEndStudio > closeStudio) {
      const remaining = Math.max(0, Math.floor(closeStudio.diff(startStudio, 'minutes').minutes));
      return t('endBeforeClose', { close: closeStudio.toFormat('HH:mm'), zone: studioZoneLabel, minutes: remaining });
    }
    if (selectedService.requiresEngineer && !assignEngineerLater && !form.engineerId && !form.engineerName.trim()) {
      return t('selectEngineer');
    }
    if (availabilityStatus === 'unavailable') {
      return availabilityNote ?? t('chooseAnotherTime');
    }
    return null;
  };

  const goToScheduleStep = () => {
    setError(null);
    if (!contactValid) {
      showContactErrors();
      return;
    }
    setActiveStep(1);
  };

  const handleSubmit = async () => {
    setError(null);
    setSuccess(null);
    if (availabilityStatus === 'checking') {
      setError(t('waitForQuote'));
      return;
    }

    if (!contactValid) {
      showContactErrors();
      return;
    }
    const scheduleError = validateScheduleStep();
    if (scheduleError) {
      setError(scheduleError);
      return;
    }

    const parsedStartLocal = DateTime.fromISO(form.startsAt, { zone: userTimeZone });
    const durationMinutes = normalizeDurationMinutes(form.durationMinutes);
    if (!parsedStartLocal.isValid) {
      setError(t('validDate'));
      return;
    }

    setSubmitting(true);
    const selectedService = services.find((service) => service.id === form.serviceOfferingId);
    if (!selectedService) {
      setError(t('serviceUnavailable'));
      setSubmitting(false);
      return;
    }
    const engineerPartyId = assignEngineerLater ? null : form.engineerId;
    const engineerName = assignEngineerLater ? null : form.engineerName.trim() || null;
    try {
      const startsAtIso = parsedStartLocal.toUTC().toISO();
      if (!startsAtIso) throw new Error(t('invalidStart'));
      if (authoritativeQuote) {
        if (!termsAccepted) {
          setError(t('termsRequired'));
          return;
        }
        const checkoutPayload = {
          pbcFullName: form.fullName.trim(),
          pbcEmail: form.email.trim(),
          pbcPhone: form.phone.trim() || null,
          pbcServiceOfferingId: selectedService.id,
          pbcStartsAt: startsAtIso,
          pbcDurationMinutes: durationMinutes,
          pbcNotes: form.notes.trim() || null,
          pbcEngineerPartyId: engineerPartyId,
          pbcEngineerName: engineerName,
          pbcResourceIds: null,
          pbcTermsAccepted: true,
        };
        bookingIdempotency.current = await getOrCreatePublicBookingIdempotency(
          'checkout',
          checkoutPayload,
          bookingIdempotency.current,
        );
        const checkout = await Bookings.createPublicCheckout(
          checkoutPayload,
          bookingIdempotency.current.key,
        );
        storePublicBookingLookupToken(checkout.booking.bookingId, checkout.lookupToken);
        if (bookingRecoveryLocale(location.pathname, location.state)) {
          rememberBookingRecoveryLocale(checkout.booking.bookingId, locale);
        }
        setCheckoutSuccess(checkout);
        setSuccess(checkout.booking);
      } else {
        const bookingPayload = {
          pbFullName: form.fullName.trim(),
          pbEmail: form.email.trim(),
          pbPhone: form.phone.trim() || null,
          pbServiceOfferingId: selectedService.id,
          pbStartsAt: startsAtIso,
          pbDurationMinutes: durationMinutes,
          pbNotes: form.notes.trim() || null,
          pbEngineerPartyId: engineerPartyId,
          pbEngineerName: engineerName,
          pbResourceIds: null,
        };
        bookingIdempotency.current = await getOrCreatePublicBookingIdempotency(
          'tentative',
          bookingPayload,
          bookingIdempotency.current,
        );
        const dto = await Bookings.createPublic(
          bookingPayload,
          bookingIdempotency.current.key,
        );
        setSuccess(dto);
      }
    } catch (err) {
      setError(toFriendlyBookingError(err, t, locale));
    } finally {
      setSubmitting(false);
    }
  };

  const handleFormSubmit = (event: React.FormEvent<HTMLFormElement>) => {
    event.preventDefault();
    if (formDisabled) return;
    if (activeStep === 0) {
      goToScheduleStep();
      return;
    }
    void handleSubmit();
  };

  const bookingWindow = useMemo(() => {
    if (!form.startsAt) return null;
    const startLocal = DateTime.fromISO(form.startsAt, { zone: userTimeZone });
    if (!startLocal.isValid) return null;
    const duration = normalizeDurationMinutes(form.durationMinutes);
    const startStudio = startLocal.setZone(studioTimeZone);
    const openStudio = startStudio.set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
    const closeStudio = startStudio.set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
    const endStudio = startStudio.plus({ minutes: duration });
    const endLocal = endStudio.setZone(userTimeZone);
    return { startLocal, endLocal, startStudio, endStudio, openStudio, closeStudio, duration };
  }, [form.durationMinutes, form.startsAt, studioTimeZone, userTimeZone]);

  const servicePriceLookup = useMemo(() => {
    const map = new Map<string, string>();
    services.forEach((svc) => {
      if (svc.priceCents == null) return;
      const display = formatMinorAmount(svc.currency, svc.priceCents);
      const label = bookingBillingUnitLabel(svc.billingUnit, locale);
      const unit = label ? ` / ${label}` : '';
      map.set(svc.id, `${display}${unit}`);
    });
    return map;
  }, [locale, services]);
  const estimatePriceLabel = useMemo(() => {
    if (authoritativeQuote?.durationMinutes === normalizeDurationMinutes(form.durationMinutes)) {
      return t('totalAndDeposit', { total: formatMinorAmount(authoritativeQuote.currency, authoritativeQuote.totalMinor), deposit: formatMinorAmount(authoritativeQuote.currency, authoritativeQuote.depositMinor) });
    }
    const svc = services.find((service) => service.id === form.serviceOfferingId);
    if (svc?.priceCents == null) return null;
    const base = formatMinorAmount(svc.currency, svc.priceCents);
    if (svc.billingUnit?.toLowerCase().includes('hora')) {
      const hours = Math.max(0.5, normalizeDurationMinutes(form.durationMinutes) / 60);
      return t('hourlyEstimate', { amount: formatMinorAmount(svc.currency, svc.priceCents * hours), hours: formatNumberForUser(hours, { maximumFractionDigits: 1 }) });
    }
    const label = bookingBillingUnitLabel(svc.billingUnit, locale);
    return `${base}${label ? ` / ${label}` : ''}`;
  }, [authoritativeQuote, form.durationMinutes, form.serviceOfferingId, locale, services, t]);
  const selectedPrice = servicePriceLookup.get(form.serviceOfferingId);

  const priceBanner = useMemo(() => {
    if (!serviceLabel) return null;
    const estimate = estimatePriceLabel ?? selectedPrice;
    if (!estimate) return null;
    return t('estimatedFor', { service: serviceLabel, estimate });
  }, [serviceLabel, estimatePriceLabel, selectedPrice, t]);

  const minStartDate = useMemo(() => {
    const nowStudio = DateTime.now().setZone(studioTimeZone);
    const openToday = nowStudio.set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
    const closeToday = nowStudio.set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
    let candidate = nowStudio.plus({ minutes: START_STEP_MINUTES });
    if (candidate < openToday) candidate = openToday;
    if (candidate > closeToday) candidate = openToday.plus({ days: 1 });
    return alignToStepMinutes(candidate.setZone(userTimeZone));
  }, [studioTimeZone, userTimeZone]);

  const minStartValue = useMemo(() => toLocalInputValue(minStartDate.toJSDate()), [minStartDate]);
  const minStartValueForInput = useMemo(
    () => toLocalInputValue(alignToStepMinutes(minStartDate.startOf('day')).toJSDate()),
    [minStartDate],
  );

  useEffect(() => {
    const current = DateTime.fromISO(form.startsAt, { zone: userTimeZone });
    if (!current.isValid || current < minStartDate) {
      setForm((prev) => ({ ...prev, startsAt: minStartValue }));
      return;
    }
    const aligned = alignToStepMinutes(current);
    if (!aligned.equals(current)) {
      setForm((prev) => ({ ...prev, startsAt: toLocalInputValue(aligned.toJSDate()) }));
    }
  }, [form.startsAt, minStartDate, minStartValue, userTimeZone]);
  const formattedStart = useMemo(() => {
    if (!bookingWindow) return null;
    return bookingWindow.startLocal.setLocale(locale).toLocaleString(DateTime.DATETIME_MED_WITH_WEEKDAY);
  }, [bookingWindow, locale]);
  const suggestedRooms = useMemo(
    () => serviceResourceLabels(services.find((service) => service.id === form.serviceOfferingId)),
    [form.serviceOfferingId, services],
  );
  const selectedServiceRequiresEngineer =
    services.find((service) => service.id === form.serviceOfferingId)?.requiresEngineer ?? false;

  const buildSummary = useCallback(
    (booking?: BookingDTO | null) => {
      const bookingWithAliases = booking as BookingWithAliases | undefined;
      const successStartIso =
        bookingWithAliases?.pbStartsAt ??
        bookingWithAliases?.cbStartsAt ??
        bookingWithAliases?.ubStartsAt ??
        booking?.startsAt;
      const startLabel =
        successStartIso && typeof successStartIso === 'string'
          ? DateTime.fromISO(successStartIso).setZone(userTimeZone).setLocale(locale).toLocaleString(DateTime.DATETIME_MED_WITH_WEEKDAY)
          : formattedStart ?? form.startsAt;
      const duration =
        (booking?.startsAt && booking?.endsAt
          ? Math.max(
              30,
              Math.round(DateTime.fromISO(booking.endsAt).diff(DateTime.fromISO(booking.startsAt), 'minutes').minutes),
            )
          : null) ?? bookingWithAliases?.pbDurationMinutes ?? form.durationMinutes;
      const engineerName = booking?.engineerName ?? bookingWithAliases?.pbEngineerName ?? form.engineerName;
      const roomsFromBooking =
        booking?.resources?.map((r) => r.brRoomName).filter((name): name is string => Boolean(name)) ??
        (form.resourceLabels.length ? form.resourceLabels : suggestedRooms);
      const price = estimatePriceLabel ?? selectedPrice ?? t('toBeConfirmed');
      const lines = [
        t('summaryTitle'),
        t('serviceValue', { service: serviceLabels.get(booking?.serviceOfferingId ?? form.serviceOfferingId) ?? booking?.serviceType ?? form.serviceType }),
        t('startValue', { start: startLabel }),
        t('durationValue', { minutes: duration }),
        t('referencePrice', { price }),
      ];
      if (roomsFromBooking.length) {
        lines.push(t('roomsValue', { rooms: roomsFromBooking.join(' + ') }));
      }
      if (engineerName) {
        lines.push(t('engineerValue', { engineer: engineerName }));
      }
      return lines.join('\n');
    },
    [estimatePriceLabel, form.durationMinutes, form.engineerName, form.resourceLabels, form.serviceOfferingId, form.serviceType, form.startsAt, formattedStart, locale, selectedPrice, serviceLabels, suggestedRooms, t, userTimeZone],
  );

  const copySummary = useCallback(
    async (booking?: BookingDTO | null) => {
      try {
        const summary = buildSummary(booking);
        await navigator.clipboard.writeText(summary);
        setSnackbar({ open: true, message: 'summaryCopied' });
      } catch {
        setSnackbar({ open: true, message: 'copyFailed' });
      }
    },
    [buildSummary],
  );

  const firstAvailable = useCallback(
    (dayOffset: number) => {
      return resolveFirstAvailableShortcut({ dayOffset, studioTimeZone, userTimeZone });
    },
    [studioTimeZone, userTimeZone],
  );

  useEffect(() => {
    setForm((prev) => {
      if (
        prev.resourceLabels.length === suggestedRooms.length
        && prev.resourceLabels.every((room, index) => room === suggestedRooms[index])
      ) return prev;
      return { ...prev, resourceLabels: suggestedRooms };
    });
  }, [suggestedRooms]);

  const maxDurationUntilClose = useMemo(() => {
    if (!bookingWindow) return null;
    const minutes = Math.floor(bookingWindow.closeStudio.diff(bookingWindow.startStudio, 'minutes').minutes);
    if (minutes <= 0) return 0;
    return minutes;
  }, [bookingWindow]);

  const engineerValue =
    engineers.find((opt) => opt.peId === form.engineerId) ??
    (form.engineerName ? { peId: -1, peName: form.engineerName } : null);

  const exactEngineerIdByName = useMemo(() => {
    const lookup = new Map<string, number | null>();
    engineers.forEach((engineer) => {
      const normalized = engineer.peName.trim().toLowerCase();
      if (!normalized) return;
      const current = lookup.get(normalized);
      if (current === undefined) {
        lookup.set(normalized, engineer.peId);
        return;
      }
      if (current !== engineer.peId) {
        lookup.set(normalized, null);
      }
    });
    return lookup;
  }, [engineers]);

  const clearSavedProfile = () => {
    setRememberProfile(false);
    setForm((prev) => ({
      ...prev,
      fullName: '',
      email: '',
      phone: '',
    }));
  };

  const outOfHours = useMemo(() => {
    if (!bookingWindow) return null;
    const { startStudio, endStudio, openStudio, closeStudio } = bookingWindow;
    if (startStudio < openStudio) {
      return t('opensAt', { open: openStudio.toFormat('HH:mm'), studioZone: studioZoneLabel, localOpen: openStudio
        .setZone(userTimeZone)
        .toFormat('HH:mm'), userZone: userZoneLabel });
    }
    if (endStudio > closeStudio) {
      return t('exceedsClosing', { close: closeStudio.toFormat('HH:mm'), zone: studioZoneLabel });
    }
    return null;
  }, [bookingWindow, studioZoneLabel, t, userTimeZone, userZoneLabel]);

  const durationLimitLabel = useMemo(() => {
    if (maxDurationUntilClose == null) return null;
    const closeLabel = bookingWindow?.closeStudio
      ? `${bookingWindow.closeStudio.toFormat('HH:mm')} (${studioZoneLabel})`
      : `${OPEN_HOURS.end}:00`;
    if (maxDurationUntilClose <= 0) {
      return t('chooseEarlier', { closing: closeLabel });
    }
    return t('maxDuration', { minutes: maxDurationUntilClose, closing: closeLabel });
  }, [bookingWindow, maxDurationUntilClose, studioZoneLabel, t]);

  const availabilityHelperText = useMemo(() => {
    const open = bookingWindow?.openStudio
      ?? DateTime.now()
        .setZone(studioTimeZone)
        .set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
    const close = bookingWindow?.closeStudio
      ?? DateTime.now()
        .setZone(studioTimeZone)
        .set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
    const openUser = open.setZone(userTimeZone);
    const closeUser = close.setZone(userTimeZone);
    const base = t('studioAndLocalHours', { open: open.toFormat('HH:mm'), close: close.toFormat('HH:mm'), studioZone: studioZoneLabel, localOpen: openUser.toFormat('HH:mm'), localClose: closeUser.toFormat('HH:mm'), userZone: userZoneLabel });
    if (availabilityStatus === 'checking') return t('checkingAvailability', { hours: base });
    if (availabilityStatus === 'unavailable') return t('timeUnavailable', { hours: base });
    if (availabilityStatus === 'available') return t('timeAvailable', { hours: base });
    if (availabilityNote) return `${base} ${availabilityNote}`;
    return base;
  }, [bookingWindow?.openStudio, bookingWindow?.closeStudio, studioTimeZone, userTimeZone, t, studioZoneLabel, userZoneLabel, availabilityStatus, availabilityNote]);

  const timeWarnings = useMemo(() => {
    const warnings: string[] = [];
    const parsedStart = DateTime.fromISO(form.startsAt || '', { zone: userTimeZone });
    if (!parsedStart.isValid) {
      warnings.push(t('dateForAvailability'));
      return warnings;
    }
    const minutesAway = parsedStart.diff(DateTime.now().setZone(userTimeZone), 'minutes').minutes;
    if (minutesAway < 90) warnings.push(t('advanceNotice'));
    const startStudio = parsedStart.setZone(studioTimeZone);
    if (startStudio.hour < OPEN_HOURS.start || startStudio.hour >= OPEN_HOURS.end) {
      warnings.push(t('studioHours', { open: OPEN_HOURS.start, close: OPEN_HOURS.end, zone: studioZoneLabel }));
    }
    if (availabilityStatus === 'unavailable') warnings.push(availabilityNote ?? t('appearsBooked'));
    return warnings;
  }, [availabilityNote, availabilityStatus, form.startsAt, studioTimeZone, studioZoneLabel, t, userTimeZone]);

  const computeMaxDurationForStart = useCallback(
    (startValue: string) => {
      const startLocal = DateTime.fromISO(startValue, { zone: userTimeZone });
      if (!startLocal.isValid) return null;
      const startStudio = startLocal.setZone(studioTimeZone);
      const closeStudio = startStudio.set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
      const diffMinutes = Math.floor(closeStudio.diff(startStudio, 'minutes').minutes);
      return diffMinutes > 0 ? diffMinutes : 0;
    },
    [studioTimeZone, userTimeZone],
  );

  const clampDurationForStart = useCallback(
    (startValue: string, desiredMinutes: number) => {
      const max = computeMaxDurationForStart(startValue);
      if (max == null || max <= 0) return desiredMinutes;
      return Math.max(30, Math.min(desiredMinutes, max));
    },
    [computeMaxDurationForStart],
  );

  const suggestedSlots = useMemo(() => {
    const slots: { value: string; label: string; helper: string }[] = [];
    const duration = normalizeDurationMinutes(form.durationMinutes);
    const nowUser = DateTime.now().setZone(userTimeZone).plus({ minutes: 15 });
    const baseDay = DateTime.fromISO(form.startsAt || '', { zone: userTimeZone });
    const day = (baseDay.isValid ? baseDay : nowUser).setZone(studioTimeZone).startOf('day');

    const openStudio = day
      .setZone(studioTimeZone)
      .set({ hour: OPEN_HOURS.start, minute: 0, second: 0, millisecond: 0 });
    const closeStudio = day
      .setZone(studioTimeZone)
      .set({ hour: OPEN_HOURS.end, minute: 0, second: 0, millisecond: 0 });
    let cursorUser = openStudio.setZone(userTimeZone);
    if (cursorUser < nowUser && cursorUser.hasSame(nowUser, 'day')) {
      cursorUser = nowUser.startOf('minute');
    }

    const pushSlot = (dtUser: DateTime) => {
      if (!dtUser.isValid) return;
      const startStudio = dtUser.setZone(studioTimeZone);
      const endStudio = startStudio.plus({ minutes: duration });
      if (startStudio < openStudio || endStudio > closeStudio) return;
      const helper = t('slotZones', { local: dtUser.setLocale(locale).toFormat('EEE dd HH:mm'), userZone: userZoneLabel, studio: startStudio.toFormat('HH:mm'), studioZone: studioZoneLabel });
      slots.push({
        value: toLocalInputValue(dtUser.toJSDate()),
        label: dtUser.toFormat('HH:mm'),
        helper,
      });
    };

    let guard = 0;
    while (guard < 48) {
      pushSlot(cursorUser);
      cursorUser = cursorUser.plus({ minutes: 30 });
      guard += 1;
      if (cursorUser.plus({ minutes: duration }) > closeStudio.setZone(userTimeZone)) break;
    }

    return slots.slice(0, 12);
  }, [form.durationMinutes, form.startsAt, locale, studioTimeZone, studioZoneLabel, t, userTimeZone, userZoneLabel]);

  const checkoutLookupToken = useMemo(() => {
    if (!checkoutSuccess) return null;
    return checkoutSuccess.lookupToken
      ?? loadPublicBookingLookupToken(checkoutSuccess.booking.bookingId);
  }, [checkoutSuccess]);
  const datafastReturnUrl = useMemo(() => {
    if (!checkoutSuccess || typeof window === 'undefined') return '';
    return new URL(
      `/reservas/orden/${checkoutSuccess.booking.bookingId}`,
      window.location.origin,
    ).toString();
  }, [checkoutSuccess]);

  const handleDatafastDeposit = useCallback(async () => {
    setAttemptedPaymentMethod('datafast');
    if (!checkoutSuccess || !checkoutLookupToken) {
      setPaymentError('orderAccessMissing');
      return;
    }
    const buyer = await datafastBuyerPrompt.requestBuyer();
    if (!buyer) return;
    setPaymentBusy(true);
    setPaymentError(null);
    try {
      const providerCheckout = await Bookings.createPublicDatafastCheckout(
        checkoutSuccess.booking.bookingId,
        checkoutLookupToken,
        buyer,
      );
      setDatafastCheckout(providerCheckout);
      setDatafastDialogOpen(true);
      setDatafastWidgetKey((current) => current + 1);
    } catch {
      setPaymentError('datafastFailed');
    } finally {
      setPaymentBusy(false);
    }
  }, [checkoutLookupToken, checkoutSuccess, datafastBuyerPrompt]);

  const handlePaypalDeposit = useCallback(async () => {
    setAttemptedPaymentMethod('paypal');
    if (!checkoutSuccess || !checkoutLookupToken) {
      setPaymentError('orderAccessMissing');
      return;
    }
    if (!paypalClientId) {
      setPaymentError('paypalUnavailable');
      return;
    }
    setPaymentBusy(true);
    setPaymentError(null);
    try {
      const providerOrder = await Bookings.createPublicPaypalOrder(
        checkoutSuccess.booking.bookingId,
        checkoutLookupToken,
      );
      setPaypalOrderId(providerOrder.pcPaypalOrderId);
      setPaypalDialogOpen(true);
    } catch {
      setPaymentError('paypalOrderFailed');
    } finally {
      setPaymentBusy(false);
    }
  }, [checkoutLookupToken, checkoutSuccess, paypalClientId]);

  const handleManualDeposit = useCallback(async () => {
    setAttemptedPaymentMethod('bank_transfer');
    if (!checkoutSuccess || !checkoutLookupToken) {
      setPaymentError('orderAccessMissing');
      return;
    }
    setPaymentBusy(true);
    setPaymentError(null);
    try {
      const updated = await Bookings.selectPublicManualPayment(
        checkoutSuccess.booking.bookingId,
        checkoutLookupToken,
      );
      setCheckoutSuccess({ ...updated, lookupToken: checkoutLookupToken });
      setManualDialogOpen(true);
    } catch {
      setPaymentError('transferFailed');
    } finally {
      setPaymentBusy(false);
    }
  }, [checkoutLookupToken, checkoutSuccess]);

  const handleManualEvidenceSubmit = useCallback(async () => {
    if (!checkoutSuccess || !checkoutLookupToken) return;
    const reference = manualReference.trim();
    if (reference.length < 3 || reference.length > 120) {
      setManualReferenceError(t('invalidReference'));
      manualReferenceInput.current?.focus();
      return;
    }
    setManualReferenceError(null);
    setPaymentBusy(true);
    setPaymentError(null);
    try {
      const updated = await Bookings.submitPublicManualEvidence(
        checkoutSuccess.booking.bookingId,
        reference,
        checkoutLookupToken,
      );
      setCheckoutSuccess({ ...updated, lookupToken: checkoutLookupToken });
      setManualDialogOpen(false);
      setManualReference('');
      setManualReferenceError(null);
      setSnackbar({
        open: true,
        message: 'referenceSent',
      });
    } catch {
      setPaymentError('referenceFailed');
    } finally {
      setPaymentBusy(false);
    }
  }, [checkoutLookupToken, checkoutSuccess, manualReference, t]);

  useEffect(() => {
    if (!datafastDialogOpen || !datafastCheckout || typeof window === 'undefined') return;
    if (datafastFormRef.current) datafastFormRef.current.innerHTML = '';
    window.wpwlOptions = datafastWidgetOptions(appI18n.resolvedLanguage?.startsWith('es') ? 'es' : 'en');
    const script = document.createElement('script');
    script.src = datafastCheckout.dcWidgetUrl;
    script.async = true;
    script.onerror = () => {
      setAttemptedPaymentMethod('datafast');
      setPaymentError(
      'widgetFailed',
    );
    };
    document.body.appendChild(script);
    return () => script.remove();
  }, [datafastCheckout, datafastDialogOpen, datafastWidgetKey]);

  useEffect(() => {
    const paypalOffered = checkoutSuccess?.paymentMethods?.includes('paypal') ?? false;
    if (!paypalOffered || !paypalClientId || typeof window === 'undefined') return;
    if (window.paypal) {
      setPaypalReady(true);
      return;
    }
    const script = document.createElement('script');
    script.src = `https://www.paypal.com/sdk/js?client-id=${encodeURIComponent(paypalClientId)}&currency=${encodeURIComponent(checkoutSuccess?.quote.currency ?? 'USD')}`;
    script.async = true;
    script.onload = () => setPaypalReady(true);
    script.onerror = () => {
      setAttemptedPaymentMethod('paypal');
      setPaymentError(
      'paypalLoadFailed',
    );
    };
    document.body.appendChild(script);
    return () => script.remove();
  }, [checkoutSuccess?.paymentMethods, checkoutSuccess?.quote.currency, paypalClientId]);

  useEffect(() => {
    if (
      !paypalDialogOpen
      || !paypalReady
      || !paypalOrderId
      || !checkoutSuccess
      || !checkoutLookupToken
      || !paypalButtonRef.current
      || typeof window === 'undefined'
      || !window.paypal
    ) return;
    paypalButtonRef.current.innerHTML = '';
    const buttons = window.paypal.Buttons({
      createOrder: () => paypalOrderId,
      onApprove: async (data) => {
        if (data.orderID !== paypalOrderId) {
          setPaymentError('paypalReferenceMismatch');
          return;
        }
        setPaymentBusy(true);
        try {
          const updated = await Bookings.capturePublicPaypalOrder(
            checkoutSuccess.booking.bookingId,
            paypalOrderId,
            checkoutLookupToken,
          );
          setCheckoutSuccess({ ...updated, lookupToken: checkoutLookupToken });
          setSuccess(updated.booking);
          setPaypalDialogOpen(false);
          setPaypalOrderId(null);
          setSnackbar({
            open: true,
            message: updated.paymentStatus === 'paid'
              ? 'paypalVerified'
              : 'paypalPending',
          });
        } catch {
          setPaymentError('paypalCaptureFailed');
        } finally {
          setPaymentBusy(false);
        }
      },
      onCancel: () => setPaymentError('paypalCancelled'),
      onError: () => setPaymentError('paypalIncomplete'),
    });
    void buttons.render(paypalButtonRef.current);
    return () => buttons.close?.();
  }, [checkoutLookupToken, checkoutSuccess, paypalDialogOpen, paypalOrderId, paypalReady]);

  if (success) {
    const successServiceLabel = serviceLabels.get(success.serviceOfferingId ?? form.serviceOfferingId) ?? success.serviceType ?? form.serviceType;
    const successWithAliases = success as BookingWithAliases | null;
    const successStartIso =
      successWithAliases?.pbStartsAt ?? successWithAliases?.cbStartsAt ?? successWithAliases?.ubStartsAt ?? success.startsAt;
    const successStartLabel =
      successStartIso && typeof successStartIso === 'string'
        ? DateTime.fromISO(successStartIso).setZone(userTimeZone).setLocale(locale).toLocaleString(DateTime.DATETIME_MED_WITH_WEEKDAY)
        : formattedStart ?? form.startsAt;
    const successDuration =
      (success.startsAt && success.endsAt
        ? Math.max(
            30,
            Math.round(
              DateTime.fromISO(success.endsAt).diff(DateTime.fromISO(success.startsAt), 'minutes').minutes,
            ),
          )
        : null) ?? successWithAliases?.pbDurationMinutes ?? form.durationMinutes;
    const successEngineer = success.engineerName ?? successWithAliases?.pbEngineerName ?? form.engineerName;
    const successRooms =
      success.resources?.map((r) => r.brRoomName).filter((name): name is string => Boolean(name)) ??
      (form.resourceLabels.length ? form.resourceLabels : []);
    const calendarUrl =
      successStartIso && successDuration
        ? buildGoogleCalendarUrl(
            successServiceLabel,
            successStartIso,
            successDuration,
            successRooms.join(' · ') || 'TDF Records',
            t('calendarDescription'),
          )
        : null;
    const icsUrl =
      successStartIso && successDuration
        ? buildIcsDataUrl(
            successServiceLabel,
            successStartIso,
            successDuration,
            successRooms.join(' · ') || 'TDF Records',
            t('calendarDescription'),
            `tdf-booking-${success.bookingId}@tdf`,
          )
        : null;
    const depositPaid = checkoutSuccess?.paymentStatus === 'paid';
    const depositProcessing = checkoutSuccess?.paymentStatus === 'processing';
    const paymentMethods = checkoutSuccess?.paymentMethods ?? [];
    const legacyPaymentMethods = (paymentMethods.includes('datafast') || (paymentMethods.includes('paypal') && paypalClientId) || paymentMethods.includes('bank_transfer')) ? (<>
                              {paymentMethods.includes('datafast') && (
                                <PaymentMethodButton
                                  disabled={paymentBusy || hostedPaymentLocked}
                                  onClick={() => void handleDatafastDeposit()}
                                >
                                  {t('cardPayment')}
                                </PaymentMethodButton>
                              )}
                              {paymentMethods.includes('paypal') && paypalClientId && (
                                <PaymentMethodButton
                                  disabled={paymentBusy || hostedPaymentLocked}
                                  onClick={() => void handlePaypalDeposit()}
                                >
                                  {t('payWithPaypal')}
                                </PaymentMethodButton>
                              )}
                              {paymentMethods.includes('bank_transfer') && (
                                <PaymentMethodButton
                                  disabled={paymentBusy || hostedPaymentLocked}
                                  onClick={() => void handleManualDeposit()}
                                >
                                  {t('recordTransfer')}
                                </PaymentMethodButton>
                              )}
                            </>) : null;
    const manualPayment = checkoutSuccess?.manualPayment;

    return (
      <Box data-testid="public-booking-layout" sx={BOOKING_LAYOUT_SX}>
        <Card
          sx={{
            ...BOOKING_COLUMN_SX,
            borderRadius: 3,
            boxShadow: '0 18px 72px rgba(15,17,24,0.26)',
            border: '1px solid rgba(255,255,255,0.08)',
            background: 'linear-gradient(135deg, rgba(255,255,255,0.02), rgba(30,64,175,0.06))',
          }}
        >
          <CardContent sx={{ p: { xs: 3, md: 5 } }}>
            <Stack spacing={2.5}>
              <Stack spacing={0.6}>
                <Typography variant="overline" color="text.secondary">
                  {pageEyebrow}
                </Typography>
                <Typography component="h1" variant="h4" fontWeight={800}>
                  {checkoutSuccess
                    ? depositPaid
                      ? t('depositVerified')
                      : depositProcessing
                        ? t('checkingDeposit')
                        : t('depositPending')
                    : t('requestSent')}
                </Typography>
                <Typography variant="body1" color="text.secondary">
                  {checkoutSuccess
                    ? depositPaid
                      ? t('verifiedDetail')
                      : depositProcessing
                        ? t('processingDetail')
                        : t('holdDetail')
                    : t('requestDetail')}
                </Typography>
              </Stack>

              <Grid container spacing={2}>
                <Grid item xs={12}>
                  <Alert severity={checkoutSuccess ? (depositPaid ? 'success' : 'info') : 'success'}>
                    {checkoutSuccess
                      ? depositPaid ? t('paidStatus') : depositProcessing ? t('processingStatus') : t('pendingStatus')
                      : t('registeredStatus')}. ID{' '}
                    <strong>{success.bookingId}</strong> · {t('service')}:{' '}
                    <strong>{successServiceLabel}</strong>
                    {checkoutSuccess && (
                      <>
                        {' '}· {t('deposit')}: <strong>{formatMinorAmount(checkoutSuccess.quote.currency, checkoutSuccess.quote.depositMinor)}</strong>
                      </>
                    )}
                  </Alert>
                </Grid>
                <Grid item xs={12}>
                  <Card
                    variant="outlined"
                    sx={{
                      bgcolor: 'rgba(255,255,255,0.02)',
                      borderColor: 'rgba(255,255,255,0.08)',
                    }}
                  >
                    <CardContent>
                      <Typography variant="subtitle2" color="text.secondary" gutterBottom>
                        {t('summary')}
                      </Typography>
                      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap" sx={WRAPPING_CHIP_ROW_SX}>
                        <Chip label={t('dateValue', { date: successStartLabel })} size="small" />
                        <Chip label={t('durationValue', { minutes: successDuration })} size="small" />
                        <Chip label={t('serviceValue', { service: successServiceLabel })} size="small" />
                        {successRooms.length > 0 && <Chip label={t('roomsValue', { rooms: successRooms.join(' + ') })} size="small" />}
                        {successEngineer && <Chip label={t('engineerValue', { engineer: successEngineer })} size="small" />}
                        {checkoutSuccess && (
                          <Chip
                            label={t('balanceValue', { balance: formatMinorAmount(checkoutSuccess.quote.currency, checkoutSuccess.quote.balanceMinor) })}
                            size="small"
                          />
                        )}
                      </Stack>
                    </CardContent>
                  </Card>
                </Grid>
                {checkoutSuccess && !depositPaid && (
                  <Grid item xs={12}>
                    <Card variant="outlined">
                      <CardContent>
                        <Stack spacing={1.5}>
                          <Typography variant="subtitle1" fontWeight={800}>{t('payDeposit')}</Typography>
                          <Typography variant="body2" color="text.secondary">
                            {t('choosePayment')}
                          </Typography>
                          {paymentError && <Alert severity="warning">{t(paymentError)}</Alert>}
                          {manualPayment?.status === 'submitted' && (
                            <Alert severity="info" variant="outlined">
                              {t('receivedReference')}
                            </Alert>
                          )}
                          {manualPayment?.status === 'under_review' && (
                            <Alert severity="info" variant="outlined">
                              {t('transferUnderReview')}
                            </Alert>
                          )}
                          {manualPayment?.status === 'rejected' && (
                            <Alert severity="warning" variant="outlined">
                              {t('evidenceRejected')}
                            </Alert>
                          )}
                          {paymentMethods.length === 0 && (
                            <Alert severity="info" variant="outlined">
                              {t('noOnlinePayment')}
                            </Alert>
                          )}
                          <Stack spacing={1.5}>
                            {!checkoutLookupToken && legacyPaymentMethods && <PaymentMethodChoices english={locale === 'en'} methods={legacyPaymentMethods} />}
                            {checkoutLookupToken && (
                              <HostedProviderCheckout
                                english={locale === 'en'}
                                additionalMethods={legacyPaymentMethods}
                                checkout={{
                                  checkoutId: checkoutSuccess.checkoutId,
                                  lookupToken: checkoutLookupToken,
                                  returnPath: `/reservas/orden/${checkoutSuccess.booking.bookingId}`,
                                }}
                                offeredMethods={paymentMethods}
                                alternativeMethods={paymentMethods.filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                                paymentFailure={paymentError && !depositPaid
                                  ? { method: attemptedPaymentMethod, needsVerification: true } : null}
                                disabled={paymentBusy || datafastDialogOpen || paypalDialogOpen || manualDialogOpen}
                                initialBuyerPhone={form.phone}
                                onSafetyLockChange={setHostedPaymentLocked}
                                onPaymentConfirmed={async () => {
                                  const updated = await Bookings.getPublicCheckout(
                                    checkoutSuccess.booking.bookingId,
                                    checkoutLookupToken,
                                  );
                                  setCheckoutSuccess({ ...updated, lookupToken: checkoutLookupToken });
                                  setSuccess(updated.booking);
                                }}
                              />
                            )}
                          </Stack>
                        </Stack>
                      </CardContent>
                    </Card>
                  </Grid>
                )}
                <Grid item xs={12}>
                  <Alert severity="info" variant="outlined">
                    <Typography variant="subtitle2" fontWeight={800} gutterBottom>
                      {t('nextSteps')}
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      {checkoutSuccess
                        ? depositPaid
                          ? t('depositNext')
                          : t('heldUntil', { until: DateTime.fromISO(checkoutSuccess.holdExpiresAt).setZone(userTimeZone).setLocale(locale).toLocaleString(DateTime.DATETIME_MED) })
                        : t('saveId')}
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      {checkoutSuccess
                        ? paymentMethods.length > 0
                          ? t('paymentNext')
                          : t('notifyPayment')
                        : t('arriveEarly')}
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      {t('contactIfLate')}
                    </Typography>
                  </Alert>
                </Grid>
                <Grid item xs={12}>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
                    {checkoutSuccess && (
                      <Button
                        variant="outlined"
                        component={RouterLink}
                        to={`/reservas/orden/${success.bookingId}`}
                        size="medium"
                      >
                        {t('trackOrder')}
                      </Button>
                    )}
                    {/* While the deposit is unpaid, paying it is the one primary action. */}
                    <Button
                      variant={checkoutSuccess && !depositPaid ? 'text' : 'contained'}
                      size="medium"
                      component={recoveredOrder ? RouterLink : 'button'}
                      to={recoveredOrder ? '/reservar' : undefined}
                      onClick={recoveredOrder ? undefined : resetForm}
                    >
                      {t('bookAgain')}
                    </Button>
                    <Button
                      variant="text"
                      size="medium"
                      onClick={() => {
                        void copySummary(success);
                      }}
                    >
                      {t('copySummary')}
                    </Button>
                    <Button variant="text" size="medium" href={STUDIO_MAP_URL} target="_blank" rel="noreferrer">
                      {t('directions')}
                    </Button>
                    <Button variant="text" size="medium" href={STUDIO_WHATSAPP_URL} target="_blank" rel="noreferrer">
                      WhatsApp
                    </Button>
                    {calendarUrl && (
                      <Button variant="text" size="medium" href={calendarUrl} target="_blank" rel="noreferrer">
                        {t('addCalendar')}
                      </Button>
                    )}
                    {icsUrl && (
                      <Button
                        variant="text"
                        size="medium"
                        href={icsUrl}
                        download={`tdf-reserva-${success.bookingId}.ics`}
                      >
                        {t('downloadCalendar')}
                      </Button>
                    )}
                  </Stack>
                </Grid>
              </Grid>
            </Stack>
          </CardContent>
        </Card>
        {datafastBuyerPrompt.dialog}
        <Dialog
          open={datafastDialogOpen}
          onClose={() => setDatafastDialogOpen(false)}
          maxWidth="xs"
          fullWidth
        >
          <DialogTitle>{t('datafastTitle')}</DialogTitle>
          <DialogContent dividers>
            <Stack spacing={1.5}>
              <Alert severity="info" variant="outlined">
                {t('datafastDetail')}
              </Alert>
              {paymentError && <Alert severity="warning">{t(paymentError)}</Alert>}
              {paymentError && <PaymentAlternativesNotice
                english={locale === 'en'}
                methods={(checkoutSuccess?.paymentMethods ?? []).filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                failedMethod={attemptedPaymentMethod}
                blocked
              />}
              {datafastCheckout && datafastReturnUrl && (
                <Box ref={datafastFormRef} key={datafastWidgetKey} sx={{ minHeight: 360 }}>
                  <form
                    action={datafastReturnUrl}
                    className="paymentWidgets"
                    data-brands="VISA MASTER DINERS AMEX DISCOVER"
                  />
                </Box>
              )}
            </Stack>
          </DialogContent>
          <DialogActions>
            <Button onClick={() => setDatafastWidgetKey((current) => current + 1)}>{t('reloadForm')}</Button>
            <Button onClick={() => setDatafastDialogOpen(false)} color="inherit">{t('close')}</Button>
          </DialogActions>
        </Dialog>
        <Dialog
          open={paypalDialogOpen}
          onClose={() => setPaypalDialogOpen(false)}
          maxWidth="xs"
          fullWidth
        >
          <DialogTitle>{t('paypalTitle')}</DialogTitle>
          <DialogContent dividers>
            <Stack spacing={1.5}>
              <Alert severity="info" variant="outlined">
                {t('paypalDetail')}
              </Alert>
              {paymentError && <Alert severity="warning">{t(paymentError)}</Alert>}
              {paymentError && <PaymentAlternativesNotice
                english={locale === 'en'}
                methods={(checkoutSuccess?.paymentMethods ?? []).filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                failedMethod={attemptedPaymentMethod}
                blocked
              />}
              <Box ref={paypalButtonRef} sx={{ minHeight: 48 }} />
            </Stack>
          </DialogContent>
          <DialogActions>
            <Button onClick={() => setPaypalDialogOpen(false)} color="inherit">{t('close')}</Button>
          </DialogActions>
        </Dialog>
        <Dialog
          open={manualDialogOpen}
          onClose={() => { if (!paymentBusy) setManualDialogOpen(false); }}
          TransitionProps={{ onEntered: () => manualReferenceInput.current?.focus() }}
          maxWidth="xs"
          fullWidth
        >
          <DialogTitle>{t('transferTitle')}</DialogTitle>
          <DialogContent dividers>
            <Stack spacing={1.5}>
              <Alert severity="warning" variant="outlined">
                {t('transferDetail')}
              </Alert>
              <Typography variant="body2" color="text.secondary">
                {t('bankPrivacy')}
              </Typography>
              <TextField
                id="booking-transfer-reference"
                label={t('bankReference')}
                value={manualReference}
                inputRef={manualReferenceInput}
                disabled={paymentBusy}
                onChange={(event) => {
                  const next = event.target.value;
                  setManualReference(next);
                  setManualReferenceError(next.trim().length < 3 || next.trim().length > 120
                    ? t('invalidReference') : null);
                }}
                onBlur={() => {
                  if (manualReference.trim().length < 3 || manualReference.trim().length > 120) {
                    setManualReferenceError(t('invalidReference'));
                  }
                }}
                inputProps={{ maxLength: 120 }}
                error={Boolean(manualReferenceError)}
                helperText={manualReferenceError ?? t('bankReferenceHint')}
                autoComplete="off"
                fullWidth
              />
              {paymentError && <Alert severity="warning">{t(paymentError)}</Alert>}
              {paymentError && <PaymentAlternativesNotice
                english={locale === 'en'}
                methods={(checkoutSuccess?.paymentMethods ?? []).filter((method) => method !== 'paypal' || Boolean(paypalClientId && paypalReady))}
                failedMethod={attemptedPaymentMethod}
                blocked
              />}
            </Stack>
          </DialogContent>
          <DialogActions>
            <Button onClick={() => setManualDialogOpen(false)} disabled={paymentBusy} color="inherit">
              {t('close')}
            </Button>
            <Button
              variant="contained"
              onClick={() => void handleManualEvidenceSubmit()}
              disabled={paymentBusy || manualReference.trim().length < 3 || manualReference.trim().length > 120}
            >
              {t('sendReference')}
            </Button>
          </DialogActions>
        </Dialog>
      </Box>
    );
  }

  const serviceField = (
    <Grid item xs={12} sx={{ minWidth: 0 }} data-testid="booking-service-field">
      <TextField
        label={t('service')}
        select
        SelectProps={{
          renderValue: (value) => serviceLabels.get(String(value)) ?? '',
          MenuProps: { PaperProps: { sx: { maxWidth: 'calc(100vw - 32px)' } } },
        }}
        sx={{
          minWidth: 0,
          '& .MuiInputBase-root': { minWidth: 0 },
          '& .MuiSelect-select.MuiSelect-select': { whiteSpace: 'normal', overflowWrap: 'anywhere', height: 'auto' },
          '& .MuiFormHelperText-root': { overflowWrap: 'anywhere' },
        }}
        value={form.serviceOfferingId}
        onChange={(e) => {
          const nextService = services.find((service) => service.id === e.target.value);
          if (!nextService || nextService.id === form.serviceOfferingId) return;
          setAuthoritativeQuote(null);
          setTermsAccepted(false);
          setForm((prev) => ({
            ...prev,
            serviceOfferingId: nextService.id,
            serviceType: nextService.name,
            resourceLabels: serviceResourceLabels(nextService),
          }));
        }}
        fullWidth
        required
        disabled={formDisabled}
        helperText={
          estimatePriceLabel
            ? t('estimateCurrency', { estimate: estimatePriceLabel, currency: studioCurrency })
            : t('currency', { currency: studioCurrency })
        }
      >
        {services.map((svc) => (
          <MenuItem key={svc.id} value={svc.id} sx={{ whiteSpace: 'normal', overflowWrap: 'anywhere' }}>
            <Stack spacing={0.25} sx={{ width: '100%', minWidth: 0 }}>
              <Typography>{serviceLabels.get(svc.id) ?? svc.name}</Typography>
              <Typography variant="body2" color="text.primary">
                {servicePriceLookup.get(svc.id)}
              </Typography>
            </Stack>
          </MenuItem>
        ))}
        {services.length === 0 && <MenuItem value="" disabled>{t('noCatalog')}</MenuItem>}
      </TextField>
    </Grid>
  );

  return (
    <Box data-testid="public-booking-layout" sx={BOOKING_LAYOUT_SX}>
      <Card
        data-testid="public-booking-card"
        sx={{
          ...BOOKING_COLUMN_SX,
          borderRadius: 3,
          boxShadow: '0 18px 72px rgba(15,17,24,0.26)',
          border: '1px solid rgba(255,255,255,0.08)',
          background: 'linear-gradient(135deg, rgba(255,255,255,0.02), rgba(30,64,175,0.06))',
        }}
      >
        <CardContent sx={{ p: { xs: 3, md: 5 } }}>
          <Stack spacing={2.5} useFlexGap>
            <Stack spacing={0.6}>
              <Typography variant="overline" color="text.secondary">
                {pageEyebrow}
              </Typography>
              <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap" useFlexGap>
                <Typography component="h1" variant="h4" fontWeight={800}>
                  {pageTitle}
                </Typography>
                {bookingStatusChip}
              </Stack>
              <Box data-testid="booking-introduction">
                <Typography data-testid="booking-introduction-copy" variant="body1" color="text.secondary">
                  {pageDescription}
                </Typography>
                <Box component="details" data-testid="booking-practical-details" sx={{ mt: 1 }}>
                  <Typography component="summary" variant="body2" color="text.secondary" sx={{ cursor: 'pointer', py: 1.25, minHeight: 44, boxSizing: 'border-box' }}>
                    {t('practicalDetails')}
                  </Typography>
                  <Stack spacing={1} sx={{ pt: 1 }}>
                    <Typography variant="body2" color="text.secondary">
                      <Trans t={t} i18nKey="hoursDetail" values={{ studioZoneLabel, userZoneLabel }} components={{ strong: <strong /> }} />
                    </Typography>
                    <Typography variant="body2" color="text.secondary">
                      {authoritativeQuote ? (
                        <Trans t={t} i18nKey="quotedDetail" values={{ currency: authoritativeQuote.currency }} components={{ strong: <strong /> }} />
                      ) : (
                        <Trans t={t} i18nKey="estimateDetail" values={{ currency: studioCurrency }} components={{ strong: <strong /> }} />
                      )}
                    </Typography>
                  </Stack>
                </Box>
              </Box>
              {activeStep === 0 && priceBanner && (
                <Alert severity="info" variant="outlined">
                  {priceBanner}
                </Alert>
              )}
              {bookingReadinessNote && (
                <Alert severity="info" variant="outlined">
                  <Stack spacing={1} alignItems="flex-start">
                    <span>{bookingReadinessNote}</span>
                    {serviceCatalogUnavailable && (
                      <Button
                        variant="outlined"
                        disabled={serviceCatalogQuery.isFetching}
                        aria-busy={serviceCatalogQuery.isFetching}
                        onClick={() => void serviceCatalogQuery.refetch()}
                      >
                        {serviceCatalogQuery.isFetching ? t('loadingCatalog') : t('retryCatalog')}
                      </Button>
                    )}
                  </Stack>
                </Alert>
              )}
              {!session && (
              <Card
                variant="outlined"
                sx={{
                  mt: 1,
                  borderColor: 'rgba(255,255,255,0.12)',
                  bgcolor: 'rgba(255,255,255,0.02)',
                }}
              >
                <CardContent sx={{ py: 1.5, px: 2 }}>
                  <Stack
                    direction={{ xs: 'column', sm: 'row' }}
                    spacing={1}
                    alignItems={{ xs: 'flex-start', sm: 'center' }}
                    justifyContent="space-between"
                    useFlexGap
                    flexWrap="wrap"
                  >
                    <Stack spacing={0.3} sx={{ minWidth: 0, flex: { sm: '1 1 240px' } }}>
                      <Typography variant="subtitle2">{t('haveAccount')}</Typography>
                      <Typography variant="body2" color="text.secondary">
                        {t('signInHint')}
                      </Typography>
                    </Stack>
                    <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap" sx={{ ...WRAPPING_CHIP_ROW_SX, maxWidth: '100%' }}>
                      <Button size="small" variant="outlined" component={RouterLink} to={loginPath}>
                        {t('signIn')}
                      </Button>
                      <Button size="small" variant="text" component={RouterLink} to={signupPath}>
                        {t('signUp')}
                      </Button>
                    </Stack>
                  </Stack>
                </CardContent>
              </Card>
              )}
            </Stack>

            <Grid container spacing={2}>
              <Grid item xs={12}>
                <form onSubmit={handleFormSubmit} noValidate={activeStep === 0}>
                  <Stack spacing={2.5} useFlexGap>
                    {isMobile ? (
                      <Stack spacing={1}>
                        <Stack direction="row" justifyContent="space-between" alignItems="center" spacing={1} useFlexGap flexWrap="wrap">
                          <Typography variant="body2" color="text.secondary">
                            {t('stepProgress', { current: activeStep + 1, total: BOOKING_STEPS.length })}
                          </Typography>
                          <Chip label={t(`steps.${BOOKING_STEPS[activeStep]}`)} size="small" color="primary" variant="outlined" />
                        </Stack>
                        <Stack direction="row" spacing={1}>
                          {BOOKING_STEPS.map((label, index) => (
                            <Box
                              key={label}
                              sx={(theme) => ({
                                flex: 1,
                                height: 6,
                                borderRadius: 999,
                                bgcolor: index <= activeStep ? 'primary.main' : theme.palette.action.disabledBackground,
                              })}
                            />
                          ))}
                        </Stack>
                      </Stack>
                    ) : (
                      <Stepper activeStep={activeStep} alternativeLabel>
                        {BOOKING_STEPS.map((label) => (
                          <Step key={label}>
                            <StepLabel>{t(`steps.${label}`)}</StepLabel>
                          </Step>
                        ))}
                      </Stepper>
                    )}
                    <Grid container spacing={2.5}>
                      {activeStep === 0 && (
                        <>
                          {serviceField}
                          {contactSummarized && <Grid item xs={12}>
                            <Box component="section" aria-label={t('contactDetails')} sx={{ p: 2, border: 1, borderColor: 'divider', borderRadius: 2 }}>
                              <Typography variant="subtitle2">{t('contactDetails')}</Typography>
                              <Typography sx={{ overflowWrap: 'anywhere' }}>{form.fullName}</Typography>
                              <Typography sx={{ overflowWrap: 'anywhere' }}>{form.email}</Typography>
                              {form.phone && <Typography sx={{ overflowWrap: 'anywhere' }}>{form.phone}</Typography>}
                              <Button ref={contactEditButton} aria-controls="booking-contact-fields" aria-expanded={false}
                                disabled={formDisabled} onClick={() => { contactFocusTarget.current = 'fields'; setEditContact(true); }}>
                                {t('editContact')}
                              </Button>
                            </Box>
                          </Grid>}
                          <Grid item xs={12} id="booking-contact-fields" hidden={contactSummarized} sx={contactSummarized ? { display: 'none' } : undefined}>
                            <Grid container spacing={2.5}>
                          <Grid item xs={12} sm={6}>
                            <TextField
                              label={t('fullName')}
                              name="name"
                              inputRef={contactNameInput}
                              autoComplete="name"
                              error={contactAttempted && Boolean(nameError)}
                              helperText={contactAttempted && nameError}
                              value={form.fullName}
                              onChange={(e) => { setEditContact(true); setForm((prev) => ({ ...prev, fullName: e.target.value })); }}
                              fullWidth
                              required
                              disabled={formDisabled}
                            />
                          </Grid>
                          <Grid item xs={12} sm={6}>
                            <TextField
                              label={t('email')}
                              type="email"
                              name="email"
                              inputProps={{ inputMode: 'email' }}
                              inputRef={contactEmailInput}
                              autoComplete="email"
                              error={contactAttempted && Boolean(emailError)}
                              helperText={contactAttempted && emailError}
                              value={form.email}
                              onChange={(e) => { setEditContact(true); setForm((prev) => ({ ...prev, email: e.target.value })); }}
                              fullWidth
                              required
                              disabled={formDisabled}
                            />
                          </Grid>
                          <Grid item xs={12}>
                            <TextField
                              type="tel"
                              label={t('phone')}
                              name="tel"
                              inputProps={{ inputMode: 'tel' }}
                              autoComplete="tel"
                              value={form.phone}
                              onChange={(e) => { setEditContact(true); setForm((prev) => ({ ...prev, phone: e.target.value })); }}
                              fullWidth
                              disabled={formDisabled}
                            />
                          </Grid>
                          <Grid item xs={12}>
                            <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                              <Checkbox
                                inputProps={{ 'aria-label': t('rememberLabel') }}
                                checked={rememberProfile}
                                onChange={(e) => setRememberProfile(e.target.checked)}
                                size="small"
                                disabled={formDisabled}
                              />
                              <Typography variant="body2" color="text.secondary">
                                {t('remember')}
                              </Typography>
                              <Button
                                size="small"
                                variant="text"
                                onClick={clearSavedProfile}
                                sx={{ ml: 'auto' }}
                                disabled={formDisabled}
                              >
                                {t('clearDetails')}
                              </Button>
                            </Stack>
                          </Grid>
                            </Grid>
                            {session && editContact && contactValid && <Button
                              disabled={formDisabled} aria-controls="booking-contact-fields" aria-expanded={true}
                              onClick={() => { contactFocusTarget.current = 'summary'; setEditContact(false); }}>
                              {t('useContact')}
                            </Button>}
                          </Grid>
                          <Grid item xs={12}>
                            <Stack
                              direction={{ xs: 'column', sm: 'row' }}
                              justifyContent="flex-end"
                              alignItems={{ xs: 'stretch', sm: 'center' }}
                            >
                              <Button
                                variant="contained"
                                type="submit"
                                disabled={formDisabled}
                                fullWidth={isMobile}
                              >
                                {t('continue')}
                              </Button>
                            </Stack>
                          </Grid>
                        </>
                      )}

                      {activeStep === 1 && (
                        <>
                          {/* The service is chosen once, in step 1; here it is shown with a way back. */}
                          <Grid item xs={12}>
                            <Stack direction="row" spacing={1} alignItems="center" useFlexGap flexWrap="wrap">
                              <Typography variant="body2" color="text.secondary">
                                {t('service')}: <strong>{serviceLabel || t('notSelected')}</strong>
                              </Typography>
                              <Button size="small" variant="text" disabled={formDisabled} onClick={() => setActiveStep(0)}>
                                {t('change')}
                              </Button>
                            </Stack>
                          </Grid>
                          <Grid item xs={12} sm={7}>
                            <TextField
                              label={t('dateTime')}
                              type="datetime-local"
                              value={form.startsAt}
                              onChange={(e) => {
                                setDurationNotice(null);
                                const next = DateTime.fromISO(e.target.value, { zone: userTimeZone });
                                const duration = normalizeDurationMinutes(form.durationMinutes);
                                if (!next.isValid) {
                                  setForm((prev) => ({ ...prev, startsAt: e.target.value }));
                                  return;
                                }
                                const safe = sanitizeStart(next, duration);
                                setForm((prev) => ({ ...prev, startsAt: toLocalInputValue(safe.toJSDate()) }));
                              }}
                              fullWidth
                              InputLabelProps={{ shrink: true }}
                              inputProps={{ min: minStartValueForInput, step: START_STEP_MINUTES * 60 }}
                              required
                              helperText={availabilityHelperText}
                              disabled={formDisabled}
                            />
                            <Stack direction="row" spacing={1} sx={{ mt: 1 }} flexWrap="wrap">
                              <Button
                                size="small"
                                variant="outlined"
                                disabled={formDisabled}
                                onClick={() => {
                                  setDurationNotice(null);
                                  setForm((prev) => {
                                    const shortcut = sanitizeStart(firstAvailable(0), normalizeDurationMinutes(prev.durationMinutes));
                                    return {
                                      ...prev,
                                      startsAt: toLocalInputValue(shortcut.toJSDate()),
                                    };
                                  });
                                }}
                              >
                                {t('firstSlot')}
                              </Button>
                              <Button
                                size="small"
                                variant="text"
                                disabled={formDisabled}
                                onClick={() => {
                                  setDurationNotice(null);
                                  setForm((prev) => {
                                    const shortcut = sanitizeStart(firstAvailable(1), normalizeDurationMinutes(prev.durationMinutes));
                                    return {
                                      ...prev,
                                      startsAt: toLocalInputValue(shortcut.toJSDate()),
                                    };
                                  });
                                }}
                              >
                                {t('tomorrow')}
                              </Button>
                              {(availabilityStatus === 'unknown' || availabilityStatus === 'unavailable') && (
                                <Button
                                  size="small"
                                  variant="text"
                                  disabled={formDisabled}
                                  onClick={() => setAvailabilityNonce((v) => v + 1)}
                                >
                                  {t('retry')}
                                </Button>
                              )}
                              {availabilityStatus !== 'available' && (
                                <Button
                                  size="small"
                                  variant="text"
                                  disabled={formDisabled}
                                  href={STUDIO_WHATSAPP_URL}
                                  target="_blank"
                                  rel="noreferrer"
                                >
                                  WhatsApp
                                </Button>
                              )}
                            </Stack>
                            {timeWarnings.length > 0 && (
                              <Alert severity="info" sx={{ mt: 1 }}>
                                {timeWarnings.map((msg, idx) => (
                                  <Typography key={idx} variant="caption" display="block">
                                    • {msg}
                                  </Typography>
                                ))}
                              </Alert>
                            )}
                          </Grid>
                          <Grid item xs={12} sm={5}>
                            <Stack spacing={1}>
                              <TextField
                                label={t('duration')}
                                type="number"
                                value={form.durationMinutes}
                                onChange={(e) => {
                                  setDurationNotice(null);
                                  setForm((prev) => ({
                                    ...prev,
                                    durationMinutes: normalizeDurationMinutes(Number(e.target.value), prev.durationMinutes),
                                  }));
                                }}
                                fullWidth
                                disabled={formDisabled}
                                inputProps={{
                                  min: 30,
                                  step: 15,
                                  max: maxDurationUntilClose != null && maxDurationUntilClose > 0 ? maxDurationUntilClose : undefined,
                                }}
                                helperText={outOfHours ?? durationLimitLabel ?? t('pricesIn', { currency: studioCurrency })}
                              />
                              <Stack direction="row" spacing={1} flexWrap="wrap" useFlexGap>
                                {[30, 60, 90, 120].map((value) => (
                                  <Chip
                                    key={value}
                                    component="button"
                                    type="button"
                                    label={`${value} min`}
                                    size="small"
                                    color={form.durationMinutes === value ? 'primary' : 'default'}
                                    aria-pressed={form.durationMinutes === value}
                                    onClick={() => setForm((prev) => ({ ...prev, durationMinutes: value }))}
                                    sx={{ borderRadius: 999 }}
                                    disabled={formDisabled || (maxDurationUntilClose != null && value > maxDurationUntilClose)}
                                  />
                                ))}
                              </Stack>
                              {durationNotice && (
                                <Typography variant="caption" color="text.secondary" sx={{ display: 'block' }}>
                                  {durationNotice}
                                </Typography>
                              )}
                            </Stack>
                          </Grid>
                          {suggestedSlots.length > 0 && (
                            <Grid item xs={12}>
                              <Box component="details">
                                <Typography component="summary" variant="body2" color="text.secondary" sx={{ cursor: 'pointer', py: 1.25, minHeight: 44, boxSizing: 'border-box' }}>
                                  {t('suggestedTimes')}
                                </Typography>
                                <Stack direction="row" spacing={1} useFlexGap flexWrap="wrap" sx={{ mt: 1 }}>
                                  {suggestedSlots.map((slot) => (
                                    <Tooltip
                                      key={slot.value}
                                      title={slot.helper}
                                      slotProps={{ popper: { popperOptions: { strategy: 'fixed' } } }}
                                    >
                                      <Chip
                                        label={slot.label}
                                        onClick={() => {
                                          setDurationNotice(null);
                                          setForm((prev) => {
                                            const adjusted = clampDurationForStart(slot.value, prev.durationMinutes);
                                            if (adjusted < prev.durationMinutes) {
                                              setDurationNotice(t('adjustedDuration', { minutes: adjusted }));
                                            }
                                            return { ...prev, startsAt: slot.value, durationMinutes: adjusted };
                                          });
                                        }}
                                        variant="outlined"
                                        color="primary"
                                        sx={{ borderRadius: 999 }}
                                        disabled={formDisabled}
                                      />
                                    </Tooltip>
                                  ))}
                                </Stack>
                              </Box>
                            </Grid>
                          )}
                          {selectedServiceRequiresEngineer && (
                            <Grid item xs={12}>
                              <Stack spacing={1}>
                                <Stack direction="row" spacing={1} alignItems="center">
                                  <Checkbox
                                    inputProps={{ 'aria-label': t('assignLater') }}
                                    checked={assignEngineerLater}
                                    onChange={(e) => {
                                      const checked = e.target.checked;
                                      setAssignEngineerLater(checked);
                                      if (checked) {
                                        setForm((prev) => ({ ...prev, engineerId: null, engineerName: '' }));
                                      }
                                    }}
                                    size="small"
                                    disabled={formDisabled}
                                  />
                                  <Typography variant="body2" color="text.secondary">
                                    {t('assignLater')}
                                  </Typography>
                                </Stack>
                                {!assignEngineerLater && (
                                  <Autocomplete<string | PublicEngineer, false, false, true>
                                    options={engineers}
                                    getOptionLabel={(opt) => (typeof opt === 'string' ? opt : opt.peName)}
                                    isOptionEqualToValue={(option, value) => {
                                      if (typeof option === 'string' || typeof value === 'string') {
                                        return typeof option === 'string' && typeof value === 'string' && option === value;
                                      }
                                      return option.peId === value.peId;
                                    }}
                                    loading={engineersLoading}
                                    freeSolo
                                    disabled={formDisabled}
                                    value={engineerValue}
                                    onChange={(_evt, value) => {
                                      if (!value) {
                                        setForm((prev) => ({ ...prev, engineerId: null, engineerName: '' }));
                                        return;
                                      }
                                      const id = typeof value === 'string' ? null : value.peId;
                                      const name = typeof value === 'string' ? value : value.peName;
                                      setForm((prev) => ({ ...prev, engineerId: id, engineerName: name }));
                                    }}
                                    inputValue={form.engineerName}
                                    onInputChange={(_evt, value, reason) => {
                                      if (reason === 'reset') return;
                                      setForm((prev) => {
                                        const normalized = value.trim().toLowerCase();
                                        const exactEngineerId =
                                          normalized === '' ? null : exactEngineerIdByName.get(normalized) ?? null;
                                        return {
                                          ...prev,
                                          engineerName: value,
                                          engineerId: exactEngineerId,
                                        };
                                      });
                                    }}
                                    renderOption={(props, option) => {
                                      const optionProps = { ...props };
                                      delete optionProps.key;
                                      const label = typeof option === 'string' ? option : option.peName;
                                      const optionKey = typeof option === 'string' ? `engineer-free-${label}` : `engineer-${option.peId}`;
                                      return (
                                        <li {...optionProps} key={optionKey}>
                                          {label}
                                        </li>
                                      );
                                    }}
                                    renderInput={(params) => (
                                      <TextField
                                        {...params}
                                        label={t('assignedEngineer')}
                                        placeholder={t('engineerPlaceholder')}
                                        required
                                        InputProps={{
                                          ...params.InputProps,
                                          endAdornment: (
                                            <>
                                              {engineersLoading ? <CircularProgress size={16} /> : null}
                                              {params.InputProps.endAdornment}
                                            </>
                                          ),
                                        }}
                                        helperText={
                                          (engineersError ? t(engineersError) : null) ??
                                          (engineers.length === 0 && !engineersLoading
                                            ? t('enterUnavailableEngineer')
                                            : t('engineerHint'))
                                        }
                                      />
                                    )}
                                  />
                                )}
                              </Stack>
                            </Grid>
                          )}
                          <Grid item xs={12}>
                            <TextField
                              label={t('notes')}
                              value={form.notes}
                              onChange={(e) => setForm((prev) => ({ ...prev, notes: e.target.value }))}
                              fullWidth
                              multiline
                              minRows={3}
                              placeholder={notesPlaceholder}
                              disabled={formDisabled}
                            />
                          </Grid>
                          <Grid item xs={12}>
                            <Card
                              variant="outlined"
                              sx={{
                                bgcolor: 'rgba(255,255,255,0.02)',
                                borderColor: 'rgba(255,255,255,0.08)',
                              }}
                            >
                              <CardContent>
                                <Stack spacing={1}>
                                  <Typography variant="subtitle2" color="text.secondary">
                                    {t('quickSummary')}
                                  </Typography>
                                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap" sx={WRAPPING_CHIP_ROW_SX}>
                                    <Chip label={serviceLabel || t('service')} size="small" color="primary" variant="outlined" />
                                    {form.resourceLabels.length > 0 && (
                                      <Chip
                                        label={t('roomsValue', { rooms: form.resourceLabels.join(' + ') })}
                                        size="small"
                                        variant="outlined"
                                      />
                                    )}
                                    <Chip
                                      label={bookingWindow
                                        ? t('windowValue', { window: bookingWindow.startLocal.setLocale(locale).until(bookingWindow.endLocal).toLocaleString(DateTime.DATETIME_MED_WITH_WEEKDAY) })
                                        : t('selectDate')}
                                      size="small"
                                      variant="outlined"
                                    />
                                    <Chip
                                      label={t('durationValue', { minutes: normalizeDurationMinutes(form.durationMinutes) })}
                                      size="small"
                                      variant="outlined"
                                    />
                                    <Chip
                                      label={t('timeZones', { studio: studioZoneLabel, user: userZoneLabel })}
                                      size="small"
                                      variant="outlined"
                                    />
                                    {selectedServiceRequiresEngineer && (
                                      <Chip
                                        label={
                                          assignEngineerLater
                                            ? t('engineerLater')
                                            : form.engineerName.trim()
                                              ? t('engineerValue', { engineer: form.engineerName.trim() })
                                              : t('chooseEngineer')
                                        }
                                        size="small"
                                        color={form.engineerName.trim() ? 'primary' : 'default'}
                                        variant="outlined"
                                      />
                                    )}
                                  </Stack>
                                  <Divider sx={{ my: 1 }} />
                                  {authoritativeQuote ? (
                                    <Stack spacing={0.5}>
                                      <Typography variant="subtitle2">{t('totalLine', { amount: formatMinorAmount(authoritativeQuote.currency, authoritativeQuote.totalMinor) })}</Typography>
                                      <Typography variant="body2">{t('depositLine', { amount: formatMinorAmount(authoritativeQuote.currency, authoritativeQuote.depositMinor) })}</Typography>
                                      <Typography variant="body2">{t('balanceLine', { amount: formatMinorAmount(authoritativeQuote.currency, authoritativeQuote.balanceMinor) })}</Typography>
                                    </Stack>
                                  ) : (
                                    <Typography variant="body2">{estimatePriceLabel ? t('estimateLine', { price: estimatePriceLabel }) : t('priceConfirmedLater')}</Typography>
                                  )}
                                  {authoritativeQuote && (
                                    <Stack component="label" direction="row" spacing={1} alignItems="flex-start">
                                      <Checkbox
                                        checked={termsAccepted}
                                        onChange={(event) => setTermsAccepted(event.target.checked)}
                                        size="small"
                                        disabled={formDisabled}
                                        inputProps={{ 'aria-label': t('acceptPrice') }}
                                      />
                                      <Typography component="span" variant="body2" color="text.secondary" sx={{ pt: 0.75 }}>
                                        {t('acceptTerms', { version: authoritativeQuote.termsVersion })}
                                      </Typography>
                                    </Stack>
                                  )}
                                </Stack>
                              </CardContent>
                            </Card>
                          </Grid>
                          <Grid item xs={12}>
                            <Stack
                              direction={{ xs: 'column', sm: 'row' }}
                              justifyContent="space-between"
                              spacing={1}
                            >
                              <Button
                                variant="text"
                                onClick={() => setActiveStep(0)}
                                disabled={formDisabled}
                                fullWidth={isMobile}
                              >
                                {t('back')}
                              </Button>
                              <Button
                                type="submit"
                                variant="contained"
                                size="large"
                                disabled={formDisabled || availabilityStatus === 'checking'}
                                fullWidth={isMobile}
                              >
                                {success
                                  ? t('requestSent')
                                  : submitting
                                    ? t('creating')
                                    : authoritativeQuote
                                      ? t('holdTime')
                                      : t('confirmBooking')}
                              </Button>
                            </Stack>
                          </Grid>
                        </>
                      )}

                      {error && (
                        <Grid item xs={12}>
                          <Alert severity="error">{error}</Alert>
                        </Grid>
                      )}
                    </Grid>
                  </Stack>
                </form>
              </Grid>
            </Grid>
          </Stack>
        </CardContent>
      </Card>
      {form.serviceOfferingId && (
        <Box data-testid="public-booking-reviews" sx={BOOKING_COLUMN_SX}>
          <ExperienceReviews
            targetKind="service_offering"
            targetId={form.serviceOfferingId}
            title={t('serviceReviews')}
          />
        </Box>
      )}
      <Snackbar
        open={snackbar.open}
        message={snackbar.message ? t(snackbar.message) : ''}
        autoHideDuration={2200}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'center' }}
        onClose={() => setSnackbar({ open: false, message: '' })}
      />
    </Box>
  );
}
