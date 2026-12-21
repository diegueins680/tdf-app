import { get, post, put } from './client';
import type { BookingDTO, DatafastCheckoutDTO, PaypalCreateDTO } from './types';
import { decodeLegacyServiceOfferingId } from './services';
import { datafastCheckoutBody, type DatafastBuyerDetails } from './datafastBuyer';

const requirePositiveInteger = (value: number, field: string): number => {
  if (!Number.isSafeInteger(value) || value <= 0) {
    throw new Error(`${field} debe ser un entero positivo.`);
  }
  return value;
};

const normalizeOptionalPositiveInteger = (
  value: number | null | undefined,
  field: string,
): number | null | undefined => {
  if (value == null) return value;
  return requirePositiveInteger(value, field);
};

const setOptionalPositiveIntParam = (
  search: URLSearchParams,
  key: string,
  value?: number,
): void => {
  if (value == null) return;
  search.set(key, String(requirePositiveInteger(value, key)));
};

export interface BookingUpdatePayload {
  ubTitle?: string;
  ubServiceOfferingId?: string;
  ubStatus?: string;
  ubNotes?: string;
  ubStartsAt?: string;
  ubEndsAt?: string;
  ubEngineerPartyId?: number | null;
  ubEngineerName?: string | null;
}

export interface PublicBookingQuoteDTO {
  policyVersion: string;
  currency: string;
  durationMinutes: number;
  subtotalMinor: number;
  taxMinor: number;
  totalMinor: number;
  depositMinor: number;
  balanceMinor: number;
  depositBps: number;
  termsVersion: string;
}

export interface PublicBookingAvailabilityDTO {
  available: boolean;
  reason?: string | null;
  serviceOfferingId: string;
  startsAt: string;
  endsAt: string;
  resourceIds: string[];
  resourceNames: string[];
  quote?: PublicBookingQuoteDTO | null;
}

export interface PublicBookingCheckoutDTO {
  booking: BookingDTO;
  checkoutId: string;
  lookupToken?: string | null;
  paymentStatus: string;
  fulfillmentStatus: string;
  holdExpiresAt: string;
  quote: PublicBookingQuoteDTO;
  paymentMethods: (
    | 'datafast'
    | 'paypal'
    | 'placetopay_card'
    | 'placetopay_bank_redirect'
    | 'placetopay_deuna_qr'
    | 'payphone_wallet'
    | 'payphone_card'
    | 'bank_transfer'
  )[];
  manualPayment?: PublicBookingManualPaymentDTO | null;
}

export interface PublicBookingManualPaymentDTO {
  paymentMethod: 'bank_transfer' | 'cash' | 'pos';
  status: 'awaiting_evidence' | 'submitted' | 'under_review' | 'approved' | 'rejected';
  submittedAt?: string | null;
}

export interface ServiceBookingManualEvidenceDTO {
  evidenceId: string;
  paymentMethod: 'bank_transfer' | 'cash' | 'pos';
  status: 'awaiting_evidence' | 'submitted' | 'under_review' | 'approved' | 'rejected';
  customerReference?: string | null;
  submittedAmountMinor?: number | null;
  currency?: string | null;
  submittedBy?: number | null;
  submittedAt?: string | null;
  reviewedBy?: number | null;
  reviewedAt?: string | null;
  reviewNotes?: string | null;
}

export interface ServiceBookingCommerceDTO {
  bookingId: number;
  checkoutId: string;
  paymentStatus: string;
  fulfillmentStatus: string;
  depositMinor: number;
  currency: string;
  holdExpiresAt: string;
  manualEvidence?: ServiceBookingManualEvidenceDTO | null;
}

export interface PublicBookingCheckoutPayload {
  pbcFullName: string;
  pbcEmail: string;
  pbcPhone?: string | null;
  pbcServiceOfferingId: string;
  pbcStartsAt: string;
  pbcDurationMinutes: number;
  pbcNotes?: string | null;
  pbcEngineerPartyId?: number | null;
  pbcEngineerName?: string | null;
  pbcResourceIds?: string[] | null;
  pbcTermsAccepted: boolean;
}

const publicBookingLookupStorageKey = (bookingId: number): string =>
  `tdf-service-booking-order-lookup:${requirePositiveInteger(bookingId, 'bookingId')}`;

export const createPublicBookingIdempotencyKey = (): string => {
  if (typeof crypto !== 'undefined' && typeof crypto.randomUUID === 'function') {
    return `service-booking-${crypto.randomUUID()}`;
  }
  return `service-booking-${Date.now()}-${Math.random().toString(16).slice(2)}`;
};

export interface PublicBookingIdempotencyEntry {
  fingerprint: string;
  key: string;
}

const publicBookingIdempotencyStorageKey = async (
  scope: 'checkout' | 'tentative',
  fingerprint: string,
): Promise<string | null> => {
  if (
    typeof window === 'undefined'
    || typeof crypto === 'undefined'
    || !crypto.subtle
    || typeof TextEncoder === 'undefined'
  ) {
    return null;
  }
  try {
    const digest = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(fingerprint));
    const digestHex = Array.from(new Uint8Array(digest), (byte) => byte.toString(16).padStart(2, '0')).join('');
    return `tdf-public-booking-idempotency:${scope}:${digestHex}`;
  } catch {
    return null;
  }
};

const isReusablePublicBookingIdempotencyKey = (value: string | null): value is string =>
  value != null
  && value.length >= 16
  && value.length <= 128
  && /^[\x21-\x7e]+$/.test(value);

export const getOrCreatePublicBookingIdempotency = async (
  scope: 'checkout' | 'tentative',
  payload: unknown,
  current?: PublicBookingIdempotencyEntry | null,
): Promise<PublicBookingIdempotencyEntry> => {
  const fingerprint = JSON.stringify(payload);
  if (current?.fingerprint === fingerprint) return current;

  const storageKey = await publicBookingIdempotencyStorageKey(scope, fingerprint);
  if (storageKey) {
    try {
      const storedKey = window.sessionStorage.getItem(storageKey);
      if (isReusablePublicBookingIdempotencyKey(storedKey)) {
        return { fingerprint, key: storedKey };
      }
      const key = createPublicBookingIdempotencyKey();
      window.sessionStorage.setItem(storageKey, key);
      return { fingerprint, key };
    } catch {
      // A blocked/full sessionStorage must not prevent a booking attempt.
    }
  }

  return { fingerprint, key: createPublicBookingIdempotencyKey() };
};

export const storePublicBookingLookupToken = (
  bookingId: number,
  lookupToken?: string | null,
): void => {
  if (!lookupToken || typeof window === 'undefined') return;
  window.sessionStorage.setItem(publicBookingLookupStorageKey(bookingId), lookupToken);
};

export const loadPublicBookingLookupToken = (bookingId: number): string | null => {
  if (typeof window === 'undefined') return null;
  return window.sessionStorage.getItem(publicBookingLookupStorageKey(bookingId));
};

const publicBookingLookupHeaders = (lookupToken: string): RequestInit => ({
  headers: { 'X-Order-Lookup-Token': lookupToken },
});

export const Bookings = {
  publicAvailability: (params: {
    serviceOfferingId: string;
    startsAt: string;
    durationMinutes: number;
  }) => {
    const search = new URLSearchParams();
    search.set('serviceOfferingId', params.serviceOfferingId);
    search.set('startsAt', params.startsAt);
    search.set('durationMinutes', String(requirePositiveInteger(params.durationMinutes, 'durationMinutes')));
    return get<PublicBookingAvailabilityDTO>(`/bookings/public/availability?${search.toString()}`);
  },
  list: (params?: { bookingId?: number; partyId?: number; engineerPartyId?: number }) => {
    const search = new URLSearchParams();
    setOptionalPositiveIntParam(search, 'bookingId', params?.bookingId);
    setOptionalPositiveIntParam(search, 'partyId', params?.partyId);
    setOptionalPositiveIntParam(search, 'engineerPartyId', params?.engineerPartyId);
    const qs = search.toString();
    return get<BookingDTO[]>(`/bookings${qs ? `?${qs}` : ''}`);
  },
  create: (body: {
    cbTitle: string;
    cbStartsAt: string;
    cbEndsAt: string;
    cbStatus: string;
    cbNotes?: string | null;
    cbServiceOfferingId: string;
    cbPartyId?: number | null;
    cbResourceIds?: string[] | null;
    cbEngineerPartyId?: number | null;
    cbEngineerName?: string | null;
  }) =>
    post<BookingDTO>('/bookings', {
      ...body,
      cbPartyId: normalizeOptionalPositiveInteger(body.cbPartyId, 'cbPartyId'),
      cbEngineerPartyId: normalizeOptionalPositiveInteger(body.cbEngineerPartyId, 'cbEngineerPartyId'),
    }),
  update: (bookingId: number, body: BookingUpdatePayload) =>
    put<BookingDTO>(`/bookings/${requirePositiveInteger(bookingId, 'bookingId')}`, body),
  createPublic: (body: {
    pbFullName: string;
    pbEmail: string;
    pbPhone?: string | null;
    pbServiceOfferingId: string;
    pbStartsAt: string;
    pbDurationMinutes?: number | null;
    pbNotes?: string | null;
    pbEngineerPartyId?: number | null;
    pbEngineerName?: string | null;
    pbResourceIds?: string[] | null;
  }, idempotencyKey: string) => {
    const { pbServiceOfferingId, ...rest } = body;
    const legacyServiceType = decodeLegacyServiceOfferingId(pbServiceOfferingId);
    return post<BookingDTO>('/bookings/public', {
      ...rest,
      ...(legacyServiceType
        ? { pbServiceType: legacyServiceType }
        : { pbServiceOfferingId }),
      pbEngineerPartyId: normalizeOptionalPositiveInteger(body.pbEngineerPartyId, 'pbEngineerPartyId'),
    }, {
      headers: { 'Idempotency-Key': idempotencyKey },
    });
  },
  createPublicCheckout: (body: PublicBookingCheckoutPayload, idempotencyKey: string) =>
    post<PublicBookingCheckoutDTO>('/bookings/public/checkout', {
      ...body,
      pbcEngineerPartyId: normalizeOptionalPositiveInteger(body.pbcEngineerPartyId, 'pbcEngineerPartyId'),
    }, {
      headers: { 'Idempotency-Key': idempotencyKey },
    }),
  getPublicCheckout: (bookingId: number, lookupToken: string) =>
    get<PublicBookingCheckoutDTO>(
      `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}`,
      { headers: { 'X-Order-Lookup-Token': lookupToken } },
    ),
  createPublicDatafastCheckout: (bookingId: number, lookupToken: string, buyer?: DatafastBuyerDetails) =>
    post<DatafastCheckoutDTO>(
      `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/datafast/checkout`,
      datafastCheckoutBody(buyer),
      publicBookingLookupHeaders(lookupToken),
    ),
  confirmPublicDatafastStatus: (
    bookingId: number,
    resourcePath: string,
    lookupToken: string,
  ) => {
    const search = new URLSearchParams({ resourcePath });
    return get<PublicBookingCheckoutDTO>(
      `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/datafast/status?${search.toString()}`,
      publicBookingLookupHeaders(lookupToken),
    );
  },
  createPublicPaypalOrder: (bookingId: number, lookupToken: string) =>
    post<PaypalCreateDTO>(
      `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/paypal/create`,
      {},
      publicBookingLookupHeaders(lookupToken),
    ),
  capturePublicPaypalOrder: (
    bookingId: number,
    paypalOrderId: string,
    lookupToken: string,
  ) => post<PublicBookingCheckoutDTO>(
    `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/paypal/capture`,
    { paypalOrderId },
    publicBookingLookupHeaders(lookupToken),
  ),
  selectPublicManualPayment: (bookingId: number, lookupToken: string) =>
    post<PublicBookingCheckoutDTO>(
      `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/manual-payment`,
      { paymentMethod: 'bank_transfer' },
      publicBookingLookupHeaders(lookupToken),
    ),
  submitPublicManualEvidence: (
    bookingId: number,
    customerReference: string,
    lookupToken: string,
  ) => post<PublicBookingCheckoutDTO>(
    `/bookings/public/orders/${requirePositiveInteger(bookingId, 'bookingId')}/manual-payment/evidence`,
    { customerReference },
    publicBookingLookupHeaders(lookupToken),
  ),
  getCommerce: (bookingId: number) =>
    get<ServiceBookingCommerceDTO>(
      `/bookings/${requirePositiveInteger(bookingId, 'bookingId')}/commerce`,
    ),
  reviewManualPayment: (
    bookingId: number,
    action: 'approve' | 'reject',
    reviewNotes: string,
  ) => post<ServiceBookingCommerceDTO>(
    `/bookings/${requirePositiveInteger(bookingId, 'bookingId')}/manual-payment/review`,
    { action, reviewNotes },
  ),
};
