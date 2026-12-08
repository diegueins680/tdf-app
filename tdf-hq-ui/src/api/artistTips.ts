import { get, post } from './client';

/**
 * PAY-TIP-002 (ADR 0137): artist tips paid with the PayPhone split. The fan
 * creates a tip, which the server freezes on a canonical checkout, and then
 * pays that checkout through the shared provider payment session routes.
 */

export interface ArtistTipOptions {
  artistId: number;
  payphone: {
    available: boolean;
    currency: string;
    minAmountMinor: number;
    maxAmountMinor: number;
    platformFeeBps: number;
    processingFeeBps: number | null;
    processingFeeFixedMinor: number | null;
    processingFeePayer: string | null;
  };
  stripe: { available: boolean };
}

export interface PayPhoneArtistTip {
  tipId: string;
  artistId: number;
  status: string;
  provider: string;
  amountMinor: number;
  currency: string;
  platformFeeMinor: number;
  processingFeeMinor: number;
  processingFeePayer: string;
  artistAmountMinor: number;
  checkoutId: string;
  expiresAt: string;
  paidAt: string | null;
  createdAt: string;
}

export interface PayPhoneArtistTipCreated {
  tip: PayPhoneArtistTip;
  lookupToken: string;
}

export interface PayPhoneArtistTipRequest {
  amountCents: number;
  currency: string;
  tipperEmail: string;
  tipperName?: string;
  message?: string;
}

const IDEMPOTENCY_PATTERN = /^[A-Za-z0-9_-]{1,128}$/;
const UUID_PATTERN = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i;

const artistPath = (artistId: number): string => {
  if (!Number.isSafeInteger(artistId) || artistId <= 0) throw new Error('artistId must be a positive integer.');
  return `/fans/artists/${artistId}`;
};

export const ArtistTips = {
  options: (artistId: number) => get<ArtistTipOptions>(`${artistPath(artistId)}/tip-options`),

  createPayPhone: (artistId: number, idempotencyKey: string, request: PayPhoneArtistTipRequest) => {
    if (!IDEMPOTENCY_PATTERN.test(idempotencyKey)) throw new Error('The tip idempotency key is invalid.');
    return post<PayPhoneArtistTipCreated>(`${artistPath(artistId)}/tips/payphone`, request, {
      headers: { 'Idempotency-Key': idempotencyKey },
    });
  },

  getPayPhone: (artistId: number, tipId: string, lookupToken: string) => {
    if (!UUID_PATTERN.test(tipId)) throw new Error('tipId must be a UUID.');
    return get<PayPhoneArtistTip>(`${artistPath(artistId)}/tips/payphone/${tipId}`, {
      headers: { 'X-Checkout-Lookup-Token': lookupToken },
    });
  },
};
