import { ApiError } from '../../api/client';
import {
  ArtistTips,
  type ArtistTipOptions,
  type PayPhoneArtistTipRequest,
} from '../../api/artistTips';
import {
  createProviderPaymentSession,
  getProviderPaymentSession,
  safePayPhoneRedirect,
  type ProviderPaymentSession,
} from '../../api/providerPaymentSessions';
import {
  clearPaymentIdempotencyKey,
  clearProviderPaymentPending,
  clearProviderPaymentResume,
  loadExistingPaymentIdempotencyKey,
  loadOrCreatePaymentIdempotencyKey,
  loadProviderPaymentPending,
  loadProviderPaymentResume,
  markProviderPaymentResumeCompleted,
  saveProviderPaymentPending,
  saveProviderPaymentResume,
} from '../../utils/providerPaymentResume';

/**
 * PAY-TIP-002 (ADR 0137): the fan side of an artist tip paid with the
 * PayPhone split. The server freezes the split and the recipient; this module
 * only previews the split, keeps the retry keys of this tab and sends the fan
 * to the PayPhone page.
 */

export interface ArtistTipSplit {
  amountMinor: number;
  platformFeeMinor: number;
  processingFeeMinor: number;
  artistAmountMinor: number;
}

/**
 * The split the server will freeze, from the published rule: TDF keeps its
 * share rounded down, the processor fee is rounded up plus its fixed part, and
 * whoever bears the processor fee loses it from their part. Mirrors
 * TDF.Commerce.ArtistTip.artistTipPayPhoneSplit; the server's answer wins.
 * Null when the amount is outside the limits or the artist would get nothing.
 */
export function artistTipSplitPreview(
  rule: ArtistTipOptions['payphone'],
  amountMinor: number,
): ArtistTipSplit | null {
  if (!Number.isSafeInteger(amountMinor)) return null;
  if (amountMinor < rule.minAmountMinor || amountMinor > rule.maxAmountMinor) return null;
  const feeBps = rule.processingFeeBps ?? 0;
  const feeFixed = rule.processingFeeFixedMinor ?? 0;
  const processing = Math.min(amountMinor, Math.ceil((amountMinor * feeBps) / 10000) + feeFixed);
  const afterProcessing = amountMinor - processing;
  const platformDue = Math.floor((amountMinor * rule.platformFeeBps) / 10000);
  const platform = rule.processingFeePayer === 'platform'
    ? Math.min(Math.max(0, platformDue - processing), afterProcessing)
    : Math.min(platformDue, afterProcessing);
  const artist = afterProcessing - platform;
  if (artist <= 0) return null;
  return { amountMinor, platformFeeMinor: platform, processingFeeMinor: processing, artistAmountMinor: artist };
}

/** "5", "5.5", "5,50" or "$ 5.50" in dollars to cents; null for anything else. */
export function parseTipAmount(raw: string): number | null {
  const normalized = raw.trim().replace(/^\$\s*/, '').replace(',', '.');
  if (!/^\d{1,6}(\.\d{1,2})?$/.test(normalized)) return null;
  const [whole = '0', fraction = ''] = normalized.split('.');
  return Number(whole) * 100 + Number(fraction.padEnd(2, '0'));
}

export const formatUsd = (minor: number): string => `$${(minor / 100).toFixed(2)}`;

/** Every tip of this artist started in this tab returns under this prefix. */
export const artistTipReturnPrefix = (artistId: number): string => `/a/${artistId}?propina=`;

export const artistTipReturnPath = (artistId: number, tipId: string): string =>
  `${artistTipReturnPrefix(artistId)}${encodeURIComponent(tipId)}`;

const REQUEST_KEY_PREFIX = 'tdf:artist-tip:request:v1:';

const storage = (): Storage | null => {
  try {
    return typeof window === 'undefined' ? null : window.sessionStorage;
  } catch {
    return null;
  }
};

const requestSignature = (request: PayPhoneArtistTipRequest): string =>
  JSON.stringify([request.amountCents, request.currency, request.tipperEmail, request.tipperName ?? null, request.message ?? null]);

/**
 * The Idempotency-Key of a tip request: the same request from this tab reuses
 * its key, so a lost answer returns the same tip instead of a second one; a
 * changed request gets a new key.
 */
export function loadOrCreateTipRequestKey(artistId: number, request: PayPhoneArtistTipRequest): string {
  const target = storage();
  const storageKey = `${REQUEST_KEY_PREFIX}${artistId}`;
  const signature = requestSignature(request);
  try {
    const stored = target?.getItem(storageKey);
    if (stored) {
      const parsed = JSON.parse(stored) as { key?: unknown; signature?: unknown };
      if (typeof parsed.key === 'string' && /^[A-Za-z0-9_-]{16,128}$/.test(parsed.key) && parsed.signature === signature) {
        return parsed.key;
      }
    }
  } catch { /* An unreadable record is replaced. */ }
  const entropy = globalThis.crypto?.randomUUID?.() ?? `${Date.now()}-${Math.random().toString(16).slice(2)}`;
  const key = `tip-${entropy}`.replace(/[^A-Za-z0-9_-]/g, '');
  try {
    target?.setItem(storageKey, JSON.stringify({ key, signature }));
  } catch { /* The caller still uses this key for the current request. */ }
  return key;
}

export const clearTipRequestKey = (artistId: number): void => {
  try {
    storage()?.removeItem(`${REQUEST_KEY_PREFIX}${artistId}`);
  } catch { /* Optional browser storage is unavailable. */ }
};

const LOOKUP_KEY_PREFIX = 'tdf:artist-tip:lookup:v1:';

/** Keep the lookup token of a tip this tab started, to read its state on return. */
export const saveTipLookupToken = (tipId: string, lookupToken: string): void => {
  try {
    storage()?.setItem(`${LOOKUP_KEY_PREFIX}${tipId}`, lookupToken);
  } catch { /* Without it the return shows the generic payment state only. */ }
};

export const storedTipLookupToken = (tipId: string): string | null => {
  try {
    const token = storage()?.getItem(`${LOOKUP_KEY_PREFIX}${tipId}`)?.trim();
    return token && token.length >= 16 && token.length <= 512 ? token : null;
  } catch {
    return null;
  }
};

export interface ArtistTipStart {
  /** The fan was sent to the PayPhone page. */
  redirected: boolean;
  /** Tips with PayPhone are off: the server answered 503. */
  notEnabled: boolean;
  /** The artist cannot take a PayPhone tip right now: the server answered 409. */
  notAvailable: boolean;
  /** An earlier attempt may still charge the fan: nothing new was started. */
  inProgress: boolean;
  /** This tab cannot keep the recovery record, so no payment was started. */
  recoveryUnavailable: boolean;
}

const outcome = (flags: Partial<ArtistTipStart>): ArtistTipStart => ({
  redirected: false, notEnabled: false, notAvailable: false, inProgress: false, recoveryUnavailable: false, ...flags,
});

const sessionEndedWithoutCharge = (session: ProviderPaymentSession): boolean =>
  session.canRetryOrFallback && (session.state === 'failed' || session.state === 'confirmed_no_charge');

const checkoutNoLongerPayable = (error: unknown): boolean =>
  error instanceof ApiError && (error.status === 404 || error.status === 409 || error.status === 410);

/**
 * Create the tip and send the fan to the PayPhone page. Before the payment
 * session request leaves, this tab records the checkout, its lookup token and
 * the session key, so a lost or ambiguous answer is replayed as the same
 * request; an attempt already started is reopened rather than paid again.
 */
export async function startArtistTip(
  artistId: number,
  request: PayPhoneArtistTipRequest,
  navigate: (url: string) => void = (url) => window.location.assign(url),
  replaced = false,
): Promise<ArtistTipStart> {
  const prefix = artistTipReturnPrefix(artistId);
  const open = (session: ProviderPaymentSession): ArtistTipStart => {
    const redirect = session.state === 'requires_customer_action' ? safePayPhoneRedirect(session.redirectUrl) : null;
    if (redirect) {
      navigate(redirect);
      return outcome({ redirected: true });
    }
    return outcome({ inProgress: !sessionEndedWithoutCharge(session) });
  };
  const forget = (checkoutId: string) => {
    clearProviderPaymentPending(checkoutId);
    clearProviderPaymentResume(checkoutId);
    clearPaymentIdempotencyKey(checkoutId, 'payphone', 'card');
  };
  try {
    const resume = loadProviderPaymentResume(undefined, prefix);
    if (resume) {
      const session = await getProviderPaymentSession(resume.checkoutId, resume.attemptId, resume.lookupToken);
      if (session.state === 'succeeded') {
        if (!markProviderPaymentResumeCompleted(resume.checkoutId)) return outcome({ recoveryUnavailable: true });
        clearProviderPaymentPending(resume.checkoutId);
      } else {
        if (!sessionEndedWithoutCharge(session)) return open(session);
        forget(resume.checkoutId);
      }
    }
    const pending = loadProviderPaymentPending(undefined, prefix);
    let checkout: { checkoutId: string; lookupToken: string; returnPath: string } | null = null;
    let sessionKey: string | null = null;
    if (pending) {
      sessionKey = loadExistingPaymentIdempotencyKey(pending.checkoutId, 'payphone', 'card');
      if (!sessionKey) return outcome({ inProgress: true });
      checkout = { checkoutId: pending.checkoutId, lookupToken: pending.lookupToken, returnPath: pending.returnPath };
    }
    if (!checkout || !sessionKey) {
      const created = await ArtistTips.createPayPhone(artistId, loadOrCreateTipRequestKey(artistId, request), request);
      if (created.tip.status === 'expired') return outcome({ inProgress: true });
      if (created.tip.status !== 'pending') {
        // The key named a tip that is already paid or over: start a fresh one once.
        clearTipRequestKey(artistId);
        if (replaced) return outcome({ inProgress: true });
        return await startArtistTip(artistId, request, navigate, true);
      }
      saveTipLookupToken(created.tip.tipId, created.lookupToken);
      checkout = {
        checkoutId: created.tip.checkoutId,
        lookupToken: created.lookupToken,
        returnPath: artistTipReturnPath(artistId, created.tip.tipId),
      };
      sessionKey = loadOrCreatePaymentIdempotencyKey(checkout.checkoutId, 'payphone', 'card');
      const recorded = saveProviderPaymentPending({
        version: 1,
        checkoutId: checkout.checkoutId,
        provider: 'payphone',
        paymentMethod: 'card',
        lookupToken: checkout.lookupToken,
        returnPath: checkout.returnPath,
        createdAt: Date.now(),
      });
      if (!recorded) {
        clearPaymentIdempotencyKey(checkout.checkoutId, 'payphone', 'card');
        return outcome({ recoveryUnavailable: true });
      }
    }
    let session: ProviderPaymentSession;
    try {
      session = await createProviderPaymentSession(checkout.checkoutId, checkout.lookupToken, sessionKey, {
        provider: 'payphone',
        paymentMethod: 'card',
      });
    } catch (error) {
      if (pending && !replaced && checkoutNoLongerPayable(error)) {
        forget(pending.checkoutId);
        clearTipRequestKey(artistId);
        return await startArtistTip(artistId, request, navigate, true);
      }
      throw error;
    }
    const resumed = saveProviderPaymentResume({
      version: 1,
      checkoutId: checkout.checkoutId,
      attemptId: session.attemptId,
      provider: 'payphone',
      paymentMethod: 'card',
      lookupToken: checkout.lookupToken,
      returnPath: checkout.returnPath,
      createdAt: Date.now(),
    });
    if (!resumed) return outcome({ recoveryUnavailable: true });
    clearProviderPaymentPending(checkout.checkoutId);
    clearTipRequestKey(artistId);
    return open(session);
  } catch (error) {
    if (error instanceof ApiError && error.status === 503) return outcome({ notEnabled: true });
    if (error instanceof ApiError && error.status === 409) return outcome({ notAvailable: true });
    throw error;
  }
}
