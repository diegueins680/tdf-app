import { beforeEach, expect, it, jest } from '@jest/globals';

import { ApiError } from '../../api/client';

const createPayPhone = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const createProviderPaymentSession = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const getProviderPaymentSession = jest.fn<(...args: unknown[]) => Promise<unknown>>();
const saveProviderPaymentResume = jest.fn<(...args: unknown[]) => boolean>();
const saveProviderPaymentPending = jest.fn<(...args: unknown[]) => boolean>();
const loadProviderPaymentResume = jest.fn<(...args: unknown[]) => unknown>();
const loadProviderPaymentPending = jest.fn<(...args: unknown[]) => unknown>();
const loadExistingPaymentIdempotencyKey = jest.fn<(...args: unknown[]) => string | null>();
const clearProviderPaymentPending = jest.fn();
const clearProviderPaymentResume = jest.fn();
const markProviderPaymentResumeCompleted = jest.fn(() => true);
const clearPaymentIdempotencyKey = jest.fn();
jest.unstable_mockModule('../../api/artistTips', () => ({ ArtistTips: { createPayPhone } }));
jest.unstable_mockModule('../../api/providerPaymentSessions', () => ({
  createProviderPaymentSession,
  getProviderPaymentSession,
  safePayPhoneRedirect: (url: string | null | undefined) =>
    url?.startsWith('https://pay.payphonetodoesposible.com/') ? url : null,
}));
jest.unstable_mockModule('../../utils/providerPaymentResume', () => ({
  markProviderPaymentResumeCompleted,
  clearPaymentIdempotencyKey,
  clearProviderPaymentPending,
  clearProviderPaymentResume,
  loadExistingPaymentIdempotencyKey,
  loadOrCreatePaymentIdempotencyKey: () => 'payment-session-0123456789abcdef',
  loadProviderPaymentPending,
  loadProviderPaymentResume,
  saveProviderPaymentPending,
  saveProviderPaymentResume,
}));
const {
  artistTipReturnPath,
  artistTipSplitPreview,
  loadOrCreateTipRequestKey,
  parseTipAmount,
  startArtistTip,
  storedTipLookupToken,
} = await import('./artistTip');

const rule = {
  available: true,
  currency: 'USD',
  minAmountMinor: 100,
  maxAmountMinor: 50000,
  platformFeeBps: 1000,
  processingFeeBps: 575,
  processingFeeFixedMinor: 0,
  processingFeePayer: 'provider',
};
const tipId = '7c1f2b4e-3a5d-4e6f-8a9b-0c1d2e3f4a5b';
const checkoutId = '0b8c6a1e-6f1d-4c33-9d0a-2f6a8a7f4c11';
const attemptId = '5e0b7f3c-2a44-4c51-8f6e-9b1d2c3a4e55';
const lookupToken = 'a'.repeat(64);
const payPage = 'https://pay.payphonetodoesposible.com/PayWithCard/abc';
const request = { amountCents: 1000, currency: 'usd', tipperEmail: 'fan@example.com' };
const created = (status = 'pending') => ({ tip: { tipId, checkoutId, status }, lookupToken });
const session = (state: string, extra: Record<string, unknown> = {}) =>
  ({ checkoutId, attemptId, state, redirectUrl: payPage, canRetryOrFallback: false, ...extra });

beforeEach(() => {
  window.sessionStorage.clear();
  for (const mock of [createPayPhone, createProviderPaymentSession, getProviderPaymentSession,
    saveProviderPaymentResume, saveProviderPaymentPending, loadProviderPaymentResume, loadProviderPaymentPending,
    loadExistingPaymentIdempotencyKey, clearProviderPaymentPending, clearProviderPaymentResume, clearPaymentIdempotencyKey]) {
    mock.mockReset();
  }
  loadProviderPaymentResume.mockReturnValue(null);
  loadProviderPaymentPending.mockReturnValue(null);
  saveProviderPaymentPending.mockReturnValue(true);
  saveProviderPaymentResume.mockReturnValue(true);
});

it('previews the split exactly like the server (ADR 0137)', () => {
  expect(artistTipSplitPreview(rule, 1000)).toEqual({
    amountMinor: 1000, platformFeeMinor: 100, processingFeeMinor: 58, artistAmountMinor: 842,
  });
  expect(artistTipSplitPreview({ ...rule, processingFeePayer: 'platform' }, 1000)).toEqual({
    amountMinor: 1000, platformFeeMinor: 42, processingFeeMinor: 58, artistAmountMinor: 900,
  });
  expect(artistTipSplitPreview(rule, 100)?.artistAmountMinor).toBe(84);
  expect(artistTipSplitPreview(rule, 99)).toBeNull();
  expect(artistTipSplitPreview(rule, 50001)).toBeNull();
  expect(artistTipSplitPreview({ ...rule, processingFeeFixedMinor: 90 }, 100)).toBeNull();
});

it('reads dollar amounts with a dot or a comma and refuses anything else', () => {
  expect(parseTipAmount('5')).toBe(500);
  expect(parseTipAmount('5.5')).toBe(550);
  expect(parseTipAmount('5,50')).toBe(550);
  expect(parseTipAmount('$ 12.05')).toBe(1205);
  expect(parseTipAmount('')).toBeNull();
  expect(parseTipAmount('5.555')).toBeNull();
  expect(parseTipAmount('-5')).toBeNull();
  expect(parseTipAmount('abc')).toBeNull();
});

it('reuses the request key only for the same request', () => {
  const first = loadOrCreateTipRequestKey(7, request);
  expect(first).toMatch(/^[A-Za-z0-9_-]{16,128}$/);
  expect(loadOrCreateTipRequestKey(7, request)).toBe(first);
  expect(loadOrCreateTipRequestKey(7, { ...request, amountCents: 2000 })).not.toBe(first);
});

it('creates the tip, records recovery before paying and opens the PayPhone page', async () => {
  createPayPhone.mockResolvedValue(created());
  createProviderPaymentSession.mockResolvedValue(session('requires_customer_action'));
  const navigate = jest.fn();
  const result = await startArtistTip(7, request, navigate);
  expect(result.redirected).toBe(true);
  expect(navigate).toHaveBeenCalledWith(payPage);
  expect(saveProviderPaymentPending).toHaveBeenCalledWith(expect.objectContaining({
    checkoutId, lookupToken, returnPath: artistTipReturnPath(7, tipId),
  }));
  expect(saveProviderPaymentPending.mock.invocationCallOrder[0]).toBeLessThan(
    createProviderPaymentSession.mock.invocationCallOrder[0] ?? 0);
  expect(createProviderPaymentSession).toHaveBeenCalledWith(checkoutId, lookupToken, 'payment-session-0123456789abcdef',
    { provider: 'payphone', paymentMethod: 'card' });
  expect(storedTipLookupToken(tipId)).toBe(lookupToken);
});

it('reopens an attempt already started instead of paying again', async () => {
  loadProviderPaymentResume.mockReturnValue({ checkoutId, attemptId, lookupToken, returnPath: artistTipReturnPath(7, tipId) });
  getProviderPaymentSession.mockResolvedValue(session('requires_customer_action'));
  const navigate = jest.fn();
  await startArtistTip(7, request, navigate);
  expect(createPayPhone).not.toHaveBeenCalled();
  expect(navigate).toHaveBeenCalledWith(payPage);
});

it('does not open a page from another host', async () => {
  createPayPhone.mockResolvedValue(created());
  createProviderPaymentSession.mockResolvedValue(session('requires_customer_action', { redirectUrl: 'https://evil.test/pay' }));
  const navigate = jest.fn();
  const result = await startArtistTip(7, request, navigate);
  expect(navigate).not.toHaveBeenCalled();
  expect(result.inProgress).toBe(true);
});

it('starts nothing when this tab cannot keep the recovery record', async () => {
  createPayPhone.mockResolvedValue(created());
  saveProviderPaymentPending.mockReturnValue(false);
  const result = await startArtistTip(7, request, jest.fn());
  expect(result.recoveryUnavailable).toBe(true);
  expect(createProviderPaymentSession).not.toHaveBeenCalled();
});

it('replaces a key that named a finished tip once', async () => {
  createPayPhone.mockResolvedValueOnce(created('paid')).mockResolvedValueOnce(created());
  createProviderPaymentSession.mockResolvedValue(session('requires_customer_action'));
  const result = await startArtistTip(7, request, jest.fn());
  expect(createPayPhone).toHaveBeenCalledTimes(2);
  expect(createPayPhone.mock.calls[0]?.[1]).not.toBe(createPayPhone.mock.calls[1]?.[1]);
  expect(result.redirected).toBe(true);
});

it('maps a closed gate and an artist without a recipient', async () => {
  createPayPhone.mockRejectedValueOnce(new ApiError('off', 503));
  expect((await startArtistTip(7, request, jest.fn())).notEnabled).toBe(true);
  createPayPhone.mockRejectedValueOnce(new ApiError('Este artista aún no recibe propinas', 409));
  expect((await startArtistTip(7, request, jest.fn())).notAvailable).toBe(true);
});

it('retains the completed attempt for return lookup and starts a fresh tip', async () => {
  loadProviderPaymentResume.mockReturnValue({ checkoutId, attemptId, lookupToken });
  getProviderPaymentSession.mockResolvedValue(session('succeeded'));
  createPayPhone.mockResolvedValue(created());
  createProviderPaymentSession.mockResolvedValue(session('requires_customer_action'));
  expect((await startArtistTip(7, request, jest.fn())).redirected).toBe(true);
  expect(markProviderPaymentResumeCompleted).toHaveBeenCalledWith(checkoutId);
  expect(clearProviderPaymentResume).not.toHaveBeenCalled();
});

it('preserves pending recovery and stays on the page if the attempt cannot be saved', async () => {
  createPayPhone.mockResolvedValue(created());
  createProviderPaymentSession.mockResolvedValue(session('requires_customer_action'));
  saveProviderPaymentResume.mockReturnValue(false);
  const navigate = jest.fn();
  expect((await startArtistTip(7, request, navigate)).recoveryUnavailable).toBe(true);
  expect(clearProviderPaymentPending).not.toHaveBeenCalled();
  expect(navigate).not.toHaveBeenCalled();
});

it('does not replace an expired tip with an unconfirmed charge', async () => {
  createPayPhone.mockResolvedValue(created('expired'));
  expect((await startArtistTip(7, request, jest.fn())).inProgress).toBe(true);
  expect(createPayPhone).toHaveBeenCalledTimes(1);
  expect(createProviderPaymentSession).not.toHaveBeenCalled();
});
