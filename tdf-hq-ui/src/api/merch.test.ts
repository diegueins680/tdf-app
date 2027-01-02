import { jest } from '@jest/globals';

const getMock = jest.fn();
const postMock = jest.fn();
const putMock = jest.fn();
const patchMock = jest.fn();
const deleteMock = jest.fn();
const postFormMock = jest.fn();
const postEmptyMock = jest.fn();

jest.unstable_mockModule('./client', () => ({
  get: getMock,
  post: postMock,
  put: putMock,
  patch: patchMock,
  del: deleteMock,
  postForm: postFormMock,
  postEmpty: postEmptyMock,
}));

const {
  Merch,
  createMerchIdempotencyKey,
  forgetStoredMerchCart,
  readStoredMerchCart,
  readStoredMerchOrder,
  storeMerchCart,
  storeMerchOrder,
} = await import('./merch');
const { MerchReputation } = await import('./merchReputation');

describe('merch API capabilities and idempotency', () => {
  beforeEach(() => {
    sessionStorage.clear();
    jest.clearAllMocks();
  });

  it('keeps opaque cart and order capabilities in session storage only', () => {
    storeMerchCart('cementerio-de-elefantes', {
      id: 'cart-id', storeId: 'store-id', storeSlug: 'cementerio-de-elefantes',
      status: 'active', currency: 'USD', expiresAt: new Date().toISOString(),
      lookupToken: 'cart-secret', items: [], productSubtotalMinor: 0, totalMinor: 0,
    });
    storeMerchOrder({
      id: 'order-id', orderNumber: 'TDF-MERCH-1', storeId: 'store-id',
      storeName: 'Cementerio de Elefantes', storeSlug: 'cementerio-de-elefantes',
      currency: 'USD', productSubtotalMinor: 1000, discountMinor: 0, taxMinor: 0,
      shippingMinor: 0, totalMinor: 1000, commercialStatus: 'pending',
      paymentStatus: 'pending', fulfillmentStatus: 'pending', refundStatus: 'none',
      disputeStatus: 'none', lookupToken: 'order-secret', createdAt: new Date().toISOString(),
      updatedAt: new Date().toISOString(), lines: [], timeline: [],
    });

    expect(readStoredMerchCart('cementerio-de-elefantes')).toEqual({ id: 'cart-id', token: 'cart-secret' });
    expect(readStoredMerchOrder('order-id')).toEqual({ id: 'order-id', token: 'order-secret' });
    expect(localStorage.length).toBe(0);

    forgetStoredMerchCart('cementerio-de-elefantes');
    expect(readStoredMerchCart('cementerio-de-elefantes')).toBeNull();
    expect(readStoredMerchOrder('order-id')).toEqual({ id: 'order-id', token: 'order-secret' });
  });

  it('rejects a cart response without its private lookup capability', () => {
    expect(() => storeMerchCart('artist', {
      id: 'cart-id', storeId: 'store-id', storeSlug: 'artist', status: 'active',
      currency: 'USD', expiresAt: new Date().toISOString(), items: [],
      productSubtotalMinor: 0, totalMinor: 0,
    })).toThrow(/capacidad privada/i);
  });

  it('sends checkout idempotency and capability headers without putting secrets in the URL', async () => {
    postMock.mockResolvedValueOnce({ id: 'order-id' });
    await Merch.checkout('cart/id', 'cart-secret', 'checkout-key-123', {
      recipient: {
        name: 'Paola', email: 'paola@example.test', phone: null, countryCode: 'EC',
        subdivision: 'P', city: 'Quito', addressLine1: 'Synthetic address',
        addressLine2: null, postalCode: null, deliveryNote: null,
      },
      shippingZoneId: 'zone-id', createAccount: false, locale: 'es',
    });

    expect(postMock).toHaveBeenCalledWith('/merch/carts/cart%2Fid/checkout', expect.any(Object), {
      headers: { 'X-Cart-Lookup-Token': 'cart-secret', 'Idempotency-Key': 'checkout-key-123' },
    });
  });

  it('cancels an unpaid order with both the private capability and a retry key', async () => {
    postMock.mockResolvedValueOnce({ id: 'order-id', commercialStatus: 'cancelled' });

    await Merch.cancelUnpaidOrder('order/id', 'order-secret', 'Changed my mind', 'cancel-key-123');

    expect(postMock).toHaveBeenCalledWith(
      '/merch/orders/order%2Fid/cancel',
      { reason: 'Changed my mind' },
      { headers: { 'X-Order-Lookup-Token': 'order-secret', 'Idempotency-Key': 'cancel-key-123' } },
    );
  });

  it('claims a guest order for reviews without placing its capability in the URL or body', async () => {
    putMock.mockResolvedValueOnce({ orderId: 'order/id', buyerLinked: true });

    await MerchReputation.claimBuyer('order/id', 'private-order-capability');

    expect(putMock).toHaveBeenCalledWith(
      '/merch/orders/order%2Fid/review-buyer-claim',
      undefined,
      { headers: { 'X-Order-Lookup-Token': 'private-order-capability' } },
    );
  });

  it('creates distinct, scoped idempotency keys', () => {
    const first = createMerchIdempotencyKey('product');
    const second = createMerchIdempotencyKey('product');
    expect(first).toMatch(/^product:/);
    expect(second).not.toBe(first);
  });

  it('updates only the scoped variant stock projection with an optimistic version', async () => {
    patchMock.mockResolvedValueOnce({ id: 'variant-id', stockOnHand: 12, version: 8 });
    await Merch.updateVariantStock('store/id', 'variant/id', {
      stockOnHand: 12,
      reorderThreshold: 3,
      active: true,
      version: 7,
    });

    expect(patchMock).toHaveBeenCalledWith(
      '/merch/seller/stores/store%2Fid/variants/variant%2Fid/stock',
      { stockOnHand: 12, reorderThreshold: 3, active: true, version: 7 },
    );
  });

  it('keeps seller and staff issue triage on distinct scoped endpoints', async () => {
    patchMock.mockResolvedValue({ id: 'issue-id', status: 'staff_review' });
    const body = { status: 'staff_review' as const, publicResponse: null, internalNotes: 'Synthetic escalation' };

    await Merch.updateSellerIssue('store/id', 'issue/id', body);
    await Merch.updateAdminIssue('issue/id', body);

    expect(patchMock).toHaveBeenNthCalledWith(1, '/merch/seller/stores/store%2Fid/issues/issue%2Fid', body);
    expect(patchMock).toHaveBeenNthCalledWith(2, '/merch/admin/issues/issue%2Fid', body);
  });

  it('keeps refund preparation idempotent and dispute monitoring read-only', async () => {
    postMock.mockResolvedValueOnce({ id: 'refund-id', status: 'requested' });
    patchMock.mockResolvedValueOnce({ id: 'refund-id', status: 'approved' });
    getMock.mockResolvedValueOnce([]);
    const request = {
      issueId: 'issue-id', amountMinor: null, reasonCode: 'customer_request',
      note: 'Synthetic refund request for API verification.',
    };

    await Merch.createAdminRefund('order/id', request, 'refund-key-123456');
    await Merch.reviewAdminRefund('refund/id', {
      decision: 'approve', reviewNote: 'Approved by an independent synthetic reviewer.',
    });
    await Merch.adminDisputes();

    expect(postMock).toHaveBeenCalledWith(
      '/merch/admin/orders/order%2Fid/refunds',
      request,
      { headers: { 'Idempotency-Key': 'refund-key-123456' } },
    );
    expect(patchMock).toHaveBeenCalledWith(
      '/merch/admin/refunds/refund%2Fid/status',
      { decision: 'approve', reviewNote: 'Approved by an independent synthetic reviewer.' },
    );
    expect(getMock).toHaveBeenCalledWith('/merch/admin/disputes');
  });

  it('records private settlement evidence with multipart idempotency and no payout request', async () => {
    postFormMock.mockResolvedValueOnce({ id: 'settlement-id', status: 'paid' });
    const file = new File(['synthetic-image'], 'receipt.png', { type: 'image/png' });

    await Merch.recordSettlementPayment(
      'settlement/id',
      file,
      '2026-09-09T18:00:00.000Z',
      'SYNTHETIC-REFERENCE-001',
      'Synthetic evidence only',
      'settlement-payment-key-001',
    );

    expect(postFormMock).toHaveBeenCalledWith(
      '/merch/admin/settlements/settlement%2Fid/payment-evidence',
      expect.any(FormData),
      { headers: { 'Idempotency-Key': 'settlement-payment-key-001' } },
    );
    const form = postFormMock.mock.calls[0]?.[1] as FormData;
    expect(form.get('file')).toBe(file);
    expect(form.get('externalReference')).toBe('SYNTHETIC-REFERENCE-001');
    expect(Array.from(form.keys()).sort()).toEqual(['externalReference', 'file', 'notes', 'paidAt']);
  });
  it('executes and reconciles an approved refund with no request body, so a repeat carries nothing new', async () => {
    postEmptyMock.mockResolvedValue({ id: 'refund-id', status: 'processing' });

    await Merch.executeAdminRefund('refund/id');
    await Merch.reconcileAdminRefund('refund/id');

    expect(postEmptyMock).toHaveBeenNthCalledWith(1, '/merch/admin/refunds/refund%2Fid/execute');
    expect(postEmptyMock).toHaveBeenNthCalledWith(2, '/merch/admin/refunds/refund%2Fid/reconcile');
  });

  it('sends only the provider refund id and the processor cost fields that staff typed', async () => {
    postMock.mockResolvedValue({});

    await Merch.recordAdminRefundProviderReference('refund/id', 'SYNTHETIC-REFUND-001');
    await Merch.recordOrderProcessorFee('order/id', {
      amountMinor: 0,
      evidenceReference: 'SYNTHETIC-STATEMENT-001',
      note: null,
    });

    expect(postMock).toHaveBeenCalledWith(
      '/merch/admin/refunds/refund%2Fid/provider-reference',
      { providerRefundId: 'SYNTHETIC-REFUND-001' },
    );
    expect(postMock).toHaveBeenCalledWith(
      '/merch/admin/orders/order%2Fid/processor-fee',
      { amountMinor: 0, evidenceReference: 'SYNTHETIC-STATEMENT-001', note: null },
    );
  });

  it('records the receipt of a refund made outside TDF as multipart with an idempotency key', async () => {
    postFormMock.mockClear();
    postFormMock.mockResolvedValueOnce({ id: 'refund-id', status: 'completed' });
    const file = new File(['synthetic-image'], 'refund-receipt.png', { type: 'image/png' });

    await Merch.recordAdminRefundManualEvidence(
      'refund/id',
      file,
      '2026-12-24T18:00:00.000Z',
      'SYNTHETIC-REFUND-RECEIPT-001',
      null,
      'refund-receipt-key-001',
    );

    expect(postFormMock).toHaveBeenCalledWith(
      '/merch/admin/refunds/refund%2Fid/manual-evidence',
      expect.any(FormData),
      { headers: { 'Idempotency-Key': 'refund-receipt-key-001' } },
    );
    const form = postFormMock.mock.calls[0]?.[1] as FormData;
    expect(form.get('file')).toBe(file);
    expect(Array.from(form.keys()).sort()).toEqual(['externalReference', 'file', 'refundedAt']);
  });
});
