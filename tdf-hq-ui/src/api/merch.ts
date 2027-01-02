import type { components } from './generated/types';
import { del, get, patch, post, postEmpty, postForm, put } from './client';
import { datafastCheckoutBody, type DatafastBuyerDetails } from './datafastBuyer';

export type MerchCapabilities = components['schemas']['MerchCapabilities'];
export type MerchStorefront = components['schemas']['MerchStorefront'];
export type MerchProduct = components['schemas']['MerchProduct'];
export type MerchProductRequest = components['schemas']['MerchProductRequest'];
export type MerchStockRequest = components['schemas']['MerchStockRequest'];
export type MerchCart = components['schemas']['MerchCart'];
export type MerchCartItemRequest = components['schemas']['MerchCartItemRequest'];
export type MerchCheckoutRequest = components['schemas']['MerchCheckoutRequest'];
export type MerchOrder = components['schemas']['MerchOrder'];
export type MerchPaypalOrder = components['schemas']['PaypalCreate'];
export type MerchDatafastCheckout = components['schemas']['DatafastCheckout'];
export type MerchStoreApplicationRequest = components['schemas']['MerchStoreApplicationRequest'];
export type MerchStoreUpdateRequest = components['schemas']['MerchStoreUpdateRequest'];
export type MerchPermissions = components['schemas']['MerchPermissions'];
export type MerchStoreMember = components['schemas']['MerchStoreMember'];
export type MerchMemberInviteRequest = components['schemas']['MerchMemberInviteRequest'];
export type MerchPolicyRequest = components['schemas']['MerchPolicyRequest'];
export type MerchShippingZoneRequest = components['schemas']['MerchShippingZoneRequest'];
export type MerchFulfillmentRequest = components['schemas']['MerchFulfillmentRequest'];
export type MerchOperationalIssue = components['schemas']['MerchOperationalIssue'];
export type MerchIssueTriageRequest = components['schemas']['MerchIssueTriageRequest'];
export type MerchRefund = components['schemas']['MerchRefund'];
export type MerchRefundRequest = components['schemas']['MerchRefundRequest'];
export type MerchRefundReviewRequest = components['schemas']['MerchRefundReviewRequest'];
export type MerchProcessorFeeStatus = components['schemas']['MerchProcessorFeeStatus'];
export type MerchProcessorFeeRequest = components['schemas']['MerchProcessorFeeRequest'];
export type MerchOrderProcessorFee = components['schemas']['MerchOrderProcessorFee'];
export type MerchDispute = components['schemas']['MerchDispute'];
export type MerchSettlement = components['schemas']['MerchSettlement'];
export type MerchSettlementRequest = components['schemas']['MerchSettlementRequest'];
export type MerchSettlementEligibleOrder = components['schemas']['MerchSettlementEligibleOrder'];
export type MerchMerchantInvitation = components['schemas']['MerchMerchantInvitation'];
export type MerchMerchantInvitationCreateRequest = components['schemas']['MerchMerchantInvitationCreateRequest'];
export type MerchMerchantInvitationCreated = components['schemas']['MerchMerchantInvitationCreated'];
export type MerchDiscountCode = components['schemas']['MerchDiscountCode'];
export type MerchPayoutProfile = components['schemas']['MerchPayoutProfile'];
export type MerchPayoutProfileRequest = components['schemas']['MerchPayoutProfileRequest'];
export type MerchDiscountCodeRequest = components['schemas']['MerchDiscountCodeRequest'];
export type MerchDiscountPreview = components['schemas']['MerchDiscountPreview'];
export type MerchAdminBankTransfer = components['schemas']['MerchAdminBankTransfer'];
export type MerchBankTransferReviewRequest = components['schemas']['MerchBankTransferReviewRequest'];

const CART_KEY_PREFIX = 'tdf-merch-cart:';
const ORDER_KEY_PREFIX = 'tdf-merch-order:';

type StoredCapability = Readonly<{ id: string; token: string }>;

const storage = () => (typeof window === 'undefined' ? null : window.sessionStorage);

const readCapability = (key: string): StoredCapability | null => {
  try {
    const raw = storage()?.getItem(key);
    if (!raw) return null;
    const value = JSON.parse(raw) as Partial<StoredCapability>;
    return typeof value.id === 'string' && typeof value.token === 'string'
      ? { id: value.id, token: value.token }
      : null;
  } catch {
    return null;
  }
};

const writeCapability = (key: string, value: StoredCapability) => {
  storage()?.setItem(key, JSON.stringify(value));
};

export const createMerchIdempotencyKey = (scope: string) =>
  `${scope}:${globalThis.crypto?.randomUUID?.() ?? `${Date.now()}-${Math.random().toString(16).slice(2)}`}`;

export const readStoredMerchCart = (storeSlug: string) =>
  readCapability(`${CART_KEY_PREFIX}${storeSlug}`);

export const storeMerchCart = (storeSlug: string, cart: MerchCart) => {
  if (!cart.lookupToken) throw new Error('La API no devolvió la capacidad privada del carrito.');
  writeCapability(`${CART_KEY_PREFIX}${storeSlug}`, { id: cart.id, token: cart.lookupToken });
};

// A cart that became an order cannot take more items: the next purchase
// starts a new cart.
export const forgetStoredMerchCart = (storeSlug: string) => {
  storage()?.removeItem(`${CART_KEY_PREFIX}${storeSlug}`);
};

export const readStoredMerchOrder = (orderId: string) =>
  readCapability(`${ORDER_KEY_PREFIX}${orderId}`);

export const storeMerchOrder = (order: MerchOrder, fallbackToken?: string) => {
  const token = order.lookupToken ?? fallbackToken;
  if (!token) throw new Error('La API no devolvió la capacidad privada de seguimiento.');
  writeCapability(`${ORDER_KEY_PREFIX}${order.id}`, { id: order.id, token });
};

const cartHeaders = (token: string): HeadersInit => ({ 'X-Cart-Lookup-Token': token });
const orderHeaders = (token: string): HeadersInit => ({ 'X-Order-Lookup-Token': token });

export const Merch = {
  capabilities: () => get<MerchCapabilities>('/merch/capabilities'),
  storefronts: (query: { q?: string; category?: string } = {}) => {
    const search = new URLSearchParams();
    if (query.q) search.set('q', query.q);
    if (query.category) search.set('category', query.category);
    const suffix = search.size ? `?${search}` : '';
    return get<MerchStorefront[]>(`/merch/storefronts${suffix}`);
  },
  storefront: (storeSlug: string) =>
    get<MerchStorefront>(`/merch/storefronts/${encodeURIComponent(storeSlug)}`),
  product: (storeSlug: string, productSlug: string) =>
    get<MerchProduct>(`/merch/storefronts/${encodeURIComponent(storeSlug)}/products/${encodeURIComponent(productSlug)}`),
  createCart: (storeSlug: string) =>
    post<MerchCart>('/merch/carts', { storeSlug }),
  cart: (cartId: string, token: string) =>
    get<MerchCart>(`/merch/carts/${encodeURIComponent(cartId)}`, { headers: cartHeaders(token) }),
  putCartItem: (cartId: string, token: string, payload: MerchCartItemRequest) =>
    put<MerchCart>(`/merch/carts/${encodeURIComponent(cartId)}/items`, payload, { headers: cartHeaders(token) }),
  deleteCartItem: (cartId: string, token: string, variantId: string) =>
    del<MerchCart>(`/merch/carts/${encodeURIComponent(cartId)}/items/${encodeURIComponent(variantId)}`, { headers: cartHeaders(token) }),
  checkout: (cartId: string, token: string, idempotencyKey: string, payload: MerchCheckoutRequest) =>
    post<MerchOrder>(`/merch/carts/${encodeURIComponent(cartId)}/checkout`, payload, {
      headers: { ...cartHeaders(token), 'Idempotency-Key': idempotencyKey },
    }),
  order: (orderId: string, token: string) =>
    get<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}`, { headers: orderHeaders(token) }),
  reportIssue: (orderId: string, token: string, issueType: string, message: string, idempotencyKey: string) =>
    post<Record<string, unknown>>(`/merch/orders/${encodeURIComponent(orderId)}/issues`, { issueType, message }, {
      headers: { ...orderHeaders(token), 'Idempotency-Key': idempotencyKey },
    }),
  cancelUnpaidOrder: (orderId: string, token: string, reason: string, idempotencyKey: string) =>
    post<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}/cancel`, { reason }, {
      headers: { ...orderHeaders(token), 'Idempotency-Key': idempotencyKey },
    }),
  selectBankTransfer: (orderId: string, token: string) =>
    post<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}/bank-transfer`, {}, { headers: orderHeaders(token) }),
  reportBankTransfer: (orderId: string, token: string, customerReference: string) =>
    post<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}/bank-transfer/evidence`, { customerReference }, { headers: orderHeaders(token) }),
  /** MKT-MERCH-PAYPAL-001. Creates or recovers the PayPal order bound to the store order. */
  createPaypalOrder: (orderId: string, token: string) =>
    post<MerchPaypalOrder>(`/merch/orders/${encodeURIComponent(orderId)}/paypal/create`, {}, { headers: orderHeaders(token) }),
  /** MKT-MERCH-PAYPAL-001. The server captures and verifies; the answer is the order as the server holds it. */
  capturePaypalOrder: (orderId: string, token: string, paypalOrderId: string) =>
    post<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}/paypal/capture`, { paypalOrderId }, { headers: orderHeaders(token) }),
  /** MKT-MERCH-DATAFAST-001. Creates or recovers the card form bound to the store order. */
  createDatafastCheckout: (orderId: string, token: string, buyer?: DatafastBuyerDetails) =>
    post<MerchDatafastCheckout>(`/merch/orders/${encodeURIComponent(orderId)}/datafast/checkout`, datafastCheckoutBody(buyer), { headers: orderHeaders(token) }),
  /** MKT-MERCH-DATAFAST-001. The server asks Datafast; a browser return is not a payment. */
  confirmDatafastStatus: (orderId: string, token: string, resourcePath: string) =>
    get<MerchOrder>(`/merch/orders/${encodeURIComponent(orderId)}/datafast/status?resourcePath=${encodeURIComponent(resourcePath)}`, { headers: orderHeaders(token) }),
  adminBankTransfers: (status?: string) =>
    get<MerchAdminBankTransfer[]>(`/merch/admin/bank-transfers${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  reviewBankTransfer: (orderId: string, payload: MerchBankTransferReviewRequest) =>
    post<MerchAdminBankTransfer>(`/merch/admin/orders/${encodeURIComponent(orderId)}/bank-transfer/review`, payload),
  favorite: (productId: string) => put<void>(`/merch/favorites/${encodeURIComponent(productId)}`, {}),
  unfavorite: (productId: string) => del<void>(`/merch/favorites/${encodeURIComponent(productId)}`),
  sellerStores: () => get<MerchStorefront[]>('/merch/seller/stores'),
  merchantInvitation: () => get<MerchMerchantInvitation>('/merch/seller/invitation'),
  redeemMerchantInvitation: (token: string) =>
    post<MerchMerchantInvitation>('/merch/seller/invitation/redeem', { token }),
  adminMerchantInvitations: () => get<MerchMerchantInvitation[]>('/merch/admin/merchant-invitations'),
  createMerchantInvitation: (payload: MerchMerchantInvitationCreateRequest) =>
    post<MerchMerchantInvitationCreated>('/merch/admin/merchant-invitations', payload),
  revokeMerchantInvitation: (invitationId: string) =>
    post<MerchMerchantInvitation>(`/merch/admin/merchant-invitations/${encodeURIComponent(invitationId)}/revoke`, {}),
  applyForStore: (payload: MerchStoreApplicationRequest, idempotencyKey: string) =>
    post<MerchStorefront>('/merch/seller/applications', payload, { headers: { 'Idempotency-Key': idempotencyKey } }),
  updateStore: (storeId: string, payload: MerchStoreUpdateRequest) =>
    put<MerchStorefront>(`/merch/seller/stores/${encodeURIComponent(storeId)}`, payload),
  members: (storeId: string) =>
    get<MerchStoreMember[]>(`/merch/seller/stores/${encodeURIComponent(storeId)}/members`),
  inviteMember: (storeId: string, payload: MerchMemberInviteRequest, idempotencyKey: string) =>
    post<MerchStoreMember>(`/merch/seller/stores/${encodeURIComponent(storeId)}/members`, payload, {
      headers: { 'Idempotency-Key': idempotencyKey },
    }),
  createPolicy: (storeId: string, payload: MerchPolicyRequest) =>
    post<Record<string, unknown>>(`/merch/seller/stores/${encodeURIComponent(storeId)}/policies`, payload),
  createShippingZone: (storeId: string, payload: MerchShippingZoneRequest) =>
    post<Record<string, unknown>>(`/merch/seller/stores/${encodeURIComponent(storeId)}/shipping-zones`, payload),
  sellerProducts: (storeId: string) =>
    get<MerchProduct[]>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products`),
  createProduct: (storeId: string, payload: MerchProductRequest, idempotencyKey: string) =>
    post<MerchProduct>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products`, payload, {
      headers: { 'Idempotency-Key': idempotencyKey },
    }),
  updateProduct: (storeId: string, productId: string, payload: MerchProductRequest) =>
    put<MerchProduct>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products/${encodeURIComponent(productId)}`, payload),
  reorderProductImages: (storeId: string, productId: string, imageIds: string[]) =>
    put<MerchProduct>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products/${encodeURIComponent(productId)}/images/order`, { imageIds }),
  deleteProductImage: (storeId: string, productId: string, imageId: string) =>
    del<MerchProduct>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products/${encodeURIComponent(productId)}/images/${encodeURIComponent(imageId)}`),
  discountCodes: (storeId: string) =>
    get<MerchDiscountCode[]>(`/merch/seller/stores/${encodeURIComponent(storeId)}/discount-codes`),
  createDiscountCode: (storeId: string, payload: MerchDiscountCodeRequest) =>
    post<MerchDiscountCode>(`/merch/seller/stores/${encodeURIComponent(storeId)}/discount-codes`, payload),
  setDiscountCodeActive: (storeId: string, codeId: string, active: boolean) =>
    patch<MerchDiscountCode>(`/merch/seller/stores/${encodeURIComponent(storeId)}/discount-codes/${encodeURIComponent(codeId)}`, { active }),
  payoutProfile: (storeId: string) =>
    get<MerchPayoutProfile>(`/merch/seller/stores/${encodeURIComponent(storeId)}/payout-profile`),
  savePayoutProfile: (storeId: string, payload: MerchPayoutProfileRequest) =>
    put<MerchPayoutProfile>(`/merch/seller/stores/${encodeURIComponent(storeId)}/payout-profile`, payload),
  previewDiscount: (cartId: string, token: string, code: string) =>
    post<MerchDiscountPreview>(`/merch/carts/${encodeURIComponent(cartId)}/discount-preview`, { code }, { headers: cartHeaders(token) }),
  updateProductStatus: (storeId: string, productId: string, status: string, reason?: string) =>
    patch<MerchProduct>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products/${encodeURIComponent(productId)}/status`, { status, reason }),
  uploadProductImage: (storeId: string, productId: string, file: File, altText: string, sortOrder: number) => {
    const form = new FormData();
    form.set('file', file);
    form.set('altText', altText);
    form.set('sortOrder', String(sortOrder));
    return postForm<Record<string, unknown>>(`/merch/seller/stores/${encodeURIComponent(storeId)}/products/${encodeURIComponent(productId)}/images`, form);
  },
  updateVariantStock: (storeId: string, variantId: string, payload: MerchStockRequest) =>
    patch<components['schemas']['MerchVariant']>(`/merch/seller/stores/${encodeURIComponent(storeId)}/variants/${encodeURIComponent(variantId)}/stock`, payload),
  sellerOrders: (storeId: string, status?: string) =>
    get<MerchOrder[]>(`/merch/seller/stores/${encodeURIComponent(storeId)}/orders${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  sellerIssues: (storeId: string, status?: string) =>
    get<MerchOperationalIssue[]>(`/merch/seller/stores/${encodeURIComponent(storeId)}/issues${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  updateSellerIssue: (storeId: string, issueId: string, payload: MerchIssueTriageRequest) =>
    patch<MerchOperationalIssue>(`/merch/seller/stores/${encodeURIComponent(storeId)}/issues/${encodeURIComponent(issueId)}`, payload),
  updateFulfillment: (storeId: string, orderId: string, payload: MerchFulfillmentRequest) =>
    patch<MerchOrder>(`/merch/seller/stores/${encodeURIComponent(storeId)}/orders/${encodeURIComponent(orderId)}/fulfillment`, payload),
  adminStores: (status?: string) =>
    get<MerchStorefront[]>(`/merch/admin/stores${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  reviewStore: (storeId: string, payload: components['schemas']['MerchStoreReviewRequest']) =>
    post<MerchStorefront>(`/merch/admin/stores/${encodeURIComponent(storeId)}/review`, payload),
  adminProducts: (status?: string) =>
    get<MerchProduct[]>(`/merch/admin/products${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  reviewProduct: (productId: string, status: 'published' | 'rejected', reason?: string) =>
    post<MerchProduct>(`/merch/admin/products/${encodeURIComponent(productId)}/review`, { status, reason }),
  adminIssues: (status?: string) =>
    get<MerchOperationalIssue[]>(`/merch/admin/issues${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  updateAdminIssue: (issueId: string, payload: MerchIssueTriageRequest) =>
    patch<MerchOperationalIssue>(`/merch/admin/issues/${encodeURIComponent(issueId)}`, payload),
  adminRefunds: (status?: string) =>
    get<MerchRefund[]>(`/merch/admin/refunds${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  createAdminRefund: (orderId: string, payload: MerchRefundRequest, idempotencyKey: string) =>
    post<MerchRefund>(`/merch/admin/orders/${encodeURIComponent(orderId)}/refunds`, payload, {
      headers: { 'Idempotency-Key': idempotencyKey },
    }),
  reviewAdminRefund: (refundId: string, payload: MerchRefundReviewRequest) =>
    patch<MerchRefund>(`/merch/admin/refunds/${encodeURIComponent(refundId)}/status`, payload),
  executeAdminRefund: (refundId: string) =>
    postEmpty<MerchRefund>(`/merch/admin/refunds/${encodeURIComponent(refundId)}/execute`),
  reconcileAdminRefund: (refundId: string) =>
    postEmpty<MerchRefund>(`/merch/admin/refunds/${encodeURIComponent(refundId)}/reconcile`),
  recordAdminRefundProviderReference: (refundId: string, providerRefundId: string) =>
    post<MerchRefund>(`/merch/admin/refunds/${encodeURIComponent(refundId)}/provider-reference`, { providerRefundId }),
  recordAdminRefundManualEvidence: (refundId: string, file: File, refundedAt: string, externalReference: string, notes: string | null, idempotencyKey: string) => {
    const form = new FormData();
    form.set('file', file);
    form.set('refundedAt', refundedAt);
    form.set('externalReference', externalReference);
    if (notes) form.set('notes', notes);
    return postForm<MerchRefund>(`/merch/admin/refunds/${encodeURIComponent(refundId)}/manual-evidence`, form, {
      headers: { 'Idempotency-Key': idempotencyKey },
    });
  },
  recordOrderProcessorFee: (orderId: string, payload: MerchProcessorFeeRequest) =>
    post<MerchOrderProcessorFee>(`/merch/admin/orders/${encodeURIComponent(orderId)}/processor-fee`, payload),
  adminDisputes: () => get<MerchDispute[]>('/merch/admin/disputes'),
  adminSettlements: (status?: string) =>
    get<MerchSettlement[]>(`/merch/admin/settlements${status ? `?status=${encodeURIComponent(status)}` : ''}`),
  settlementEligibleOrders: (storeId: string) =>
    get<MerchSettlementEligibleOrder[]>(`/merch/admin/stores/${encodeURIComponent(storeId)}/settlement-orders`),
  createSettlement: (payload: MerchSettlementRequest) =>
    post<MerchSettlement>('/merch/admin/settlements', payload),
  updateSettlementStatus: (settlementId: string, status: 'approved' | 'held', reason?: string | null) =>
    patch<MerchSettlement>(`/merch/admin/settlements/${encodeURIComponent(settlementId)}/status`, { status, reason }),
  recordSettlementPayment: (settlementId: string, file: File, paidAt: string, externalReference: string, notes: string | null, idempotencyKey: string) => {
    const form = new FormData();
    form.set('file', file);
    form.set('paidAt', paidAt);
    form.set('externalReference', externalReference);
    if (notes) form.set('notes', notes);
    return postForm<MerchSettlement>(`/merch/admin/settlements/${encodeURIComponent(settlementId)}/payment-evidence`, form, {
      headers: { 'Idempotency-Key': idempotencyKey },
    });
  },
};
