import { serializeCsvCell } from './csv';
import { formatEventMoney } from './eventFinanceMoney';
import { parseOptionalPriceCents } from './priceInput';

export const formatMerchMoney = (minor: number, currency = 'USD', locale = 'es-EC') =>
  formatEventMoney(minor, currency, locale);

export const readMerchMoneyInput = (
  raw: string,
  language: 'es' | 'en',
  { required = false, positive = false }: { required?: boolean; positive?: boolean } = {},
): { minor: number | null; error: string | null } => {
  try {
    const minor = parseOptionalPriceCents(raw);
    if (required && minor === null) return { minor, error: language === 'en' ? 'Enter an amount.' : 'Ingresa un monto.' };
    if (positive && minor === 0) return { minor, error: language === 'en' ? 'The amount must be greater than zero.' : 'El monto debe ser mayor que cero.' };
    return { minor, error: null };
  } catch {
    return { minor: null, error: language === 'en'
      ? 'Use a non-negative amount with up to two decimals, within the supported range.'
      : 'Usa un monto no negativo con hasta dos decimales, dentro del rango admitido.' };
  }
};

// INTEGER columns in the merch schema; weights have the narrower server limit.
export const readMerchIntegerInput = (raw: string, language: 'es' | 'en', minimum = 0, maximum = 2147483647): {
  value: number | null; error: string | null;
} => {
  const text = raw.trim();
  const value = /^\d+$/.test(text) ? Number(text) : NaN;
  if (!Number.isSafeInteger(value) || value < minimum || value > maximum) return {
    value: null,
    error: language === 'en' ? `Enter a whole number from ${minimum} to ${maximum}.`
      : `Ingresa un número entero entre ${minimum} y ${maximum}.`,
  };
  return { value, error: null };
};

export const merchCategoryLabel = (category: string, language: 'es' | 'en') => {
  switch (category) {
    case 'apparel': return language === 'en' ? 'Clothing' : 'Ropa';
    case 'vinyl': return language === 'en' ? 'Vinyl' : 'Vinilo';
    case 'cd': return 'CD';
    case 'cassette': return language === 'en' ? 'Cassette' : 'Casete';
    case 'poster': return language === 'en' ? 'Poster' : 'Afiche';
    case 'accessory': return language === 'en' ? 'Accessory' : 'Accesorio';
    case 'limited_edition': return language === 'en' ? 'Limited edition' : 'Edición limitada';
    case 'bundle': return language === 'en' ? 'Bundle' : 'Paquete';
    case 'other': return language === 'en' ? 'Other' : 'Otros';
    default: return language === 'en' ? 'Other category' : 'Otra categoría';
  }
};

export const merchStatusLabel = (status: string, language: 'es' | 'en') => {
  const labels: Record<string, readonly [string, string]> = {
    requested: ['Solicitada', 'Requested'],
    under_review: ['En revisión', 'Under review'],
    approved: ['Aprobada', 'Approved'],
    active: ['Activa', 'Active'],
    suspended: ['Suspendida', 'Suspended'],
    draft: ['Borrador', 'Draft'],
    pending_review: ['En revisión', 'Under review'],
    published: ['Publicado', 'Published'],
    sold_out: ['Agotado', 'Sold out'],
    paused: ['Pausado', 'Paused'],
    rejected: ['Rechazado', 'Rejected'],
    archived: ['Archivado', 'Archived'],
    pending: ['Pendiente', 'Pending'],
    processing: ['Procesando', 'Processing'],
    succeeded: ['Completado', 'Succeeded'],
    failed: ['Fallido', 'Failed'],
    cancelled: ['Cancelado', 'Cancelled'],
    inquiry: ['Consulta', 'Inquiry'],
    dispute: ['Disputa', 'Dispute'],
    chargeback: ['Contracargo', 'Chargeback'],
    needs_response: ['Requiere respuesta', 'Needs response'],
    won: ['Ganada', 'Won'],
    lost: ['Perdida', 'Lost'],
    preparing: ['En preparación', 'Preparing'],
    ready_for_pickup: ['Listo para retirar', 'Ready for pickup'],
    shipped: ['Enviado', 'Shipped'],
    delivered: ['Entregado', 'Delivered'],
    problem: ['Con incidencia', 'Issue reported'],
    // Existing server states and issue types; these labels do not advance any
    // workflow or equate support review/approval with movement of funds.
    withdrawn: ['Solicitud retirada', 'Application withdrawn'],
    inactive: ['Inactiva', 'Inactive'],
    closed: ['Cerrada', 'Closed'],
    created: ['Creado', 'Created'],
    confirmed: ['Confirmado', 'Confirmed'],
    completed: ['Completado', 'Completed'],
    paid: ['Pagado', 'Paid'],
    partially_refunded: ['Reembolsado parcialmente', 'Partially refunded'],
    refunded: ['Reembolsado', 'Refunded'],
    disputed: ['En disputa', 'Disputed'],
    return_requested: ['Devolución solicitada', 'Return requested'],
    returned: ['Devuelto', 'Returned'],
    none: ['Ninguno', 'None'],
    partial: ['Parcial', 'Partial'],
    open: ['Abierto', 'Open'],
    not_ready: ['Aún no disponible', 'Not ready'],
    ready: ['Listo', 'Ready'],
    held: ['Retenido', 'Held'],
    adjusted: ['Ajustado', 'Adjusted'],
    reversed: ['Revertido', 'Reversed'],
    seller_review: ['En revisión del vendedor', 'Under seller review'],
    staff_review: ['En revisión del equipo TDF', 'Under TDF staff review'],
    awaiting_buyer: ['Esperando al comprador', 'Awaiting buyer'],
    resolved: ['Resuelto', 'Resolved'],
    general: ['Consulta general', 'General inquiry'],
    address: ['Dirección', 'Address'],
    stock: ['Existencias', 'Stock'],
    shipping: ['Envío', 'Shipping'],
    damaged: ['Producto dañado', 'Damaged product'],
    missing: ['Producto faltante', 'Missing product'],
    cancellation: ['Cancelación', 'Cancellation'],
    return: ['Devolución', 'Return'],
    refund: ['Reembolso', 'Refund'],
    fraud: ['Posible fraude', 'Suspected fraud'],
  };
  return labels[status]?.[language === 'en' ? 1 : 0] ?? status.replace(/_/g, ' ');
};

// Expiry waits this long past the hold for a payment with no final answer
// (ADR 0140, decision 4; `merch_checkout_expiry_due` in the database).
const MERCH_PAYMENT_GRACE_MS = 30 * 60_000;

/**
 * Whether a payment the buyer already started can still be finished on the
 * provider's page. The server refuses a new attempt once the hold ends, but it
 * keeps the items held for a payment in progress until the grace period ends.
 */
export const merchPaymentResumable = (
  payment: { checkoutStatus: string; expiresAt: string; inProgress: boolean } | null | undefined,
  paymentStatus: string,
  now = Date.now(),
): boolean => {
  if (!payment?.inProgress || paymentStatus !== 'pending') return false;
  if (payment.checkoutStatus !== 'awaiting_payment' && payment.checkoutStatus !== 'processing') return false;
  const holdEnds = new Date(payment.expiresAt).getTime();
  return Number.isFinite(holdEnds) && now < holdEnds + MERCH_PAYMENT_GRACE_MS;
};

export const merchLanguage = (resolvedLanguage?: string): 'es' | 'en' =>
  resolvedLanguage?.toLowerCase().startsWith('en') ? 'en' : 'es';

export interface MerchOrderExportRow {
  orderNumber: string;
  createdAt?: string;
  commercialStatus: string;
  paymentStatus: string;
  fulfillmentStatus: string;
  refundStatus: string;
  disputeStatus: string;
  settlementStatus?: string;
  currency: string;
  productSubtotalMinor: number;
  taxMinor: number;
  shippingMinor: number;
  totalMinor: number;
  tdfCommissionMinor?: number;
  sellerNetMinor?: number;
}

/**
 * What a seller with the finance permission reads about an order's processor
 * cost. Null when the server did not send it (no finance permission).
 */
/**
 * The value of a `datetime-local` input for an instant, in the browser's own
 * time zone: a form reads the field back as local time when it is sent.
 */
export const localDateTimeInputValue = (date: Date) =>
  new Date(date.getTime() - date.getTimezoneOffset() * 60_000).toISOString().slice(0, 16);

/**
 * Where a "when was it paid" field starts: this minute, unless that would fall
 * before the moment it must not precede (the refund request, the settlement
 * approval). The field shows whole minutes, so within that first minute it
 * starts at the next whole minute after that moment instead.
 */
export const localDateTimeInputDefault = (now: Date, notBefore?: string | null) => {
  const minute = 60_000;
  const thisMinute = Math.floor(now.getTime() / minute) * minute;
  const earliest = notBefore ? Date.parse(notBefore) : Number.NaN;
  const start = Number.isFinite(earliest) && thisMinute < earliest ? Math.ceil(earliest / minute) * minute : thisMinute;
  return localDateTimeInputValue(new Date(start));
};

export const merchSellerProcessorFeeLine = (
  order: { currency: string; processorFeeMinor?: number | null; processorFeeStatus?: string | null; sellerNetMinor?: number | null },
  language: 'es' | 'en',
): string | null => {
  if (!order.processorFeeStatus) return null;
  const en = language === 'en';
  if (order.processorFeeStatus === 'unknown' || order.processorFeeMinor == null) {
    return en
      ? 'Processor cost: not recorded yet. It is deducted from your net once known, before this order is settled.'
      : 'Costo del procesador: aún sin registrar. Se descuenta de tu neto cuando se conozca, antes de liquidar este pedido.';
  }
  const net = order.sellerNetMinor == null ? '' : ` · ${en ? 'Your net' : 'Tu neto'}: ${formatMerchMoney(order.sellerNetMinor, order.currency)}`;
  if (order.processorFeeStatus === 'no_fee') {
    return `${en ? 'Processor cost: none (bank transfer)' : 'Costo del procesador: ninguno (transferencia bancaria)'}${net}`;
  }
  return `${en ? 'Processor cost' : 'Costo del procesador'}: ${formatMerchMoney(order.processorFeeMinor, order.currency)}${net}`;
};

export const buildMerchOrdersCsv = (
  orders: MerchOrderExportRow[],
  language: 'es' | 'en',
) => {
  const includesFinance = orders.some(
    (order) => order.tdfCommissionMinor !== undefined || order.sellerNetMinor !== undefined,
  );
  const commonHeaders = language === 'en'
    ? ['Order', 'Created at', 'Commercial status', 'Payment status', 'Fulfillment status', 'Refund status', 'Dispute status', 'Settlement status', 'Currency', 'Product subtotal (minor)', 'Tax (minor)', 'Shipping (minor)', 'Total (minor)']
    : ['Pedido', 'Creado', 'Estado comercial', 'Estado de pago', 'Estado de entrega', 'Estado de reembolso', 'Estado de disputa', 'Estado de liquidación', 'Moneda', 'Subtotal de productos (minor)', 'Impuestos (minor)', 'Envío (minor)', 'Total (minor)'];
  const financeHeaders = language === 'en'
    ? ['TDF commission (minor)', 'Seller net (minor)']
    : ['Comisión TDF (minor)', 'Neto del vendedor (minor)'];
  const rows = orders.map((order) => {
    const common = [
      order.orderNumber,
      order.createdAt,
      order.commercialStatus,
      order.paymentStatus,
      order.fulfillmentStatus,
      order.refundStatus,
      order.disputeStatus,
      order.settlementStatus,
      order.currency,
      order.productSubtotalMinor,
      order.taxMinor,
      order.shippingMinor,
      order.totalMinor,
    ];
    const finance = includesFinance ? [order.tdfCommissionMinor, order.sellerNetMinor] : [];
    return [...common, ...finance].map(serializeCsvCell).join(',');
  });

  // The BOM makes UTF-8 Spanish headers open reliably in common spreadsheet tools.
  return `\uFEFF${[...commonHeaders, ...(includesFinance ? financeHeaders : [])].map(serializeCsvCell).join(',')}\r\n${rows.join('\r\n')}\r\n`;
};
