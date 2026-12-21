/**
 * Spanish names for status codes the API reports in English.
 * Presentation only: an unknown code is shown as received rather than hidden.
 */
const labelFrom = (labels: Readonly<Record<string, string>>, raw: string | null | undefined): string => {
  const value = raw?.trim() ?? '';
  const key = value.toLowerCase();
  return Object.prototype.hasOwnProperty.call(labels, key) ? labels[key]! : value;
};

const TICKET_ORDER_STATUS_LABELS: Readonly<Record<string, string>> = {
  pending: 'Pendiente de pago',
  paid: 'Pagada',
  cancelled: 'Cancelada',
  canceled: 'Cancelada',
  refunded: 'Reembolsada',
};

const TICKET_STATUS_LABELS: Readonly<Record<string, string>> = {
  issued: 'Válida',
  checked_in: 'Ingresó',
  cancelled: 'Cancelada',
  canceled: 'Cancelada',
  refunded: 'Reembolsada',
  refund_pending: 'Reembolso en proceso',
};

const MANUAL_EVIDENCE_STATUS_LABELS: Readonly<Record<string, string>> = {
  awaiting_evidence: 'Esperando comprobante',
  submitted: 'Comprobante enviado',
  under_review: 'En revisión',
  approved: 'Aprobada',
  rejected: 'Rechazada',
};

const LEAD_INQUIRY_STATUS_LABELS: Readonly<Record<string, string>> = {
  open: 'Abierta',
  new: 'Nueva',
  contacted: 'Contactada',
  closed: 'Cerrada',
  converted: 'Convertida',
  completed: 'Completada',
};

const ASSET_STATUS_LABELS: Readonly<Record<string, string>> = {
  active: 'Disponible',
  booked: 'Prestado',
  outformaintenance: 'En mantenimiento',
  retired: 'Retirado',
  sold: 'Vendido',
};

const PAYMENT_METHOD_LABELS: Readonly<Record<string, string>> = {
  produbanco: 'Produbanco',
  bank: 'Transferencia bancaria',
  cash: 'Efectivo',
  card: 'Tarjeta',
  crypto: 'Cripto',
  other: 'Otro',
};

export const ticketOrderStatusLabel = (status: string | null | undefined): string =>
  labelFrom(TICKET_ORDER_STATUS_LABELS, status);

export const ticketStatusLabel = (status: string | null | undefined): string =>
  labelFrom(TICKET_STATUS_LABELS, status);

export const manualEvidenceStatusLabel = (status: string | null | undefined): string =>
  labelFrom(MANUAL_EVIDENCE_STATUS_LABELS, status);

export const leadInquiryStatusLabel = (status: string | null | undefined): string =>
  labelFrom(LEAD_INQUIRY_STATUS_LABELS, status);

export const assetStatusLabel = (status: string | null | undefined): string =>
  labelFrom(ASSET_STATUS_LABELS, status);

/** Display name only: the value sent to the API stays the code. */
export const paymentMethodLabel = (method: string | null | undefined): string =>
  labelFrom(PAYMENT_METHOD_LABELS, method);
