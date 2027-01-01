import type { ProviderPaymentSession } from '../api/providerPaymentSessions';

// Placetopay certification: one wording for a payment's status wherever the
// buyer reads it (return summary and payment history).
export const paymentStatusLabel = (state: ProviderPaymentSession['state'], english: boolean): string => {
  switch (state) {
    case 'succeeded': return english ? 'Approved' : 'Aprobada';
    case 'confirmed_no_charge': return english ? 'Rejected' : 'Rechazada';
    case 'failed': return english ? 'Failed' : 'Fallida';
    default: return english ? 'Pending' : 'Pendiente';
  }
};

/** Amount with its ISO 4217 currency code, as in "USD 11,50". */
export const formatPaymentAmount = (amountMinor: number, currency: string, locale: string): string =>
  `${currency} ${new Intl.NumberFormat(locale, { minimumFractionDigits: 2, maximumFractionDigits: 2 })
    .format(amountMinor / 100)}`;
