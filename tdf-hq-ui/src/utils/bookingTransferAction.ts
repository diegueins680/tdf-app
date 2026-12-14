import type { PublicBookingCheckoutDTO } from '../api/bookings';

export function bookingTransferAction(
  order: PublicBookingCheckoutDTO,
  now: number,
): 'select' | 'submit' | null {
  if (!(Date.parse(order.holdExpiresAt) > now)
    || !order.paymentMethods.includes('bank_transfer')
    || !['awaiting_payment', 'failed'].includes(order.paymentStatus)) return null;

  if (!order.manualPayment) return 'select';
  const { paymentMethod, status } = order.manualPayment;
  return paymentMethod === 'bank_transfer' && (status === 'awaiting_evidence' || status === 'rejected')
    ? 'submit' : null;
}

export function bookingTrackingMethods(order: PublicBookingCheckoutDTO, now: number, paypalConfigured: boolean) {
  if (!(Date.parse(order.holdExpiresAt) > now)
    || !['awaiting_payment', 'failed'].includes(order.paymentStatus)
    || ['submitted', 'under_review', 'approved'].includes(order.manualPayment?.status ?? '')) return [];

  return order.paymentMethods.filter(method => {
    switch (method) {
      case 'datafast':
      case 'placetopay_card':
      case 'placetopay_bank_redirect':
      case 'placetopay_deuna_qr':
      case 'payphone_wallet':
      case 'payphone_card':
        return true;
      case 'paypal':
        return paypalConfigured;
      case 'bank_transfer':
        return bookingTransferAction(order, now) !== null;
      default:
        return false;
    }
  });
}
