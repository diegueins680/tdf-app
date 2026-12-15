import {
  assetStatusLabel,
  leadInquiryStatusLabel,
  manualEvidenceStatusLabel,
  paymentMethodLabel,
  ticketOrderStatusLabel,
  ticketStatusLabel,
} from './statusLabels';

describe('status labels', () => {
  it('translates known codes regardless of case', () => {
    expect(ticketOrderStatusLabel('refunded')).toBe('Reembolsada');
    expect(ticketOrderStatusLabel('Paid')).toBe('Pagada');
    expect(ticketStatusLabel('checked_in')).toBe('Ingresó');
    expect(manualEvidenceStatusLabel('under_review')).toBe('En revisión');
    expect(leadInquiryStatusLabel('Open')).toBe('Abierta');
    expect(assetStatusLabel('OutForMaintenance')).toBe('En mantenimiento');
    expect(paymentMethodLabel('Bank')).toBe('Transferencia bancaria');
    expect(paymentMethodLabel('Cash')).toBe('Efectivo');
  });

  it('falls back to the raw value for unknown or empty codes', () => {
    expect(ticketOrderStatusLabel('on_hold')).toBe('on_hold');
    expect(paymentMethodLabel('PayPal')).toBe('PayPal');
    expect(ticketStatusLabel(null)).toBe('');
  });
});
