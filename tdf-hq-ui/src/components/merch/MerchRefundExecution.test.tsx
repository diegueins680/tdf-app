import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { MerchOrderProcessorFee, MerchProcessorFeeRequest, MerchRefund } from '../../api/merch';

const refund = (overrides: Partial<MerchRefund> = {}): MerchRefund => ({
  id: '9f000000-0000-4000-8000-000000000001', orderId: '94000000-0000-4000-8000-000000000001', orderNumber: 'TDF-MERCH-SYNTHETIC',
  storeId: '92000000-0000-4000-8000-000000000001', storeName: 'Marca Sintética', issueId: '9e000000-0000-4000-8000-000000000001',
  status: 'approved', amountMinor: 1000, currency: 'USD', reasonCode: 'customer_request', provider: 'paypal',
  requestedBy: 1, requestedByName: 'Solicitante Sintética', approvedBy: 2, approvedByName: 'Aprobador Sintético',
  createdAt: '2026-12-24T15:00:00Z', settlementStatus: 'not_ready', commissionReversedMinor: 0, rail: 'paypal',
  executionAvailable: true, readbackAvailable: false, providerReferenceNeeded: false, receiptRequired: false, ...overrides,
});

const executeAdminRefund = jest.fn<(id: string) => Promise<MerchRefund>>();
const reconcileAdminRefund = jest.fn<(id: string) => Promise<MerchRefund>>();
const recordAdminRefundProviderReference = jest.fn<(id: string, providerRefundId: string) => Promise<MerchRefund>>();
const recordAdminRefundManualEvidence = jest.fn<(id: string, file: File, refundedAt: string, externalReference: string, notes: string | null, key: string) => Promise<MerchRefund>>();
const recordOrderProcessorFee = jest.fn<(orderId: string, payload: MerchProcessorFeeRequest) => Promise<MerchOrderProcessorFee>>();
jest.unstable_mockModule('../../api/merch', () => ({
  createMerchIdempotencyKey: (scope: string) => `${scope}:synthetic-key`,
  Merch: { executeAdminRefund, reconcileAdminRefund, recordAdminRefundProviderReference, recordAdminRefundManualEvidence, recordOrderProcessorFee },
}));
const { default: MerchRefundExecution, refundNextStep, paypalRefundIdLooksValid, refundReceiptReferenceLooksValid } = await import('./MerchRefundExecution');
const { default: MerchProcessorFeeForm, processorFeeEditable, processorFeeStatusLabel } = await import('./MerchProcessorFeeForm');

const changed = jest.fn();
const wrap = (node: React.ReactElement) => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  render(<QueryClientProvider client={client}>{node}</QueryClientProvider>);
};
const mount = (item: MerchRefund, language: 'es' | 'en' = 'es') => wrap(<MerchRefundExecution refund={item} language={language} onChanged={changed} />);

beforeEach(() => {
  changed.mockReset();
  executeAdminRefund.mockReset().mockResolvedValue(refund({ status: 'succeeded', executionAvailable: false }));
  reconcileAdminRefund.mockReset().mockResolvedValue(refund({ status: 'succeeded', executionAvailable: false }));
  recordAdminRefundProviderReference.mockReset().mockResolvedValue(refund({ status: 'processing', executionAvailable: false, readbackAvailable: true }));
  recordAdminRefundManualEvidence.mockReset().mockResolvedValue(refund({ status: 'succeeded', executionAvailable: false, rail: 'manual' }));
  recordOrderProcessorFee.mockReset().mockResolvedValue({ orderId: 'o', orderNumber: 'TDF-MERCH-SYNTHETIC', currency: 'USD', processorFeeMinor: 107, processorFeeStatus: 'staff_recorded', sellerNetMinor: 2188, settlementStatus: 'not_ready' });
});
afterEach(cleanup);

describe('what staff can do next with a refund', () => {
  it('follows what the server reports, one step at a time', () => {
    const none = { status: 'requested', executionAvailable: false, readbackAvailable: false, providerReferenceNeeded: false, receiptRequired: false } as const;
    expect(refundNextStep(none)).toBe('none');
    expect(refundNextStep({ ...none, status: 'approved', executionAvailable: true })).toBe('send');
    expect(refundNextStep({ ...none, status: 'processing', readbackAvailable: true })).toBe('readback');
    expect(refundNextStep({ ...none, status: 'processing', providerReferenceNeeded: true })).toBe('reference');
    expect(refundNextStep({ ...none, status: 'approved', receiptRequired: true })).toBe('receipt');
    expect(refundNextStep({ ...none, status: 'succeeded', executionAvailable: true })).toBe('done');
    expect(refundNextStep({ ...none, status: 'cancelled' })).toBe('none');
  });

  it('accepts only provider-shaped references', () => {
    expect(paypalRefundIdLooksValid(' 1AB23456CD789012E ')).toBe(true);
    expect(paypalRefundIdLooksValid('')).toBe(false);
    expect(paypalRefundIdLooksValid('no spaces allowed')).toBe(false);
    expect(refundReceiptReferenceLooksValid('TRX-2026.12_24')).toBe(true);
    expect(refundReceiptReferenceLooksValid('ab')).toBe(false);
    expect(refundReceiptReferenceLooksValid('ref/123')).toBe(false);
  });
});

describe('executing an approved refund', () => {
  it('sends a PayPal refund once and says it is never re-sent', async () => {
    mount(refund());
    expect(screen.getByText(/Se envía una sola vez/)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: /Enviar reembolso de .* a PayPal/ }));
    await waitFor(() => expect(executeAdminRefund).toHaveBeenCalledTimes(1));
    expect(executeAdminRefund).toHaveBeenCalledWith('9f000000-0000-4000-8000-000000000001');
    await waitFor(() => expect(changed).toHaveBeenCalled());
  });

  it('shows the refusal the API gives and still reloads the refund', async () => {
    executeAdminRefund.mockReset().mockRejectedValue(new Error('PayPal did not answer'));
    mount(refund(), 'en');
    fireEvent.click(screen.getByRole('button', { name: /Send .* refund to PayPal/ }));
    expect(await screen.findByText(/The refund did not change: PayPal did not answer/)).toBeTruthy();
    await waitFor(() => expect(changed).toHaveBeenCalled());
  });

  it('offers no way to send again when the outcome is unknown, only to record the PayPal refund ID', async () => {
    mount(refund({ status: 'processing', executionAvailable: false, providerReferenceNeeded: true, executionState: 'outcome_unknown', failureCode: 'merch_refund_outcome_unknown' }));
    expect(screen.queryByRole('button', { name: /Enviar reembolso/ })).toBeNull();
    expect(screen.getByText(/no se volverá a enviar/)).toBeTruthy();
    // The same state is shown while the first request is still on its way, so
    // the message never tells anyone to refund by hand.
    const message = screen.getByText(/no se volverá a enviar/).textContent ?? '';
    expect(message).toMatch(/Si no aparece, no hagas otro reembolso/);
    expect(message).toMatch(/pide a un administrador que lo concilie con PayPal/);
    expect(message).not.toMatch(/haz el reembolso/i);
    const record = screen.getByRole('button', { name: 'Registrar ID del reembolso' });
    expect(record.hasAttribute('disabled')).toBe(true);
    fireEvent.change(screen.getByRole('textbox', { name: 'ID del reembolso en PayPal' }), { target: { value: ' 1AB23456CD789012E ' } });
    fireEvent.click(record);
    await waitFor(() => expect(recordAdminRefundProviderReference).toHaveBeenCalledWith(expect.any(String), '1AB23456CD789012E'));
    expect(executeAdminRefund).not.toHaveBeenCalled();
  });

  it('tells staff in English to hold and reconcile, never to refund by hand', () => {
    mount(refund({ status: 'processing', executionAvailable: false, providerReferenceNeeded: true, executionState: 'executing' }), 'en');
    const message = screen.getByText(/will not be sent again/).textContent ?? '';
    expect(message).toMatch(/do not make another refund/);
    expect(message).toMatch(/ask an administrator to reconcile it with PayPal/);
    expect(message).not.toMatch(/make the refund in PayPal/i);
  });

  it('only reads PayPal back once PayPal named the refund', async () => {
    mount(refund({ status: 'processing', executionAvailable: false, readbackAvailable: true, providerRefundId: 'REFUND-SYNTH', executionState: 'awaiting_readback' }));
    expect(screen.queryByRole('button', { name: /Enviar reembolso/ })).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Comprobar el reembolso en PayPal' }));
    await waitFor(() => expect(reconcileAdminRefund).toHaveBeenCalledTimes(1));
    expect(executeAdminRefund).not.toHaveBeenCalled();
  });

  it('asks for the receipt of a refund made outside TDF and never offers to send it', async () => {
    mount(refund({ provider: 'bank_transfer', rail: 'manual', executionAvailable: false, receiptRequired: true }));
    expect(screen.queryByRole('button', { name: /PayPal/ })).toBeNull();
    expect(screen.getByText(/no mueve dinero/)).toBeTruthy();
    const submit = screen.getByRole('button', { name: 'Registrar comprobante del reembolso' });
    expect(submit.hasAttribute('disabled')).toBe(true);
    const file = new File(['synthetic'], 'comprobante.png', { type: 'image/png' });
    fireEvent.change(screen.getByLabelText('Comprobante del reembolso'), { target: { files: [file] } });
    fireEvent.change(screen.getByRole('textbox', { name: /Referencia del banco o proveedor/ }), { target: { value: ' TRX-123 ' } });
    await waitFor(() => expect(submit.hasAttribute('disabled')).toBe(false));
    fireEvent.click(submit);
    await waitFor(() => expect(recordAdminRefundManualEvidence).toHaveBeenCalledTimes(1));
    const call = recordAdminRefundManualEvidence.mock.calls[0]!;
    expect(call[1]).toBe(file);
    expect(call[3]).toBe('TRX-123');
    expect(call[4]).toBeNull();
    expect(call[5]).toBe('refund-receipt:synthetic-key');
  });

  it('never starts the receipt time before the refund request, even within its first minute', async () => {
    const createdAt = new Date(Math.floor(Date.now() / 60_000) * 60_000 + 59_999).toISOString();
    mount(refund({ provider: 'bank_transfer', rail: 'manual', executionAvailable: false, receiptRequired: true, createdAt }));
    const file = new File(['synthetic'], 'comprobante.png', { type: 'image/png' });
    fireEvent.change(screen.getByLabelText('Comprobante del reembolso'), { target: { files: [file] } });
    fireEvent.change(screen.getByRole('textbox', { name: /Referencia del banco o proveedor/ }), { target: { value: 'TRX-124' } });
    const submit = screen.getByRole('button', { name: 'Registrar comprobante del reembolso' });
    await waitFor(() => expect(submit.hasAttribute('disabled')).toBe(false));
    fireEvent.click(submit);
    await waitFor(() => expect(recordAdminRefundManualEvidence).toHaveBeenCalledTimes(1));
    const sent = recordAdminRefundManualEvidence.mock.calls[0]![2];
    expect(Date.parse(sent)).toBeGreaterThanOrEqual(Date.parse(createdAt));
    expect(Date.parse(sent) - Date.parse(createdAt)).toBeLessThan(60_000);
  });

  it('reports the provider fee only as the provider reported it', () => {
    mount(refund({ status: 'succeeded', executionAvailable: false, providerRefundId: 'REFUND-SYNTH' }));
    expect(screen.getByText(/PayPal no indicó si devolvió parte de su comisión/)).toBeTruthy();
    cleanup();
    mount(refund({ status: 'succeeded', executionAvailable: false, providerFeeRefundedMinor: 34, settlementStatus: 'adjusted', commissionReversedMinor: 100 }));
    const text = document.body.textContent ?? '';
    expect(text).toContain('Comisión de PayPal devuelta');
    expect(text).toContain('0,34');
    expect(text).toContain('ya se había pagado al vendedor');
  });
});

describe('recording the processor cost of an order', () => {
  const order = { id: '94000000-0000-4000-8000-000000000001', orderNumber: 'TDF-MERCH-SYNTHETIC', currency: 'USD', processorFeeMinor: 0, processorFeeStatus: 'unknown' } as const;
  const recorded = jest.fn();

  it('lets staff edit only a cost no payment method reported', () => {
    expect(processorFeeEditable('unknown')).toBe(true);
    expect(processorFeeEditable('staff_recorded')).toBe(true);
    expect(processorFeeEditable('provider_reported')).toBe(false);
    expect(processorFeeEditable('no_fee')).toBe(false);
    expect(processorFeeStatusLabel('unknown', 'es')).toBe('sin registrar');
    expect(processorFeeStatusLabel('no_fee', 'en')).toBe('none (bank transfer)');
  });

  it('says an unknown cost blocks the settlement and records it in cents with its reference', async () => {
    wrap(<MerchProcessorFeeForm order={order} language="es" onRecorded={recorded} />);
    expect(screen.getByText(/no puede entrar en una liquidación/)).toBeTruthy();
    const submit = screen.getByRole('button', { name: 'Registrar costo' });
    expect(submit.hasAttribute('disabled')).toBe(true);
    fireEvent.change(screen.getByRole('textbox', { name: /Costo del procesador de TDF-MERCH-SYNTHETIC/ }), { target: { value: '1,07' } });
    expect(submit.hasAttribute('disabled')).toBe(true);
    fireEvent.change(screen.getByRole('textbox', { name: /Referencia del estado de cuenta/ }), { target: { value: ' LOTE-2026-12 ' } });
    fireEvent.click(submit);
    await waitFor(() => expect(recordOrderProcessorFee).toHaveBeenCalledWith(order.id, { amountMinor: 107, evidenceReference: 'LOTE-2026-12' }));
    await waitFor(() => expect(recorded).toHaveBeenCalled());
  });

  it('accepts zero only when typed, never an empty amount', () => {
    wrap(<MerchProcessorFeeForm order={order} language="en" onRecorded={recorded} />);
    fireEvent.change(screen.getByRole('textbox', { name: /Statement or batch reference/ }), { target: { value: 'STATEMENT-1' } });
    const submit = screen.getByRole('button', { name: 'Record cost' });
    expect(submit.hasAttribute('disabled')).toBe(true);
    fireEvent.change(screen.getByRole('textbox', { name: /Processor cost of/ }), { target: { value: '0' } });
    expect(submit.hasAttribute('disabled')).toBe(false);
  });

  it('shows a reported cost without any way to change it', () => {
    wrap(<MerchProcessorFeeForm order={{ ...order, processorFeeMinor: 107, processorFeeStatus: 'provider_reported' }} language="es" onRecorded={recorded} />);
    expect(screen.getByText(/informado por el medio de pago/)).toBeTruthy();
    expect(screen.queryByRole('button')).toBeNull();
  });
});
