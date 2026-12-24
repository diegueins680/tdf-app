import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { MerchOrder } from '../../api/merch';

const selectBankTransfer = jest.fn<(orderId: string, token: string) => Promise<MerchOrder>>();
const reportBankTransfer = jest.fn<(orderId: string, token: string, reference: string) => Promise<MerchOrder>>();
jest.unstable_mockModule('../../api/merch', () => ({ Merch: { selectBankTransfer, reportBankTransfer } }));
const { default: MerchOrderBankTransfer, readTransferReference, transferNotice } = await import('./MerchOrderBankTransfer');

const order = (bankTransfer?: Partial<NonNullable<MerchOrder['bankTransfer']>>, paymentStatus = 'pending') => ({
  id: 'order-a', orderNumber: 'TDF-MERCH-SYNTHETIC', currency: 'USD', totalMinor: 3000, paymentStatus,
  bankTransfer: bankTransfer && {
    instructions: 'Banco Sintético\nCuenta 000', paymentReference: 'TDF-MERCH-SYNTHETIC', amountMinor: 3000, currency: 'USD',
    evidenceStatus: 'awaiting_evidence', holdExpiresAt: '2026-12-23T18:00:00Z', ...bankTransfer,
  },
}) as unknown as MerchOrder;
const changed = jest.fn<() => Promise<unknown>>();
let client: QueryClient;
const mount = (value: MerchOrder, offered = true) => {
  client = new QueryClient({ defaultOptions: { mutations: { retry: false } } });
  render(<QueryClientProvider client={client}><MerchOrderBankTransfer orderId="order-a" token="synthetic-token" order={value} offered={offered} english={false} onChanged={changed} /></QueryClientProvider>);
};
beforeEach(() => { selectBankTransfer.mockReset().mockResolvedValue(order({})); reportBankTransfer.mockReset().mockResolvedValue(order({ evidenceStatus: 'submitted' })); changed.mockReset().mockResolvedValue(undefined); });
afterEach(() => { cleanup(); client.clear(); });

describe('paying a store order by bank transfer', () => {
  it('offers the transfer only while the order can choose it', () => {
    mount(order(), false);
    expect(screen.queryByRole('button', { name: 'Pagar por transferencia' })).toBeNull();
  });

  it('chooses the transfer once and reloads the order', async () => {
    mount(order());
    fireEvent.click(screen.getByRole('button', { name: 'Pagar por transferencia' }));
    await waitFor(() => expect(changed).toHaveBeenCalledTimes(1));
    expect(selectBankTransfer).toHaveBeenCalledWith('order-a', 'synthetic-token');
  });

  it('shows where to transfer and sends a trimmed reference', async () => {
    mount(order({}));
    expect(screen.getByText('TDF-MERCH-SYNTHETIC')).toBeTruthy();
    expect(screen.getByText(/Banco Sintético/)).toBeTruthy();
    const field = screen.getByRole('textbox', { name: /Número de comprobante o referencia/ });
    fireEvent.submit(screen.getByRole('form', { name: 'Avisar de tu transferencia' }));
    expect(reportBankTransfer).not.toHaveBeenCalled();
    expect(field.getAttribute('aria-invalid')).toBe('true');
    fireEvent.change(field, { target: { value: '  REF-123  ' } });
    fireEvent.submit(screen.getByRole('form', { name: 'Avisar de tu transferencia' }));
    await waitFor(() => expect(changed).toHaveBeenCalledTimes(1));
    expect(reportBankTransfer).toHaveBeenCalledWith('order-a', 'synthetic-token', 'REF-123');
  });

  it('never asks for a reference again once one is under review', () => {
    mount(order({ evidenceStatus: 'submitted', customerReference: 'REF-123' }));
    expect(screen.queryByRole('textbox')).toBeNull();
    expect(screen.getByText(/Recibimos tu aviso/)).toBeTruthy();
    expect(screen.getByText(/REF-123/)).toBeTruthy();
  });

  it('explains an order that closed before any transfer was reported', () => {
    mount(order({}, 'failed'));
    expect(screen.queryByRole('textbox')).toBeNull();
    expect(screen.getByText(/se cerró antes de recibir el aviso/)).toBeTruthy();
  });
});

describe('transfer reference and notices', () => {
  it('accepts 3 to 120 characters on one line', () => {
    expect(readTransferReference('  AB1 ', false).reference).toBe('AB1');
    expect(readTransferReference('ab', false).error).toMatch(/comprobante/);
    expect(readTransferReference('x'.repeat(121), true).error).toMatch(/reference number/);
    expect(readTransferReference('uno\ndos', false).reference).toBeNull();
  });

  it('tells the buyer the refusal reason and never calls a reported transfer paid', () => {
    expect(transferNotice({ evidenceStatus: 'awaiting_evidence' }, 'x', false)).toBeNull();
    expect(transferNotice({ evidenceStatus: 'under_review' }, '23 dic', false)?.text).toMatch(/queda pagado cuando veamos/);
    expect(transferNotice({ evidenceStatus: 'approved' }, 'x', true)?.severity).toBe('success');
    const refused = transferNotice({ evidenceStatus: 'rejected', reviewNotes: 'No llegó el dinero.' }, 'x', false);
    expect(refused?.severity).toBe('error');
    expect(refused?.text).toContain('No llegó el dinero.');
  });
});
