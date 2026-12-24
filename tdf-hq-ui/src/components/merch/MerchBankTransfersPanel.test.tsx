import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { MerchAdminBankTransfer, MerchBankTransferReviewRequest } from '../../api/merch';

const transfer = (overrides: Partial<MerchAdminBankTransfer> = {}): MerchAdminBankTransfer => ({
  orderId: '94000000-0000-4000-8000-000000000001', orderNumber: 'TDF-MERCH-SYNTHETIC', storeId: '92000000-0000-4000-8000-000000000001',
  storeName: 'Marca Sintética', buyerName: 'Compradora Sintética', buyerEmail: 'compradora@example.test', amountMinor: 3000, currency: 'USD',
  evidenceStatus: 'submitted', customerReference: 'REF-123', checkoutStatus: 'awaiting_payment', paymentStatus: 'pending',
  selectedAt: '2026-12-23T15:00:00Z', holdExpiresAt: '2026-12-25T15:00:00Z', ...overrides,
});
let listed: MerchAdminBankTransfer[] = [];
const reviewBankTransfer = jest.fn<(orderId: string, payload: MerchBankTransferReviewRequest) => Promise<MerchAdminBankTransfer>>();
jest.unstable_mockModule('../../api/merch', () => ({ Merch: { adminBankTransfers: async () => listed, reviewBankTransfer } }));
const { default: MerchBankTransfersPanel, readTransferReviewNotes, transferNeedsDecision, transferStatusLabel } = await import('./MerchBankTransfersPanel');

let client: QueryClient;
const mount = async () => {
  client = new QueryClient({ defaultOptions: { queries: { retry: false }, mutations: { retry: false } } });
  render(<QueryClientProvider client={client}><MerchBankTransfersPanel language="es" /></QueryClientProvider>);
  await waitFor(() => expect(client.isFetching()).toBe(0));
};
beforeEach(() => { listed = [transfer()]; reviewBankTransfer.mockReset().mockResolvedValue(transfer({ evidenceStatus: 'approved' })); });
afterEach(() => { cleanup(); client.clear(); });

describe('staff review of store order bank transfers', () => {
  it('asks for notes before either decision and sends them trimmed', async () => {
    await mount();
    const confirm = await screen.findByRole('button', { name: 'Confirmar pago' });
    expect(confirm.hasAttribute('disabled')).toBe(true);
    expect(screen.getByRole('button', { name: 'Rechazar transferencia' }).hasAttribute('disabled')).toBe(true);
    fireEvent.change(screen.getByRole('textbox', { name: /Notas de la revisión de TDF-MERCH-SYNTHETIC/ }), { target: { value: '  Visto en el banco el 23.  ' } });
    fireEvent.click(confirm);
    await waitFor(() => expect(reviewBankTransfer).toHaveBeenCalledTimes(1));
    expect(reviewBankTransfer).toHaveBeenCalledWith('94000000-0000-4000-8000-000000000001', { action: 'approve', notes: 'Visto en el banco el 23.' });
  });

  it('shows the refusal the API gives and keeps the notes', async () => {
    reviewBankTransfer.mockReset().mockRejectedValue(new Error('The stock hold ended'));
    await mount();
    const notes = await screen.findByRole<HTMLTextAreaElement>('textbox', { name: /Notas de la revisión/ });
    fireEvent.change(notes, { target: { value: 'No llegó el dinero.' } });
    fireEvent.click(screen.getByRole('button', { name: 'Rechazar transferencia' }));
    expect((await screen.findByRole('alert')).textContent).toContain('The stock hold ended');
    expect(reviewBankTransfer).toHaveBeenCalledWith(expect.any(String), { action: 'reject', notes: 'No llegó el dinero.' });
    expect(notes.value).toBe('No llegó el dinero.');
  });

  it('offers no decision before the buyer reports a transfer or after one was made', async () => {
    listed = [transfer({ evidenceStatus: 'awaiting_evidence', customerReference: undefined }), transfer({ orderId: '94000000-0000-4000-8000-000000000002', evidenceStatus: 'approved', reviewNotes: 'Visto en el banco.' })];
    await mount();
    await screen.findByText(/todavía no avisa/);
    expect(screen.queryByRole('button', { name: 'Confirmar pago' })).toBeNull();
    expect(within(document.body).getByText('Pago confirmado')).toBeTruthy();
  });
});

describe('transfer review rules', () => {
  it('needs a decision only while reported and undecided', () => {
    expect(transferNeedsDecision({ evidenceStatus: 'submitted' })).toBe(true);
    expect(transferNeedsDecision({ evidenceStatus: 'under_review' })).toBe(true);
    expect(transferNeedsDecision({ evidenceStatus: 'awaiting_evidence' })).toBe(false);
    expect(transferNeedsDecision({ evidenceStatus: 'rejected' })).toBe(false);
  });

  it('reads notes of 3 to 2000 characters and labels every state', () => {
    expect(readTransferReviewNotes(' ok ')).toBeNull();
    expect(readTransferReviewNotes(' visto ')).toBe('visto');
    expect(readTransferReviewNotes('x'.repeat(2001))).toBeNull();
    expect(transferStatusLabel('submitted', false)).toBe('Por confirmar');
    expect(transferStatusLabel('rejected', true)).toBe('Refused');
    expect(transferStatusLabel('otro', false)).toBe('otro');
  });
});
